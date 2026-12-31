{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

-- | Comparing quotes with the spec texts.
module ICal.SpecCheck.Check where

import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import ICal.SpecCheck.Link
import ICal.SpecCheck.Quote
import ICal.SpecCheck.Spec
import Myers.Diff (PolyDiff (..), getGroupedVectorDiffBy)

-- | Whether a word of a quote is the same as a word of the spec.
--
-- Haddock needs some characters escaped with a backslash, and a quote may or
-- may not escape them.
wordMatches :: Text -> Text -> Bool
wordMatches quoted spec = quoted == spec || unescapeHaddock quoted == spec

unescapeHaddock :: Text -> Text
unescapeHaddock =
  let go :: String -> String
      go = \case
        ('\\' : c : rest) -> c : go rest
        (c : rest) -> c : go rest
        [] -> []
   in T.pack . go . T.unpack

quoteIndexKeys :: Text -> [Text]
quoteIndexKeys w = S.toList (S.fromList [w, unescapeHaddock w])

-- | Where a quote occurs in a haystack: the positions of the words of each
-- segment.
data Match = Match
  { matchSource :: !SourceId,
    matchSegments :: !(NonEmpty IntSet)
  }
  deriving (Show)

matchWords :: Match -> IntSet
matchWords = IS.unions . NE.toList . matchSegments

haystackMatches :: Haystack -> Quote -> [Match]
haystackMatches haystack quote =
  let (firstSegment :| otherSegments) = quoteSegments quote
      occurrences s = occurrencesBy wordMatches quoteIndexKeys s haystack
      laterSegments = map (\s -> (V.length s, occurrences s)) otherSegments
      segmentAt start s = IS.fromDistinctAscList [start .. start + V.length s - 1]
   in mapMaybe
        ( \start ->
            ( \laterStarts ->
                Match
                  { matchSource = haystackSource haystack,
                    matchSegments = segmentAt start firstSegment :| zipWith segmentAt laterStarts otherSegments
                  }
            )
              <$> laterOccurrences (start + V.length firstSegment) laterSegments
        )
        (occurrences firstSegment)

-- | The places in the spec that a quote is taken to quote.
--
-- Short quotes often occur more than once, so this prefers occurrences that
-- agree with the link above the quote, and otherwise takes the first
-- occurrence in each haystack.
quoteMatches :: Map RfcName Rfc -> [Haystack] -> Quote -> [Match]
quoteMatches rfcs haystacks quote =
  let allMatches = concatMap (`haystackMatches` quote) haystacks
      preferred = filter (\m -> maybe False (\hint -> hintFits rfcs hint m) (quoteHint quote)) allMatches
      chosen = if null preferred then allMatches else preferred
   in M.elems (M.fromListWith (\_ earlier -> earlier) (map (\m -> (matchSource m, m)) chosen))

-- | The RFC words that a match covers.
--
-- Quoting an erratum does not cover the text that it changes, because the
-- original has to be quoted next to it.
matchCoverage :: Match -> Map RfcName IntSet
matchCoverage match = case matchSource match of
  SourceIdRfc rfc -> M.singleton rfc (matchWords match)
  SourceIdErratum _ _ -> M.empty

-- | A quote of text that an erratum changes, without the erratum right below it
data MissingErratum = MissingErratum
  { missingErratumQuote :: !Quote,
    missingErratumId :: !ErratumId
  }
  deriving (Show)

-- | The errata that are missing next to the quotes of one comment.
--
-- The quotes right below a quote of an RFC have to show every change that an
-- erratum makes to the words in it.
missingErrata :: Map ErratumId ErratumText -> [(Quote, [Match])] -> [MissingErratum]
missingErrata errata = \case
  [] -> []
  ((quote, matches) : rest) ->
    let isErratumQuote (q, _) = case quoteHint q of
          Just (HintErratum _) -> True
          Just (HintSection _ _) -> False
          Nothing -> False
        shown = concatMap snd (takeWhile isErratumQuote rest)
        missing =
          [ MissingErratum
              { missingErratumQuote = quote,
                missingErratumId = eid
              }
          | not (isErratumQuote (quote, matches)),
            (eid, erratum) <- M.toList errata,
            any (\change -> any (matchReads (erratumRfc (erratumTextErratum erratum)) change) matches && not (any (matchShows eid change) shown)) (erratumTextChanges erratum)
          ]
     in missing ++ missingErrata errata rest

-- | Whether a match in an RFC reads words that an erratum changes.
matchReads :: RfcName -> ErratumChange -> Match -> Bool
matchReads rfc change match = case matchSource match of
  SourceIdRfc r -> r == rfc && maybe False (intersects (matchWords match)) (erratumChangeOld change)
  SourceIdErratum _ _ -> False

-- | Whether a match reads the words that an erratum puts in place.
matchShows :: ErratumId -> ErratumChange -> Match -> Bool
matchShows eid change match = case matchSource match of
  SourceIdErratum _ e -> e == eid && intersects (matchWords match) (erratumChangeNew change)
  SourceIdRfc _ -> False

intersects :: IntSet -> IntSet -> Bool
intersects a b = not (IS.disjoint a b)

-- | The errata with a change that no quote shows.
--
-- This finds the errata that do not say where in the RFC they add text.
unquotedErrata :: Map ErratumId ErratumText -> [Match] -> [ErratumId]
unquotedErrata errata matches =
  [ eid
  | (eid, erratum) <- M.toList errata,
    any (\change -> not (any (matchShows eid change) matches)) (erratumTextChanges erratum)
  ]

-- | A quote that does not occur in the spec, compared to the text it most
-- likely means to quote.
data Mismatch = Mismatch
  { mismatchSource :: !SourceId,
    -- | The position of the first word of the compared text
    mismatchPosition :: !Int,
    -- | First: only in the quote, Second: only in the spec
    mismatchDiff :: !(Vector (PolyDiff (Vector Text) (Vector Text)))
  }
  deriving (Show)

-- | Locate the most likely quoted text by letting every three consecutive
-- quote words vote for where the quote would start, and diff the quote with
-- the text there.
--
-- A quote that shares no three consecutive words with the spec lets every
-- single word vote instead.
closestMismatch :: [Haystack] -> Quote -> Maybe Mismatch
closestMismatch haystacks quote =
  let qws = quoteWords quote
      unescaped = V.map unescapeHaddock qws
      quoteTrigrams = V.toList (V.izipWith3 (\i a b c -> (i, (a, b, c))) unescaped (V.drop 1 unescaped) (V.drop 2 unescaped))
      votesBy :: (Ord k) => [(Int, k)] -> (Haystack -> Map k IntSet) -> Map (Int, Int) Int
      votesBy keys index =
        M.fromListWith
          (+)
          [ ((ri, rp - qi), 1 :: Int)
          | (ri, r) <- zip [0 ..] haystacks,
            (qi, key) <- keys,
            rp <- IS.toList (M.findWithDefault IS.empty key (index r))
          ]
      trigramVotes = votesBy quoteTrigrams haystackTrigrams
      votes =
        if M.null trigramVotes
          then votesBy (V.toList (V.indexed unescaped)) haystackIndex
          else trigramVotes
      -- An earlier haystack wins ties.
      best = case sortOn (\(key, count) -> (Down count, key)) (M.toList votes) of
        [] -> Nothing
        ((key, _) : _) -> Just key
      slack = 10
   in do
        (ri, offset) <- best
        haystack <- case drop ri haystacks of
          (r : _) -> Just r
          [] -> Nothing
        let rws = haystackWords haystack
        let start = max 0 (offset - slack)
        let end = min (V.length rws) (offset + V.length qws + slack)
        let window = V.slice start (max 0 (end - start)) rws
        let diff = getGroupedVectorDiffBy wordMatches qws window
        let isSpecOnly = \case
              Second _ -> True
              First _ -> False
              Both _ _ -> False
        let leading = V.takeWhile isSpecOnly diff
        let trimmed = V.reverse (V.dropWhile isSpecOnly (V.reverse (V.dropWhile isSpecOnly diff)))
        let leadingLength = V.sum (V.map (\case Second ws -> V.length ws; First _ -> 0; Both _ _ -> 0) leading)
        pure
          Mismatch
            { mismatchSource = haystackSource haystack,
              mismatchPosition = start + leadingLength,
              mismatchDiff = trimmed
            }

-- | A section that need not be quoted, with its subsections.
data UnquotedSection = UnquotedSection
  { unquotedSectionRfc :: !RfcName,
    unquotedSectionId :: !SectionId,
    unquotedSectionReason :: !Text
  }
  deriving (Show, Eq)

-- | A constructor that need not refer to the spec, although its type does
data ExemptConstructor = ExemptConstructor
  { exemptConstructorType :: !Text,
    exemptConstructorName :: !Text,
    exemptConstructorReason :: !Text
  }
  deriving (Show, Eq)

-- | A parser or a renderer that need not quote the grammar
data ExemptFunction = ExemptFunction
  { exemptFunctionScope :: !Text,
    exemptFunctionName :: !Text,
    exemptFunctionReason :: !Text
  }
  deriving (Show, Eq)

-- | A grammar rule that need not have both a parser and a renderer
data ExemptRule = ExemptRule
  { exemptRuleRfc :: !RfcName,
    exemptRuleName :: !Text,
    exemptRuleReason :: !Text
  }
  deriving (Show, Eq)

-- | An example in the spec that need not be quoted at a test
data ExemptExample = ExemptExample
  { exemptExampleRfc :: !RfcName,
    -- | The line number in the RFC file where the example starts
    exemptExampleLine :: !Text,
    exemptExampleReason :: !Text
  }
  deriving (Show, Eq)

-- | A line of a file with exceptions that is not of its form.
data ExceptionsError = ExceptionsError
  { exceptionsErrorLineNumber :: !Int,
    exceptionsErrorLine :: !Text,
    exceptionsErrorProblem :: !ExceptionsProblem
  }
  deriving (Show)

data ExceptionsProblem
  = ExceptionsProblemNotTwoWords
  | ExceptionsProblemNoReason
  deriving (Show)

renderExceptionsError :: ExceptionsError -> String
renderExceptionsError ExceptionsError {..} =
  unwords
    [ "Line",
      show @Int exceptionsErrorLineNumber,
      case exceptionsErrorProblem of
        ExceptionsProblemNotTwoWords -> "does not have two words before a colon:"
        ExceptionsProblemNoReason -> "gives no reason after a colon:",
      show @Text exceptionsErrorLine
    ]

-- | Lines of the form @<rfc> <section>: <reason>@.
parseUnquotedSections :: Text -> Either ExceptionsError [UnquotedSection]
parseUnquotedSections =
  parseExceptions $ \rfc section reason ->
    UnquotedSection
      { unquotedSectionRfc = RfcName rfc,
        unquotedSectionId = SectionId section,
        unquotedSectionReason = reason
      }

-- | Lines of the form @<type> <constructor>: <reason>@.
parseExemptConstructors :: Text -> Either ExceptionsError [ExemptConstructor]
parseExemptConstructors =
  parseExceptions $ \typeName constructor reason ->
    ExemptConstructor
      { exemptConstructorType = typeName,
        exemptConstructorName = constructor,
        exemptConstructorReason = reason
      }

-- | Lines of the form @<module or instance> <function>: <reason>@.
parseExemptFunctions :: Text -> Either ExceptionsError [ExemptFunction]
parseExemptFunctions =
  parseExceptions $ \scope function reason ->
    ExemptFunction
      { exemptFunctionScope = scope,
        exemptFunctionName = function,
        exemptFunctionReason = reason
      }

-- | Lines of the form @<rfc> <rule>: <reason>@.
parseExemptRules :: Text -> Either ExceptionsError [ExemptRule]
parseExemptRules =
  parseExceptions $ \rfc rule reason ->
    ExemptRule
      { exemptRuleRfc = RfcName rfc,
        exemptRuleName = rule,
        exemptRuleReason = reason
      }

-- | Lines of the form @<rfc> <line>: <reason>@.
parseExemptExamples :: Text -> Either ExceptionsError [ExemptExample]
parseExemptExamples =
  parseExceptions $ \rfc l reason ->
    ExemptExample
      { exemptExampleRfc = RfcName rfc,
        exemptExampleLine = l,
        exemptExampleReason = reason
      }

-- | Lines with two words, a colon and a reason.
-- Empty lines and lines that start with @#@ are ignored.
parseExceptions :: (Text -> Text -> Text -> a) -> Text -> Either ExceptionsError [a]
parseExceptions toException contents =
  let parseLine (lineNumber, line) =
        let content = T.strip line
            (subject, afterColon) = T.breakOn ":" content
            reason = T.strip (T.drop 1 afterColon)
            lineError problem =
              Left
                ExceptionsError
                  { exceptionsErrorLineNumber = lineNumber,
                    exceptionsErrorLine = line,
                    exceptionsErrorProblem = problem
                  }
         in if T.null content || "#" `T.isPrefixOf` content
              then Right Nothing
              else case T.words subject of
                [first, second]
                  | T.null reason -> lineError ExceptionsProblemNoReason
                  | otherwise -> Right (Just (toException first second reason))
                _ -> lineError ExceptionsProblemNotTwoWords
   in catMaybes <$> traverse parseLine (zip [1 ..] (T.lines contents))

-- | Lines of an RFC section that contain a word that no quote covers.
data Uncovered = Uncovered
  { uncoveredRfc :: !RfcName,
    uncoveredSection :: !SectionId,
    uncoveredLines :: !(NonEmpty Int)
  }
  deriving (Show)

uncoveredText :: [UnquotedSection] -> IntSet -> Rfc -> [Uncovered]
uncoveredText unquoted covered rfc =
  let isUnquoted section =
        any
          (\u -> unquotedSectionRfc u == rfcName rfc && sectionWithin (unquotedSectionId u) section)
          unquoted
      uncoveredWords =
        V.filter
          ( \(i, w) ->
              rfcWordKind w == WordKindBody
                && not (IS.member i covered)
                && not (isBoilerplate (rfcWordSection w))
                && not (isUnquoted (rfcWordSection w))
          )
          (V.indexed (rfcWords rfc))
      bySection =
        M.fromListWith
          S.union
          [(rfcWordSection w, S.singleton (rfcWordLine w)) | (_, w) <- V.toList uncoveredWords]
   in sortOn (NE.head . uncoveredLines) $
        mapMaybe
          ( \(section, ls) ->
              ( \ne ->
                  Uncovered
                    { uncoveredRfc = rfcName rfc,
                      uncoveredSection = section,
                      uncoveredLines = ne
                    }
              )
                <$> NE.nonEmpty (S.toAscList ls)
          )
          (M.toList bySection)

-- | Whether a section would have uncovered text if it were not listed as one
-- that need not be quoted.
needsUnquotedSection :: [UnquotedSection] -> IntSet -> Rfc -> UnquotedSection -> Bool
needsUnquotedSection unquoted covered rfc section =
  any
    (sectionWithin (unquotedSectionId section) . uncoveredSection)
    (uncoveredText (filter (/= section) unquoted) covered rfc)

-- | Whether a match is in the part of the spec that a hint points at.
--
-- A section hint has to name the smallest section that contains the whole
-- match.
-- It does not fit the text of an erratum, so that a comment does not present
-- corrected text as the text of the RFC.
hintFits :: Map RfcName Rfc -> Hint -> Match -> Bool
hintFits rfcs hint match =
  case (hint, matchSource match) of
    (HintSection rfc s, SourceIdRfc r) -> r == rfc && matchSection rfcs match == Just s
    (HintSection _ _, SourceIdErratum _ _) -> False
    (HintErratum eid, SourceIdErratum _ e) -> e == eid
    (HintErratum _, SourceIdRfc _) -> False

-- | The smallest section of the RFC that contains every word of a match.
matchSection :: Map RfcName Rfc -> Match -> Maybe SectionId
matchSection rfcs match = case matchSource match of
  SourceIdErratum _ _ -> Nothing
  SourceIdRfc name -> do
    rfc <- M.lookup name rfcs
    sections <- NE.nonEmpty $ mapMaybe (fmap rfcWordSection . (rfcWords rfc V.!?)) (IS.toList (matchWords match))
    pure $ foldr1 commonSection sections

commonSection :: SectionId -> SectionId -> SectionId
commonSection (SectionId a) (SectionId b) =
  SectionId $
    T.intercalate "." $
      map fst $
        takeWhile (uncurry (==)) (zip (T.splitOn "." a) (T.splitOn "." b))

-- | Whether a quote says where it comes from, correctly.
data Attribution
  = AttributionAttributed
  | -- | There is no link to a section or erratum above the quote, which
    -- comes from here
    AttributionUnattributed !(NonEmpty (SourceId, Maybe SectionId))
  | -- | The quote is not where the link above it points, but here
    AttributionMisattributed !Hint !(NonEmpty (SourceId, Maybe SectionId))
  deriving (Show)

quoteAttribution :: Map RfcName Rfc -> Quote -> NonEmpty Match -> Attribution
quoteAttribution rfcs quote matches =
  let places = NE.map (\m -> (matchSource m, matchSection rfcs m)) matches
   in case quoteHint quote of
        Nothing -> AttributionUnattributed places
        Just hint ->
          if any (hintFits rfcs hint) matches
            then AttributionAttributed
            else AttributionMisattributed hint places
