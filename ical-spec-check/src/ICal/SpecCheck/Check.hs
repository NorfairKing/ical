{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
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
import Data.Maybe (catMaybes, listToMaybe, mapMaybe)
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

-- | Where a quote occurs in a haystack: one path per segment.
data Match = Match
  { matchSource :: !SourceId,
    matchPaths :: !(NonEmpty [Int])
  }
  deriving (Show)

haystackMatches :: Haystack -> Quote -> [Match]
haystackMatches haystack quote =
  let (firstSegment :| otherSegments) = quoteSegments quote
      paths s = pathsBy wordMatches quoteIndexKeys s haystack
      laterPaths = map paths otherSegments
      endPosition path = maybe 0 (nodePosition haystack) (lastMaybe path)
      -- Each later segment is taken at its first occurrence after the
      -- previous one.
      rest :: Int -> [[[Int]]] -> Maybe [[Int]]
      rest from = \case
        [] -> Just []
        (ps : others) ->
          case filter (maybe False ((> from) . nodePosition haystack) . listToMaybe) ps of
            [] -> Nothing
            (p : _) -> (p :) <$> rest (endPosition p) others
   in mapMaybe
        ( \p ->
            ( \ps ->
                Match
                  { matchSource = haystackSource haystack,
                    matchPaths = p :| ps
                  }
            )
              <$> rest (endPosition p) laterPaths
        )
        (paths firstSegment)

-- | The places in the spec that a quote is taken to quote.
--
-- Short quotes often occur more than once, so this prefers occurrences that
-- agree with the link above the quote, and otherwise takes the first
-- occurrence in each haystack.
quoteMatches :: Map RfcName Rfc -> Map ErratumId Erratum -> [Haystack] -> Quote -> [(Haystack, Match)]
quoteMatches rfcs errata haystacks quote =
  let allMatches = concatMap (\h -> map (\m -> (h, m)) (haystackMatches h quote)) haystacks
      fitsHint (h, m) = maybe False (\hint -> hintFits rfcs errata hint h m) (quoteHint quote)
      preferred = filter fitsHint allMatches
      chosen = if null preferred then allMatches else preferred
   in M.elems (M.fromListWith (\_ earlier -> earlier) (map (\(h, m) -> (matchSource m, (h, m))) chosen))

sourceRfc :: SourceId -> RfcName
sourceRfc = \case
  SourceIdRfc r -> r
  SourceIdErratum r _ -> r

-- | The RFC words that a match covers.
--
-- Words that an erratum put in have no origin, so each path covers every
-- RFC word between the first and the last word it can trace back.
matchCoverage :: Haystack -> Match -> Map RfcName IntSet
matchCoverage haystack match =
  M.unionsWith IS.union $
    flip map (NE.toList (matchPaths match)) $ \path ->
      let origins = mapMaybe hayWordOrigin (mapMaybe (haystackWords haystack V.!?) path)
          byRfc = M.fromListWith (++) (map (\(WordRef r i) -> (r, [i])) origins)
       in M.mapMaybe (fmap (\is -> IS.fromList [minimum is .. maximum is]) . NE.nonEmpty) byRfc

-- | A quote that does not occur in the spec, compared to the text it most
-- likely means to quote.
data Mismatch = Mismatch
  { mismatchSource :: !SourceId,
    mismatchReading :: !ReadingKind,
    -- | The first RFC word of the compared text, if it has any
    mismatchOrigin :: !(Maybe WordRef),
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
      readings = [(haystackSource h, r) | h <- haystacks, r <- haystackReadings h]
      votesBy :: (Ord k) => [(Int, k)] -> (Reading -> Map k IntSet) -> Map (Int, Int) Int
      votesBy keys index =
        M.fromListWith
          (+)
          [ ((ri, rp - qi), 1 :: Int)
          | (ri, (_, r)) <- zip [0 ..] readings,
            (qi, key) <- keys,
            rp <- IS.toList (M.findWithDefault IS.empty key (index r))
          ]
      trigramVotes = votesBy quoteTrigrams readingTrigrams
      votes =
        if M.null trigramVotes
          then votesBy (V.toList (V.indexed unescaped)) readingUnigrams
          else trigramVotes
      -- The original reading comes first, so it wins ties.
      best = case sortOn (\(key, count) -> (Down count, key)) (M.toList votes) of
        [] -> Nothing
        ((key, _) : _) -> Just key
      slack = 10
   in do
        (ri, offset) <- best
        (source, reading) <- case drop ri readings of
          (r : _) -> Just r
          [] -> Nothing
        let rws = readingWords reading
        let start = max 0 (offset - slack)
        let end = min (V.length rws) (offset + V.length qws + slack)
        let window = V.map hayWordText (V.slice start (max 0 (end - start)) rws)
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
            { mismatchSource = source,
              mismatchReading = readingKind reading,
              mismatchOrigin = V.find (const True) (V.mapMaybe hayWordOrigin (V.drop (start + leadingLength) rws)),
              mismatchDiff = trimmed
            }

-- | A section that need not be quoted, with its subsections.
data UnquotedSection = UnquotedSection
  { unquotedSectionRfc :: !RfcName,
    unquotedSectionId :: !SectionId,
    unquotedSectionKind :: !UnquotedKind,
    unquotedSectionReason :: !Text
  }
  deriving (Show, Eq)

data UnquotedKind
  = -- | There is no code to put a quote of the section next to
    UnquotedKindNeedsNoQuote
  | -- | The code that the section is about does not exist yet
    UnquotedKindPostponed
  deriving (Show, Eq)

-- | A line of the unquoted sections file that is not of its form.
data UnquotedSectionsError = UnquotedSectionsError
  { unquotedSectionsErrorLineNumber :: !Int,
    unquotedSectionsErrorLine :: !Text,
    unquotedSectionsErrorProblem :: !UnquotedSectionsProblem
  }
  deriving (Show)

data UnquotedSectionsProblem
  = UnquotedSectionsProblemNoSection
  | UnquotedSectionsProblemNoReason
  deriving (Show)

renderUnquotedSectionsError :: UnquotedSectionsError -> String
renderUnquotedSectionsError UnquotedSectionsError {..} =
  unwords
    [ "Line",
      show @Int unquotedSectionsErrorLineNumber,
      case unquotedSectionsErrorProblem of
        UnquotedSectionsProblemNoSection -> "names no section:"
        UnquotedSectionsProblemNoReason -> "gives no reason after a colon:",
      show @Text unquotedSectionsErrorLine
    ]

-- | Lines of the form @<rfc> <section>: <reason>@, or
-- @later <rfc> <section>: <reason>@ for a section that is postponed.
-- Empty lines and lines that start with @#@ are ignored.
parseUnquotedSections :: Text -> Either UnquotedSectionsError [UnquotedSection]
parseUnquotedSections contents =
  let parseLine :: (Int, Text) -> Either UnquotedSectionsError (Maybe UnquotedSection)
      parseLine (lineNumber, line) =
        let stripped = T.strip line
            (kind, content) = maybe (UnquotedKindNeedsNoQuote, stripped) (\rest -> (UnquotedKindPostponed, T.strip rest)) (T.stripPrefix "later " stripped)
            (rfcAndSection, afterColon) = T.breakOn ":" content
            (rfc, section) = T.breakOn " " rfcAndSection
            reason = T.strip (T.drop 1 afterColon)
            lineError problem =
              Left
                UnquotedSectionsError
                  { unquotedSectionsErrorLineNumber = lineNumber,
                    unquotedSectionsErrorLine = line,
                    unquotedSectionsErrorProblem = problem
                  }
         in if
              | T.null content || "#" `T.isPrefixOf` content -> Right Nothing
              | T.null (T.strip section) -> lineError UnquotedSectionsProblemNoSection
              | T.null reason -> lineError UnquotedSectionsProblemNoReason
              | otherwise ->
                  Right
                    ( Just
                        UnquotedSection
                          { unquotedSectionRfc = RfcName rfc,
                            unquotedSectionId = SectionId (T.strip section),
                            unquotedSectionKind = kind,
                            unquotedSectionReason = reason
                          }
                    )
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

-- | Whether a match is in the part of the spec that a hint points at.
--
-- A section hint has to name the smallest section that contains the whole
-- match.
-- An erratum hint fits a match in the erratum itself, and a match in the RFC
-- within the section that the erratum is about.
hintFits :: Map RfcName Rfc -> Map ErratumId Erratum -> Hint -> Haystack -> Match -> Bool
hintFits rfcs errata hint haystack match =
  let section = matchSection rfcs haystack match
   in case (hint, haystackSource haystack) of
        (HintSection rfc s, SourceIdRfc r) -> r == rfc && section == Just s
        (HintSection rfc s, SourceIdErratum r eid) ->
          r == rfc && fmap erratumSection (M.lookup eid errata) == Just s
        (HintErratum eid, SourceIdErratum _ e) -> e == eid
        (HintErratum eid, SourceIdRfc r) -> case M.lookup eid errata of
          Nothing -> False
          Just erratum ->
            erratumRfc erratum == r
              && maybe False (sectionWithin (erratumSection erratum)) section

-- | The smallest section that contains every RFC word that a match traces
-- back to.
matchSection :: Map RfcName Rfc -> Haystack -> Match -> Maybe SectionId
matchSection rfcs haystack match =
  fmap (foldr1 commonSection) $
    NE.nonEmpty $
      concatMap (mapMaybe (haystackWordSection rfcs haystack)) (NE.toList (matchPaths match))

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

quoteAttribution :: Map RfcName Rfc -> Map ErratumId Erratum -> Quote -> NonEmpty (Haystack, Match) -> Attribution
quoteAttribution rfcs errata quote matches =
  let places = fmap (\(h, m) -> (matchSource m, matchSection rfcs h m)) matches
   in case quoteHint quote of
        Nothing -> AttributionUnattributed places
        Just hint ->
          if any (uncurry (hintFits rfcs errata hint)) matches
            then AttributionAttributed
            else AttributionMisattributed hint places
