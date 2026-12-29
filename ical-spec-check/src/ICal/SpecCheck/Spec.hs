{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | The spec texts that comments quote: RFCs in their plain-text form and
-- errata pages from the RFC editor.
module ICal.SpecCheck.Spec where

import Control.Monad ((>=>))
import Data.Char (isAsciiUpper, isDigit, isSpace)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Data.List (mapAccumL, partition)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import Myers.Diff (PolyDiff (..), getGroupedVectorDiffBy)
import Text.HTML.TagSoup (Tag (..), innerText, isTagCloseName, isTagOpenName, parseTags, partitions)
import Text.Read (readMaybe)

-- | The name of an RFC, as in its file name: @rfc5545@
newtype RfcName = RfcName {unRfcName :: Text}
  deriving (Show, Eq, Ord)

-- | A section number like @3.8.1.2@ or @A.1@, or the title of an unnumbered
-- section like @Abstract@.
newtype SectionId = SectionId {unSectionId :: Text}
  deriving (Show, Eq, Ord)

-- | The text before the first section heading.
frontMatter :: SectionId
frontMatter = SectionId "front-matter"

-- | Whether the second section is the first one or one of its subsections.
sectionWithin :: SectionId -> SectionId -> Bool
sectionWithin (SectionId parent) (SectionId child) =
  child == parent || T.snoc parent '.' `T.isPrefixOf` child

data Rfc = Rfc
  { rfcName :: !RfcName,
    rfcScope :: !RfcScope,
    rfcLines :: !(Vector Text),
    rfcWords :: !(Vector RfcWord)
  }
  deriving (Show)

-- | How much of an RFC the code has to quote.
data RfcScope
  = RfcScopeImplemented
  | -- | Only an RFC that comments refer to, so no part of it has to be quoted
    RfcScopeReferenced
  deriving (Show, Eq)

data RfcWord = RfcWord
  { rfcWordText :: !Text,
    -- | One-based line number in the RFC file
    rfcWordLine :: !Int,
    rfcWordSection :: !SectionId,
    rfcWordKind :: !WordKind
  }
  deriving (Show)

-- | Headings are part of the text that a quote may span, but nobody needs to
-- quote them.
data WordKind
  = WordKindHeading
  | WordKindBody
  deriving (Show, Eq)

rfcSections :: Rfc -> [SectionId]
rfcSections = V.toList . V.uniq . V.map rfcWordSection . rfcWords

parseRfc :: RfcScope -> RfcName -> Text -> Rfc
parseRfc scope name contents =
  let ls = T.lines contents
      step :: SectionId -> (Int, Text) -> (SectionId, [RfcWord])
      step section (lineNumber, line) =
        let wordsAs kind s =
              map
                ( \w ->
                    RfcWord
                      { rfcWordText = w,
                        rfcWordLine = lineNumber,
                        rfcWordSection = s,
                        rfcWordKind = kind
                      }
                )
                (T.words line)
         in case classifyRfcLine line of
              RfcLinePageBoundary -> (section, [])
              RfcLineHeading newSection -> (newSection, wordsAs WordKindHeading newSection)
              RfcLineBody -> (section, wordsAs WordKindBody section)
      (_, wordss) = mapAccumL step frontMatter (zip [1 ..] ls)
   in Rfc
        { rfcName = name,
          rfcScope = scope,
          rfcLines = V.fromList ls,
          rfcWords = V.fromList (concat wordss)
        }

data RfcLine
  = -- | Page headers, footers and form feeds: these interrupt paragraphs,
    -- which quotes do not reproduce.
    RfcLinePageBoundary
  | RfcLineHeading !SectionId
  | RfcLineBody

classifyRfcLine :: Text -> RfcLine
classifyRfcLine line =
  let indented = maybe True (isSpace . fst) (T.uncons line)
   in if
        | T.any (== '\f') line -> RfcLinePageBoundary
        | indented -> RfcLineBody
        | "RFC " `T.isPrefixOf` line -> RfcLinePageBoundary
        | "[Page " `T.isInfixOf` line && "]" `T.isSuffixOf` line -> RfcLinePageBoundary
        | otherwise -> maybe RfcLineBody RfcLineHeading (headingSection line)

headingSection :: Text -> Maybe SectionId
headingSection line =
  let isNumber c = not (T.null c) && T.all isDigit c
      isAppendixLetter c = T.length c == 1 && T.all isAsciiUpper c
      stripped = T.strip line
      firstWord = T.takeWhile (not . isSpace) line
      appendix = T.stripPrefix "Appendix " line
   in if stripped `elem` unnumberedHeadings
        then Just (SectionId stripped)
        else case appendix of
          Just rest -> SectionId <$> T.stripSuffix "." (T.takeWhile (not . isSpace) rest)
          Nothing -> do
            number <- T.stripSuffix "." firstWord
            let components = T.splitOn "." number
            case components of
              [] -> Nothing
              (c : cs) ->
                if (isNumber c || (isAppendixLetter c && not (null cs))) && all isNumber cs
                  then Just (SectionId number)
                  else Nothing

unnumberedHeadings :: [Text]
unnumberedHeadings =
  "Abstract" : "Acknowledgments" : "Acknowledgements" : boilerplateHeadings

-- | Headings of the sections that every RFC has, and that never say anything
-- for an implementation to do.
boilerplateHeadings :: [Text]
boilerplateHeadings =
  [ "Status of This Memo",
    "Copyright Notice",
    "Copyright and License Notice",
    "Table of Contents",
    "Author's Address",
    "Authors' Addresses"
  ]

isBoilerplate :: SectionId -> Bool
isBoilerplate section =
  section == frontMatter || unSectionId section `elem` boilerplateHeadings

-- | The number of an erratum, as in @https://www.rfc-editor.org/errata/eid5602@
newtype ErratumId = ErratumId {unErratumId :: Word}
  deriving (Show, Eq, Ord)

data ErratumStatus
  = ErratumStatusVerified
  | ErratumStatusReported
  | ErratumStatusHeldForDocumentUpdate
  | ErratumStatusRejected
  deriving (Show, Eq)

data Erratum = Erratum
  { erratumId :: !ErratumId,
    erratumRfc :: !RfcName,
    erratumStatus :: !ErratumStatus,
    erratumSection :: !SectionId,
    erratumSays :: !Text,
    erratumShouldSay :: !Text,
    erratumNotes :: !(Maybe Text)
  }
  deriving (Show)

-- | Why an erratum page could not be read.
data ErratumError
  = ErratumErrorNoStatus
  | ErratumErrorUnknownStatus !Text
  | ErratumErrorNoSection
  | ErratumErrorPreBlocks !Int
  deriving (Show)

renderErratumError :: ErratumError -> String
renderErratumError = \case
  ErratumErrorNoStatus -> "No status found."
  ErratumErrorUnknownStatus s -> unwords ["Unknown status:", show @Text s]
  ErratumErrorNoSection -> "No \"Section ... says:\" found."
  ErratumErrorPreBlocks n -> unwords ["Expected two or three <pre> blocks, but found", show @Int n]

-- | Parse the part of an erratum page that describes the erratum.
parseErratum :: RfcName -> ErratumId -> Text -> Either ErratumError Erratum
parseErratum rfc eid html = do
  let tags = parseTags html
  let texts = filter (not . T.null) [T.strip t | TagText t <- tags]
  statusText <- case dropWhile (/= "Status:") texts of
    (_ : s : _) -> Right s
    _ -> Left ErratumErrorNoStatus
  status <- case statusText of
    "Verified" -> Right ErratumStatusVerified
    "Reported" -> Right ErratumStatusReported
    "Held for Document Update" -> Right ErratumStatusHeldForDocumentUpdate
    "Rejected" -> Right ErratumStatusRejected
    s -> Left (ErratumErrorUnknownStatus s)
  -- Some errata add a page number after the section, as in
  -- @Section 2.1 (pg 7) says:@.
  section <-
    maybe (Left ErratumErrorNoSection) Right $
      listToMaybe $
        mapMaybe (fmap (\t -> T.takeWhile (/= ' ') (fromMaybe t (T.stripPrefix "Appendix " t))) . (T.stripPrefix "Section " >=> T.stripSuffix " says:")) texts
  let pres =
        map
          (innerText . takeWhile (not . isTagCloseName "pre"))
          (partitions (isTagOpenName "pre") tags)
  (says, shouldSay, notes) <- case pres of
    [s, ss] -> Right (s, ss, Nothing)
    [s, ss, n] -> Right (s, ss, Just n)
    _ -> Left (ErratumErrorPreBlocks (length pres))
  pure
    Erratum
      { erratumId = eid,
        erratumRfc = rfc,
        erratumStatus = status,
        erratumSection = SectionId section,
        erratumSays = says,
        erratumShouldSay = shouldSay,
        erratumNotes = notes
      }

-- | A line of the old or the new text of an erratum.
data ErratumLine
  = -- | Text of the RFC
    ErratumLineText ![Text]
  | -- | A line of only @^@s that points at what changes in the line above it
    ErratumLineMarker ![Text]
  | -- | A line of only @...@, for text that the erratum leaves out
    ErratumLineElision

erratumLines :: Text -> [ErratumLine]
erratumLines =
  map
    ( \l ->
        let ws = T.words l
         in if
              | T.strip l == "..." -> ErratumLineElision
              | not (null ws) && all (T.all (== '^')) ws -> ErratumLineMarker ws
              | otherwise -> ErratumLineText ws
    )
    . T.lines

-- | The runs of RFC text between elisions, with the positions of their words
-- counted from the given one.
erratumSegments :: Int -> Text -> [Vector (Int, Text)]
erratumSegments start t =
  let go :: Int -> [ErratumLine] -> NonEmpty [(Int, Text)]
      go position = \case
        [] -> [] :| []
        (l : ls) -> case l of
          ErratumLineText ws ->
            let (s :| ss) = go (position + length ws) ls
             in (zip [position ..] ws ++ s) :| ss
          ErratumLineMarker ws -> go (position + length ws) ls
          ErratumLineElision ->
            let (s :| ss) = go (position + 1) ls
             in [] :| (s : ss)
   in map V.fromList (filter (not . null) (NE.toList (go start (erratumLines t))))

parseErratumId :: Text -> Maybe ErratumId
parseErratumId = fmap ErratumId . readMaybe . T.unpack

data SourceId
  = SourceIdRfc !RfcName
  | SourceIdErratum !RfcName !ErratumId
  deriving (Show, Eq, Ord)

-- | The words of a source, in which quotes are searched.
data Haystack = Haystack
  { haystackSource :: !SourceId,
    haystackWords :: !(Vector Text),
    haystackIndex :: !(Map Text IntSet),
    -- [allow:HsStrictFields] Only finding the closest text for a mismatched
    -- quote needs it, so it is left lazy.
    haystackTrigrams :: Map (Text, Text, Text) IntSet
  }

makeHaystack :: SourceId -> Vector Text -> Haystack
makeHaystack source ws =
  Haystack
    { haystackSource = source,
      haystackWords = ws,
      haystackIndex = M.fromListWith IS.union [(w, IS.singleton i) | (i, w) <- V.toList (V.indexed ws)],
      haystackTrigrams =
        M.fromListWith
          IS.union
          (V.toList (V.izipWith3 (\i a b c -> ((a, b, c), IS.singleton i)) ws (V.drop 1 ws) (V.drop 2 ws)))
    }

-- | The haystack of an RFC as it was published, without its errata.
--
-- The position of a word is its position in 'rfcWords'.
rfcHaystack :: Rfc -> Haystack
rfcHaystack rfc = makeHaystack (SourceIdRfc (rfcName rfc)) (V.map rfcWordText (rfcWords rfc))

-- | The positions at which the haystack reads the needle, in order.
occurrencesBy :: (Text -> Text -> Bool) -> (Text -> [Text]) -> Vector Text -> Haystack -> [Int]
occurrencesBy matches indexKeys needle haystack =
  case V.uncons needle of
    Nothing -> []
    Just (firstWord, _) ->
      let n = V.length needle
          readsNeedleAt i =
            let window = V.take n (V.drop i (haystackWords haystack))
             in V.length window == n && V.and (V.zipWith matches needle window)
       in filter readsNeedleAt $
            IS.toAscList $
              IS.unions $
                map (\k -> M.findWithDefault IS.empty k (haystackIndex haystack)) (indexKeys firstWord)

-- | The positions of the segments after the first one, each at its first
-- occurrence after the previous one.
laterOccurrences :: Int -> [(Int, [Int])] -> Maybe [Int]
laterOccurrences from = \case
  [] -> Just []
  ((len, starts) : others) -> do
    start <- listToMaybe (dropWhile (< from) starts)
    (start :) <$> laterOccurrences (start + len) others

data SpecError
  = SpecErrorErratumParse !RfcName !ErratumId !ErratumError
  | -- | An erratum file whose name is not an erratum number.
    SpecErrorErratumFileNotNumbered !RfcName !Text
  | -- | The text that an erratum says the RFC says, does not occur in the RFC.
    SpecErrorErratumSaysNotFound !RfcName !ErratumId
  | -- | The old and the new text of an erratum leave out different numbers of
    -- parts, so it is unclear which part replaces which.
    SpecErrorErratumElisionsDiffer !ErratumId
  | SpecErrorErratumForUnknownRfc !RfcName !ErratumId
  deriving (Show)

-- | An erratum with the text of its page, and where it changes the RFC.
data ErratumText = ErratumText
  { erratumTextErratum :: !Erratum,
    erratumTextHaystack :: !Haystack,
    erratumTextChanges :: ![ErratumChange]
  }

-- | One place where an erratum changes the RFC.
data ErratumChange = ErratumChange
  { -- | The words of the RFC that change, or the word next to the place where
    -- the erratum only adds words.
    --
    -- Nothing if the erratum does not say where in its section it adds words.
    erratumChangeOld :: !(Maybe IntSet),
    -- | The words of the page of the erratum that replace them, or the word
    -- next to the place where the erratum only removes words.
    erratumChangeNew :: !IntSet
  }
  deriving (Show)

-- | Whether an erratum changes the RFC.
--
-- One that nobody has judged yet counts, so that whoever reads the quote of
-- the RFC knows about it.
erratumApplies :: Erratum -> Bool
erratumApplies erratum = case erratumStatus erratum of
  ErratumStatusVerified -> True
  ErratumStatusReported -> True
  ErratumStatusHeldForDocumentUpdate -> True
  ErratumStatusRejected -> False

-- | The text of the page of an erratum, compared with the RFC.
erratumText :: Map RfcName Rfc -> Erratum -> Either SpecError ErratumText
erratumText rfcs erratum = do
  let says = T.words (erratumSays erratum)
  let beforeSays = T.words (T.unwords ["Section", unSectionId (erratumSection erratum), "says:"])
  let beforeShouldSay = beforeSays ++ says ++ T.words "It should say:"
  let haystack =
        makeHaystack (SourceIdErratum (erratumRfc erratum) (erratumId erratum)) $
          V.fromList $
            concat
              [ beforeShouldSay,
                T.words (erratumShouldSay erratum),
                maybe [] (\notes -> T.words "Notes:" ++ T.words notes) (erratumNotes erratum)
              ]
  let newSegments = erratumSegments (length beforeShouldSay) (erratumShouldSay erratum)
  changes <-
    if
      | not (erratumApplies erratum) -> Right []
      | T.unwords says == "[Missing item]" ->
          Right
            [ ErratumChange
                { erratumChangeOld = Nothing,
                  erratumChangeNew = IS.fromList (concatMap (map fst . V.toList) newSegments)
                }
            ]
      | otherwise -> do
          rfc <-
            maybe (Left (SpecErrorErratumForUnknownRfc (erratumRfc erratum) (erratumId erratum))) Right $
              M.lookup (erratumRfc erratum) rfcs
          oldSegments <-
            maybe (Left (SpecErrorErratumSaysNotFound (erratumRfc erratum) (erratumId erratum))) Right $
              locateErratum rfc erratum
          if length oldSegments == length newSegments
            then Right (concat (zipWith segmentChanges oldSegments newSegments))
            else Left (SpecErrorErratumElisionsDiffer (erratumId erratum))
  pure
    ErratumText
      { erratumTextErratum = erratum,
        erratumTextHaystack = haystack,
        erratumTextChanges = changes
      }

-- | The segments of an erratum's old text, with their positions in the RFC.
locateErratum :: Rfc -> Erratum -> Maybe [Vector (Int, Text)]
locateErratum rfc erratum =
  let haystack = rfcHaystack rfc
      segments = map (V.map snd) (erratumSegments 0 (erratumSays erratum))
      occurrences segment = occurrencesBy (==) pure segment haystack
      startsInSection i = maybe False (sectionWithin (erratumSection erratum) . rfcWordSection) (rfcWords rfc V.!? i)
      withPositions start = V.imap (\i w -> (start + i, w))
   in case segments of
        [] -> Nothing
        (firstSegment : otherSegments) ->
          let (preferred, others) = partition startsInSection (occurrences firstSegment)
              laterSegments = map (\s -> (V.length s, occurrences s)) otherSegments
              startsFrom start = (start :) <$> laterOccurrences (start + V.length firstSegment) laterSegments
           in (\starts -> zipWith withPositions starts segments)
                <$> listToMaybe (mapMaybe startsFrom (preferred ++ others))

-- | Where two versions of a text differ.
segmentChanges :: Vector (Int, Text) -> Vector (Int, Text) -> [ErratumChange]
segmentChanges old new =
  let -- The positions of a number of words, or of the word before the place
      -- where there are none.
      -- At the start of the text, there is only a word after that place.
      wordsAt :: Vector (Int, Text) -> Int -> Int -> IntSet
      wordsAt ws from len =
        let positions = IS.fromList . map fst . V.toList
         in if len > 0
              then positions (V.take len (V.drop from ws))
              else positions (V.take 1 (V.drop (max 0 (from - 1)) ws))
      go :: Int -> Int -> [PolyDiff (Vector (Int, Text)) (Vector (Int, Text))] -> [ErratumChange]
      go oldFrom newFrom groups =
        let (changed, rest) = break isBoth groups
            oldLength = sum (map (\case First ws -> V.length ws; Second _ -> 0; Both _ _ -> 0) changed)
            newLength = sum (map (\case First _ -> 0; Second ws -> V.length ws; Both _ _ -> 0) changed)
            changes =
              [ ErratumChange
                  { erratumChangeOld = Just (wordsAt old oldFrom oldLength),
                    erratumChangeNew = wordsAt new newFrom newLength
                  }
              | not (null changed)
              ]
         in changes ++ case rest of
              [] -> []
              (Both ws _ : others) -> go (oldFrom + oldLength + V.length ws) (newFrom + newLength + V.length ws) others
              (First _ : _) -> []
              (Second _ : _) -> []
      isBoth = \case
        Both _ _ -> True
        First _ -> False
        Second _ -> False
   in go 0 0 (V.toList (getGroupedVectorDiffBy (\(_, a) (_, b) -> a == b) old new))

lastMaybe :: [a] -> Maybe a
lastMaybe = listToMaybe . reverse
