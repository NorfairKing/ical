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
import Data.List (mapAccumL, partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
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
    rfcLines :: !(Vector Text),
    rfcWords :: !(Vector RfcWord)
  }
  deriving (Show)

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

parseRfc :: RfcName -> Text -> Rfc
parseRfc name contents =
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
  "Abstract" : "Acknowledgments" : boilerplateHeadings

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
        mapMaybe (fmap (T.takeWhile (/= ' ')) . (T.stripPrefix "Section " >=> T.stripSuffix " says:")) texts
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

-- | The runs of RFC text between elisions
erratumSegments :: Text -> [Vector Text]
erratumSegments t =
  let go :: [ErratumLine] -> NonEmpty [Text]
      go = \case
        [] -> [] :| []
        (l : ls) ->
          let (s :| ss) = go ls
           in case l of
                ErratumLineText ws -> (ws ++ s) :| ss
                ErratumLineMarker _ -> s :| ss
                ErratumLineElision -> [] :| (s : ss)
   in map V.fromList (filter (not . null) (NE.toList (go (erratumLines t))))

parseErratumId :: Text -> Maybe ErratumId
parseErratumId = fmap ErratumId . readMaybe . T.unpack

-- | Where a word of a haystack came from, so that matching it covers that
-- word of the RFC.
data WordRef = WordRef
  { wordRefRfc :: !RfcName,
    wordRefIndex :: !Int
  }
  deriving (Show, Eq, Ord)

data SourceId
  = SourceIdRfc !RfcName
  | SourceIdErratum !RfcName !ErratumId
  deriving (Show, Eq, Ord)

data HayWord = HayWord
  { hayWordText :: !Text,
    hayWordOrigin :: !(Maybe WordRef)
  }
  deriving (Show)

-- | The text of a source, in which quotes are searched.
--
-- The words form a graph: every path through it reads a version of the text.
-- For an RFC, the versions are the RFC with any of its verified errata
-- applied, because a quote may include some errata and not others.
data Haystack = Haystack
  { haystackSource :: !SourceId,
    haystackWords :: !(Vector HayWord),
    haystackNext :: !(Vector [Int]),
    haystackPrev :: !(Vector [Int]),
    -- | Where a word is in the original text.
    -- A word that an erratum put in is where the text it replaces starts.
    haystackPosition :: !(Vector Int),
    haystackIndex :: !(Map Text IntSet),
    -- | Versions of the text, read from start to end, to compare quotes that
    -- occur nowhere with
    haystackReadings :: ![Reading]
  }

data ReadingKind
  = ReadingKindOriginal
  | ReadingKindWithAllErrata
  deriving (Show, Eq)

data Reading = Reading
  { readingKind :: !ReadingKind,
    readingWords :: !(Vector HayWord),
    -- [allow:HsStrictFields] Only finding the closest text for a mismatched
    -- quote needs it, so it is left lazy.
    readingTrigrams :: Map (Text, Text, Text) IntSet,
    -- [allow:HsStrictFields] Left lazy like the trigrams, because only quotes
    -- that share no three consecutive words with the reading need it.
    readingUnigrams :: Map Text IntSet
  }

makeReading :: ReadingKind -> Vector HayWord -> Reading
makeReading kind ws =
  Reading
    { readingKind = kind,
      readingWords = ws,
      readingTrigrams =
        let texts = V.map hayWordText ws
         in M.fromListWith
              IS.union
              (V.toList (V.izipWith3 (\i a b c -> ((a, b, c), IS.singleton i)) texts (V.drop 1 texts) (V.drop 2 texts))),
      readingUnigrams = wordIndex ws
    }

wordIndex :: Vector HayWord -> Map Text IntSet
wordIndex ws =
  M.fromListWith
    IS.union
    [(hayWordText w, IS.singleton i) | (i, w) <- V.toList (V.indexed ws)]

-- | A haystack with a single version of its text.
linearHaystack :: SourceId -> Vector HayWord -> Haystack
linearHaystack source ws =
  let n = V.length ws
   in Haystack
        { haystackSource = source,
          haystackWords = ws,
          haystackNext = V.generate n (\i -> [i + 1 | i + 1 < n]),
          haystackPrev = V.generate n (\i -> [i - 1 | i > 0]),
          haystackPosition = V.generate n id,
          haystackIndex = wordIndex ws,
          haystackReadings = [makeReading ReadingKindOriginal ws]
        }

rfcHayWords :: Rfc -> Vector HayWord
rfcHayWords rfc =
  V.imap
    ( \i w ->
        HayWord
          { hayWordText = rfcWordText w,
            hayWordOrigin = Just (WordRef (rfcName rfc) i)
          }
    )
    (rfcWords rfc)

-- | All paths through the haystack that read the needle, in order of where
-- they start.
pathsBy :: (Text -> Text -> Bool) -> (Text -> [Text]) -> Vector Text -> Haystack -> [[Int]]
pathsBy matches indexKeys needle haystack =
  let wordMatchesAt k node =
        case (needle V.!? k, haystackWords haystack V.!? node) of
          (Just w, Just hw) -> matches w (hayWordText hw)
          _ -> False
      go :: Int -> Int -> [[Int]]
      go k node
        | not (wordMatchesAt k node) = []
        | k + 1 >= V.length needle = [[node]]
        | otherwise = map (node :) (maybe [] (concatMap (go (k + 1))) (haystackNext haystack V.!? node))
   in case V.uncons needle of
        Nothing -> []
        Just (firstWord, _) ->
          concatMap (go 0) $
            IS.toAscList $
              IS.unions $
                map (\k -> M.findWithDefault IS.empty k (haystackIndex haystack)) (indexKeys firstWord)

exactPaths :: Vector Text -> Haystack -> [[Int]]
exactPaths = pathsBy (==) pure

nodePosition :: Haystack -> Int -> Int
nodePosition haystack node = fromMaybe node (haystackPosition haystack V.!? node)

-- | The section a word of a haystack was taken from, if any.
haystackWordSection :: Map RfcName Rfc -> Haystack -> Int -> Maybe SectionId
haystackWordSection rfcs haystack i = do
  hayWord <- haystackWords haystack V.!? i
  WordRef name ix <- hayWordOrigin hayWord
  rfc <- M.lookup name rfcs
  rfcWordSection <$> rfcWords rfc V.!? ix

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

-- | The paths that read the segments of an erratum's old text.
--
-- Each later segment is taken at its first occurrence after the previous one.
locateErratum :: Map RfcName Rfc -> Haystack -> Erratum -> Maybe [[Int]]
locateErratum rfcs haystack erratum =
  case erratumSegments (erratumSays erratum) of
    [] -> Nothing
    (firstSegment : otherSegments) ->
      let startsInSection = \case
            (i : _) -> maybe False (sectionWithin (erratumSection erratum)) (haystackWordSection rfcs haystack i)
            [] -> False
          (preferred, others) = partition startsInSection (exactPaths firstSegment haystack)
          endPosition path = maybe 0 (nodePosition haystack) (lastMaybe path)
          rest :: Int -> [Vector Text] -> Maybe [[Int]]
          rest from = \case
            [] -> Just []
            (s : ss) ->
              case filter (maybe False ((> from) . nodePosition haystack) . listToMaybe) (exactPaths s haystack) of
                [] -> Nothing
                (p : _) -> (p :) <$> rest (endPosition p) ss
       in listToMaybe $
            mapMaybe
              (\p -> (p :) <$> rest (endPosition p) otherSegments)
              (preferred ++ others)

-- | The haystack of an RFC, with its verified errata as alternatives.
--
-- Verified errata are applied in order of their number, each to the text
-- that the previous ones produced, so a later erratum must quote the text as
-- earlier errata corrected it.
-- An erratum that does not apply is reported and left out.
rfcHaystack :: Map RfcName Rfc -> Rfc -> [Erratum] -> ([SpecError], Haystack)
rfcHaystack rfcs rfc errata =
  let source = SourceIdRfc (rfcName rfc)
      original = linearHaystack source (rfcHayWords rfc)
      verified = sortOn erratumId (filter ((== ErratumStatusVerified) . erratumStatus) errata)
      locate :: Haystack -> Erratum -> Either SpecError [([Int], Vector Text)]
      locate haystack erratum = do
        paths <-
          maybe (Left (SpecErrorErratumSaysNotFound (rfcName rfc) (erratumId erratum))) Right $
            locateErratum rfcs haystack erratum
        let replacements = erratumSegments (erratumShouldSay erratum)
        if length replacements /= length paths
          then Left (SpecErrorErratumElisionsDiffer (erratumId erratum))
          else Right (zip paths replacements)
      step :: ([SpecError], Haystack, Haystack) -> Erratum -> ([SpecError], Haystack, Haystack)
      step (errs, graph, corrected) erratum = case locate graph erratum of
        Left err -> (errs ++ [err], graph, corrected)
        Right branches ->
          let newGraph = foldl' addBranch graph branches
              newCorrected = case locate corrected erratum of
                Left _ -> corrected
                Right linearBranches -> linearHaystack source (spliceLinear (haystackWords corrected) linearBranches)
           in (errs, newGraph {haystackIndex = wordIndex (haystackWords newGraph)}, newCorrected)
      (errors, finalGraph, finalCorrected) = foldl' step ([], original, original) verified
   in ( errors,
        finalGraph
          { haystackReadings =
              makeReading ReadingKindOriginal (haystackWords original)
                : [makeReading ReadingKindWithAllErrata (haystackWords finalCorrected) | not (null verified)]
          }
      )

-- | Add a path that reads the replacement instead of the given path.
addBranch :: Haystack -> ([Int], Vector Text) -> Haystack
addBranch haystack (path, replacement) =
  case (listToMaybe path, lastMaybe path) of
    (Just firstNode, Just lastNode) ->
      let n = V.length (haystackWords haystack)
          k = V.length replacement
          new = [n .. n + k - 1]
          preds = fromMaybe [] (haystackPrev haystack V.!? firstNode)
          succs = fromMaybe [] (haystackNext haystack V.!? lastNode)
          -- The nodes that enter and leave the branch
          entries = if k == 0 then succs else [n]
          exits = if k == 0 then preds else [n + k - 1]
          position = nodePosition haystack firstNode
          newNext = V.fromList [if i + 1 < k then [n + i + 1] else succs | i <- [0 .. k - 1]]
          newPrev = V.fromList [if i > 0 then [n + i - 1] else preds | i <- [0 .. k - 1]]
          next' =
            V.accum (++) (haystackNext haystack V.++ newNext) [(p, entries) | p <- preds]
          prev' =
            V.accum (++) (haystackPrev haystack V.++ newPrev) [(s, exits) | s <- succs]
       in haystack
            { haystackWords =
                haystackWords haystack
                  V.++ V.map
                    ( \t ->
                        HayWord
                          { hayWordText = t,
                            hayWordOrigin = Nothing
                          }
                    )
                    replacement,
              haystackNext = next',
              haystackPrev = prev',
              haystackPosition = haystackPosition haystack V.++ V.fromList (map (const position) new)
            }
    _ -> haystack

-- | Replace contiguous paths of a single version of a text.
spliceLinear :: Vector HayWord -> [([Int], Vector Text)] -> Vector HayWord
spliceLinear ws branches =
  let replace acc (path, new) = case listToMaybe path of
        Nothing -> acc
        Just start ->
          V.concat
            [ V.take start acc,
              V.map
                ( \t ->
                    HayWord
                      { hayWordText = t,
                        hayWordOrigin = Nothing
                      }
                )
                new,
              V.drop (start + length path) acc
            ]
   in -- Replacing from the end keeps the earlier paths' positions valid.
      foldl' replace ws (reverse branches)

-- | The text of an erratum page as a haystack.
--
-- The words of the text that the erratum says the RFC says, are traced back
-- to the RFC, so that quoting the erratum covers that part of the RFC.
erratumHaystack :: Map RfcName Rfc -> Erratum -> Either SpecError Haystack
erratumHaystack rfcs erratum = do
  rfc <-
    maybe (Left (SpecErrorErratumForUnknownRfc (erratumRfc erratum) (erratumId erratum))) Right $
      M.lookup (erratumRfc erratum) rfcs
  paths <-
    maybe (Left (SpecErrorErratumSaysNotFound (rfcName rfc) (erratumId erratum))) Right $
      locateErratum rfcs (linearHaystack (SourceIdRfc (rfcName rfc)) (rfcHayWords rfc)) erratum
  let plain =
        map
          ( \t ->
              HayWord
                { hayWordText = t,
                  hayWordOrigin = Nothing
                }
          )
          . T.words
  let traced :: [Int] -> [ErratumLine] -> [HayWord]
      traced origins = \case
        [] -> []
        (l : ls) -> case l of
          ErratumLineText ws ->
            let (used, unused) = splitAt (length ws) origins
             in zipWith
                  ( \w o ->
                      HayWord
                        { hayWordText = w,
                          hayWordOrigin = Just (WordRef (rfcName rfc) o)
                        }
                  )
                  ws
                  used
                  ++ traced unused ls
          ErratumLineMarker ws -> plain (T.unwords ws) ++ traced origins ls
          ErratumLineElision -> plain "..." ++ traced origins ls
  pure $
    linearHaystack (SourceIdErratum (erratumRfc erratum) (erratumId erratum)) $
      V.fromList $
        concat
          [ plain (T.unwords ["Section", unSectionId (erratumSection erratum), "says:"]),
            traced (concat paths) (erratumLines (erratumSays erratum)),
            plain "It should say:",
            plain (erratumShouldSay erratum),
            maybe [] (\notes -> plain "Notes:" ++ plain notes) (erratumNotes erratum)
          ]

lastMaybe :: [a] -> Maybe a
lastMaybe = listToMaybe . reverse
