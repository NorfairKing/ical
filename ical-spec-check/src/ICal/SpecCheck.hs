{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Check that the spec quotes in the comments of the code are verbatim, and
-- that together they quote the whole spec.
module ICal.SpecCheck (main) where

import Control.Monad (filterM, forM, unless)
import qualified Data.ByteString as SB
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import ICal.SpecCheck.Check
import ICal.SpecCheck.Link
import ICal.SpecCheck.Quote
import ICal.SpecCheck.Spec
import Myers.Diff (PolyDiff (..))
import OptEnvConf
import Path
import Path.IO
import Paths_ical_spec_check (version)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stdout, utf8)
import Text.Colour
import Text.Colour.Term (putChunksLocale)

data Settings = Settings
  { settingSpecDir :: !(Path Abs Dir),
    settingsUnquotedSections :: !(Path Abs File),
    settingSourceDirs :: !(NonEmpty (Path Abs Dir))
  }

settingsP :: Parser Settings
settingsP = do
  settingSpecDir <-
    directoryPathSetting
      [ help "Directory with the spec texts: rfcNNNN.txt files, and errata pages in errata/rfcNNNN/NNNN.html",
        option,
        long "spec-dir",
        metavar "DIR"
      ]
  settingsUnquotedSections <-
    filePathSetting
      [ help "File that lists the spec sections that need not be quoted",
        option,
        long "unquoted-sections",
        metavar "FILE"
      ]
  settingSourceDirs <-
    someNonEmpty $
      directoryPathSetting
        [ help "Directory to look for Haskell files in",
          argument,
          metavar "DIR"
        ]
  pure Settings {..}

main :: IO ()
main = do
  settings <- runParser version "Compare the spec quotes in comments with the spec texts" settingsP
  hSetEncoding stdout utf8
  report <- produceReport settings
  putChunksLocale (renderReport report)
  unless (reportPasses report) exitFailure

data Report = Report
  { reportRfcs :: !(Map RfcName Rfc),
    reportSpecErrors :: ![SpecError],
    reportUnquotedSectionErrors :: ![String],
    reportQuoteErrors :: ![(SomeBase File, QuoteError)],
    reportLinkProblems :: ![(SomeBase File, Link, LinkProblem)],
    reportIncorrect :: ![(SomeBase File, Quote, Maybe Mismatch)],
    -- | Quotes that do not say correctly where they come from
    reportMisattributed :: ![(SomeBase File, Quote, Attribution)],
    reportUncovered :: ![Uncovered],
    -- | Sections that will be quoted once their code exists, with how many of
    -- their lines are not quoted yet
    reportPostponed :: ![(UnquotedSection, Int)],
    reportQuoteCount :: !Int
  }

reportPasses :: Report -> Bool
reportPasses Report {..} =
  and
    [ null reportSpecErrors,
      null reportUnquotedSectionErrors,
      null reportQuoteErrors,
      null reportLinkProblems,
      null reportIncorrect,
      null reportMisattributed,
      null reportUncovered
    ]

produceReport :: Settings -> IO Report
produceReport Settings {..} = do
  (rfcs, errataResults) <- loadSpecs settingSpecDir
  let (erratumParseErrors, errata) = partitionEithers errataResults
  let errataById = M.fromList (map (\e -> (erratumId e, e)) errata)
  unquotedContents <- readTextFile settingsUnquotedSections
  let (unquotedParseErrors, unquoted) = case parseUnquotedSections unquotedContents of
        Left err -> ([renderUnquotedSectionsError err], [])
        Right us -> ([], us)
  -- No quote can depend on an erratum for a section that needs no quote, so
  -- such errata are not applied, and need not be understood.
  let isForUnquotedSection e =
        any
          (\u -> unquotedSectionKind u == UnquotedKindNeedsNoQuote && unquotedSectionRfc u == erratumRfc e && sectionWithin (unquotedSectionId u) (erratumSection e))
          unquoted
  let appliedErrata = filter (not . isForUnquotedSection) errata
  let errataByRfc = M.fromListWith (++) (map (\e -> (erratumRfc e, [e])) appliedErrata)
  let (rfcHaystackErrorss, rfcHaystackList) =
        Prelude.unzip (map (\rfc -> rfcHaystack rfcs rfc (M.findWithDefault [] (rfcName rfc) errataByRfc)) (M.elems rfcs))
  let (erratumHaystackErrors, erratumHaystackList) = partitionEithers (map (erratumHaystack rfcs) appliedErrata)
  let haystackList = rfcHaystackList ++ erratumHaystackList
  let unknownUnquoted =
        flip mapMaybe unquoted $ \u ->
          let known = maybe False (elem (unquotedSectionId u) . rfcSections) (M.lookup (unquotedSectionRfc u) rfcs)
           in if known
                then Nothing
                else Just (unwords ["Unknown section in", fromAbsFile settingsUnquotedSections, ":", show @Text (unRfcName (unquotedSectionRfc u)), show @Text (unSectionId (unquotedSectionId u))])
  sourceFiles <- concat <$> mapM haskellFiles (NE.toList settingSourceDirs)
  cwd <- getCurrentDir
  fileResults <- forM sourceFiles $ \file -> do
    contents <- readTextFile file
    let shownPath = maybe (Abs file) Rel (stripProperPrefix cwd file)
    let (quoteErrors, quotes) = fileQuotes contents
    let linkProblemsHere =
          [ (shownPath, link, problem)
          | link <- textLinks contents,
            problem <- linkProblems (fmap rfcSections . (`M.lookup` rfcs)) (`M.member` errataById) link
          ]
    let checked = map (\q -> (q, quoteMatches rfcs errataById haystackList q)) quotes
    let misattributed =
          [ (shownPath, q, attribution)
          | (q, matches) <- checked,
            Just ms <- [NE.nonEmpty matches],
            let attribution = quoteAttribution rfcs errataById q ms,
            case attribution of
              AttributionAttributed -> False
              AttributionUnattributed _ -> True
              AttributionMisattributed _ _ -> True
          ]
    let incorrect =
          [ (shownPath, q, closestMismatch haystackList q)
          | (q, matches) <- checked,
            null matches
          ]
    let coverage = M.unionsWith (<>) [matchCoverage h m | (_, matches) <- checked, (h, m) <- matches]
    pure
      ( map (\e -> (shownPath, e)) quoteErrors,
        linkProblemsHere,
        incorrect,
        misattributed,
        coverage,
        length quotes
      )
  let coverage = M.unionsWith (<>) [c | (_, _, _, _, c, _) <- fileResults]
  let needsNoQuote = filter ((== UnquotedKindNeedsNoQuote) . unquotedSectionKind) unquoted
  let postponed = filter ((== UnquotedKindPostponed) . unquotedSectionKind) unquoted
  let allUncovered = concatMap (\rfc -> uncoveredText needsNoQuote (M.findWithDefault mempty (rfcName rfc) coverage) rfc) (M.elems rfcs)
  let isPostponedIn u p = unquotedSectionRfc p == uncoveredRfc u && sectionWithin (unquotedSectionId p) (uncoveredSection u)
  let uncovered = filter (\u -> not (any (isPostponedIn u) postponed)) allUncovered
  let postponedWithLines = map (\p -> (p, sum [NE.length (uncoveredLines u) | u <- allUncovered, isPostponedIn u p])) postponed
  let quotedPostponed =
        [ unwords ["Section", T.unpack (unRfcName (unquotedSectionRfc p)), T.unpack (unSectionId (unquotedSectionId p)), "is quoted completely now, so it is no longer postponed: remove its \"later\" line"]
        | (p, 0) <- postponedWithLines
        ]
  pure
    Report
      { reportRfcs = rfcs,
        reportSpecErrors = erratumParseErrors ++ concat rfcHaystackErrorss ++ erratumHaystackErrors,
        reportUnquotedSectionErrors = unquotedParseErrors ++ unknownUnquoted ++ quotedPostponed,
        reportPostponed = postponedWithLines,
        reportQuoteErrors = concat [e | (e, _, _, _, _, _) <- fileResults],
        reportLinkProblems = concat [u | (_, u, _, _, _, _) <- fileResults],
        reportIncorrect = concat [i | (_, _, i, _, _, _) <- fileResults],
        reportMisattributed = concat [m | (_, _, _, m, _, _) <- fileResults],
        reportUncovered = uncovered,
        reportQuoteCount = sum [n | (_, _, _, _, _, n) <- fileResults]
      }

loadSpecs :: Path Abs Dir -> IO (Map RfcName Rfc, [Either SpecError Erratum])
loadSpecs specDir = do
  (_, specFiles) <- listDir specDir
  rfcs <- fmap M.fromList $
    forM (filter ((== Just ".txt") . fileExtension) specFiles) $ \file -> do
      rfc <- RfcName . T.pack . fromRelFile . fst <$> splitExtension (filename file)
      contents <- readTextFile file
      pure (rfc, parseRfc rfc contents)
  errataDir <- (specDir </>) <$> parseRelDir "errata"
  errataFiles <- maybe [] snd <$> forgivingAbsence (listDirRecur errataDir)
  errata <- forM (filter ((== Just ".html") . fileExtension) errataFiles) $ \file -> do
    let rfc = RfcName (T.dropWhileEnd (== '/') (T.pack (fromRelDir (dirname (parent file)))))
    base <- T.pack . fromRelFile . fst <$> splitExtension (filename file)
    contents <- readTextFile file
    pure $ case parseErratumId base of
      Nothing -> Left (SpecErrorErratumFileNotNumbered rfc base)
      Just eid -> case parseErratum rfc eid contents of
        Left err -> Left (SpecErrorErratumParse rfc eid err)
        Right erratum -> Right erratum
  pure (rfcs, errata)

readTextFile :: Path Abs File -> IO Text
readTextFile file = TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile file)

-- | Haskell files in a directory, except in hidden and build directories.
haskellFiles :: Path Abs Dir -> IO [Path Abs File]
haskellFiles dir = do
  (_, files) <- listDirRecur dir
  flip filterM files $ \file ->
    pure $
      fileExtension file == Just ".hs"
        && case stripProperPrefix dir file of
          Nothing -> False
          Just rel ->
            let components = T.splitOn "/" (T.pack (fromRelFile rel))
             in not (any (\c -> "." `T.isPrefixOf` c || c == "dist-newstyle") components)

renderReport :: Report -> [Chunk]
renderReport report@Report {..} =
  concat
    [ concatMap (\e -> line [fore red "Spec error: ", chunk (T.pack (renderSpecError e))]) reportSpecErrors,
      concatMap (\e -> line [fore red "Unquoted sections error: ", chunk (T.pack e)]) reportUnquotedSectionErrors,
      concatMap
        ( \(file, e) -> case e of
            QuoteErrorUnclosedQuote l -> line [location file l, fore red "quote is never closed with a line with only @"]
        )
        reportQuoteErrors,
      concatMap (uncurry3 renderLinkProblem) reportLinkProblems,
      concatMap (renderIncorrect report) reportIncorrect,
      concatMap (uncurry3 renderMisattributed) reportMisattributed,
      concatMap (renderUncovered report) reportUncovered,
      concatMap renderPostponed reportPostponed,
      line [],
      renderSummary report
    ]

renderSummary :: Report -> [Chunk]
renderSummary Report {..} =
  let countChunk :: Int -> Chunk
      countChunk n = (if n == 0 then fore green else fore red) (chunk (tshow n))
      uncoveredBySection = map (\u -> (u, NE.length (uncoveredLines u))) reportUncovered
      totalWords = sum (map (V.length . V.filter ((== WordKindBody) . rfcWordKind) . rfcWords) (M.elems reportRfcs))
   in concat
        [ line [fore blue "Quotes:            ", chunk (tshow reportQuoteCount)],
          line [fore blue "Incorrect quotes:  ", countChunk (length reportIncorrect)],
          line [fore blue "Unclosed quotes:   ", countChunk (length reportQuoteErrors)],
          line [fore blue "Link problems:     ", countChunk (length reportLinkProblems)],
          line [fore blue "Unattributed:      ", countChunk (length [() | (_, _, AttributionUnattributed _) <- reportMisattributed])],
          line [fore blue "Misattributed:     ", countChunk (length [() | (_, _, AttributionMisattributed _ _) <- reportMisattributed])],
          line [fore blue "Spec errors:       ", countChunk (length reportSpecErrors + length reportUnquotedSectionErrors)],
          line [fore blue "Unquoted sections: ", countChunk (length reportUncovered)],
          line [fore blue "Unquoted lines:    ", countChunk (sum (map snd uncoveredBySection))],
          line [fore blue "Postponed:         ", fore yellow (chunk (tshow (length reportPostponed))), " sections, ", fore yellow (chunk (tshow (sum (map snd reportPostponed)))), " lines"],
          line [fore blue "Spec words:        ", chunk (tshow totalWords)]
        ]

renderLinkProblem :: SomeBase File -> Link -> LinkProblem -> [Chunk]
renderLinkProblem file link problem =
  let url = fore yellow (chunk (linkUrl link))
   in line $
        location file (linkLine link) : case problem of
          LinkProblemUnrecognisedSpecUrl -> [fore red "link to an unrecognised spec page: ", url]
          LinkProblemNonCanonicalUrl canonical -> [fore red "link ", url, fore red " should be ", fore green (chunk canonical)]
          LinkProblemUnknownSection -> [fore red "link to a section that the spec does not have: ", url]
          LinkProblemUnknownErratum -> [fore red "link to an erratum that is not among the spec texts: ", url]
          LinkProblemTextDisagrees -> [fore red "link text ", fore yellow (chunk (maybe "" (\t -> T.concat ["[", t, "]"]) (linkText link))), fore red " does not name what ", url, fore red " points at"]

renderMisattributed :: SomeBase File -> Quote -> Attribution -> [Chunk]
renderMisattributed file quote = \case
  AttributionAttributed -> []
  AttributionUnattributed places ->
    line $
      [location file (quoteLine quote), fore red "quote has no link above it in its comment, and comes from "]
        ++ renderPlaces places
  AttributionMisattributed hint places ->
    line $
      [location file (quoteLine quote), fore red "quote is attributed to ", fore yellow (chunk (renderHint hint)), fore red " but comes from "]
        ++ renderPlaces places

renderPlaces :: NonEmpty (SourceId, Maybe SectionId) -> [Chunk]
renderPlaces places =
  intercalateChunks ", " (map (\(source, section) -> chunk (T.unwords (renderSource source : maybe [] (\s -> ["section", unSectionId s]) section))) (NE.toList places))

renderHint :: Hint -> Text
renderHint = \case
  HintSection rfc section -> T.unwords [unRfcName rfc, "section", unSectionId section]
  HintErratum eid -> renderErratumId eid

renderSource :: SourceId -> Text
renderSource = \case
  SourceIdRfc rfc -> unRfcName rfc
  SourceIdErratum rfc eid -> T.unwords [unRfcName rfc, renderErratumId eid]

intercalateChunks :: Chunk -> [Chunk] -> [Chunk]
intercalateChunks sep = \case
  [] -> []
  (c : cs) -> c : concatMap (\x -> [sep, x]) cs

uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (a, b, c) = f a b c

renderIncorrect :: Report -> (SomeBase File, Quote, Maybe Mismatch) -> [Chunk]
renderIncorrect report (file, quote, mMismatch) = case mMismatch of
  Nothing -> line [location file (quoteLine quote), fore red "quote does not resemble any spec text"]
  Just mismatch ->
    concat
      [ line
          ( [location file (quoteLine quote), fore red "quote differs from "]
              ++ sourceLocation report mismatch
              ++ [" ", fore red "[-comment-]", " ", fore green "{+spec+}"]
          ),
        renderDiff (mismatchDiff mismatch),
        line []
      ]

renderDiff :: V.Vector (PolyDiff (V.Vector Text) (V.Vector Text)) -> [Chunk]
renderDiff diff =
  let groups = V.toList (V.indexed diff)
      lastIndex = V.length diff - 1
      context = 6
      contextWords i ws =
        let n = V.length ws
            firstPart = V.toList (V.take context ws)
            lastPart = V.toList (V.drop (n - context) ws)
         in if
              | n <= 2 * context -> V.toList ws
              | i == 0 -> "…" : lastPart
              | i == lastIndex -> firstPart ++ ["…"]
              | otherwise -> firstPart ++ ["…"] ++ lastPart
      tokens = flip concatMap groups $ \(i, g) -> case g of
        Both ws _ -> map (\w -> (w, id)) (contextWords i ws)
        First ws -> [(T.concat ["[-", T.unwords (V.toList ws), "-]"], fore red)]
        Second ws -> [(T.concat ["{+", T.unwords (V.toList ws), "+}"], fore green)]
   in concatMap (\ts -> line (chunk "    " : concatMap (\(t, c) -> [c (chunk t), " "]) ts)) (wrap 76 tokens)

-- | Greedily fill lines up to a width, without splitting tokens.
wrap :: Int -> [(Text, a)] -> [[(Text, a)]]
wrap width =
  let go :: Int -> [(Text, a)] -> [(Text, a)] -> [[(Text, a)]]
      go used current = \case
        [] -> [reverse current | not (null current)]
        (t : ts) ->
          let len = T.length (fst t) + 1
           in if used + len > width && not (null current)
                then reverse current : go len [t] ts
                else go (used + len) (t : current) ts
   in go 0 []

renderPostponed :: (UnquotedSection, Int) -> [Chunk]
renderPostponed (UnquotedSection {..}, lineCount) =
  line
    [ fore yellow "Postponed: ",
      chunk (unRfcName unquotedSectionRfc),
      " section ",
      fore yellow (chunk (unSectionId unquotedSectionId)),
      " (",
      chunk (tshow lineCount),
      " lines): ",
      chunk unquotedSectionReason
    ]

renderUncovered :: Report -> Uncovered -> [Chunk]
renderUncovered Report {..} Uncovered {..} =
  let rfcLineTexts = maybe V.empty rfcLines (M.lookup uncoveredRfc reportRfcs)
   in concat
        [ line
            [ fore red "Not quoted: ",
              chunk (unRfcName uncoveredRfc),
              " section ",
              fore yellow (chunk (unSectionId uncoveredSection)),
              " (",
              chunk (tshow (NE.length uncoveredLines)),
              " lines)"
            ],
          concatMap
            (\l -> line [rfcLocation uncoveredRfc l, chunk (fromMaybe "" (rfcLineTexts V.!? (l - 1)))])
            (NE.toList uncoveredLines),
          line []
        ]

-- | Where the compared text of a mismatch is, in terms of RFC sections and lines.
sourceLocation :: Report -> Mismatch -> [Chunk]
sourceLocation Report {..} Mismatch {..} =
  let describeRfcPosition = case mismatchOrigin >>= \(WordRef rfc i) -> (,) rfc <$> (M.lookup rfc reportRfcs >>= \r -> rfcWords r V.!? i) of
        Nothing -> []
        Just (rfc, w) ->
          [ " section ",
            fore yellow (chunk (unSectionId (rfcWordSection w))),
            " (",
            chunk (unRfcName rfc),
            ".txt:",
            chunk (tshow (rfcWordLine w)),
            ")"
          ]
      readingDescription = case mismatchReading of
        ReadingKindOriginal -> []
        ReadingKindWithAllErrata -> [" with all verified errata applied,"]
   in case mismatchSource of
        SourceIdRfc rfc -> chunk (unRfcName rfc) : readingDescription ++ describeRfcPosition
        SourceIdErratum rfc eid -> [chunk (unRfcName rfc), " ", chunk (renderErratumId eid)]

renderSpecError :: SpecError -> String
renderSpecError = \case
  SpecErrorErratumParse rfc eid err -> unwords ["Could not parse", T.unpack (unRfcName rfc), T.unpack (renderErratumId eid), ":", renderErratumError err]
  SpecErrorErratumFileNotNumbered rfc base -> unwords ["The erratum file", show @Text base, "of", T.unpack (unRfcName rfc), "is not named after an erratum number"]
  SpecErrorErratumSaysNotFound rfc eid ->
    unwords [T.unpack (renderErratumId eid), "says", T.unpack (unRfcName rfc), "says a text that it does not contain"]
  SpecErrorErratumElisionsDiffer eid -> unwords [T.unpack (renderErratumId eid), "leaves out a different number of parts of the old and the new text"]
  SpecErrorErratumForUnknownRfc rfc eid -> unwords [T.unpack (renderErratumId eid), "is for", T.unpack (unRfcName rfc), "which is not among the spec texts"]

renderErratumId :: ErratumId -> Text
renderErratumId (ErratumId n) = T.pack (unwords ["erratum", show @Word n])

location :: SomeBase File -> Int -> Chunk
location file l = fore cyan (chunk (T.pack (concat [fromSomeFile file, ":", show @Int l, ": "])))

rfcLocation :: RfcName -> Int -> Chunk
rfcLocation rfc l = fore cyan (chunk (T.pack (concat [T.unpack (unRfcName rfc), ".txt:", show @Int l, ": "])))

line :: [Chunk] -> [Chunk]
line cs = cs ++ ["\n"]

tshow :: forall a. (Show a) => a -> Text
tshow = T.pack . show @a
