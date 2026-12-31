{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Check that the spec quotes in the comments of the code are verbatim, that
-- they come with the errata that change them, that comments quote what they
-- refer to, that constructors refer to the spec when their type does, that
-- parsers and renderers quote their grammar and the other way around, that
-- tests quote every example, and that together the comments quote the whole
-- spec.
module ICal.SpecCheck (main) where

import Control.Monad (filterM, forM, unless)
import qualified Data.ByteString as SB
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import GHC.Types.SrcLoc (unLoc)
import ICal.SpecCheck.Check
import ICal.SpecCheck.Constructor
import ICal.SpecCheck.Example
import ICal.SpecCheck.Grammar
import ICal.SpecCheck.Haskell
import ICal.SpecCheck.Link
import ICal.SpecCheck.Quote
import ICal.SpecCheck.Reference
import ICal.SpecCheck.Spec
import ICal.SpecCheck.Test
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
    settingsExemptConstructors :: !(Path Abs File),
    settingsExemptFunctions :: !(Path Abs File),
    settingsExemptRules :: !(Path Abs File),
    settingsUntestedExamples :: !(Path Abs File),
    settingsGrammarDir :: !(Path Abs Dir),
    settingSourceDirs :: !(NonEmpty (Path Abs Dir))
  }

settingsP :: Parser Settings
settingsP = do
  settingSpecDir <-
    directoryPathSetting
      [ help "Directory with the spec texts: rfcNNNN.txt files, other RFCs that comments refer to in referenced/rfcNNNN.txt, and errata pages in errata/rfcNNNN/NNNN.html",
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
  settingsExemptConstructors <-
    filePathSetting
      [ help "File that lists the constructors that need not refer to the spec, although their type does",
        option,
        long "exempt-constructors",
        metavar "FILE"
      ]
  settingsExemptFunctions <-
    filePathSetting
      [ help "File that lists the parsers and renderers that need not quote the grammar",
        option,
        long "exempt-functions",
        metavar "FILE"
      ]
  settingsExemptRules <-
    filePathSetting
      [ help "File that lists the grammar rules that need not have a parser and a renderer",
        option,
        long "exempt-rules",
        metavar "FILE"
      ]
  settingsUntestedExamples <-
    filePathSetting
      [ help "File that lists the examples in the spec that need not be quoted at a test",
        option,
        long "untested-examples",
        metavar "FILE"
      ]
  settingsGrammarDir <-
    directoryPathSetting
      [ help "The source directory with the parsers and the renderers of the grammar",
        option,
        long "grammar-dir",
        metavar "DIR"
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
    reportMissingErrata :: ![(SomeBase File, MissingErratum)],
    reportUnquotedErrata :: ![ErratumId],
    reportReferenceProblems :: ![(SomeBase File, Reference, ReferenceProblem)],
    reportExemptConstructorErrors :: ![String],
    reportUnparsedFiles :: ![SomeBase File],
    reportUnreferencedConstructors :: ![(SomeBase File, UnreferencedConstructor)],
    reportExemptGrammarErrors :: ![String],
    reportFunctionsWithoutGrammar :: ![(SomeBase File, GrammarFunction)],
    reportUnimplementedRules :: ![(Rule, NonEmpty Direction)],
    reportUntestedExampleErrors :: ![String],
    reportUntestedExamples :: ![UntestedExample],
    reportExampleCount :: !Int,
    reportUncovered :: ![Uncovered],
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
      null reportMissingErrata,
      null reportUnquotedErrata,
      null reportReferenceProblems,
      null reportExemptConstructorErrors,
      null reportUnparsedFiles,
      null reportUnreferencedConstructors,
      null reportExemptGrammarErrors,
      null reportFunctionsWithoutGrammar,
      null reportUnimplementedRules,
      null reportUntestedExampleErrors,
      null reportUntestedExamples,
      null reportUncovered
    ]

-- | What there is to report about one Haskell file
data FileResult = FileResult
  { fileResultQuoteErrors :: ![(SomeBase File, QuoteError)],
    fileResultLinkProblems :: ![(SomeBase File, Link, LinkProblem)],
    fileResultIncorrect :: ![(SomeBase File, Quote, Maybe Mismatch)],
    fileResultMisattributed :: ![(SomeBase File, Quote, Attribution)],
    fileResultMissingErrata :: ![(SomeBase File, MissingErratum)],
    fileResultReferenceProblems :: ![(SomeBase File, Reference, ReferenceProblem)],
    -- | 'Nothing' if the file does not parse
    fileResultUnreferencedConstructors :: !(Maybe [UnreferencedConstructor]),
    -- | The parsers and renderers, with the grammar rules that they quote
    fileResultGrammarFunctions :: ![(GrammarFunction, [Rule])],
    fileResultPath :: !(SomeBase File),
    fileResultMatches :: ![Match],
    -- | The matches of the quotes in the comments of tests
    fileResultTestMatches :: ![(TestState, Match)],
    fileResultQuoteCount :: !Int
  }

produceReport :: Settings -> IO Report
produceReport Settings {..} = do
  (rfcs, errataResults) <- loadSpecs settingSpecDir
  let (erratumParseErrors, errata) = partitionEithers errataResults
  unquotedContents <- readTextFile settingsUnquotedSections
  let (unquotedParseErrors, unquoted) = case parseUnquotedSections unquotedContents of
        Left err -> ([renderExceptionsError err], [])
        Right us -> ([], us)
  exemptContents <- readTextFile settingsExemptConstructors
  let (exemptParseErrors, exempt) = case parseExemptConstructors exemptContents of
        Left err -> ([renderExceptionsError err], [])
        Right es -> ([], es)
  let isForUnquotedSection e =
        any
          (\u -> unquotedSectionRfc u == erratumRfc e && sectionWithin (unquotedSectionId u) (erratumSection e))
          unquoted
  exemptFunctionContents <- readTextFile settingsExemptFunctions
  let (exemptFunctionParseErrors, exemptFunctions) = case parseExemptFunctions exemptFunctionContents of
        Left err -> ([renderExceptionsError err], [])
        Right es -> ([], es)
  exemptRuleContents <- readTextFile settingsExemptRules
  let (exemptRuleParseErrors, exemptRules) = case parseExemptRules exemptRuleContents of
        Left err -> ([renderExceptionsError err], [])
        Right es -> ([], es)
  exemptExampleContents <- readTextFile settingsUntestedExamples
  let (exemptExampleParseErrors, exemptExamples) = case parseExemptExamples exemptExampleContents of
        Left err -> ([renderExceptionsError err], [])
        Right es -> ([], es)
  -- An erratum for a section that needs no quote is never missing, so it need
  -- not be understood.
  let relevantErrata = filter (\e -> not (isForUnquotedSection e || erratumSection e == SectionId "ToC")) errata
  let (erratumTextErrors, erratumTexts) = partitionEithers (map (erratumText rfcs) relevantErrata)
  let errataById = M.fromList (map (\e -> (erratumId (erratumTextErratum e), e)) erratumTexts)
  let haystackList = map rfcHaystack (M.elems rfcs) ++ map erratumTextHaystack erratumTexts
  let unknownUnquoted =
        flip mapMaybe unquoted $ \u ->
          let known = maybe False (elem (unquotedSectionId u) . rfcSections) (M.lookup (unquotedSectionRfc u) rfcs)
           in if known
                then Nothing
                else Just (unwords ["Unknown section in", fromAbsFile settingsUnquotedSections, ":", show @Text (unRfcName (unquotedSectionRfc u)), show @Text (unSectionId (unquotedSectionId u))])
  let implementedRfcs = filter ((== RfcScopeImplemented) . rfcScope) (M.elems rfcs)
  let rules = concatMap (grammarRules unquoted) implementedRfcs
  sourceFiles <- concat <$> mapM haskellFiles (NE.toList settingSourceDirs)
  cwd <- getCurrentDir
  fileResults <- forM sourceFiles $ \file -> do
    contents <- readTextFile file
    let shownPath = maybe (Abs file) Rel (stripProperPrefix cwd file)
    let comments = fileComments contents
    let checkedComments = map (map (\q -> (q, quoteMatches rfcs haystackList q)) . commentQuotes) comments
    let checked = concat checkedComments
    let linkProblemsHere =
          [ (shownPath, link, problem)
          | link <- textLinks contents,
            problem <- linkProblems (fmap rfcSections . (`M.lookup` rfcs)) (`M.member` errataById) link
          ]
    let misattributed =
          [ (shownPath, q, attribution)
          | (q, matches) <- checked,
            Just ms <- [NE.nonEmpty matches],
            let attribution = quoteAttribution rfcs q ms,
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
    let missing = concatMap (missingErrata errataById) checkedComments
    let referenceProblems =
          [ (shownPath, reference, problem)
          | comment <- comments,
            reference <- commentReferences comment,
            Just problem <- [referenceProblem (`M.member` rfcs) (mapMaybe quoteHint (commentQuotes comment)) reference]
          ]
    let mDeclarations = moduleDeclarations contents
    let functions =
          if settingsGrammarDir `isProperPrefixOf` file
            then maybe [] (grammarFunctions contents) mDeclarations
            else []
    let quotedRules function =
          [ rule
          | rule <- rules,
            any (\(q, ms) -> functionContains function (quoteLine q) && any (matchDefines rule) ms) checked
          ]
    let commentState = commentTestState contents (maybe [] testExpressions mDeclarations)
    let testMatches =
          if isTestModule file
            then [(state, match) | (q, ms) <- checked, Just state <- [commentState (quoteLine q)], match <- ms]
            else []
    pure
      FileResult
        { fileResultQuoteErrors = map ((,) shownPath) (concatMap commentQuoteErrors comments),
          fileResultLinkProblems = linkProblemsHere,
          fileResultIncorrect = incorrect,
          fileResultMisattributed = misattributed,
          fileResultMissingErrata = map ((,) shownPath) missing,
          fileResultReferenceProblems = referenceProblems,
          fileResultUnreferencedConstructors = concatMap unreferencedConstructors . declaredTypes . map unLoc <$> mDeclarations,
          fileResultGrammarFunctions = map (\function -> (function, quotedRules function)) functions,
          fileResultPath = shownPath,
          fileResultMatches = concatMap snd checked,
          fileResultTestMatches = testMatches,
          fileResultQuoteCount = length checked
        }

  let matches = concatMap fileResultMatches fileResults
  let unreferenced = [(fileResultPath result, u) | result <- fileResults, u <- fromMaybe [] (fileResultUnreferencedConstructors result)]
  let exempts e u = exemptConstructorType e == unreferencedConstructorType u && exemptConstructorName e == unreferencedConstructorName u
  let needlesslyExempt = filter (\e -> not (any (exempts e . snd) unreferenced)) exempt
  let functionsWithRules = [(fileResultPath result, f, rs) | result <- fileResults, (f, rs) <- fileResultGrammarFunctions result]
  let functionsWithoutGrammar = [(path, f) | (path, f, []) <- functionsWithRules, grammarFunctionDefinition f == DefinitionOwn]
  let exemptsFunction e f = exemptFunctionScope e == grammarFunctionScope f && exemptFunctionName e == grammarFunctionName f
  let needlesslyExemptFunctions = filter (\e -> not (any (exemptsFunction e . snd) functionsWithoutGrammar)) exemptFunctions
  let missingDirections rule =
        filter
          (\direction -> not (any (\(_, f, rs) -> grammarFunctionDirection f == direction && rule `elem` rs) functionsWithRules))
          [DirectionParse, DirectionRender]
  let unimplemented = [(rule, directions) | rule <- rules, Just directions <- [NE.nonEmpty (missingDirections rule)]]
  let exemptsRule e r = exemptRuleRfc e == ruleRfc r && exemptRuleName e == ruleName r
  let needlesslyExemptRules = filter (\e -> not (any (exemptsRule e . fst) unimplemented)) exemptRules
  let testCoverage state =
        M.unionsWith (<>) [matchCoverage match | result <- fileResults, (s, match) <- fileResultTestMatches result, s == state]
  let enabledCoverage = testCoverage TestStateEnabled
  let disabledCoverage = testCoverage TestStateDisabled
  let untested =
        concatMap
          ( \rfc ->
              untestedExamples
                rfc
                (M.findWithDefault mempty (rfcName rfc) enabledCoverage)
                (M.findWithDefault mempty (rfcName rfc) disabledCoverage)
                (rfcExamples unquoted rfc)
          )
          implementedRfcs
  let exampleCount = sum (map (length . rfcExamples unquoted) implementedRfcs)
  let exemptsExample e u = exemptExampleRfc e == exampleRfc (untestedExample u) && exemptExampleLine e == tshow (exampleLine (untestedExample u))
  let needlesslyExemptExamples = filter (\e -> not (any (exemptsExample e) untested)) exemptExamples
  let coverage = M.unionsWith (<>) (map matchCoverage matches)
  let uncovered = concatMap (\rfc -> uncoveredText unquoted (M.findWithDefault mempty (rfcName rfc) coverage) rfc) implementedRfcs
  let isNeeded u =
        any
          (\rfc -> rfcName rfc == unquotedSectionRfc u && needsUnquotedSection unquoted (M.findWithDefault mempty (rfcName rfc) coverage) rfc u)
          implementedRfcs
  let needlesslyUnquoted = filter (not . isNeeded) unquoted
  pure
    Report
      { reportRfcs = rfcs,
        reportSpecErrors = erratumParseErrors ++ erratumTextErrors,
        reportUnquotedSectionErrors = unquotedParseErrors ++ unknownUnquoted ++ map (\u -> renderNeedless settingsUnquotedSections [unRfcName (unquotedSectionRfc u), unSectionId (unquotedSectionId u)]) needlesslyUnquoted,
        reportQuoteErrors = concatMap fileResultQuoteErrors fileResults,
        reportLinkProblems = concatMap fileResultLinkProblems fileResults,
        reportIncorrect = concatMap fileResultIncorrect fileResults,
        reportMisattributed = concatMap fileResultMisattributed fileResults,
        reportMissingErrata = concatMap fileResultMissingErrata fileResults,
        reportUnquotedErrata = unquotedErrata errataById matches,
        reportReferenceProblems = concatMap fileResultReferenceProblems fileResults,
        reportExemptConstructorErrors = exemptParseErrors ++ map (\e -> renderNeedless settingsExemptConstructors [exemptConstructorType e, exemptConstructorName e]) needlesslyExempt,
        reportUnparsedFiles = [fileResultPath result | result <- fileResults, isNothing (fileResultUnreferencedConstructors result)],
        reportUnreferencedConstructors = filter (\(_, u) -> not (any (`exempts` u) exempt)) unreferenced,
        reportExemptGrammarErrors =
          concat
            [ exemptFunctionParseErrors,
              exemptRuleParseErrors,
              map (\e -> renderNeedless settingsExemptFunctions [exemptFunctionScope e, exemptFunctionName e]) needlesslyExemptFunctions,
              map (\e -> renderNeedless settingsExemptRules [unRfcName (exemptRuleRfc e), exemptRuleName e]) needlesslyExemptRules
            ],
        reportFunctionsWithoutGrammar = filter (\(_, f) -> not (any (`exemptsFunction` f) exemptFunctions)) functionsWithoutGrammar,
        reportUnimplementedRules = filter (\(r, _) -> not (any (`exemptsRule` r) exemptRules)) unimplemented,
        reportUntestedExampleErrors = exemptExampleParseErrors ++ map (\e -> renderNeedless settingsUntestedExamples [unRfcName (exemptExampleRfc e), exemptExampleLine e]) needlesslyExemptExamples,
        reportUntestedExamples = filter (\u -> not (any (`exemptsExample` u) exemptExamples)) untested,
        reportExampleCount = exampleCount,
        reportUncovered = uncovered,
        reportQuoteCount = sum (map fileResultQuoteCount fileResults)
      }

renderNeedless :: Path Abs File -> [Text] -> String
renderNeedless file subject =
  unwords
    [ T.unpack (T.unwords subject),
      "needs no exception, so it should not be in",
      fromRelFile (filename file)
    ]

loadSpecs :: Path Abs Dir -> IO (Map RfcName Rfc, [Either SpecError Erratum])
loadSpecs specDir = do
  let loadRfcs scope dir = do
        files <- maybe [] snd <$> forgivingAbsence (listDir dir)
        forM (filter ((== Just ".txt") . fileExtension) files) $ \file -> do
          rfc <- RfcName . T.pack . fromRelFile . fst <$> splitExtension (filename file)
          contents <- readTextFile file
          pure (rfc, parseRfc scope rfc contents)
  implemented <- loadRfcs RfcScopeImplemented specDir
  referencedDir <- (specDir </>) <$> parseRelDir "referenced"
  referenced <- loadRfcs RfcScopeReferenced referencedDir
  let rfcs = M.fromList (referenced ++ implemented)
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

-- | Whether test discovery finds the tests of a module.
isTestModule :: Path Abs File -> Bool
isTestModule = T.isSuffixOf "Spec.hs" . T.pack . fromAbsFile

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
      concatMap (uncurry renderMissingErratum) reportMissingErrata,
      concatMap (\eid -> line [fore red "No quote shows all of ", chunk (renderErratumId eid)]) reportUnquotedErrata,
      concatMap (uncurry3 renderReferenceProblem) reportReferenceProblems,
      concatMap (\e -> line [fore red "Exempt constructors error: ", chunk (T.pack e)]) reportExemptConstructorErrors,
      concatMap (\file -> line [location file 1, fore red "file does not parse, so its declarations cannot be checked"]) reportUnparsedFiles,
      concatMap (uncurry renderUnreferencedConstructor) reportUnreferencedConstructors,
      concatMap (\e -> line [fore red "Exempt grammar error: ", chunk (T.pack e)]) reportExemptGrammarErrors,
      concatMap (uncurry renderFunctionWithoutGrammar) reportFunctionsWithoutGrammar,
      concatMap (uncurry renderUnimplementedRule) reportUnimplementedRules,
      concatMap (\e -> line [fore red "Untested examples error: ", chunk (T.pack e)]) reportUntestedExampleErrors,
      concatMap (renderUntestedExample report) reportUntestedExamples,
      concatMap (renderUncovered report) reportUncovered,
      line [],
      renderSummary report
    ]

renderSummary :: Report -> [Chunk]
renderSummary Report {..} =
  let countChunk :: Int -> Chunk
      countChunk n = (if n == 0 then fore green else fore red) (chunk (tshow n))
      uncoveredBySection = map (\u -> (u, NE.length (uncoveredLines u))) reportUncovered
      totalWords = sum (map (V.length . V.filter ((== WordKindBody) . rfcWordKind) . rfcWords) (filter ((== RfcScopeImplemented) . rfcScope) (M.elems reportRfcs)))
   in concat
        [ line [fore blue "Quotes:            ", chunk (tshow reportQuoteCount)],
          line [fore blue "Incorrect quotes:  ", countChunk (length reportIncorrect)],
          line [fore blue "Unclosed quotes:   ", countChunk (length reportQuoteErrors)],
          line [fore blue "Link problems:     ", countChunk (length reportLinkProblems)],
          line [fore blue "Unattributed:      ", countChunk (length [() | (_, _, AttributionUnattributed _) <- reportMisattributed])],
          line [fore blue "Misattributed:     ", countChunk (length [() | (_, _, AttributionMisattributed _ _) <- reportMisattributed])],
          line [fore blue "Missing errata:    ", countChunk (length reportMissingErrata + length reportUnquotedErrata)],
          line [fore blue "Reference problems:", " ", countChunk (length reportReferenceProblems)],
          line [fore blue "Constructors without reference: ", countChunk (length reportUnreferencedConstructors)],
          line [fore blue "Functions without grammar: ", countChunk (length reportFunctionsWithoutGrammar)],
          line [fore blue "Unimplemented rules: ", countChunk (length reportUnimplementedRules)],
          line [fore blue "Examples:          ", chunk (tshow reportExampleCount)],
          line [fore blue "Untested examples: ", countChunk (length reportUntestedExamples)],
          line [fore blue "Spec errors:       ", countChunk (length reportSpecErrors + length reportUnquotedSectionErrors + length reportExemptConstructorErrors + length reportExemptGrammarErrors + length reportUntestedExampleErrors)],
          line [fore blue "Unparsed files:    ", countChunk (length reportUnparsedFiles)],
          line [fore blue "Unquoted sections: ", countChunk (length reportUncovered)],
          line [fore blue "Unquoted lines:    ", countChunk (sum (map snd uncoveredBySection))],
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

renderMissingErratum :: SomeBase File -> MissingErratum -> [Chunk]
renderMissingErratum file MissingErratum {..} =
  line
    [ location file (quoteLine missingErratumQuote),
      fore red "quote is of text that ",
      fore yellow (chunk (renderErratumId missingErratumId)),
      fore red " changes, and no quote right below it shows how"
    ]

renderReferenceProblem :: SomeBase File -> Reference -> ReferenceProblem -> [Chunk]
renderReferenceProblem file reference problem =
  let target = fore yellow (chunk (renderReferenceTarget (referenceTarget reference)))
   in line $
        location file (referenceLine reference) : case problem of
          ReferenceProblemNotQuoted -> [fore red "comment refers to ", target, fore red " but does not quote it"]
          ReferenceProblemUnknownRfc -> [fore red "comment refers to ", target, fore red ", which is not among the spec texts"]

renderFunctionWithoutGrammar :: SomeBase File -> GrammarFunction -> [Chunk]
renderFunctionWithoutGrammar file GrammarFunction {..} =
  line
    [ location file grammarFunctionLine,
      chunk $ case grammarFunctionDirection of
        DirectionParse -> "parser "
        DirectionRender -> "renderer ",
      fore yellow (chunk grammarFunctionName),
      chunk " of ",
      fore yellow (chunk grammarFunctionScope),
      fore red " quotes no grammar rule"
    ]

renderUnimplementedRule :: Rule -> NonEmpty Direction -> [Chunk]
renderUnimplementedRule Rule {..} directions =
  let needed = \case
        DirectionParse -> "parser"
        DirectionRender -> "renderer"
   in line
        [ chunk (T.concat [unRfcName ruleRfc, ".txt:", tshow ruleLine, ": "]),
          fore red (chunk (T.unwords ["no", T.intercalate " and no " (map needed (NE.toList directions)), "quotes the rule "])),
          fore yellow (chunk ruleName)
        ]

renderUnreferencedConstructor :: SomeBase File -> UnreferencedConstructor -> [Chunk]
renderUnreferencedConstructor file UnreferencedConstructor {..} =
  line
    [ location file unreferencedConstructorLine,
      fore red "haddock of constructor ",
      fore yellow (chunk unreferencedConstructorName),
      fore red " does not link to the spec, but that of its type ",
      fore yellow (chunk unreferencedConstructorType),
      fore red " does"
    ]

renderReferenceTarget :: ReferenceTarget -> Text
renderReferenceTarget = \case
  ReferenceTargetRfc rfc -> unRfcName rfc
  ReferenceTargetSection mRfc section -> T.unwords (maybe [] (\rfc -> [unRfcName rfc]) mRfc ++ ["section", unSectionId section])
  ReferenceTargetErratum eid -> renderErratumId eid
  ReferenceTargetUnnumbered word -> T.unwords ["the", word]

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

renderUntestedExample :: Report -> UntestedExample -> [Chunk]
renderUntestedExample report UntestedExample {..} =
  let Example {..} = untestedExample
   in concat
        [ line
            [ rfcLocation exampleRfc exampleLine,
              fore red $ case untestedExampleReason of
                UntestedReasonNotQuoted -> "no test quotes all of the example in section "
                UntestedReasonOnlyDisabled -> "only a disabled test quotes all of the example in section ",
              fore yellow (chunk (unSectionId exampleSection)),
              fore red ", these lines are missing:"
            ],
          renderRfcLines report exampleRfc untestedExampleLines,
          line []
        ]

renderUncovered :: Report -> Uncovered -> [Chunk]
renderUncovered report Uncovered {..} =
  concat
    [ line
        [ fore red "Not quoted: ",
          chunk (unRfcName uncoveredRfc),
          " section ",
          fore yellow (chunk (unSectionId uncoveredSection)),
          " (",
          chunk (tshow (NE.length uncoveredLines)),
          " lines)"
        ],
      renderRfcLines report uncoveredRfc uncoveredLines,
      line []
    ]

renderRfcLines :: Report -> RfcName -> NonEmpty Int -> [Chunk]
renderRfcLines Report {..} rfc =
  let rfcLineTexts = maybe V.empty rfcLines (M.lookup rfc reportRfcs)
   in concatMap (\l -> line [rfcLocation rfc l, chunk (fromMaybe "" (rfcLineTexts V.!? (l - 1)))]) . NE.toList

-- | Where the compared text of a mismatch is, in terms of RFC sections and lines.
sourceLocation :: Report -> Mismatch -> [Chunk]
sourceLocation Report {..} Mismatch {..} =
  case mismatchSource of
    SourceIdErratum rfc eid -> [chunk (unRfcName rfc), " ", chunk (renderErratumId eid)]
    SourceIdRfc rfc ->
      chunk (unRfcName rfc) : case M.lookup rfc reportRfcs >>= \r -> rfcWords r V.!? mismatchPosition of
        Nothing -> []
        Just w ->
          [ " section ",
            fore yellow (chunk (unSectionId (rfcWordSection w))),
            " (",
            chunk (unRfcName rfc),
            ".txt:",
            chunk (tshow (rfcWordLine w)),
            ")"
          ]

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
