{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

-- | The example calendars in the repositories of other implementations.
--
-- Unlike the calendars that we generate, these show input that we never render
-- ourselves.
module ICal.Interop.ExampleCalendars
  ( exampleCalendarsSpec,
    withCRLFLineEndings,
  )
where

import Conformance (HaltReason (..))
import Control.Monad (forM, forM_)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Char8 as SB8
import Data.List (sort)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import ICal
import ICal.Interop
import ICal.Interop.Exclusion (Symptom (..))
import Path
import Path.IO
import System.Environment (lookupEnv)
import Test.Syd

-- | Test what we, and the given implementations, make of the example calendars.
--
-- Many of them are invalid on purpose, and the implementations have bugs, so
-- the golden files list which calendars we do not parse without fixing them, and
-- which ones an implementation does not round-trip.
exampleCalendarsSpec :: [Implementation] -> Spec
exampleCalendarsSpec implementations = do
  examples <- runIO readExampleCalendars
  describe "parsing" $
    forM_ examples $ \(source, calendars) ->
      it (unwords ["parses the example calendars of", sourceName source]) $
        goldenTextFile (concat ["test_resources/example-calendars/parsing/", sourceName source, ".txt"]) $
          pure $
            T.unlines
              [ T.concat [T.pack (fromRelFile path), ": ", problem]
              | (path, contents) <- calendars,
                Just problem <- [parseProblem contents]
              ]
  describe "round trips" $
    forM_ implementations $ \Implementation {..} ->
      -- How long this takes is up to the implementation.
      withTimeout (5 * 60 * 1000000) $
        it (unwords ["round-trips the example calendars through", fromRelFile implementationEchoProgram]) $
          goldenTextFile (concat ["test_resources/example-calendars/round-trips/", fromRelFile implementationEchoProgram, ".txt"]) $
            withEcho implementationEchoProgram $ \echo -> do
              problems <- forM examples $ \(source, calendars) ->
                forM calendars $ \(path, contents) ->
                  -- What an invalid calendar means is up to each implementation.
                  case runConform (parseICalendarByteString contents) of
                    Left _ -> pure Nothing
                    -- An echo program renders one calendar.
                    Right (_ : _ : _, _) -> pure Nothing
                    Right ([], _) -> pure Nothing
                    Right (parsed@[_], _) -> do
                      roundTrip <- echoRoundTripOf echo implementationRepairOutput contents parsed
                      pure $ case roundTrip of
                        RoundTripFaithful -> Nothing
                        RoundTripFailed failure ->
                          Just $ T.concat [T.pack (fromRelFile (source </> path)), ": ", symptomDescription (failureSymptom failure)]
              pure $ T.unlines $ concatMap catMaybes problems

-- | The name of the directory, without the slash at the end that it has as a path.
sourceName :: Path Rel Dir -> String
sourceName = T.unpack . T.dropWhileEnd (== '/') . T.pack . fromRelDir

symptomDescription :: Symptom -> Text
symptomDescription = \case
  SymptomChanges -> "changes"
  SymptomRejects -> "rejects"
  SymptomCrashes -> "crashes"
  SymptomTimesOut -> "times out"
  SymptomRunsAway -> "runs away"
  SymptomRendersInvalid -> "renders invalid"
  SymptomRendersUnstably -> "renders unstably"

-- | Why a calendar does not parse strictly, if it does not.
parseProblem :: SB.ByteString -> Maybe Text
parseProblem contents =
  let -- Some errors contain most of the calendar.
      summarise :: String -> Text
      summarise = T.take 200 . T.unwords . T.words . T.pack
   in case runConform (parseICalendarByteString contents) of
        Right ([], _) -> Just "no calendars"
        Right (_ : _, _) -> Nothing
        Left halt -> Just $ case runConformLenient (parseICalendarByteString contents) of
          Left err -> T.concat ["rejected: ", summarise (show @ICalParseError err)]
          Right _ -> T.concat ["fixed: ", summarise (show @(HaltReason ICalParseError ICalParseFixableError) halt)]

-- | The example calendars of each source, in a stable order.
readExampleCalendars :: IO [(Path Rel Dir, [(Path Rel File, SB.ByteString)])]
readExampleCalendars = do
  -- [ref:ExampleCalendars]
  -- [allow:HsOptEnvConfOnly] The options of a test suite are those of sydtest, and nix sets this, not a person.
  setting <- lookupEnv "ICAL_INTEROP_EXAMPLE_CALENDARS"
  root <- case setting of
    Just directory -> parseAbsDir directory
    Nothing -> expectationFailure "ICAL_INTEROP_EXAMPLE_CALENDARS is not set, run this in the nix development shell."
  (sources, _) <- listDirRel root
  forM (sort sources) $ \source -> do
    (_, files) <- listDirRecurRel (root </> source)
    calendars <- forM (sort files) $ \file -> do
      contents <- SB.readFile (fromAbsFile (root </> source </> file))
      pure (file, withCRLFLineEndings contents)
    pure (source, calendars)

-- | Repositories often hold text files with only line feeds, and convert them
-- on checkout, so a file without any carriage return says nothing about the
-- implementation that it is an example for.
withCRLFLineEndings :: SB.ByteString -> SB.ByteString
withCRLFLineEndings contents =
  if SB8.elem '\r' contents
    then contents
    else SB8.intercalate "\r\n" (SB8.split '\n' contents)
