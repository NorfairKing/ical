{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Compare the recurrence sets that we compute with those that other
-- implementations compute.
module ICal.Interop.Recurrence
  ( Expander (..),
    recurrenceInteroperabilitySpec,
    expansionExampleTest,
  )
where

import Conformance (Conform, HaltReason, Notes)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, when)
import Data.Bifunctor (bimap, first)
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (UnicodeException)
import Data.Time (Day, addDays)
import Data.Void (Void)
import ICal
import ICal.Interop
import ICal.Interop.Exclusion
import ICal.Interop.Recurrence.Gen
import ICal.Interop.Recurrence.ZonedGen
import ICal.Recurrence
import Path
import System.Timeout
import Test.QuickCheck (forAll, forAllShrink)
import Test.Syd
import Test.Syd.Validity

-- | An external implementation that can expand recurrence rules.
data Expander = Expander
  { -- | Looked up on the PATH; it implements the [ref:ExpansionProtocol].
    expanderProgram :: !(Path Rel File),
    -- | Change the generated calendars to stay clear of the bugs we know
    -- the implementation has, the last one first.
    expanderExclusions :: ![Exclusion]
  }

-- | Test that an external implementation computes the recurrence sets that we
-- do.
--
-- [tag:ExpansionProtocol]
-- The program answers requests like those of the [ref:EchoProtocol], with
-- other contents:
--
-- * A request is a date as YYYYMMDD, a CRLF, and an iCalendar stream with one
--   event, which has a DTSTART and one RRULE.
-- * The response after @O@ is every start in the recurrence set of the event
--   that is not on a later day than that date, in any order and separated by
--   line feeds.
--   A start is a DATE if the DTSTART is one, a floating DATE-TIME if the
--   DTSTART is one, and a DATE-TIME in UTC otherwise.
recurrenceInteroperabilitySpec :: Expander -> Spec
recurrenceInteroperabilitySpec expander@Expander {..} = do
  -- How long this takes is up to the implementation.
  withTimeout (5 * 60 * 1000000) $
    aroundAll (withEcho expanderProgram) $
      itWithOuter (unwords ["computes the same recurrence sets as", fromRelFile expanderProgram]) $ \echo ->
        forAllShrink genRecurringCalendar shrinkRecurringCalendar $ shouldExpandTheSame expander echo
  withTimeout (5 * 60 * 1000000) $
    aroundAll (withEcho expanderProgram) $
      itWithOuter (unwords ["converts the same local times to UTC as", fromRelFile expanderProgram]) $ \echo ->
        forAll genZonedCalendar $ shouldExpandTheSame expander echo
  describe (unwords ["the exclusions for", fromRelFile expanderProgram]) $
    forM_ (eachWithoutIt expanderExclusions) $ \(this, others) ->
      describe (exclusionName this) $
        forM_ (zip [1 :: Int ..] (NE.toList (exclusionExamples this))) $ \(number, example) ->
          it (unwords ["needs the exclusion for example", show @Int number]) $
            expansionExampleTest expander others example

shouldExpandTheSame :: Expander -> Echo -> Calendar -> IO ()
shouldExpandTheSame Expander {..} echo generated = do
  let avoided = avoidAll expanderExclusions generated
  shouldBeValid avoided
  expansion echo avoided >>= shouldAgree

-- | Test that the implementation has the symptom of an example of an
-- exclusion without that exclusion, and agrees on the example with it.
expansionExampleTest ::
  Expander ->
  -- | The other exclusions
  [Exclusion] ->
  ExclusionExample ->
  IO ()
expansionExampleTest Expander {..} others ExclusionExample {..} =
  context (unlines ["example:", T.unpack exclusionExampleCalendar]) $ do
    calendar <- case runConformStrict (parseICalendar exclusionExampleCalendar) of
      Right (calendar :| []) -> pure calendar
      Right calendars -> expectationFailure $ unwords ["Expected one calendar in the example, got", show @Int (length calendars)]
      Left err -> expectationFailure $ unlines ["Could not parse the example:", show @(Either ICalParseError (Notes ICalParseFixableError ICalParseWarning)) err]
    let expansionWith :: [Exclusion] -> IO Expansion
        expansionWith exclusions =
          withEcho expanderProgram $ \echo ->
            expansion echo (avoidAll exclusions calendar)
    withoutThis <- expansionWith others
    case expansionSymptom withoutThis of
      Just symptom ->
        when (symptom /= exclusionExampleSymptom) $
          context (unwords ["without the exclusion, expected", show @Symptom exclusionExampleSymptom, "but got", show @Symptom symptom]) $
            shouldAgree withoutThis
      Nothing ->
        expectationFailure $
          unlines
            [ "The implementation agrees on this without the exclusion:",
              T.unpack (renderVCalendar (avoidAll others calendar)),
              "If it no longer has the bug, remove the exclusion that avoids it."
            ]
    context "with the exclusion" $
      expansionWith expanderExclusions >>= shouldAgree

-- | What both sides made of a calendar.
data Expansion = Expansion
  { expansionInput :: !Text,
    -- | What the implementation gave
    expansionTheirs :: !(Either NoOutput (Either UnreadableExpansion (Set Timestamp))),
    expansionOurs :: !(Set Timestamp)
  }

-- | Why we cannot read the starts that a program gave.
data UnreadableExpansion
  = UnreadableExpansionNotUTF8 !UnicodeException
  | UnreadableExpansionTimestamp !(HaltReason PropertyTypeParseError PropertyTypeFixableError)
  deriving (Show)

expansionSymptom :: Expansion -> Maybe Symptom
expansionSymptom Expansion {..} = case expansionTheirs of
  Left noOutput -> Just (noOutputSymptom noOutput)
  Right (Left _) -> Just SymptomRendersInvalid
  Right (Right theirs) -> if theirs == expansionOurs then Nothing else Just SymptomChanges

shouldAgree :: Expansion -> IO ()
shouldAgree Expansion {..} =
  context (unlines ["input:", T.unpack expansionInput]) $
    case expansionTheirs of
      Left noOutput -> failForNoOutput "the input" noOutput
      Right (Left err) -> expectationFailure $ unlines ["Could not parse the output:", show @UnreadableExpansion err]
      Right (Right theirs) -> do
        -- The differences are readable, also when the sets are large.
        let render :: Set Timestamp -> [String]
            render = map (T.unpack . renderTimestamp) . take 6 . S.toAscList
        context (unlines ["first of our own instances:", unwords (render expansionOurs)]) $
          (render (theirs `S.difference` expansionOurs), render (expansionOurs `S.difference` theirs))
            `shouldBe` ([], [])

expansion :: Echo -> Calendar -> IO Expansion
expansion echo calendar = do
  limit <- case expansionLimit calendar of
    Just limit -> pure limit
    Nothing -> expectationFailure "Expected an event with a DTSTART and an RRULE"
  let rendered = renderVCalendar calendar
  -- The day of a local time can be a day away from its day in UTC, so ask for
  -- more than what we compare.
  let expandedLimit = if null (calendarTimeZones calendar) then limit else addDays 2 limit
  let upToLimit :: Set Timestamp -> Set Timestamp
      upToLimit = S.filter ((<= limit) . timestampDay)
  ours <- timeout expansionTimeoutMicroseconds $ case ourExpansion expandedLimit calendar of
    Left err -> expectationFailure $ unlines ["We could not expand this ourselves:", show @(HaltReason RecurrenceError RecurrenceFixableError) err, T.unpack rendered]
    Right starts -> evaluate (upToLimit starts)
  expansionOurs <- case ours of
    Just starts -> pure starts
    Nothing -> expectationFailure $ unlines ["We timed out on expanding this ourselves:", T.unpack rendered]
  response <- echoRendered echo $ SB.concat [TE.encodeUtf8 (renderDate (Date expandedLimit)), "\r\n", TE.encodeUtf8 rendered]
  pure
    Expansion
      { expansionInput = rendered,
        expansionTheirs = fmap (fmap upToLimit . parseStarts) response,
        expansionOurs = expansionOurs
      }

expansionTimeoutMicroseconds :: Int
expansionTimeoutMicroseconds = 10 * 1000 * 1000

-- | The starts of the instances of every event in a calendar.
ourExpansion :: Day -> Calendar -> Either (HaltReason RecurrenceError RecurrenceFixableError) (Set Timestamp)
ourExpansion limit calendar =
  let starts :: R (Set Timestamp)
      starts = do
        occurrences <- recurEvents limit (calendarEvents calendar)
        resolved <- forM (concatMap S.toList (M.elems occurrences)) resolveOccurrence
        pure $ S.fromList $ mapMaybe resolvedStart resolved
   in fst <$> runConform (runCalendarR limit calendar starts)

parseStarts :: SB.ByteString -> Either UnreadableExpansion (Set Timestamp)
parseStarts output = do
  text <- first UnreadableExpansionNotUTF8 (TE.decodeUtf8' output)
  S.fromList <$> mapM parseTimestamp (T.lines text)

parseTimestamp :: Text -> Either UnreadableExpansion Timestamp
parseTimestamp text =
  let timestamp :: Conform PropertyTypeParseError PropertyTypeFixableError Void Timestamp
      timestamp
        | T.isSuffixOf "Z" text = TimestampUTCTime <$> parseDateTimeUTC text
        | T.any (== 'T') text = TimestampLocalTime <$> parseDateTimeFloating text
        | otherwise = TimestampDay . unDate <$> parseDate text
   in bimap UnreadableExpansionTimestamp fst (runConform timestamp)

renderTimestamp :: Timestamp -> Text
renderTimestamp = \case
  TimestampDay day -> renderDate (Date day)
  TimestampLocalTime localTime -> renderDateTimeFloating localTime
  TimestampUTCTime utcTime -> renderDateTimeUTC utcTime

timestampDay :: Timestamp -> Day
timestampDay = \case
  TimestampDay day -> day
  TimestampLocalTime localTime -> wholeLocalTimeDay localTime
  TimestampUTCTime utcTime -> wholeUTCTimeDay utcTime
