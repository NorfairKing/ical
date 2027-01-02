{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Recurrence.TypesSpec (spec) where

import Control.Exception (displayException)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Time (DayOfWeek (..), fromGregorian)
import ICal
import ICal.Recurrence
import ICal.Recurrence.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Recurrence" $ do
    genValidSpec @Recurrence
  describe "RecurrenceEnd" $ do
    genValidSpec @RecurrenceEnd
  describe "Timestamp" $ do
    genValidSpec @Timestamp
  describe "Recurring" $ do
    genValidSpec @(Recurring Event)
    genValidSpec @(Recurring Todo)
    genValidSpec @(Recurring Journal)
    it "is valid with exactly the durations that are positive" $
      forAllValid $ \recurring ->
        forAllValid $ \duration ->
          (if durationSeconds duration > 0 then shouldBeValid else shouldBeInvalid)
            (recurring :: Recurring ()) {recurringEnd = Just (Right duration)}
  describe "Occurrence" $ do
    genValidSpec @(Occurrence Event)
    genValidSpec @(Occurrence Todo)
    genValidSpec @(Occurrence Journal)
    it "is valid with exactly the durations that are positive" $
      forAllValid $ \occurrence ->
        forAllValid $ \duration ->
          (if durationSeconds duration > 0 then shouldBeValid else shouldBeInvalid)
            (occurrence :: Occurrence ()) {occurrenceEnd = Just (Right duration)}
  describe "Resolved" $ do
    genValidSpec @(Resolved Event)
  describe "displayException" $ do
    let date = DateTimeStartDate (Date (fromGregorian 2020 01 01))
    let localTime = WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 0 0)
    let utcTime = WholeUTCTime (fromGregorian 2020 01 02) 36000
    let zone = makeTimeZone (TimeZoneIdentifier "Nowhere") S.empty
    it "renders every RecurrenceError the same way as before" $
      pureGoldenStringFile "test_resources/error/recurrence-error.txt" $
        unlines $
          map
            (displayException @RecurrenceError)
            [ RecurrenceErrorStartEndMismatch date (RecurrenceEndDateTime (DateTimeUTC utcTime)),
              RecurrenceErrorThisAndFutureMismatch date (DateTimeStartDateTime (DateTimeUTC utcTime)) (DateTimeStartDateTime (DateTimeFloating localTime)),
              RecurrenceErrorExactDurationMismatch (DateTimeUTC utcTime) (DateTimeFloating localTime),
              RecurrenceErrorTimeZoneNotFound "Nowhere",
              RecurrenceErrorFailedToResolveLocalTime zone localTime,
              RecurrenceErrorFailedToResolveLocalTimeCached M.empty localTime,
              RecurrenceErrorFailedToUnresolveUTCTime zone utcTime,
              RecurrenceErrorFailedToUnresolveUTCTimeCached M.empty utcTime
            ]
    it "renders every RecurrenceFixableError the same way as before" $
      pureGoldenStringFile "test_resources/error/recurrence-fixable-error.txt" $
        unlines $
          map
            (displayException @RecurrenceFixableError)
            [ RecurrenceFixableErrorMultipleRecurrenceRules (S.fromList [makeRecurrenceRule FrequencyDaily, makeRecurrenceRule FrequencyWeekly]),
              RecurrenceFixableErrorByDayNumeric (ByDaySpecific 2 Monday),
              RecurrenceFixableErrorIdentifierUnmatched (UID "0") date,
              RecurrenceFixableErrorIdentifierDuplicate (UID "0") date,
              RecurrenceFixableErrorMultipleSeries (UID "0"),
              RecurrenceFixableErrorNotLeapSecond (UTCOffset 3600) localTime
            ]
