{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.Recurrence.TimeZoneSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Time as Time
import ICal (parseComponentFromText)
import ICal.Component
import ICal.Component.Gen ()
import ICal.Parameter (TimeZoneIdentifierParam)
import ICal.Property
import ICal.PropertyType
import ICal.Recurrence
import ICal.WholeTime
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  it "resolves and unresolves back to any local time that the time zone has" $ do
    forAllValid $ \tzid ->
      forAllValid $ \start ->
        forAllValid $ \fromOffset ->
          forAllValid $ \toOffset ->
            forAllValid $ \lt -> do
              let from = TimeZoneOffsetFrom fromOffset
              let to = TimeZoneOffsetTo toOffset
              let tz = makeTimeZone tzid [TimeZoneObservanceStandard $ Standard $ makeObservance start from to]
              -- A transition that moves the clock forward skips the local
              -- times between the two offsets, so no instant maps to them
              -- and resolving one lands on an instant belonging to an
              -- earlier local time.
              --
              -- 'localTimeExists' in 'ICal.Recurrence' defines existence as
              -- exactly this round trip, and 'recurEvents' drops the
              -- instances that fail it.  So the gap is derived from the two
              -- offsets here, the same way the neighbouring tests derive
              -- which offset each direction picks.  Deriving it from the
              -- round trip would assert a tautology.  The gap itself is
              -- covered separately below.
              let inTransitionGap =
                    lt >= start
                      && wholeLocalTimeToUTC (utcOffsetTimeZone toOffset) lt
                        < wholeLocalTimeToUTC (utcOffsetTimeZone fromOffset) start
              -- Whether 'time' keeps a leap second across a round trip depends
              -- on both the time of day and the offset: at 23:59:60 with a zero
              -- offset it survives, and everywhere else it normalises into the
              -- following minute.  That is a property of splitting an instant
              -- into a wall clock rather than anything about time zones, so it
              -- is out of scope here.  'isLeapSecond' is the same predicate
              -- 'localTimeExists' uses to rule one out, and it is a syntactic
              -- check on the local time rather than anything derived from this
              -- round trip.  The cases below pin what actually happens to one.
              when (not inTransitionGap && not (isLeapSecond lt)) $ do
                actual <- shouldConform $ do
                  resolved <- resolveLocalTime tz lt
                  unresolveUTCTime tz resolved
                actual `shouldBe` lt

  describe "resolveDateTime" $ do
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- If the value
    -- specified by UNTIL is synchronized with the specified recurrence,
    -- this DATE or DATE-TIME becomes the last instance of the
    -- recurrence.
    -- @
    it "keeps the onset at a UTC UNTIL of an observance in a zone ahead of UTC" $ do
      tz <-
        shouldConformStrict $
          parseComponentFromText $
            T.concat
              [ "BEGIN:VTIMEZONE\r\n",
                "TZID:Europe/Example\r\n",
                "BEGIN:STANDARD\r\n",
                "DTSTART:19701025T030000\r\n",
                "RRULE:FREQ=YEARLY;UNTIL=19961027T010000Z;BYDAY=-1SU;BYMONTH=10\r\n",
                "TZOFFSETFROM:+0200\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n",
                "BEGIN:DAYLIGHT\r\n",
                "DTSTART:19700329T020000\r\n",
                "RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=3\r\n",
                "TZOFFSETFROM:+0100\r\n",
                "TZOFFSETTO:+0200\r\n",
                "END:DAYLIGHT\r\n",
                "END:VTIMEZONE\r\n"
              ]
      resolved <-
        shouldConform $
          resolveLocalTime tz (WholeLocalTime (Time.fromGregorian 1996 11 15) (WholeTimeOfDay 12 0 0))
      resolved `shouldBe` WholeUTCTime (Time.fromGregorian 1996 11 15) (11 * 60 * 60)

    it "Works for any single-standard-observance timezone just like the time library would" $
      forAllValid $ \tzid ->
        forAllValid $ \start ->
          forAllValid $ \fromOffset ->
            forAllValid $ \toOffset ->
              forAllValid $ \lt -> do
                let from = TimeZoneOffsetFrom fromOffset
                let to = TimeZoneOffsetTo toOffset
                let tz = makeTimeZone tzid [TimeZoneObservanceStandard $ Standard $ makeObservance start from to]
                let expectedTz =
                      utcOffsetTimeZone $
                        if lt < start
                          then fromOffset
                          else toOffset
                resolved <- shouldConform $ resolveLocalTime tz lt
                resolved `shouldBe` wholeLocalTimeToUTC expectedTz lt

    it "Works for any single-daylight-observance timezone just like the time library would" $
      forAllValid $ \tzid ->
        forAllValid $ \start ->
          forAllValid $ \fromOffset ->
            forAllValid $ \toOffset ->
              forAllValid $ \lt -> do
                let from = TimeZoneOffsetFrom fromOffset
                let to = TimeZoneOffsetTo toOffset
                let tz = makeTimeZone tzid [TimeZoneObservanceDaylight $ Daylight $ makeObservance start from to]
                let expectedTz =
                      utcOffsetTimeZone $
                        if lt < start
                          then fromOffset
                          else toOffset
                resolved <- shouldConform $ resolveLocalTime tz lt
                resolved `shouldBe` wholeLocalTimeToUTC expectedTz lt

  describe "a transition that moves the clock forward" $ do
    -- The property above generates its local time independently of the
    -- transition it generates, so the two land within an hour of each other
    -- essentially never and the gap goes uncovered.  These pin it.
    let tz =
          makeTimeZone
            (TimeZoneIdentifier "Test/SpringForward")
            [ TimeZoneObservanceStandard $
                Standard $
                  makeObservance
                    (WholeLocalTime (Time.fromGregorian 2023 03 26) (WholeTimeOfDay 02 00 00))
                    (TimeZoneOffsetFrom (UTCOffset 3600))
                    (TimeZoneOffsetTo (UTCOffset 7200))
            ]
    let day = Time.fromGregorian 2023 03 26
    let roundTrip :: WholeTimeOfDay -> IO WholeLocalTime
        roundTrip tod = shouldConform $ do
          resolved <- resolveLocalTime tz (WholeLocalTime day tod)
          unresolveUTCTime tz resolved
    it "keeps a local time before the gap" $
      roundTrip (WholeTimeOfDay 01 30 00)
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 01 30 00)
    it "moves the local time at which the gap starts" $
      roundTrip (WholeTimeOfDay 02 00 00)
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 01 00 00)
    it "moves a local time inside the gap" $
      roundTrip (WholeTimeOfDay 02 30 00)
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 01 30 00)
    it "keeps the local time at which the gap ends" $
      roundTrip (WholeTimeOfDay 03 00 00)
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 03 00 00)

  describe "a leap second" $ do
    -- The property above excludes local times holding a leap second.  These pin
    -- the behaviour that justifies the exclusion, so it cannot quietly stop
    -- being justified: whether a leap second survives depends on the time of
    -- day and on the offset, neither of which is a statement about time zones.
    --
    -- Every observance here has one offset for both TZOFFSETFROM and
    -- TZOFFSETTO, so there is no transition and nothing but the offset is in
    -- play.
    let day = Time.fromGregorian 2020 06 30
    let roundTrip :: UTCOffset -> WholeLocalTime -> IO WholeLocalTime
        roundTrip offset lt = shouldConform $ do
          let tz =
                makeTimeZone
                  (TimeZoneIdentifier "Test/Fixed")
                  [ TimeZoneObservanceStandard $
                      Standard $
                        makeObservance
                          (WholeLocalTime (Time.fromGregorian 1970 01 01) wholeMidnight)
                          (TimeZoneOffsetFrom offset)
                          (TimeZoneOffsetTo offset)
                  ]
          resolved <- resolveLocalTime tz lt
          unresolveUTCTime tz resolved
    it "survives at the end of the day at a zero offset" $
      roundTrip (UTCOffset 0) (WholeLocalTime day (WholeTimeOfDay 23 59 60))
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 23 59 60)
    it "normalises into the following minute earlier in the day" $
      roundTrip (UTCOffset 0) (WholeLocalTime day (WholeTimeOfDay 00 00 60))
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 00 01 00)
    it "normalises at the end of the day at a non-zero offset" $
      roundTrip (UTCOffset 3600) (WholeLocalTime day (WholeTimeOfDay 23 59 60))
        `shouldReturn` WholeLocalTime (Time.addDays 1 day) wholeMidnight

  describe "unresolveDateTime" $ do
    it "Works for any single-standard-observance timezone just like the time library would" $ do
      forAllValid $ \tzid ->
        forAllValid $ \start ->
          forAllValid $ \fromOffset ->
            forAllValid $ \toOffset ->
              forAllValid $ \ut -> do
                let from = TimeZoneOffsetFrom fromOffset
                let to = TimeZoneOffsetTo toOffset
                let tz = makeTimeZone tzid [TimeZoneObservanceStandard $ Standard $ makeObservance start from to]
                let expectedTz =
                      utcOffsetTimeZone $
                        if ut < wholeLocalTimeToUTC (utcOffsetTimeZone fromOffset) start
                          then fromOffset
                          else toOffset
                resolved <- shouldConform $ unresolveUTCTime tz ut
                resolved `shouldBe` wholeUTCToLocalTime expectedTz ut

    it "Works for any single-daylight-observance timezone just like the time library would" $ do
      forAllValid $ \tzid ->
        forAllValid $ \start ->
          forAllValid $ \fromOffset ->
            forAllValid $ \toOffset ->
              forAllValid $ \ut -> do
                let from = TimeZoneOffsetFrom fromOffset
                let to = TimeZoneOffsetTo toOffset
                let tz = makeTimeZone tzid [TimeZoneObservanceDaylight $ Daylight $ makeObservance start from to]
                let expectedTz =
                      utcOffsetTimeZone $
                        if ut < wholeLocalTimeToUTC (utcOffsetTimeZone fromOffset) start
                          then fromOffset
                          else toOffset
                resolved <- shouldConform $ unresolveUTCTime tz ut
                resolved `shouldBe` wholeUTCToLocalTime expectedTz ut

  -- No valid time zone is like this, but nothing stops one from being
  -- constructed.
  describe "a time zone without any observances" $ do
    let limit = Time.fromGregorian 2025 01 01
    let param = "Nowhere"
    let tz = makeTimeZone (TimeZoneIdentifier "Nowhere") S.empty
    let localTime = WholeLocalTime (Time.fromGregorian 2023 7 25) (WholeTimeOfDay 19 0 0)
    let utcTime = wholeLocalTimeToUTC Time.utc localTime
    it "fails to resolve a local time" $
      runConformLenient (runR limit [(param, tz)] (resolveLocalTimeR param localTime))
        `shouldBe` Left (RecurrenceErrorFailedToResolveLocalTimeCached M.empty localTime)
    it "fails to unresolve a UTC time" $
      runConformLenient (runR limit [(param, tz)] (unresolveUTCTimeR param utcTime))
        `shouldBe` Left (RecurrenceErrorFailedToUnresolveUTCTimeCached M.empty utcTime)
    it "keeps the instances that it cannot compare with a UTC Until" $ do
      let start = DateTimeStartDateTime (DateTimeZoned param localTime)
      let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC utcTime))}
      shouldConform (runR limit [(param, tz)] (boundByUntil start rule [start])) `shouldReturn` [start]
  describe "unresolveTimestampR" $ do
    let param = "Europe/Warsaw" :: TimeZoneIdentifierParam
    let offset = UTCOffset (2 * 3600) -- +02:00 (CEST)
    let tz =
          makeTimeZone
            (TimeZoneIdentifier "Europe/Warsaw")
            [ TimeZoneObservanceStandard $
                Standard $
                  makeObservance
                    (WholeLocalTime (Time.fromGregorian 1970 1 1) wholeMidnight)
                    (TimeZoneOffsetFrom offset)
                    (TimeZoneOffsetTo offset)
            ]
    let limit = Time.fromGregorian 2023 12 31
    let run ts = shouldConform $ runR limit [(param, tz)] $ unresolveTimestampR param ts
    it "renders a UTC instant as wall-clock in the target zone (regression: UTC events used to be kept at UTC wall-clock)" $ do
      actual <-
        run
          ( TimestampUTCTime
              (wholeLocalTimeToUTC Time.utc (WholeLocalTime (Time.fromGregorian 2023 7 25) (WholeTimeOfDay 19 0 0)))
          )
      actual `shouldBe` Right (WholeLocalTime (Time.fromGregorian 2023 7 25) (WholeTimeOfDay 21 0 0))
    it "passes any floating local time through unchanged" $
      forAllValid $ \lt -> do
        actual <- run (TimestampLocalTime lt)
        actual `shouldBe` Right lt
    it "passes any date through unchanged" $
      forAllValid $ \d -> do
        actual <- run (TimestampDay d)
        actual `shouldBe` Left d
