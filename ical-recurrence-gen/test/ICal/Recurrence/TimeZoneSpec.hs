{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.Recurrence.TimeZoneSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Exception (evaluate)
import Control.Monad
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Void
import ICal (parseComponentFromText)
import ICal.Component
import ICal.Component.Gen ()
import ICal.Parameter (TimeZoneIdentifierParam)
import ICal.Property
import ICal.PropertyType
import ICal.PropertyType.Gen (genLocalTimeAtOneOf)
import ICal.Recurrence
import ICal.Repair (infallible)
import ICal.WholeTime
import System.Timeout (timeout)
import Test.QuickCheck (choose, forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  it "resolves and unresolves back to any local time that the time zone has" $ do
    forAllValid $ \tzid ->
      forAllValid $ \fromOffset ->
        forAll (genLocalTimeAtOneOf [fromOffset]) $ \start ->
          forAllValid $ \toOffset ->
            forAllValid $ \lt -> do
              let from = TimeZoneOffsetFrom fromOffset
              let to = TimeZoneOffsetTo toOffset
              let tz = makeTimeZone tzid [TimeZoneObservanceStandard $ Standard $ makeObservance start from to]
              -- A transition that moves the clock forward skips the local
              -- times between the two offsets, so no instant maps to them.
              -- The gap is derived from the two offsets here, because
              -- deriving it from the round trip would assert a tautology.
              -- The gap itself is covered separately below.
              let inTransitionGap =
                    lt >= start
                      && utcOffsetLocalTimeToUTC toOffset lt
                        < utcOffsetLocalTimeToUTC fromOffset start
              -- Whether a second 60 survives a round trip depends on both the
              -- time of day and the offset: it does where it is 23:59:60 in
              -- UTC, and everywhere else it is read as the second 59.
              -- That is a property of leap seconds rather than anything about
              -- time zones, so it is out of scope here.
              -- The cases below pin what actually happens to one.
              when (not inTransitionGap && wholeTimeOfDaySecond (wholeLocalTimeTimeOfDay lt) < 60) $ do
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

    it "keeps the seconds of the offset" $ do
      tz <-
        shouldConformStrict $
          parseComponentFromText $
            T.concat
              [ "BEGIN:VTIMEZONE\r\n",
                "TZID:LMT\r\n",
                "BEGIN:STANDARD\r\n",
                "DTSTART:18000101T000000\r\n",
                "TZOFFSETFROM:+001730\r\n",
                "TZOFFSETTO:+001730\r\n",
                "END:STANDARD\r\n",
                "END:VTIMEZONE\r\n"
              ]
      let localTime = WholeLocalTime (Time.fromGregorian 1850 01 01) (WholeTimeOfDay 12 00 00)
      let utcTime = WholeUTCTime (Time.fromGregorian 1850 01 01) (11 * 3600 + 42 * 60 + 30)
      shouldConform (resolveLocalTime tz localTime) `shouldReturn` utcTime
      shouldConform (runR (Time.fromGregorian 1850 01 02) [("LMT", tz)] (resolveLocalTimeR "LMT" localTime))
        `shouldReturn` utcTime

    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- If, based on the definition of the referenced time zone, the local
    -- time described occurs more than once (when changing from daylight
    -- to standard time), the DATE-TIME value refers to the first
    -- occurrence of the referenced time.  Thus, TZID=America/
    -- New_York:20071104T013000 indicates November 4, 2007 at 1:30 A.M.
    -- EDT (UTC-04:00).  If the local time described does not occur (when
    -- changing from standard to daylight time), the DATE-TIME value is
    -- interpreted using the UTC offset before the gap in local times.
    -- Thus, TZID=America/New_York:20070311T023000 indicates March 11,
    -- 2007 at 3:30 A.M. EDT (UTC-04:00), one hour after 1:30 A.M. EST
    -- (UTC-05:00).
    -- @
    describe "the examples of local times that do not occur exactly once" $ do
      let newYork =
            makeTimeZone
              (TimeZoneIdentifier "America/New_York")
              [ TimeZoneObservanceDaylight $
                  Daylight $
                    makeObservance
                      (WholeLocalTime (Time.fromGregorian 2007 03 11) (WholeTimeOfDay 02 00 00))
                      (TimeZoneOffsetFrom (UTCOffset (-(5 * 3600))))
                      (TimeZoneOffsetTo (UTCOffset (-(4 * 3600)))),
                TimeZoneObservanceStandard $
                  Standard $
                    makeObservance
                      (WholeLocalTime (Time.fromGregorian 2007 11 04) (WholeTimeOfDay 02 00 00))
                      (TimeZoneOffsetFrom (UTCOffset (-(4 * 3600))))
                      (TimeZoneOffsetTo (UTCOffset (-(5 * 3600))))
              ]
      it "resolves a local time that occurs twice to its first occurrence" $
        shouldConform (resolveLocalTime newYork (WholeLocalTime (Time.fromGregorian 2007 11 04) (WholeTimeOfDay 01 30 00)))
          `shouldReturn` WholeUTCTime (Time.fromGregorian 2007 11 04) (5 * 3600 + 30 * 60)
      it "resolves a local time that does not occur with the offset before the gap" $
        shouldConform (resolveLocalTime newYork (WholeLocalTime (Time.fromGregorian 2007 03 11) (WholeTimeOfDay 02 30 00)))
          `shouldReturn` WholeUTCTime (Time.fromGregorian 2007 03 11) (7 * 3600 + 30 * 60)

    it "uses the offset on the right side of the onset, for any single-standard-observance timezone" $
      forAllValid $ \tzid ->
        forAllValid $ \fromOffset ->
          forAll (genLocalTimeAtOneOf [fromOffset]) $ \start ->
            forAllValid $ \toOffset ->
              forAllValid $ \lt -> do
                let from = TimeZoneOffsetFrom fromOffset
                let to = TimeZoneOffsetTo toOffset
                let tz = makeTimeZone tzid [TimeZoneObservanceStandard $ Standard $ makeObservance start from to]
                -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
                --
                -- @
                -- If the local time described does not occur (when
                -- changing from standard to daylight time), the DATE-TIME value is
                -- interpreted using the UTC offset before the gap in local times.
                -- @
                let gapEnd = addSecondsToLocalTime (toInteger (unUTCOffset toOffset) - toInteger (unUTCOffset fromOffset)) start
                let expectedOffset =
                      if lt < max start gapEnd
                        then fromOffset
                        else toOffset
                runConformLenient (resolveLocalTime tz lt)
                  `shouldBe` runConformLenient (utcOffsetLocalTimeToUTC expectedOffset <$> infallible (localTimeAtOffset expectedOffset lt))

    it "uses the offset on the right side of the onset, for any single-daylight-observance timezone" $
      forAllValid $ \tzid ->
        forAllValid $ \fromOffset ->
          forAll (genLocalTimeAtOneOf [fromOffset]) $ \start ->
            forAllValid $ \toOffset ->
              forAllValid $ \lt -> do
                let from = TimeZoneOffsetFrom fromOffset
                let to = TimeZoneOffsetTo toOffset
                let tz = makeTimeZone tzid [TimeZoneObservanceDaylight $ Daylight $ makeObservance start from to]
                -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
                --
                -- @
                -- If the local time described does not occur (when
                -- changing from standard to daylight time), the DATE-TIME value is
                -- interpreted using the UTC offset before the gap in local times.
                -- @
                let gapEnd = addSecondsToLocalTime (toInteger (unUTCOffset toOffset) - toInteger (unUTCOffset fromOffset)) start
                let expectedOffset =
                      if lt < max start gapEnd
                        then fromOffset
                        else toOffset
                runConformLenient (resolveLocalTime tz lt)
                  `shouldBe` runConformLenient (utcOffsetLocalTimeToUTC expectedOffset <$> infallible (localTimeAtOffset expectedOffset lt))

  describe "an onset at a leap second" $ do
    let tz =
          makeTimeZone
            (TimeZoneIdentifier "Test/LeapSecond")
            [ TimeZoneObservanceStandard $
                Standard $
                  makeObservance
                    (WholeLocalTime (Time.fromGregorian 2008 12 31) (WholeTimeOfDay 18 59 60))
                    (TimeZoneOffsetFrom (UTCOffset (-18000)))
                    (TimeZoneOffsetTo (UTCOffset (-14400)))
            ]
    let lastDay = Time.fromGregorian 2008 12 31
    let nextDay = Time.fromGregorian 2009 1 1
    it "changes the local time from that leap second on" $ do
      shouldConformStrict (unresolveUTCTime tz (WholeUTCTime lastDay 86399))
        `shouldReturn` WholeLocalTime lastDay (WholeTimeOfDay 18 59 59)
      shouldConformStrict (unresolveUTCTime tz (WholeUTCTime lastDay 86400))
        `shouldReturn` WholeLocalTime lastDay (WholeTimeOfDay 19 59 60)
      shouldConformStrict (unresolveUTCTime tz (WholeUTCTime nextDay 0))
        `shouldReturn` WholeLocalTime lastDay (WholeTimeOfDay 20 0 0)
    it "resolves the local times on both sides of that leap second" $ do
      shouldConformStrict (resolveLocalTime tz (WholeLocalTime lastDay (WholeTimeOfDay 18 59 59)))
        `shouldReturn` WholeUTCTime lastDay 86399
      shouldConformStrict (resolveLocalTime tz (WholeLocalTime lastDay (WholeTimeOfDay 20 0 0)))
        `shouldReturn` WholeUTCTime nextDay 0

  describe "observanceOccurrences" $
    it "excludes a repaired onset by a floating EXDATE with the same second 60" $ do
      Standard observance <-
        shouldConformLenient $
          parseComponentFromText $
            T.concat
              [ "BEGIN:STANDARD\r\n",
                "DTSTART:20070311T020000\r\n",
                "RDATE:20080311T020060,20090311T020060\r\n",
                "EXDATE:20080311T020060\r\n",
                "TZOFFSETFROM:-0500\r\n",
                "TZOFFSETTO:-0400\r\n",
                "END:STANDARD\r\n"
              ]
      let limit = Time.fromGregorian 2010 1 1
      shouldConformStrict (runR limit M.empty (observanceOccurrences limit observance))
        `shouldReturn` [ WholeLocalTime (Time.fromGregorian 2007 3 11) (WholeTimeOfDay 2 0 0),
                         WholeLocalTime (Time.fromGregorian 2009 3 11) (WholeTimeOfDay 2 0 59)
                       ]

  describe "chooseResolutionOffset'" $ do
    let day = Time.fromGregorian 2023 10 29
    let backward = M.singleton (WholeLocalTime day (WholeTimeOfDay 03 00 00)) (UTCOffset 7200, UTCOffset 3600)
    it "uses the offset before a transition that moves the clock backward until that transition" $
      chooseResolutionOffset' backward (WholeLocalTime day (WholeTimeOfDay 02 59 59))
        `shouldBe` Just (UTCOffset 7200)
    it "uses the offset after a transition that moves the clock backward from that transition on" $
      chooseResolutionOffset' backward (WholeLocalTime day (WholeTimeOfDay 03 00 00))
        `shouldBe` Just (UTCOffset 3600)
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
    it "moves the local time at which the gap starts to where it ends" $
      roundTrip (WholeTimeOfDay 02 00 00)
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 03 00 00)
    it "moves a local time inside the gap by the size of the gap" $
      roundTrip (WholeTimeOfDay 02 30 00)
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 03 30 00)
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
    let roundTrip :: UTCOffset -> WholeLocalTime -> Either RecurrenceError (WholeLocalTime, Notes RecurrenceFixableError Void)
        roundTrip offset lt = runConformLenient $ do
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
        `shouldBe` Right (WholeLocalTime day (WholeTimeOfDay 23 59 60), mempty)
    it "survives at the end of the day in UTC at a non-zero offset" $
      roundTrip (UTCOffset 3600) (WholeLocalTime day (WholeTimeOfDay 00 59 60))
        `shouldBe` Right (WholeLocalTime day (WholeTimeOfDay 00 59 60), mempty)
    it "is read as the second 59 earlier in the day" $
      roundTrip (UTCOffset 0) (WholeLocalTime day (WholeTimeOfDay 00 00 60))
        `shouldBe` Right
          ( WholeLocalTime day (WholeTimeOfDay 00 00 59),
            Notes
              { notesFixableErrors = [RecurrenceFixableErrorNotLeapSecond (UTCOffset 0) (WholeLocalTime day (WholeTimeOfDay 00 00 60))],
                notesWarnings = []
              }
          )
    it "is read as the second 59 at the end of the day at a non-zero offset" $
      roundTrip (UTCOffset 3600) (WholeLocalTime day (WholeTimeOfDay 23 59 60))
        `shouldBe` Right
          ( WholeLocalTime day (WholeTimeOfDay 23 59 59),
            Notes
              { notesFixableErrors = [RecurrenceFixableErrorNotLeapSecond (UTCOffset 3600) (WholeLocalTime day (WholeTimeOfDay 23 59 60))],
                notesWarnings = []
              }
          )

  describe "unresolveDateTime" $ do
    describe "an onset at an offset with seconds" $ do
      -- Amsterdam moved the clock from 00:00:00 to 00:00:28.
      let tz =
            makeTimeZone
              (TimeZoneIdentifier "Europe/Amsterdam")
              [ TimeZoneObservanceStandard $
                  Standard $
                    makeObservance
                      (WholeLocalTime (Time.fromGregorian 1937 07 01) wholeMidnight)
                      (TimeZoneOffsetFrom (UTCOffset (19 * 60 + 32)))
                      (TimeZoneOffsetTo (UTCOffset (20 * 60)))
              ]
      let shouldUnresolveTo :: WholeUTCTime -> WholeLocalTime -> IO ()
          shouldUnresolveTo utcTime localTime = do
            shouldConform (unresolveUTCTime tz utcTime) `shouldReturn` localTime
            shouldConform (runR (Time.fromGregorian 1937 07 02) [("Europe/Amsterdam", tz)] (unresolveUTCTimeR "Europe/Amsterdam" utcTime))
              `shouldReturn` localTime
      it "uses the offset before the onset until the second before it" $
        WholeUTCTime (Time.fromGregorian 1937 06 30) (23 * 3600 + 40 * 60 + 27)
          `shouldUnresolveTo` WholeLocalTime (Time.fromGregorian 1937 06 30) (WholeTimeOfDay 23 59 59)
      it "uses the offset after the onset from the second of the onset on" $
        WholeUTCTime (Time.fromGregorian 1937 06 30) (23 * 3600 + 40 * 60 + 28)
          `shouldUnresolveTo` WholeLocalTime (Time.fromGregorian 1937 07 01) (WholeTimeOfDay 00 00 28)

    it "uses the offset on the right side of the onset, for any single-standard-observance timezone" $ do
      forAllValid $ \tzid ->
        forAllValid $ \fromOffset ->
          forAll (genLocalTimeAtOneOf [fromOffset]) $ \start ->
            forAllValid $ \toOffset ->
              forAllValid $ \ut -> do
                let from = TimeZoneOffsetFrom fromOffset
                let to = TimeZoneOffsetTo toOffset
                let tz = makeTimeZone tzid [TimeZoneObservanceStandard $ Standard $ makeObservance start from to]
                let expectedOffset =
                      if ut < utcOffsetLocalTimeToUTC fromOffset start
                        then fromOffset
                        else toOffset
                resolved <- shouldConform $ unresolveUTCTime tz ut
                resolved `shouldBe` utcOffsetUTCToLocalTime expectedOffset ut

    it "uses the offset on the right side of the onset, for any single-daylight-observance timezone" $ do
      forAllValid $ \tzid ->
        forAllValid $ \fromOffset ->
          forAll (genLocalTimeAtOneOf [fromOffset]) $ \start ->
            forAllValid $ \toOffset ->
              forAllValid $ \ut -> do
                let from = TimeZoneOffsetFrom fromOffset
                let to = TimeZoneOffsetTo toOffset
                let tz = makeTimeZone tzid [TimeZoneObservanceDaylight $ Daylight $ makeObservance start from to]
                let expectedOffset =
                      if ut < utcOffsetLocalTimeToUTC fromOffset start
                        then fromOffset
                        else toOffset
                resolved <- shouldConform $ unresolveUTCTime tz ut
                resolved `shouldBe` utcOffsetUTCToLocalTime expectedOffset ut

  describe "transitions after the limit" $ do
    let param = "Europe/Zurich" :: TimeZoneIdentifierParam
    let yearlyOnLastSundayOf :: Month -> RecurrenceRule
        yearlyOnLastSundayOf month =
          (makeRecurrenceRule FrequencyYearly)
            { recurrenceRuleByMonth = [ByMonth month],
              recurrenceRuleByDay = [ByDaySpecific (-1) Time.Sunday]
            }
    let zurich =
          makeTimeZone
            (TimeZoneIdentifier "Europe/Zurich")
            [ TimeZoneObservanceDaylight $
                Daylight $
                  ( makeObservance
                      (WholeLocalTime (Time.fromGregorian 2025 03 30) (WholeTimeOfDay 02 00 00))
                      (TimeZoneOffsetFrom (UTCOffset 3600))
                      (TimeZoneOffsetTo (UTCOffset 7200))
                  )
                    { observanceRecurrenceRules = [yearlyOnLastSundayOf MonthMarch]
                    },
              TimeZoneObservanceStandard $
                Standard $
                  ( makeObservance
                      (WholeLocalTime (Time.fromGregorian 2025 10 26) (WholeTimeOfDay 03 00 00))
                      (TimeZoneOffsetFrom (UTCOffset 7200))
                      (TimeZoneOffsetTo (UTCOffset 3600))
                  )
                    { observanceRecurrenceRules = [yearlyOnLastSundayOf MonthOctober]
                    }
            ]
    let genDay = Time.fromGregorian <$> choose (2024, 2100) <*> choose (1, 12) <*> choose (1, 31)
    it "resolves a local time to the same moment, whatever the limit" $
      forAll genDay $ \limit ->
        forAll genDay $ \day ->
          forAllValid $ \timeOfDay -> do
            let localTime = WholeLocalTime day timeOfDay
            let expected = runConformLenient $ runR (Time.fromGregorian 2101 01 01) [(param, zurich)] $ resolveLocalTimeR param localTime
            void expected `shouldBe` Right ()
            runConformLenient (runR limit [(param, zurich)] (resolveLocalTimeR param localTime)) `shouldBe` expected
            runConformLenient (resolveLocalTime zurich localTime) `shouldBe` expected
    it "unresolves a UTC time to the same local time, whatever the limit" $
      forAll genDay $ \limit ->
        forAll genDay $ \day ->
          forAll (choose (0, 86399)) $ \seconds -> do
            let utcTime = WholeUTCTime day seconds
            expected <- shouldConformStrict $ runR (Time.fromGregorian 2101 01 02) [(param, zurich)] $ unresolveUTCTimeR param utcTime
            shouldConformStrict (runR limit [(param, zurich)] (unresolveUTCTimeR param utcTime)) `shouldReturn` expected
            shouldConformStrict (unresolveUTCTime zurich utcTime) `shouldReturn` expected
    it "unresolves a UTC time after a transition on the next local day" $ do
      -- The clock goes from 00:30 to 01:30 on the 1st of April, which is at
      -- 14:30 in UTC on the 31st of March.
      let tz =
            makeTimeZone
              (TimeZoneIdentifier "Test/East")
              [ TimeZoneObservanceDaylight $
                  Daylight $
                    ( makeObservance
                        (WholeLocalTime (Time.fromGregorian 2020 04 01) (WholeTimeOfDay 00 30 00))
                        (TimeZoneOffsetFrom (UTCOffset (10 * 3600)))
                        (TimeZoneOffsetTo (UTCOffset (11 * 3600)))
                    )
                      { observanceRecurrenceRules = [makeRecurrenceRule FrequencyYearly]
                      },
                TimeZoneObservanceStandard $
                  Standard $
                    ( makeObservance
                        (WholeLocalTime (Time.fromGregorian 2020 10 01) (WholeTimeOfDay 03 00 00))
                        (TimeZoneOffsetFrom (UTCOffset (11 * 3600)))
                        (TimeZoneOffsetTo (UTCOffset (10 * 3600)))
                    )
                      { observanceRecurrenceRules = [makeRecurrenceRule FrequencyYearly]
                      }
              ]
      let day = Time.fromGregorian 2026 03 31
      let utcTime = WholeUTCTime day (14 * 3600 + 30 * 60)
      let localTime = WholeLocalTime (Time.fromGregorian 2026 04 01) (WholeTimeOfDay 01 30 00)
      shouldConformStrict (unresolveUTCTime tz utcTime) `shouldReturn` localTime
      shouldConformStrict (runR day [("Test/East", tz)] (unresolveUTCTimeR "Test/East" utcTime)) `shouldReturn` localTime
    it "takes steps that double in length to expand a time zone further" $ do
      let limit = Time.fromGregorian 2026 01 01
      transitions <- shouldConformStrict $ timeZoneTransitions limit zurich
      map timeZoneTransitionsLimit (take 4 (iterate timeZoneTransitionsLater transitions))
        `shouldBe` map (`Time.addDays` limit) [0, 366, 3 * 366, 7 * 366]
    it "expands a time zone no further than a day needs" $ do
      let limit = Time.fromGregorian 2026 01 01
      transitions <- shouldConformStrict $ timeZoneTransitions limit zurich
      let limitFor day = timeZoneTransitionsLimit $ transitionsUntil (Time.addDays day limit) transitions
      map limitFor [-1, 0, 1, 366, 367]
        `shouldBe` map (`Time.addDays` limit) [0, 0, 366, 366, 3 * 366]
    it "expands a time zone no further than the last day that can be written" $ do
      let lastDay = Time.fromGregorian 9999 12 31
      transitions <- shouldConformStrict $ timeZoneTransitions (Time.fromGregorian 2026 01 01) zurich
      let limitFor day = timeZoneTransitionsLimit $ transitionsUntil day transitions
      map limitFor [lastDay, Time.addDays 1 lastDay, Time.addDays 100000000000 lastDay]
        `shouldBe` [lastDay, lastDay, lastDay]
    it "unresolves a UTC time that is too late to be written" $ do
      let day = Time.addDays 100000000000 (Time.fromGregorian 2026 01 01)
      shouldConformStrict (runR (Time.fromGregorian 2026 05 01) [(param, zurich)] (unresolveUTCTimeR param (WholeUTCTime day 36000)))
        `shouldReturn` WholeLocalTime day (WholeTimeOfDay 11 0 0)
    it "resolves and unresolves too late a time directly with a time zone, without expanding it that far" $ do
      let day = Time.addDays 100000000000 (Time.fromGregorian 2026 01 01)
      let localTime = WholeLocalTime day (WholeTimeOfDay 11 0 0)
      let utcTime = WholeUTCTime day 36000
      -- Expanding the time zone up to that day would take far longer.
      let withinTenSeconds :: Resolv a -> IO (Maybe a)
          withinTenSeconds resolv = timeout 10000000 (shouldConformStrict resolv >>= evaluate)
      withinTenSeconds (resolveLocalTime zurich localTime) `shouldReturn` Just utcTime
      withinTenSeconds (unresolveUTCTime zurich utcTime) `shouldReturn` Just localTime
    it "reports what it fixes in a time zone once, whatever it resolves" $ do
      let byDay = ByDaySpecific 1 Time.Sunday
      let tz =
            makeTimeZone
              (TimeZoneIdentifier "Test/Numbered")
              [ TimeZoneObservanceStandard $
                  Standard $
                    ( makeObservance
                        (WholeLocalTime (Time.fromGregorian 2025 01 05) wholeMidnight)
                        (TimeZoneOffsetFrom (UTCOffset 0))
                        (TimeZoneOffsetTo (UTCOffset 0))
                    )
                      { observanceRecurrenceRules =
                          [(makeRecurrenceRule FrequencyWeekly) {recurrenceRuleByDay = [byDay]}]
                      }
              ]
      let localTimes = [WholeLocalTime (Time.fromGregorian year 07 01) wholeMidnight | year <- [2025 .. 2030]]
      let run :: [WholeLocalTime] -> Either RecurrenceError ([WholeUTCTime], [RecurrenceFixableError])
          run times =
            fmap (fmap notesFixableErrors) $
              runConformLenient $
                runR (Time.fromGregorian 2026 01 01) [("Test/Numbered", tz)] $
                  mapM (resolveLocalTimeR "Test/Numbered") times
      run [] `shouldBe` Right ([], [RecurrenceFixableErrorByDayNumeric byDay])
      run localTimes
        `shouldBe` Right (map (wholeLocalTimeToUTC Time.utc) localTimes, [RecurrenceFixableErrorByDayNumeric byDay])

  -- No valid time zone is like this, but nothing stops one from being
  -- constructed.
  describe "a time zone without any observances" $ do
    let limit = Time.fromGregorian 2025 01 01
    let param = "Nowhere"
    let tz = makeTimeZone (TimeZoneIdentifier "Nowhere") S.empty
    let localTime = WholeLocalTime (Time.fromGregorian 2023 7 25) (WholeTimeOfDay 19 0 0)
    let utcTime = wholeLocalTimeToUTC Time.utc localTime
    -- [check:tag RecurrenceErrorFailedToResolveLocalTime] Make sure that this still reaches the error.
    it "fails to resolve a local time without a context" $
      runConformLenient (resolveLocalTime tz localTime)
        `shouldBe` Left (RecurrenceErrorFailedToResolveLocalTime tz localTime)
    -- [check:tag RecurrenceErrorFailedToUnresolveUTCTime] Make sure that this still reaches the error.
    it "fails to unresolve a UTC time without a context" $
      runConformLenient (unresolveUTCTime tz utcTime)
        `shouldBe` Left (RecurrenceErrorFailedToUnresolveUTCTime tz utcTime)
    -- [check:tag RecurrenceErrorFailedToResolveLocalTimeCached] Make sure that this still reaches the error.
    it "fails to resolve a local time" $
      runConformLenient (runR limit [(param, tz)] (resolveLocalTimeR param localTime))
        `shouldBe` Left (RecurrenceErrorFailedToResolveLocalTimeCached M.empty localTime)
    -- [check:tag RecurrenceErrorFailedToUnresolveUTCTimeCached] Make sure that this still reaches the error.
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
