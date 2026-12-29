{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.TimeZoneSpec (spec) where

import Conformance.TestUtils
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import Data.Time (fromGregorian)
import ICal
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Observance" $ do
    genValidSpec @Observance
    -- "RDATE" in this usage MUST be specified as a date with local time value
    it "is not valid with an RDATE in UTC" $
      shouldBeInvalid $
        ( makeObservance
            (WholeLocalTime (fromGregorian 1967 10 29) (WholeTimeOfDay 2 0 0))
            (TimeZoneOffsetFrom (UTCOffset (-14400)))
            (TimeZoneOffsetTo (UTCOffset (-18000)))
        )
          { observanceRecurrenceDateTimes =
              S.singleton $
                RecurrenceDateTimes $
                  DateTimesUTC $
                    NES.singleton $
                      WholeUTCTime (fromGregorian 1987 10 25) 21600
          }

  describe "Standard" $ do
    genValidSpec @Standard
    componentSpec @Standard
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- In the case of the "STANDARD" and "DAYLIGHT"
    -- sub-components the UNTIL rule part MUST always be specified as a
    -- date with UTC time.
    -- @
    it "refuses a floating UNTIL, when parsing strictly" $ do
      let rendered =
            T.concat
              [ "BEGIN:STANDARD\r\n",
                "DTSTART:19701025T030000\r\n",
                "RRULE:FREQ=YEARLY;UNTIL=19961027T030000;BYDAY=-1SU;BYMONTH=10\r\n",
                "TZOFFSETFROM:+0200\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n"
              ]
      case runConformStrict (parseComponentFromText @Standard rendered) of
        Left _ -> pure ()
        Right standard -> expectationFailure $ show standard
    it "converts a floating UNTIL to UTC by TZOFFSETFROM, when parsing leniently" $ do
      expected <-
        shouldConformStrict $
          parseComponentFromText @Standard $
            T.concat
              [ "BEGIN:STANDARD\r\n",
                "DTSTART:19701025T030000\r\n",
                "RRULE:FREQ=YEARLY;UNTIL=19961027T010000Z;BYDAY=-1SU;BYMONTH=10\r\n",
                "TZOFFSETFROM:+0200\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n"
              ]
      standard <-
        shouldConformLenient $
          parseComponentFromText @Standard $
            T.concat
              [ "BEGIN:STANDARD\r\n",
                "DTSTART:19701025T030000\r\n",
                "RRULE:FREQ=YEARLY;UNTIL=19961027T030000;BYDAY=-1SU;BYMONTH=10\r\n",
                "TZOFFSETFROM:+0200\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n"
              ]
      standard `shouldBe` expected

  describe "Daylight" $ do
    genValidSpec @Daylight
    componentSpec @Daylight

  describe "makeTimeZone" $
    it "has only an identifier and observances" $
      forAllValid $ \tzid ->
        forAllValid $ \observances ->
          makeTimeZone tzid observances
            `shouldBe` TimeZone
              { timeZoneId = tzid,
                timeZoneLastModified = Nothing,
                timeZoneURL = Nothing,
                timeZoneObservances = observances,
                timeZoneRelatedTos = S.empty,
                timeZoneConcepts = S.empty,
                timeZoneLinks = S.empty,
                timeZoneReferenceIdentifiers = S.empty,
                timeZoneOtherProperties = M.empty
              }

  describe "TimeZone" $ do
    genValidSpec @TimeZoneObservance
    genValidSpec @Standard
    genValidSpec @Daylight
    genValidSpec @Observance
    genValidSpec @TimeZone
    componentSpec @TimeZone

  describe "timeZoneUTCOffsets" $
    it "has the offsets before and after the onsets of every observance" $
      forAllValid $ \start -> do
        let standard = makeObservance start (TimeZoneOffsetFrom (UTCOffset 1172)) (TimeZoneOffsetTo (UTCOffset 3600))
        let daylight = makeObservance start (TimeZoneOffsetFrom (UTCOffset 5400)) (TimeZoneOffsetTo (UTCOffset 7200))
        let timeZone =
              makeTimeZone
                (TimeZoneIdentifier "Example")
                (S.fromList [TimeZoneObservanceStandard (Standard standard), TimeZoneObservanceDaylight (Daylight daylight)])
        S.fromList (timeZoneUTCOffsets timeZone)
          `shouldBe` S.fromList [UTCOffset 1172, UTCOffset 3600, UTCOffset 5400, UTCOffset 7200]

  componentScenarioDir @TimeZone [reldir|test_resources/timezone|]
