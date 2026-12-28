{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.TimeZoneSpec (spec) where

import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import Data.Time (LocalTime (..), TimeOfDay (..), UTCTime (..), fromGregorian)
import ICal.Component
import ICal.Component.Gen
import ICal.Property
import ICal.PropertyType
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
            (LocalTime (fromGregorian 1967 10 29) (TimeOfDay 2 0 0))
            (TimeZoneOffsetFrom (UTCOffset (-14400)))
            (TimeZoneOffsetTo (UTCOffset (-18000)))
        )
          { observanceRecurrenceDateTimes =
              S.singleton $
                RecurrenceDateTimes $
                  DateTimesUTC $
                    NES.singleton $
                      UTCTime (fromGregorian 1987 10 25) 21600
          }

  describe "Standard" $ do
    genValidSpec @Standard
    componentSpec @Standard

  describe "Daylight" $ do
    genValidSpec @Daylight
    componentSpec @Daylight

  describe "TimeZone" $ do
    genValidSpec @TimeZoneObservance
    genValidSpec @Standard
    genValidSpec @Daylight
    genValidSpec @Observance
    genValidSpec @TimeZone
    componentSpec @TimeZone

  componentScenarioDir @TimeZone [reldir|test_resources/timezone|]
