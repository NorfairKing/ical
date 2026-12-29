{-# LANGUAGE OverloadedLists #-}

module ICal.Recurrence.RecurrenceRule.HourlySpec (spec) where

import Data.Time (fromGregorian)
import ICal.PropertyType.RecurrenceRule
import ICal.Recurrence.RecurrenceRule.Hourly
import ICal.WholeTime
import Test.Syd

spec :: Spec
spec =
  describe "hourlyDateTimeRecurrence" $
    it "generates neither the start nor anything before it" $ do
      let day = fromGregorian 2020 01 01
      let start = WholeLocalTime day (WholeTimeOfDay 10 30 00)
      take 2 (hourlyDateTimeRecurrence day start (Interval 1) [] [] [] [] [] [ByMinute 15, ByMinute 30, ByMinute 45] [] [])
        `shouldBe` [ WholeLocalTime day (WholeTimeOfDay 10 45 00),
                     WholeLocalTime day (WholeTimeOfDay 11 15 00)
                   ]
