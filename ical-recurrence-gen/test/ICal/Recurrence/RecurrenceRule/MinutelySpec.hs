{-# LANGUAGE OverloadedLists #-}

module ICal.Recurrence.RecurrenceRule.MinutelySpec (spec) where

import Data.Time (fromGregorian)
import ICal.PropertyType.RecurrenceRule
import ICal.Recurrence.RecurrenceRule.Minutely
import ICal.WholeTime
import Test.Syd

spec :: Spec
spec =
  describe "minutelyDateTimeRecurrence" $
    it "generates neither the start nor anything before it" $ do
      let day = fromGregorian 2020 01 01
      let start = WholeLocalTime day (WholeTimeOfDay 10 30 30)
      take 2 (minutelyDateTimeRecurrence day start (Interval 1) [] [] [] [] [] [] [BySecond 0, BySecond 30, BySecond 45] [])
        `shouldBe` [ WholeLocalTime day (WholeTimeOfDay 10 30 45),
                     WholeLocalTime day (WholeTimeOfDay 10 31 00)
                   ]
