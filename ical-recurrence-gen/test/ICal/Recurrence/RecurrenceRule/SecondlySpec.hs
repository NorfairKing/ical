{-# LANGUAGE OverloadedLists #-}

module ICal.Recurrence.RecurrenceRule.SecondlySpec (spec) where

import Data.Time (fromGregorian)
import ICal.PropertyType.RecurrenceRule
import ICal.Recurrence.RecurrenceRule.Secondly
import ICal.WholeTime
import Test.Syd

spec :: Spec
spec =
  describe "secondlyDateTimeRecurrence" $
    it "generates neither the start nor anything before it" $ do
      let day = fromGregorian 2020 01 01
      let start = WholeLocalTime day (WholeTimeOfDay 10 30 30)
      take 2 (secondlyDateTimeRecurrence day start (Interval 1) [] [] [] [] [] [] [] [])
        `shouldBe` [ WholeLocalTime day (WholeTimeOfDay 10 30 31),
                     WholeLocalTime day (WholeTimeOfDay 10 30 32)
                   ]
