{-# LANGUAGE OverloadedLists #-}
-- Otherwise GHC computes constants only once, and then a retry of a test that
-- measures the computation would measure nothing.
{-# OPTIONS_GHC -fno-full-laziness #-}

module ICal.Recurrence.RecurrenceRule.SecondlySpec (spec) where

import Control.Exception (evaluate)
import Data.Time (fromGregorian)
import ICal.PropertyType.RecurrenceRule
import ICal.Recurrence.RecurrenceRule.Secondly
import ICal.WholeTime
import System.Mem (getAllocationCounter)
import Test.Syd

spec :: Spec
spec =
  describe "secondlyDateTimeRecurrence" $ do
    it "generates neither the start nor anything before it" $ do
      let day = fromGregorian 2020 01 01
      let start = WholeLocalTime day (WholeTimeOfDay 10 30 30)
      take 2 (secondlyDateTimeRecurrence day start (Interval 1) [] [] [] [] [] [] [] [])
        `shouldBe` [ WholeLocalTime day (WholeTimeOfDay 10 30 31),
                     WholeLocalTime day (WholeTimeOfDay 10 30 32)
                   ]
    -- Every test that runs at the same time makes the others wait, so a time
    -- limit would depend on those and on the machine.
    -- What a thread allocates does not.
    it "skips a day without an instance instead of looking at every second" $ do
      let day = fromGregorian 2001 01 01
      let occurrences = secondlyDateTimeRecurrence day (WholeLocalTime day wholeMidnight) (Interval 1) [ByMonth MonthFebruary] [] [] [] [] [] [] []
      -- The counter counts down.
      counterBefore <- getAllocationCounter
      numberOfOccurrences <- evaluate (length occurrences)
      counterAfter <- getAllocationCounter
      numberOfOccurrences `shouldBe` 0
      let allocatedBytes = counterBefore - counterAfter
      allocatedBytes `shouldSatisfy` (< 4 * 1000 * 1000)
