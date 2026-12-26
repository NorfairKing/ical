module ICal.Recurrence.RecurrenceRule.WeekDateSpec (spec) where

import Data.GenValidity.Time ()
import ICal.PropertyType.RecurrenceRule.Gen ()
import ICal.Recurrence.RecurrenceRule.WeekDate
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec =
  describe "toWeekDateWithStart" $ do
    it "gives a week number between 1 and the number of weeks in its year" $
      forAllValid $ \weekStart ->
        forAllValid $ \day ->
          let (year, week, _) = toWeekDateWithStart weekStart day
           in (week >= 1, week <= weeksInYear weekStart year) `shouldBe` (True, True)
    it "roundtrips with fromWeekDateWithStart" $
      forAllValid $ \weekStart ->
        forAllValid $ \day ->
          let (year, week, dayOfWeek) = toWeekDateWithStart weekStart day
           in fromWeekDateWithStart weekStart year week dayOfWeek `shouldBe` Just day
