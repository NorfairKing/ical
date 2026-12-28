module ICal.Recurrence.RecurrenceRule.WeekDateSpec (spec) where

import Data.GenValidity.Time ()
import qualified Data.Time as Time
import qualified Data.Time.Calendar.WeekDate as Time
import ICal.PropertyType.RecurrenceRule
import ICal.PropertyType.RecurrenceRule.Gen ()
import ICal.Recurrence.RecurrenceRule.WeekDate
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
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
    it "gives the ISO 8601 week date for the days around every new year when weeks start on Monday" $
      forAllValid $ \day -> do
        let (year, _, _) = Time.toGregorian day
        let days = [Time.fromGregorian year 12 25 .. Time.fromGregorian (year + 1) 1 8]
        let isoWeekDate d =
              let (y, w, dow) = Time.toWeekDate d
               in (y, fromIntegral w, toEnum dow)
        map (toWeekDateWithStart (WeekStart Time.Monday)) days `shouldBe` map isoWeekDate days
  describe "daysInYear" $
    it "is the number of days from the first to the last" $
      forAllValid $ \day -> do
        let (year, _, _) = Time.toGregorian day
        daysInYear year
          `shouldBe` length [Time.fromGregorian year 1 1 .. Time.fromGregorian year 12 31]
  describe "firstDayOfTheWSWeekThatContainsJan1st" $
    it "is the last week start that is not after January 1st" $
      forAllValid $ \weekStart ->
        forAllValid $ \day -> do
          let (year, _, _) = Time.toGregorian day
          let january1st = Time.fromGregorian year 1 1
          filter
            ((== unWeekStart weekStart) . Time.dayOfWeek)
            [Time.addDays (-6) january1st .. january1st]
            `shouldBe` [firstDayOfTheWSWeekThatContainsJan1st weekStart year]
  describe "integerToWordClamped" $ do
    it "is the identity on any word" $
      forAllValid $ \w ->
        integerToWordClamped (toInteger w) `shouldBe` w
    it "is the identity on zero" $
      integerToWordClamped 0 `shouldBe` 0
    it "gives the smallest word for a negative number" $
      integerToWordClamped (-1) `shouldBe` minBound
    it "gives the biggest word for a number that is too big" $
      integerToWordClamped (toInteger (maxBound :: Word) + 1) `shouldBe` maxBound
