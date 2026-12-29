{-# LANGUAGE OverloadedLists #-}

module ICal.Recurrence.RecurrenceRule.UtilSpec (spec) where

import Data.GenValidity.Time ()
import qualified Data.Time as Time
import ICal.PropertyType.RecurrenceRule
import ICal.Recurrence.RecurrenceRule.Util
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "monthIndices" $
    it "counts from either end of the month" $
      monthIndices (Time.fromGregorian 2020 02 10) `shouldBe` (10, -20)
  describe "byDayLimitInYear" $ do
    let lastSundayOf2020 = Time.fromGregorian 2020 12 27
    it "accepts a numbered week day counted from the start of the year" $
      byDayLimitInYear [ByDaySpecific 52 Time.Sunday] lastSundayOf2020 `shouldBe` True
    it "accepts a numbered week day counted from the end of the year" $
      byDayLimitInYear [ByDaySpecific (-1) Time.Sunday] lastSundayOf2020 `shouldBe` True
    it "rejects another number" $
      byDayLimitInYear [ByDaySpecific 51 Time.Sunday] lastSundayOf2020 `shouldBe` False
    it "rejects another week day" $
      byDayLimitInYear [ByDaySpecific 52 Time.Saturday] lastSundayOf2020 `shouldBe` False
  describe "byMonthDayExpandMonth" $ do
    it "counts from either end of the month" $
      byMonthDayExpandMonth 2021 MonthFebruary [ByMonthDay 1, ByMonthDay (-1)] `shouldBe` Just [1, 28]
    it "counts from the end of the month in a leap year" $
      byMonthDayExpandMonth 2020 MonthFebruary [ByMonthDay (-1)] `shouldBe` Just [29]
    it "counts from the end of a month with 31 days" $
      byMonthDayExpandMonth 2021 MonthMarch [ByMonthDay (-1)] `shouldBe` Just [31]
  describe "byMonthDayExpand" $ do
    it "counts from the end of the month" $
      byMonthDayExpand 2021 MonthFebruary 5 [ByMonthDay (-1)] `shouldBe` [28]
    it "counts from the end of the month in a leap year" $
      byMonthDayExpand 2020 MonthFebruary 5 [ByMonthDay (-1)] `shouldBe` [29]
  describe "byEveryWeekDayWeek" $
    it "ignores the numbers of the week days" $
      byEveryWeekDayWeek [ByDayEvery Time.Tuesday, ByDaySpecific 2 Time.Wednesday, ByDaySpecific 3 Time.Friday]
        `shouldBe` Just [Time.Tuesday, Time.Wednesday, Time.Friday]
  describe "daysOfMonth" $
    it "indexes every day of the month" $ do
      let days = daysOfMonth 2021 02
      take 2 days
        `shouldBe` [ (Time.fromGregorian 2021 02 01, 1, -4, Time.Monday),
                     (Time.fromGregorian 2021 02 02, 1, -4, Time.Tuesday)
                   ]
      length days `shouldBe` 28
  describe "specificWeekDayIndex" $
    it "counts the occurrences of the weekday in the month from either end" $
      forAllValid $ \d -> do
        let (y, m, _) = Time.toGregorian d
        let days = [Time.fromGregorian y m 1 .. Time.fromGregorian y m 31]
        let sameWeekDay = filter ((== Time.dayOfWeek d) . Time.dayOfWeek) days
        specificWeekDayIndex d
          `shouldBe` ( length (takeWhile (<= d) sameWeekDay),
                       negate (length (dropWhile (< d) sameWeekDay))
                     )
  describe "specificYearWeekDayIndex" $ do
    it "counts from the last day of a common year and of a leap year" $ do
      specificYearWeekDayIndex (Time.fromGregorian 2019 12 25) `shouldBe` (52, -1)
      specificYearWeekDayIndex (Time.fromGregorian 2019 12 24) `shouldBe` (52, -2)
      specificYearWeekDayIndex (Time.fromGregorian 2020 12 25) `shouldBe` (52, -1)
      specificYearWeekDayIndex (Time.fromGregorian 2020 12 24) `shouldBe` (52, -2)
    it "counts the occurrences of the weekday in the year from either end" $
      forAllValid $ \d -> do
        let (y, _, _) = Time.toGregorian d
        let days = [Time.fromGregorian y 1 1 .. Time.fromGregorian y 12 31]
        let sameWeekDay = filter ((== Time.dayOfWeek d) . Time.dayOfWeek) days
        specificYearWeekDayIndex d
          `shouldBe` ( length (takeWhile (<= d) sameWeekDay),
                       negate (length (dropWhile (< d) sameWeekDay))
                     )
