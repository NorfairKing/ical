{-# LANGUAGE OverloadedLists #-}

module ICal.Recurrence.RecurrenceRule.UtilSpec (spec) where

import Data.GenValidity.Time ()
import qualified Data.Time as Time
import ICal.Number (integerToWordClamped)
import ICal.PropertyType.Gen ()
import ICal.PropertyType.RecurrenceRule
import ICal.PropertyType.RecurrenceRule.Gen ()
import ICal.Recurrence.RecurrenceRule.Util
import ICal.WholeTime
import ICal.WholeTime.Gen ()
import Test.QuickCheck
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
  describe "stepLocalTimesOnDays" $ do
    let naiveSteps :: (Time.Day -> Bool) -> Integer -> Time.Day -> WholeLocalTime -> Interval -> [WholeLocalTime]
        naiveSteps isOnDay step limit start (Interval interval) =
          filter (isOnDay . wholeLocalTimeDay) $
            takeWhile ((<= limit) . wholeLocalTimeDay) $
              map (\i -> addSecondsToLocalTime (i * toInteger interval * step) start) [0 ..]
    it "selects the same steps as looking at every step" $
      -- The second number keeps the number of steps in many days small.
      forAll (elements [(1, 44), (60, 1), (3600, 0)]) $ \(step, perDay) ->
        forAll (oneof [choose (-1, 3), choose (0, 800)]) $ \days ->
          forAll ((\factor -> Interval (integerToWordClamped (factor * max 1 (days * perDay)))) <$> choose (1, 50)) $ \interval ->
            forAllValid $ \start ->
              forAll (oneof [pure mempty, genValid]) $ \byMonths ->
                forAll (oneof [pure mempty, genValid]) $ \byYearDays ->
                  forAll (oneof [pure mempty, genValid]) $ \byMonthDays ->
                    forAll (oneof [pure mempty, genValid]) $ \byDays -> do
                      let limit = Time.addDays days (wholeLocalTimeDay start)
                      let isOnDay :: Time.Day -> Bool
                          isOnDay day =
                            byMonthLimit byMonths day
                              && byYearDayLimit byYearDays day
                              && byMonthDayLimit byMonthDays day
                              && byEveryWeekDayLimit byDays day
                      stepLocalTimesOnDays (byDayLimits byMonths byYearDays byMonthDays byDays) step limit start interval
                        `shouldBe` naiveSteps isOnDay step limit start interval
    it "steps from a second 60 at the end of the day into the next day" $ do
      let start = WholeLocalTime (Time.fromGregorian 2016 12 31) (WholeTimeOfDay 23 59 60)
      stepLocalTimesOnDays (const True) 43200 (Time.fromGregorian 2017 01 01) start (Interval 1)
        `shouldBe` [ WholeLocalTime (Time.fromGregorian 2017 01 01) (WholeTimeOfDay 0 0 0),
                     WholeLocalTime (Time.fromGregorian 2017 01 01) (WholeTimeOfDay 12 0 0)
                   ]
    it "continues at the next step of the interval after the days that it skips" $ do
      let start = WholeLocalTime (Time.fromGregorian 2021 01 31) (WholeTimeOfDay 20 0 0)
      stepLocalTimesOnDays (== Time.fromGregorian 2021 02 02) 3600 (Time.fromGregorian 2021 02 03) start (Interval 7)
        `shouldBe` [ WholeLocalTime (Time.fromGregorian 2021 02 02) (WholeTimeOfDay 0 0 0),
                     WholeLocalTime (Time.fromGregorian 2021 02 02) (WholeTimeOfDay 7 0 0),
                     WholeLocalTime (Time.fromGregorian 2021 02 02) (WholeTimeOfDay 14 0 0),
                     WholeLocalTime (Time.fromGregorian 2021 02 02) (WholeTimeOfDay 21 0 0)
                   ]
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
