module ICal.Recurrence.RecurrenceRule.UtilSpec (spec) where

import Data.GenValidity.Time ()
import qualified Data.Time as Time
import ICal.Recurrence.RecurrenceRule.Util
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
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
  describe "specificYearWeekDayIndex" $
    it "counts the occurrences of the weekday in the year from either end" $
      forAllValid $ \d -> do
        let (y, _, _) = Time.toGregorian d
        let days = [Time.fromGregorian y 1 1 .. Time.fromGregorian y 12 31]
        let sameWeekDay = filter ((== Time.dayOfWeek d) . Time.dayOfWeek) days
        specificYearWeekDayIndex d
          `shouldBe` ( length (takeWhile (<= d) sameWeekDay),
                       negate (length (dropWhile (< d) sameWeekDay))
                     )
