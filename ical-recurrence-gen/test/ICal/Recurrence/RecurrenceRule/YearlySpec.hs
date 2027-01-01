{-# LANGUAGE OverloadedLists #-}

module ICal.Recurrence.RecurrenceRule.YearlySpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad
import Data.GenValidity.Time ()
import Data.Maybe
import qualified Data.Set as S
import Data.Time (DayOfWeek (..), addDays, fromGregorian)
import ICal.PropertyType.RecurrenceRule
import ICal.Recurrence (RecurrenceFixableError (..), runRWithoutZones)
import ICal.Recurrence.RecurrenceRule
import ICal.Recurrence.RecurrenceRule.WeekDate (toWeekDateWithStart)
import ICal.Recurrence.RecurrenceRule.Yearly
import ICal.Recurrence.TestUtils
import ICal.WholeTime
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let d = fromGregorian
  let l = WholeLocalTime
  let t = WholeTimeOfDay
  let yearlyDateTimeNextOccurrence lim start i ba bb bc bd be bf bg bh bi bj =
        listToMaybe $ yearlyDateTimeRecurrence lim start i ba bb bc bd be bf bg bh bi bj
  let yearlyDateNextOccurrence lim start i ba bb bc bd be bf bg =
        fmap wholeLocalTimeDay $ listToMaybe $ yearlyDateTimeRecurrence lim (WholeLocalTime start wholeMidnight) i ba bb bc bd be bf [] [] [] bg
  describe "recurRecurrenceRuleLocalTimes" $ do
    specify "ByDay selects every such day of the calendar year, whatever the week start" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- If an integer
      -- modifier is not present, it means all days of this type within the
      -- specified frequency.
      -- @
      --
      -- @
      -- The WKST rule part specifies the day on which the workweek starts.
      -- Valid values are MO, TU, WE, TH, FR, SA, and SU.  This is
      -- significant when a WEEKLY "RRULE" has an interval greater than 1,
      -- and a BYDAY rule part is specified.  This is also significant when
      -- in a YEARLY "RRULE" when a BYWEEKNO rule part is specified.
      -- @
      --
      -- The 31st of December 2001 is a Monday of 2001, but its week is the
      -- first one of 2002.
      forAllValid $ \weekStart ->
        let limit = d 2003 12 31
            rule =
              (makeRecurrenceRule FrequencyYearly)
                { recurrenceRuleInterval = Interval 2,
                  recurrenceRuleByDay = [ByDayEvery Monday],
                  recurrenceRuleBySetPos = [BySetPos 1, BySetPos (-1)],
                  recurrenceRuleWeekStart = weekStart
                }
            start = l (d 2001 01 01) wholeMidnight
         in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
              `shouldReturn` [ start,
                               l (d 2001 12 31) wholeMidnight,
                               l (d 2003 01 06) wholeMidnight,
                               l (d 2003 12 29) wholeMidnight
                             ]
    specify "ByMonthDay selects nothing in a month that does not have that day" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- Recurrence rules may generate recurrence instances with an invalid
      -- date (e.g., February 30) or nonexistent local time (e.g., 1:30 AM
      -- on a day where the local time is moved forward by an hour at 1:00
      -- AM).  Such recurrence instances MUST be ignored and MUST NOT be
      -- counted as part of the recurrence set.
      -- @
      --
      -- [Erratum 4271](https://www.rfc-editor.org/errata/eid4271)
      --
      -- @
      -- It should say:
      --
      -- Recurrence rules may generate recurrence instances with an invalid
      -- date (e.g., February 30). Such recurrence instances MUST be ignored
      -- and MUST NOT be counted as part of the recurrence set.
      --
      -- Recurrence rules may generate recurrence instances with a nonexistent
      -- local time ((e.g., 1:30 AM on a day where the local time is moved
      -- forward by an hour at 1:00 AM).  Such recurrence instances are
      -- handled as specified in Section 3.3.5.
      -- @
      let limit = d 2005 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthFebruary],
                recurrenceRuleByMonthDay = [ByMonthDay (-31)],
                recurrenceRuleByDay = [ByDayEvery Monday]
              }
          start = l (d 2001 02 05) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [start]
    specify "BySetPos selects within the whole year, not only within the part of the year after DTSTART" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYSETPOS rule part specifies a COMMA-separated list of values
      -- that corresponds to the nth occurrence within the set of
      -- recurrence instances specified by the rule.  BYSETPOS operates on
      -- a set of recurrence instances in one interval of the recurrence
      -- rule.  For example, in a WEEKLY rule, the interval would be one
      -- week A set of recurrence instances starts at the beginning of the
      -- interval defined by the FREQ rule part.
      -- @
      --
      -- The set starts at the beginning of the year, so for 2020 it is the
      -- 15th of January, April, July and October.  BYSETPOS=1 selects the
      -- 15th of January 2020, which is before DTSTART and so is not part of
      -- the recurrence set; the 15th of July must not take its place.
      --
      -- @
      -- the BYxxx rule parts
      -- are applied to the current set of evaluated occurrences in the
      -- following order: BYMONTH, BYWEEKNO, BYYEARDAY, BYMONTHDAY, BYDAY,
      -- BYHOUR, BYMINUTE, BYSECOND and BYSETPOS; then COUNT and UNTIL are
      -- evaluated.
      -- @
      let limit = d 2021 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthApril, ByMonth MonthJuly, ByMonth MonthOctober],
                recurrenceRuleBySetPos = [BySetPos 1]
              }
          start = l (d 2020 06 15) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2020 06 15) wholeMidnight,
                             l (d 2021 01 15) wholeMidnight
                           ]
    specify "ByMonth limits ByYearDay, no matter on which day of the month DTSTART is" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- If multiple BYxxx rule parts are specified, then after evaluating
      -- the specified FREQ and INTERVAL rule parts, the BYxxx rule parts
      -- are applied to the current set of evaluated occurrences in the
      -- following order: BYMONTH, BYWEEKNO, BYYEARDAY, BYMONTHDAY, BYDAY,
      -- BYHOUR, BYMINUTE, BYSECOND and BYSETPOS; then COUNT and UNTIL are
      -- evaluated.
      -- @
      let limit = d 2022 12 31
          start = l (d 2020 01 15) wholeMidnight
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary],
                recurrenceRuleByYearDay = [ByYearDay 1, ByYearDay 100]
              }
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                             l (d 2021 01 01) wholeMidnight,
                             l (d 2022 01 01) wholeMidnight
                           ]
    specify "BySetPos selects within the whole year, no matter where the limit lies" $ do
      -- The other way the limit leaks into filterSetPos in this function.
      -- The set BYSETPOS numbers "starts at the beginning of the interval
      -- defined by the FREQ rule part", so it is the whole year regardless of
      -- where our limit falls.  The July instance of 2022 lies beyond the
      -- limit, so 2022 contributes nothing at all, and its January instance
      -- must not take that place.
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthJuly],
                recurrenceRuleBySetPos = [BySetPos (-1)]
              }
      let start = l (d 2020 01 15) wholeMidnight
      shouldRecur (recurRecurrenceRuleLocalTimes (d 2022 12 31) start rule)
        `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                         l (d 2020 07 15) wholeMidnight,
                         l (d 2021 07 15) wholeMidnight,
                         l (d 2022 07 15) wholeMidnight
                       ]
      shouldRecur (recurRecurrenceRuleLocalTimes (d 2022 07 01) start rule)
        `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                         l (d 2020 07 15) wholeMidnight,
                         l (d 2021 07 15) wholeMidnight
                       ]
    specify "ByWeekNo 53 does not occur in a year that has only 52 weeks" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYWEEKNO rule part specifies a COMMA-separated list of
      -- ordinals specifying weeks of the year.  Valid values are 1 to 53
      -- or -53 to -1.  This corresponds to weeks according to week
      -- numbering as defined in [ISO.8601.2004].  A week is defined as a
      -- seven day period, starting on the day of the week defined to be
      -- the week start (see WKST).  Week number one of the calendar year
      -- is the first week that contains at least four (4) days in that
      -- calendar year.
      -- @
      --
      -- @
      --    Note: Assuming a Monday week start, week 53 can only occur when
      --    Thursday is January 1 or if it is a leap year and Wednesday is
      --    January 1.
      -- @
      --
      -- So 53 is a valid value that simply does not exist in every year, and
      -- a year that does not have it contributes nothing, the way a February
      -- without a 30th does.  2019, 2021 and 2022 have 52 weeks; 2020 has 53.
      let limit = d 2021 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByWeekNo = [ByWeekNo 53],
                recurrenceRuleByDay = [ByDayEvery Monday]
              }
          start = l (d 2019 01 07) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2019 01 07) wholeMidnight,
                             l (d 2020 12 28) wholeMidnight
                           ]
    specify "BySetPos selects within the whole year, not only within the part of the year after DTSTART" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYSETPOS rule part specifies a COMMA-separated list of values
      -- that corresponds to the nth occurrence within the set of
      -- recurrence instances specified by the rule.  BYSETPOS operates on
      -- a set of recurrence instances in one interval of the recurrence
      -- rule.  For example, in a WEEKLY rule, the interval would be one
      -- week A set of recurrence instances starts at the beginning of the
      -- interval defined by the FREQ rule part.
      -- @
      --
      -- The set starts at the beginning of the year, so for 2020 it is the
      -- 15th of January, April, July and October.  BYSETPOS=1 selects the
      -- 15th of January 2020, which is before DTSTART and so is not part of
      -- the recurrence set; the 15th of July must not take its place.
      --
      -- @
      -- the BYxxx rule parts
      -- are applied to the current set of evaluated occurrences in the
      -- following order: BYMONTH, BYWEEKNO, BYYEARDAY, BYMONTHDAY, BYDAY,
      -- BYHOUR, BYMINUTE, BYSECOND and BYSETPOS; then COUNT and UNTIL are
      -- evaluated.
      -- @
      let limit = d 2021 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthApril, ByMonth MonthJuly, ByMonth MonthOctober],
                recurrenceRuleBySetPos = [BySetPos 1]
              }
          start = l (d 2020 06 15) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2020 06 15) wholeMidnight,
                             l (d 2021 01 15) wholeMidnight
                           ]
    specify "BySetPos selects within the whole year, no matter where the limit lies" $ do
      -- The other way the limit leaks into filterSetPos in this function.
      -- The set BYSETPOS numbers "starts at the beginning of the interval
      -- defined by the FREQ rule part", so it is the whole year regardless of
      -- where our limit falls.  The July instance of 2022 lies beyond the
      -- limit, so 2022 contributes nothing at all, and its January instance
      -- must not take that place.
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthJuly],
                recurrenceRuleBySetPos = [BySetPos (-1)]
              }
      let start = l (d 2020 01 15) wholeMidnight
      shouldRecur (recurRecurrenceRuleLocalTimes (d 2022 12 31) start rule)
        `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                         l (d 2020 07 15) wholeMidnight,
                         l (d 2021 07 15) wholeMidnight,
                         l (d 2022 07 15) wholeMidnight
                       ]
      shouldRecur (recurRecurrenceRuleLocalTimes (d 2022 07 01) start rule)
        `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                         l (d 2020 07 15) wholeMidnight,
                         l (d 2021 07 15) wholeMidnight
                       ]
    specify "Count takes the chronologically first instances when a week does not start on a Monday" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The COUNT rule part defines the number of occurrences at which to
      -- range-bound the recurrence.  The "DTSTART" property value always
      -- counts as the first occurrence.
      -- @
      --
      -- @
      -- A week is defined as a
      -- seven day period, starting on the day of the week defined to be
      -- the week start (see WKST).
      -- @
      --
      -- With a week start of Sunday, week 1 of 2021 therefore starts on
      -- Sunday the 3rd of January and week 1 of 2022 on Sunday the 2nd.
      -- Counting three occurrences from DTSTART gives the Monday after it
      -- and then the Sunday of week 1 of 2022.
      let limit = d 2023 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 3,
                recurrenceRuleByWeekNo = [ByWeekNo 1],
                recurrenceRuleByDay = [ByDayEvery Monday, ByDayEvery Sunday],
                recurrenceRuleWeekStart = WeekStart Sunday
              }
          start = l (d 2021 01 03) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2021 01 03) wholeMidnight,
                             l (d 2021 01 04) wholeMidnight,
                             l (d 2022 01 02) wholeMidnight
                           ]
    specify "Until does not stop early when a week does not start on a Monday" $
      -- The same out-of-order emission as the case above, but reached through
      -- Until rather than Count, where it is worse: recurUntil returns the
      -- empty set at the first element past the Until, so one day out of order
      -- truncates every day after it.  The Sunday of week 1 of 2022 is lost
      -- even though it falls before the Monday that stops the walk.
      let limit = d 2025 01 01
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeFloating $ l (d 2022 01 02) wholeMidnight,
                recurrenceRuleByWeekNo = [ByWeekNo 1],
                recurrenceRuleByDay = [ByDayEvery Monday, ByDayEvery Sunday],
                recurrenceRuleWeekStart = WeekStart Sunday
              }
          start = l (d 2021 01 03) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2021 01 03) wholeMidnight,
                             l (d 2021 01 04) wholeMidnight,
                             l (d 2022 01 02) wholeMidnight
                           ]
    specify "Count takes the chronologically first instances when a ByMonthDay is negative" $
      -- A second way the occurrences come out of order, which the same sort
      -- also settles.  Without a test for it, replacing that sort with
      -- ordering at the source would silently bring this back.
      --
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYMONTHDAY rule part specifies a COMMA-separated list of days
      -- of the month.  Valid values are 1 to 31 or -31 to -1.  For
      -- example, -10 represents the tenth to the last day of the month.
      -- @
      --
      -- byMonthDayExpand resolves -1 to the 31st but keeps the order of the
      -- values before they were resolved, so the 31st comes out before the
      -- 15th.
      let limit = d 2023 01 01
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 3,
                recurrenceRuleByMonth = [ByMonth MonthJanuary],
                recurrenceRuleByMonthDay = [ByMonthDay (-1), ByMonthDay 15]
              }
          start = l (d 2020 01 15) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                             l (d 2020 01 31) wholeMidnight,
                             l (d 2021 01 15) wholeMidnight
                           ]
    specify "BySetPos selects within the whole year, not only within the part of the year after DTSTART" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYSETPOS rule part specifies a COMMA-separated list of values
      -- that corresponds to the nth occurrence within the set of
      -- recurrence instances specified by the rule.  BYSETPOS operates on
      -- a set of recurrence instances in one interval of the recurrence
      -- rule.  For example, in a WEEKLY rule, the interval would be one
      -- week A set of recurrence instances starts at the beginning of the
      -- interval defined by the FREQ rule part.
      -- @
      --
      -- The set starts at the beginning of the year, so for 2020 it is the
      -- 15th of January, April, July and October.  BYSETPOS=1 selects the
      -- 15th of January 2020, which is before DTSTART and so is not part of
      -- the recurrence set; the 15th of July must not take its place.
      --
      -- @
      -- the BYxxx rule parts
      -- are applied to the current set of evaluated occurrences in the
      -- following order: BYMONTH, BYWEEKNO, BYYEARDAY, BYMONTHDAY, BYDAY,
      -- BYHOUR, BYMINUTE, BYSECOND and BYSETPOS; then COUNT and UNTIL are
      -- evaluated.
      -- @
      let limit = d 2021 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthApril, ByMonth MonthJuly, ByMonth MonthOctober],
                recurrenceRuleBySetPos = [BySetPos 1]
              }
          start = l (d 2020 06 15) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2020 06 15) wholeMidnight,
                             l (d 2021 01 15) wholeMidnight
                           ]
    specify "BySetPos selects within the whole year, no matter where the limit lies" $ do
      -- The other way the limit leaks into filterSetPos in this function.
      -- The set BYSETPOS numbers "starts at the beginning of the interval
      -- defined by the FREQ rule part", so it is the whole year regardless of
      -- where our limit falls.  The July instance of 2022 lies beyond the
      -- limit, so 2022 contributes nothing at all, and its January instance
      -- must not take that place.
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthJuly],
                recurrenceRuleBySetPos = [BySetPos (-1)]
              }
      let start = l (d 2020 01 15) wholeMidnight
      shouldRecur (recurRecurrenceRuleLocalTimes (d 2022 12 31) start rule)
        `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                         l (d 2020 07 15) wholeMidnight,
                         l (d 2021 07 15) wholeMidnight,
                         l (d 2022 07 15) wholeMidnight
                       ]
      shouldRecur (recurRecurrenceRuleLocalTimes (d 2022 07 01) start rule)
        `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                         l (d 2020 07 15) wholeMidnight,
                         l (d 2021 07 15) wholeMidnight
                       ]
    specify "ByWeekNo 53 does not occur in a year that has only 52 weeks" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYWEEKNO rule part specifies a COMMA-separated list of
      -- ordinals specifying weeks of the year.  Valid values are 1 to 53
      -- or -53 to -1.  This corresponds to weeks according to week
      -- numbering as defined in [ISO.8601.2004].  A week is defined as a
      -- seven day period, starting on the day of the week defined to be
      -- the week start (see WKST).  Week number one of the calendar year
      -- is the first week that contains at least four (4) days in that
      -- calendar year.
      -- @
      --
      -- @
      --    Note: Assuming a Monday week start, week 53 can only occur when
      --    Thursday is January 1 or if it is a leap year and Wednesday is
      --    January 1.
      -- @
      --
      -- So 53 is a valid value that simply does not exist in every year, and
      -- a year that does not have it contributes nothing, the way a February
      -- without a 30th does.  2019, 2021 and 2022 have 52 weeks; 2020 has 53.
      let limit = d 2021 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByWeekNo = [ByWeekNo 53],
                recurrenceRuleByDay = [ByDayEvery Monday]
              }
          start = l (d 2019 01 07) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2019 01 07) wholeMidnight,
                             l (d 2020 12 28) wholeMidnight
                           ]
    specify "BySetPos selects within the whole year, not only within the part of the year after DTSTART" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYSETPOS rule part specifies a COMMA-separated list of values
      -- that corresponds to the nth occurrence within the set of
      -- recurrence instances specified by the rule.  BYSETPOS operates on
      -- a set of recurrence instances in one interval of the recurrence
      -- rule.  For example, in a WEEKLY rule, the interval would be one
      -- week A set of recurrence instances starts at the beginning of the
      -- interval defined by the FREQ rule part.
      -- @
      --
      -- The set starts at the beginning of the year, so for 2020 it is the
      -- 15th of January, April, July and October.  BYSETPOS=1 selects the
      -- 15th of January 2020, which is before DTSTART and so is not part of
      -- the recurrence set; the 15th of July must not take its place.
      --
      -- @
      -- the BYxxx rule parts
      -- are applied to the current set of evaluated occurrences in the
      -- following order: BYMONTH, BYWEEKNO, BYYEARDAY, BYMONTHDAY, BYDAY,
      -- BYHOUR, BYMINUTE, BYSECOND and BYSETPOS; then COUNT and UNTIL are
      -- evaluated.
      -- @
      let limit = d 2021 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthApril, ByMonth MonthJuly, ByMonth MonthOctober],
                recurrenceRuleBySetPos = [BySetPos 1]
              }
          start = l (d 2020 06 15) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ l (d 2020 06 15) wholeMidnight,
                             l (d 2021 01 15) wholeMidnight
                           ]
    specify "BySetPos selects within the whole year, no matter where the limit lies" $ do
      -- The other way the limit leaks into filterSetPos in this function.
      -- The set BYSETPOS numbers "starts at the beginning of the interval
      -- defined by the FREQ rule part", so it is the whole year regardless of
      -- where our limit falls.  The July instance of 2022 lies beyond the
      -- limit, so 2022 contributes nothing at all, and its January instance
      -- must not take that place.
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthJuly],
                recurrenceRuleBySetPos = [BySetPos (-1)]
              }
      let start = l (d 2020 01 15) wholeMidnight
      shouldRecur (recurRecurrenceRuleLocalTimes (d 2022 12 31) start rule)
        `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                         l (d 2020 07 15) wholeMidnight,
                         l (d 2021 07 15) wholeMidnight,
                         l (d 2022 07 15) wholeMidnight
                       ]
      shouldRecur (recurRecurrenceRuleLocalTimes (d 2022 07 01) start rule)
        `shouldReturn` [ l (d 2020 01 15) wholeMidnight,
                         l (d 2020 07 15) wholeMidnight,
                         l (d 2021 07 15) wholeMidnight
                       ]
    specify "ByWeekNo selects in the week that the limit is in, also when that is the first week of the next year" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- Week number one of the calendar year
      -- is the first week that contains at least four (4) days in that
      -- calendar year.
      -- @
      --
      -- The 30th of December 2024 is in week 1 of 2025.
      let limit = d 2024 12 31
          rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByWeekNo = [ByWeekNo 1],
                recurrenceRuleByDay = [ByDayEvery Monday]
              }
          start = l (d 2024 01 01) wholeMidnight
       in shouldRecur (recurRecurrenceRuleLocalTimes limit start rule)
            `shouldReturn` [ start,
                             l (d 2024 12 30) wholeMidnight
                           ]
    specify "ByWeekNo counts the interval from the year that the week of DTSTART belongs to, which depends on the week start" $ do
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The WKST rule part specifies the day on which the workweek starts.
      -- Valid values are MO, TU, WE, TH, FR, SA, and SU.  This is
      -- significant when a WEEKLY "RRULE" has an interval greater than 1,
      -- and a BYDAY rule part is specified.  This is also significant when
      -- in a YEARLY "RRULE" when a BYWEEKNO rule part is specified.
      -- @
      --
      -- The 1st of January 2015 is a Thursday.
      -- It is in week 1 of 2015 when weeks start on Monday, but in week 53 of
      -- 2014 when they start on Sunday.
      let limit = d 2018 12 31
      let start = l (d 2015 01 01) wholeMidnight
      let rule weekStart =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleByWeekNo = [ByWeekNo 1, ByWeekNo 53],
                recurrenceRuleByDay = [ByDayEvery Thursday],
                recurrenceRuleWeekStart = WeekStart weekStart
              }
      shouldRecur (recurRecurrenceRuleLocalTimes limit start (rule Monday))
        `shouldReturn` [ start,
                         l (d 2015 12 31) wholeMidnight,
                         l (d 2017 01 05) wholeMidnight
                       ]
      shouldRecur (recurRecurrenceRuleLocalTimes limit start (rule Sunday))
        `shouldReturn` [ start,
                         l (d 2016 01 07) wholeMidnight,
                         l (d 2018 01 04) wholeMidnight
                       ]
    specify "ByWeekNo selects exactly the days of such weeks, in the years that the interval selects" $
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- This corresponds to weeks according to week
      -- numbering as defined in [ISO.8601.2004].
      -- @
      --
      -- Only the days around New Year can be in a week of another year, so an
      -- arbitrary day would hardly ever be interesting.
      forAllValid $ \weekStart ->
        forAll (elements [1, 2, 52, 53]) $ \weekNo ->
          forAll (choose (1, 4)) $ \interval ->
            forAll (addDays <$> choose (-7, 7) <*> (d <$> choose (2000, 2030) <*> pure 1 <*> pure 1)) $ \startDay ->
              forAll (addDays <$> choose (-7, 7) <*> (d <$> choose (2031, 2040) <*> pure 1 <*> pure 1)) $ \limit ->
                let rule =
                      (makeRecurrenceRule FrequencyYearly)
                        { recurrenceRuleInterval = Interval interval,
                          recurrenceRuleByWeekNo = [ByWeekNo weekNo],
                          recurrenceRuleByDay = S.fromList (map ByDayEvery [Monday .. Sunday]),
                          recurrenceRuleWeekStart = weekStart
                        }
                    (startYear, _, _) = toWeekDateWithStart weekStart startDay
                    isSelected day =
                      let (year, week, _) = toWeekDateWithStart weekStart day
                       in toInteger week == toInteger weekNo
                            && S.member year (S.fromList [startYear, startYear + toInteger interval .. year])
                 in shouldRecur (recurRecurrenceRuleLocalTimes limit (l startDay wholeMidnight) rule)
                      `shouldReturn` S.fromList
                        [ l day wholeMidnight
                        | day <- [startDay .. limit],
                          day == startDay || isSelected day
                        ]
    specify "ByWeekNo with a numeric ByDay does not expand to every day of the week" $ do
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- Furthermore, the BYDAY rule part MUST NOT be specified with a numeric value
      -- with the FREQ rule part set to YEARLY when the BYWEEKNO rule part
      -- is specified.
      -- @
      --
      -- So this rule does not conform, and the number is ignored.
      let limit = d 2020 12 31
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByWeekNo = [ByWeekNo 20],
                recurrenceRuleByDay = [ByDaySpecific 2 Monday]
              }
      let start = l (d 2020 01 01) wholeMidnight
      shouldConformLenient (runRWithoutZones (recurRecurrenceRuleLocalTimes limit start rule))
        `shouldReturn` [start, l (d 2020 05 11) wholeMidnight]
    specify "ByWeekNo counts a ByYearDay in the year of the day, also when its week belongs to another year" $ do
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYYEARDAY rule part specifies a COMMA-separated list of days
      -- of the year.  Valid values are 1 to 366 or -366 to -1.  For
      -- example, -1 represents the last day of the year (December 31st)
      -- and -306 represents the 306th to the last day of the year (March
      -- 1st).
      -- @
      --
      -- The first and last four days of a year are always in its first week or
      -- in the last week of a year, so selecting those weeks must not make a
      -- difference.
      -- The start and the limit are far from New Year, so that it does not
      -- matter which year their weeks belong to.
      let limit = d 2030 06 01
      let start = l (d 2015 06 01) wholeMidnight
      let yearDays :: [Int]
          yearDays = [1, 2, 3, 4, 363, 364, 365, 366, -366, -365, -364, -363, -4, -3, -2, -1]
      forM_ ([Monday .. Sunday] :: [DayOfWeek]) $ \weekStart ->
        forM_ yearDays $ \yearDay -> do
          let ruleWithoutWeeks =
                (makeRecurrenceRule FrequencyYearly)
                  { recurrenceRuleByYearDay = [ByYearDay yearDay],
                    recurrenceRuleWeekStart = WeekStart weekStart
                  }
          let ruleWithWeeks = ruleWithoutWeeks {recurrenceRuleByWeekNo = [ByWeekNo 1, ByWeekNo 52, ByWeekNo 53]}
          expected <- shouldRecur (recurRecurrenceRuleLocalTimes limit start ruleWithoutWeeks)
          shouldRecur (recurRecurrenceRuleLocalTimes limit start ruleWithWeeks)
            `shouldReturn` expected
    specify "ByWeekNo ignores the number of each numeric ByDay, with a fixable error" $ do
      let limit = d 2020 12 31
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByWeekNo = [ByWeekNo 20],
                recurrenceRuleByDay = [ByDayEvery Tuesday, ByDaySpecific 2 Wednesday, ByDaySpecific 3 Friday]
              }
      let start = l (d 2020 01 01) wholeMidnight
      runConformLenient (runRWithoutZones (recurRecurrenceRuleLocalTimes limit start rule))
        `shouldBe` Right
          ( [start, l (d 2020 05 12) wholeMidnight, l (d 2020 05 13) wholeMidnight, l (d 2020 05 15) wholeMidnight],
            Notes
              { notesFixableErrors =
                  [ RecurrenceFixableErrorByDayNumeric (ByDaySpecific 2 Wednesday),
                    RecurrenceFixableErrorByDayNumeric (ByDaySpecific 3 Friday)
                  ],
                notesWarnings = []
              }
          )
  describe "yearlyDateTimeRecurrence" $ do
    --  An unimportant limit because we don't specify any rules that have no occurrences
    let limit = d 2030 01 01
    describe "No ByX's" $ do
      specify "Every year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 08 08) tod) (Interval 1) [] (WeekStart Monday) [] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2021 08 08) tod)
      specify "Every other year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 08 08) tod) (Interval 2) [] (WeekStart Monday) [] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2022 08 08) tod)
    describe "ByMonth" $ do
      specify "Every year in Sept" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 09 30) tod) (Interval 1) [ByMonth MonthSeptember] (WeekStart Monday) [] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2020 09 30) tod)
      specify "Every other year in Sept" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 10 30) tod) (Interval 2) [ByMonth MonthOctober] (WeekStart Monday) [] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2021 10 30) tod)
      specify "Every five years in Sept" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2015 11 30) tod) (Interval 5) [ByMonth MonthNovember] (WeekStart Monday) [] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2020 11 30) tod)
      specify "Every year in Sept and Nov" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 09 30) tod) (Interval 1) [ByMonth MonthSeptember, ByMonth MonthNovember] (WeekStart Monday) [] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2019 11 30) tod)
    describe "ByWeekNo" $ do
      specify "The day of the week of the start in every last week of the year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 12 31) tod) (Interval 1) [] (WeekStart Monday) [ByWeekNo (-1)] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2020 12 29) tod)
      specify "The day of the week of the start in every sixth week, in february" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2025 02 09) tod) (Interval 1) [ByMonth MonthFebruary] (WeekStart Monday) [ByWeekNo 6] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2026 02 08) tod)
    describe "ByYearDay" $ do
      specify "Every first and last day of the year, at the end" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 12 31) tod) (Interval 1) [] (WeekStart Monday) [] [ByYearDay 1, ByYearDay (-1)] [] [] [] [] [] []
            `shouldBe` Just (l (d 2020 01 01) tod)
      specify "Every first and last day of the year, at the start" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 01 01) tod) (Interval 1) [] (WeekStart Monday) [] [ByYearDay 1, ByYearDay (-1)] [] [] [] [] [] []
            `shouldBe` Just (l (d 2019 12 31) tod)
      specify "Every ByMonth February" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 02 05) tod) (Interval 1) [ByMonth MonthFebruary] (WeekStart Monday) [] [] [] [] [] [] [] []
            `shouldBe` Just (l (d 2020 02 05) tod)
      specify "Every first day of the year, as long as it's also in the first week of the year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2026 01 01) tod) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1] [ByYearDay 1] [] [] [] [] [] []
            `shouldBe` Just (l (d 2029 01 01) tod)
      specify "Every 1st of march, except on leap years" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 03 01) tod) (Interval 1) [ByMonth MonthMarch] (WeekStart Monday) [] [ByYearDay 60] [] [] [] [] [] []
            `shouldBe` Just (l (d 2021 03 01) tod)
    describe "ByMonthDay" $ do
      specify "Every 29th day of the month of the start" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 01 29) tod) (Interval 1) [] (WeekStart Monday) [] [] [ByMonthDay 29] [] [] [] [] []
            `shouldBe` Just (l (d 2020 01 29) tod)
      specify "Every 15th and 20th day of the month of the start" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 01 20) tod) (Interval 1) [] (WeekStart Monday) [] [] [ByMonthDay 15, ByMonthDay 20] [] [] [] [] []
            `shouldBe` Just (l (d 2021 01 15) tod)
      specify "Every 15th and 20th day of every ByMonth February and ByMonth March" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 03 20) tod) (Interval 1) [ByMonth MonthFebruary, ByMonth MonthMarch] (WeekStart Monday) [] [] [ByMonthDay 15, ByMonthDay 20] [] [] [] [] []
            `shouldBe` Just (l (d 2021 02 15) tod)
      specify "Every 29th day of the month that is also the 60th day of the year (29 feb)" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 02 29) tod) (Interval 1) [] (WeekStart Monday) [] [ByYearDay 60] [ByMonthDay 29] [] [] [] [] []
            `shouldBe` Just (l (d 2024 02 29) tod)
      specify "Every 30th or 31st day of the month that is also the first week of the year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2018 12 31) tod) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1] [] [ByMonthDay 30, ByMonthDay 31] [] [] [] [] []
            `shouldBe` Just (l (d 2019 12 30) tod)
    describe "ByDay" $ do
      specify "Every monday and wednesday" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 08 12) tod) (Interval 1) [] (WeekStart Monday) [] [] [] [ByDayEvery Monday, ByDayEvery Wednesday] [] [] [] []
            `shouldBe` Just (l (d 2020 08 17) tod)
      specify "Every first monday of the year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 01 06) tod) (Interval 1) [] (WeekStart Monday) [] [] [] [ByDaySpecific 1 Monday] [] [] [] []
            `shouldBe` Just (l (d 2021 01 04) tod)
      specify "Every monday in the first and second weeks of the year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 01 06) tod) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1, ByWeekNo 2] [] [] [ByDayEvery Monday] [] [] [] []
            `shouldBe` Just (l (d 2021 01 04) tod)
      specify "Every saturday in june" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 06 13) tod) (Interval 1) [ByMonth MonthJune] (WeekStart Monday) [] [] [] [ByDayEvery Saturday] [] [] [] []
            `shouldBe` Just (l (d 2020 06 20) tod)
      specify "Every fourth saturday in june" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 06 22) tod) (Interval 1) [ByMonth MonthJune] (WeekStart Monday) [] [] [] [ByDaySpecific 4 Saturday] [] [] [] []
            `shouldBe` Just (l (d 2020 06 27) tod)
      specify "Every last saturday in june" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 06 13) tod) (Interval 1) [ByMonth MonthJune] (WeekStart Monday) [] [] [] [ByDaySpecific (-1) Saturday] [] [] [] []
            `shouldBe` Just (l (d 2020 06 27) tod)
      specify "Every first day of the month of the start that is a monday" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2021 03 01) tod) (Interval 1) [] (WeekStart Monday) [] [] [ByMonthDay 1] [ByDayEvery Monday] [] [] [] []
            `shouldBe` Just (l (d 2027 03 01) tod)
      specify "Every tuesday, on a year day divisible by 100" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2020 10 26) tod) (Interval 1) [] (WeekStart Monday) [] [ByYearDay 100, ByYearDay 200, ByYearDay 300] [] [ByDayEvery Tuesday] [] [] [] []
            `shouldBe` Just (l (d 2022 07 19) tod)
      specify "Every Monday and Tuesday in the first week of every year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (l (d 2019 12 31) tod) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1] [] [] [ByDayEvery Monday, ByDayEvery Tuesday] [] [] [] []
            `shouldBe` Just (l (d 2021 01 04) tod)
    describe "ByHour" $ do
      specify "16h every other year" $
        yearlyDateTimeNextOccurrence limit (WholeLocalTime (d 2020 08 06) (t 16 00 00)) (Interval 2) [] (WeekStart Monday) [] [] [] [] [ByHour 16] [] [] []
          `shouldBe` Just (WholeLocalTime (d 2022 08 06) (t 16 00 00))
    describe "ByMinute" $ do
      specify "16h20 every third year" $
        yearlyDateTimeNextOccurrence limit (WholeLocalTime (d 2020 08 06) (t 16 20 00)) (Interval 3) [] (WeekStart Monday) [] [] [] [] [ByHour 16] [ByMinute 20] [] []
          `shouldBe` Just (WholeLocalTime (d 2023 08 06) (t 16 20 00))
    describe "BySecond" $ do
      specify "16h20m30s every fourth year" $
        yearlyDateTimeNextOccurrence limit (WholeLocalTime (d 2020 08 06) (t 16 20 30)) (Interval 4) [] (WeekStart Monday) [] [] [] [] [ByHour 16] [ByMinute 20] [BySecond 30] []
          `shouldBe` Just (WholeLocalTime (d 2024 08 06) (t 16 20 30))
      specify "every 15th and 20th second" $
        yearlyDateTimeNextOccurrence limit (WholeLocalTime (d 2020 08 06) (t 15 00 15)) (Interval 1) [] (WeekStart Monday) [] [] [] [] [] [] [BySecond 15, BySecond 20] []
          `shouldBe` Just (WholeLocalTime (d 2020 08 06) (t 15 00 20))
    describe "BySetPos" $ do
      specify "The last weekday of the year" $
        forAllValid $ \tod ->
          yearlyDateTimeNextOccurrence limit (WholeLocalTime (d 2022 10 05) tod) (Interval 1) [] (WeekStart Monday) [] [] [] [ByDayEvery Monday, ByDayEvery Tuesday, ByDayEvery Wednesday, ByDayEvery Thursday, ByDayEvery Friday] [] [] [] [BySetPos (-1)]
            `shouldBe` Just (WholeLocalTime (d 2022 12 30) tod)
  describe "yearlyDateNextOccurrence limit" $ do
    --  An unimportant limit because we don't specify any rules that have no occurrences
    let limit = d 2030 01 01
    describe "No ByX's" $ do
      specify "Every year" $
        yearlyDateNextOccurrence limit (d 2020 08 08) (Interval 1) [] (WeekStart Monday) [] [] [] [] []
          `shouldBe` Just (d 2021 08 08)
      specify "Every other year" $
        yearlyDateNextOccurrence limit (d 2020 08 08) (Interval 2) [] (WeekStart Monday) [] [] [] [] []
          `shouldBe` Just (d 2022 08 08)
    describe "ByMonth" $ do
      specify "Every year in Sept" $
        yearlyDateNextOccurrence limit (d 2019 09 30) (Interval 1) [ByMonth MonthSeptember] (WeekStart Monday) [] [] [] [] []
          `shouldBe` Just (d 2020 09 30)
      specify "Every other year in Sept" $
        yearlyDateNextOccurrence limit (d 2019 09 30) (Interval 2) [ByMonth MonthSeptember] (WeekStart Monday) [] [] [] [] []
          `shouldBe` Just (d 2021 09 30)
      specify "Every five years in Sept" $
        yearlyDateNextOccurrence limit (d 2015 09 30) (Interval 5) [ByMonth MonthSeptember] (WeekStart Monday) [] [] [] [] []
          `shouldBe` Just (d 2020 09 30)
      specify "Every year in Sept and Nov" $
        yearlyDateNextOccurrence limit (d 2019 09 30) (Interval 1) [ByMonth MonthSeptember, ByMonth MonthNovember] (WeekStart Monday) [] [] [] [] []
          `shouldBe` Just (d 2019 11 30)
    describe "ByWeekNo" $ do
      specify "Every 53rd week from the end, which a year of 52 weeks does not have" $
        yearlyDateNextOccurrence limit (d 2001 01 01) (Interval 1) [] (WeekStart Monday) [ByWeekNo (-53)] [] [] [ByDayEvery Monday] []
          `shouldBe` Just (d 2003 12 29)
      specify "The day of the week of the start in every last week of the year" $
        yearlyDateNextOccurrence limit (d 2019 12 31) (Interval 1) [] (WeekStart Monday) [ByWeekNo (-1)] [] [] [] []
          `shouldBe` Just (d 2020 12 29)
      specify "The day of the week of the start in every sixth week, in february" $
        yearlyDateNextOccurrence limit (d 2025 02 09) (Interval 1) [ByMonth MonthFebruary] (WeekStart Monday) [ByWeekNo 6] [] [] [] []
          `shouldBe` Just (d 2026 02 08)
      specify "The day of the week of the start in every first week of the year" $
        yearlyDateNextOccurrence limit (d 2019 12 31) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1] [] [] [] []
          `shouldBe` Just (d 2021 01 05)
    describe "ByYearDay" $ do
      specify "Every first and last day of the year, at the end" $
        yearlyDateNextOccurrence limit (d 2019 12 31) (Interval 1) [] (WeekStart Monday) [] [ByYearDay 1, ByYearDay (-1)] [] [] []
          `shouldBe` Just (d 2020 01 01)
      specify "Every first and last day of the year, at the start" $
        yearlyDateNextOccurrence limit (d 2019 01 01) (Interval 1) [] (WeekStart Monday) [] [ByYearDay 1, ByYearDay (-1)] [] [] []
          `shouldBe` Just (d 2019 12 31)
      specify "Every ByMonth February" $
        yearlyDateNextOccurrence limit (d 2019 02 05) (Interval 1) [ByMonth MonthFebruary] (WeekStart Monday) [] [] [] [] []
          `shouldBe` Just (d 2020 02 05)
      specify "Every first day of the year, as long as it's also in the first week of the year" $
        yearlyDateNextOccurrence limit (d 2026 01 01) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1] [ByYearDay 1] [] [] []
          `shouldBe` Just (d 2029 01 01)
      specify "Every 1st of march, except on leap years" $
        yearlyDateNextOccurrence limit (d 2019 03 01) (Interval 1) [ByMonth MonthMarch] (WeekStart Monday) [] [ByYearDay 60] [] [] []
          `shouldBe` Just (d 2021 03 01)
    describe "ByMonthDay" $ do
      specify "Every 29th day of the month of the start" $
        yearlyDateNextOccurrence limit (d 2019 01 29) (Interval 1) [] (WeekStart Monday) [] [] [ByMonthDay 29] [] []
          `shouldBe` Just (d 2020 01 29)
      specify "Every 15th and 20th day of the month of the start" $
        yearlyDateNextOccurrence limit (d 2020 01 20) (Interval 1) [] (WeekStart Monday) [] [] [ByMonthDay 15, ByMonthDay 20] [] []
          `shouldBe` Just (d 2021 01 15)
      specify "Every 15th and 20th day of every ByMonth February and ByMonth March" $
        yearlyDateNextOccurrence limit (d 2020 03 20) (Interval 1) [ByMonth MonthFebruary, ByMonth MonthMarch] (WeekStart Monday) [] [] [ByMonthDay 15, ByMonthDay 20] [] []
          `shouldBe` Just (d 2021 02 15)
      specify "Every 29th day of the month that is also the 60th day of the year (29 feb)" $
        yearlyDateNextOccurrence limit (d 2020 02 29) (Interval 1) [] (WeekStart Monday) [] [ByYearDay 60] [ByMonthDay 29] [] []
          `shouldBe` Just (d 2024 02 29)
      specify "Every 30th or 31st day of the month that is also the first week of the year" $
        yearlyDateNextOccurrence limit (d 2018 12 31) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1] [] [ByMonthDay 30, ByMonthDay 31] [] []
          `shouldBe` Just (d 2019 12 30)
    describe "ByDay" $ do
      specify "Every monday and wednesday" $
        yearlyDateNextOccurrence limit (d 2020 08 12) (Interval 1) [] (WeekStart Monday) [] [] [] [ByDayEvery Monday, ByDayEvery Wednesday] []
          `shouldBe` Just (d 2020 08 17)
      specify "Every first monday of the year" $
        yearlyDateNextOccurrence limit (d 2020 01 06) (Interval 1) [] (WeekStart Monday) [] [] [] [ByDaySpecific 1 Monday] []
          `shouldBe` Just (d 2021 01 04)
      specify "Every 4th monday of the year" $
        yearlyDateNextOccurrence limit (d 2020 01 27) (Interval 1) [] (WeekStart Monday) [] [] [] [ByDaySpecific 4 Monday] []
          `shouldBe` Just (d 2021 01 25)
      specify "Every monday in the first and second weeks of the year" $
        yearlyDateNextOccurrence limit (d 2020 01 06) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1, ByWeekNo 2] [] [] [ByDayEvery Monday] []
          `shouldBe` Just (d 2021 01 04)
      specify "Every saturday in june" $
        yearlyDateNextOccurrence limit (d 2020 06 13) (Interval 1) [ByMonth MonthJune] (WeekStart Monday) [] [] [] [ByDayEvery Saturday] []
          `shouldBe` Just (d 2020 06 20)
      specify "Every fourth saturday in june" $
        yearlyDateNextOccurrence limit (d 2019 06 22) (Interval 1) [ByMonth MonthJune] (WeekStart Monday) [] [] [] [ByDaySpecific 4 Saturday] []
          `shouldBe` Just (d 2020 06 27)
      specify "Every last saturday in june" $
        yearlyDateNextOccurrence limit (d 2020 06 13) (Interval 1) [ByMonth MonthJune] (WeekStart Monday) [] [] [] [ByDaySpecific (-1) Saturday] []
          `shouldBe` Just (d 2020 06 27)
      specify "Every first day of the month of the start that is a monday" $
        yearlyDateNextOccurrence limit (d 2021 03 01) (Interval 1) [] (WeekStart Monday) [] [] [ByMonthDay 1] [ByDayEvery Monday] []
          `shouldBe` Just (d 2027 03 01)
      specify "Every first monday of the year that is also the first of the month" $
        yearlyDateNextOccurrence limit (d 2001 01 01) (Interval 1) [] (WeekStart Monday) [] [] [ByMonthDay 1] [ByDaySpecific 1 Monday] []
          `shouldBe` Just (d 2007 01 01)
      specify "Every tuesday, on a year day divisible by 100" $
        yearlyDateNextOccurrence limit (d 2020 10 26) (Interval 1) [] (WeekStart Monday) [] [ByYearDay 100, ByYearDay 200, ByYearDay 300] [] [ByDayEvery Tuesday] []
          `shouldBe` Just (d 2022 07 19)
      specify "Every Monday and Tuesday in the first week of every year" $
        yearlyDateNextOccurrence limit (d 2019 12 31) (Interval 1) [] (WeekStart Monday) [ByWeekNo 1] [] [] [ByDayEvery Monday, ByDayEvery Tuesday] []
          `shouldBe` Just (d 2021 01 04)
