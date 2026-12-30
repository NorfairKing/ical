{-# LANGUAGE LambdaCase #-}

-- | Changes to recurrence rules that avoid bugs which more than one
-- implementation has.
module ICal.Interop.Recurrence.Avoid
  ( isNumericByDay,
    withByDayNumbersInMonth,
    withByDayNumbersAtMost,
    withoutWeeksAroundNewYear,
    withDaysOfWeekNumbers,
    withMonthsOfMonthDays,
  )
where

import qualified Data.Set as S
import Data.Time (DayOfWeek (..))
import ICal

isNumericByDay :: ByDay -> Bool
isNumericByDay = \case
  ByDayEvery _ -> False
  ByDaySpecific _ _ -> True

-- | Every number of a day that counts within a month at most 5, because no
-- month has more of any day.
withByDayNumbersInMonth :: RecurrenceRule -> RecurrenceRule
withByDayNumbersInMonth rule =
  let countsInMonth =
        case recurrenceRuleFrequency rule of
          FrequencyMonthly -> True
          FrequencyYearly -> not (S.null (recurrenceRuleByMonth rule))
          FrequencySecondly -> False
          FrequencyMinutely -> False
          FrequencyHourly -> False
          FrequencyDaily -> False
          FrequencyWeekly -> False
   in if countsInMonth
        then rule {recurrenceRuleByDay = S.map (withByDayNumbersAtMost 5) (recurrenceRuleByDay rule)}
        else rule

withByDayNumbersAtMost :: Int -> ByDay -> ByDay
withByDayNumbersAtMost bound = \case
  ByDayEvery day -> ByDayEvery day
  ByDaySpecific number day -> ByDaySpecific (max (negate bound) (min bound number)) day

-- | Replaces each week that can have days in two years by the one next to it.
withoutWeeksAroundNewYear :: ByWeekNo -> ByWeekNo
withoutWeeksAroundNewYear (ByWeekNo number) =
  ByWeekNo $
    if number > 0
      then max 2 (min 51 number)
      else max (-51) (min (-2) number)

-- | Writes out the days of the weeks of a rule with only week numbers.
withDaysOfWeekNumbers :: RecurrenceRule -> RecurrenceRule
withDaysOfWeekNumbers rule =
  if not (S.null (recurrenceRuleByWeekNo rule)) && S.null (recurrenceRuleByDay rule)
    then rule {recurrenceRuleByDay = S.fromList (map ByDayEvery [Monday .. Sunday])}
    else rule

-- | Writes out the months of a yearly rule with days of the month but without
-- months.
withMonthsOfMonthDays :: RecurrenceRule -> RecurrenceRule
withMonthsOfMonthDays rule =
  if recurrenceRuleFrequency rule == FrequencyYearly
    && not (S.null (recurrenceRuleByMonthDay rule))
    && S.null (recurrenceRuleByMonth rule)
    then rule {recurrenceRuleByMonth = S.fromList (map ByMonth [minBound .. maxBound])}
    else rule
