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
    withLongMonths,
    withPositionsOnlyIn,
    withoutCountOfLimits,
    withoutTimesIn,
    withoutCountOfTimes,
    withoutPositionsOfTimes,
    withFirstAndLastPositions,
    withoutIntervalOfMonths,
    withoutLimitsOnWeekNumbers,
    withoutLimitsOnYearDays,
    withoutIntervalOfLimitedTimes,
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

-- | Without positions in rules of any other frequency than the given ones.
withPositionsOnlyIn :: [Frequency] -> RecurrenceRule -> RecurrenceRule
withPositionsOnlyIn frequencies rule =
  if recurrenceRuleFrequency rule `elem` frequencies
    then rule
    else rule {recurrenceRuleBySetPos = S.empty}

isShorterThanDaily :: Frequency -> Bool
isShorterThanDaily = \case
  FrequencySecondly -> True
  FrequencyMinutely -> True
  FrequencyHourly -> True
  FrequencyDaily -> False
  FrequencyWeekly -> False
  FrequencyMonthly -> False
  FrequencyYearly -> False

-- | Without an INTERVAL in a rule of a frequency of less than a day that has any
-- limits.
withoutIntervalOfLimitedTimes :: RecurrenceRule -> RecurrenceRule
withoutIntervalOfLimitedTimes rule =
  if isShorterThanDaily (recurrenceRuleFrequency rule) && hasParts rule
    then rule {recurrenceRuleInterval = Interval 1}
    else rule

-- | Only the first and the last position, which every set of instances has.
withFirstAndLastPositions :: BySetPos -> BySetPos
withFirstAndLastPositions (BySetPos position) = BySetPos (signum position)

-- | Without an INTERVAL in a monthly rule with months.
withoutIntervalOfMonths :: RecurrenceRule -> RecurrenceRule
withoutIntervalOfMonths rule =
  if recurrenceRuleFrequency rule == FrequencyMonthly && not (S.null (recurrenceRuleByMonth rule))
    then rule {recurrenceRuleInterval = Interval 1}
    else rule

-- | Without the limits on the weeks of a rule, except on their days.
withoutLimitsOnWeekNumbers :: RecurrenceRule -> RecurrenceRule
withoutLimitsOnWeekNumbers rule =
  if S.null (recurrenceRuleByWeekNo rule)
    then rule
    else
      rule
        { recurrenceRuleByMonth = S.empty,
          recurrenceRuleByMonthDay = S.empty,
          recurrenceRuleByYearDay = S.empty
        }

-- | Without the limits on the days of the year of a yearly rule.
withoutLimitsOnYearDays :: RecurrenceRule -> RecurrenceRule
withoutLimitsOnYearDays rule =
  if S.null (recurrenceRuleByYearDay rule) || recurrenceRuleFrequency rule /= FrequencyYearly
    then rule
    else
      rule
        { recurrenceRuleByMonth = S.empty,
          recurrenceRuleByMonthDay = S.empty,
          recurrenceRuleByWeekNo = S.empty,
          recurrenceRuleByDay = S.empty
        }

-- | Without the times of day in rules of the given frequencies.
withoutTimesIn :: [Frequency] -> RecurrenceRule -> RecurrenceRule
withoutTimesIn frequencies rule =
  if recurrenceRuleFrequency rule `elem` frequencies
    then
      rule
        { recurrenceRuleByHour = S.empty,
          recurrenceRuleByMinute = S.empty,
          recurrenceRuleBySecond = S.empty
        }
    else rule

-- | Without a COUNT in a rule of a frequency of less than a day.
withoutCountOfTimes :: RecurrenceRule -> RecurrenceRule
withoutCountOfTimes rule =
  if isShorterThanDaily (recurrenceRuleFrequency rule)
    then case recurrenceRuleUntilCount rule of
      Just (Right _) -> rule {recurrenceRuleUntilCount = Nothing}
      Just (Left _) -> rule
      Nothing -> rule
    else rule

-- | Without positions in rules with times of day.
withoutPositionsOfTimes :: RecurrenceRule -> RecurrenceRule
withoutPositionsOfTimes rule =
  if S.null (recurrenceRuleByHour rule) && S.null (recurrenceRuleByMinute rule) && S.null (recurrenceRuleBySecond rule)
    then rule
    else rule {recurrenceRuleBySetPos = S.empty}

-- | Without a COUNT in a rule that has any limits.
withoutCountOfLimits :: RecurrenceRule -> RecurrenceRule
withoutCountOfLimits rule =
  if hasParts rule
    then case recurrenceRuleUntilCount rule of
      Just (Right _) -> rule {recurrenceRuleUntilCount = Nothing}
      Just (Left _) -> rule
      Nothing -> rule
    else rule

hasParts :: RecurrenceRule -> Bool
hasParts rule =
  any
    not
    [ S.null (recurrenceRuleBySecond rule),
      S.null (recurrenceRuleByMinute rule),
      S.null (recurrenceRuleByHour rule),
      S.null (recurrenceRuleByDay rule),
      S.null (recurrenceRuleByMonthDay rule),
      S.null (recurrenceRuleByYearDay rule),
      S.null (recurrenceRuleByWeekNo rule),
      S.null (recurrenceRuleByMonth rule)
    ]

-- | Uses only months with 31 days in a yearly rule that takes the day of the
-- month from the DTSTART.
withLongMonths :: RecurrenceRule -> RecurrenceRule
withLongMonths rule =
  if recurrenceRuleFrequency rule == FrequencyYearly
    && S.null (recurrenceRuleByMonthDay rule)
    && S.null (recurrenceRuleByDay rule)
    then rule {recurrenceRuleByMonth = S.map (ByMonth . longMonth . unByMonth) (recurrenceRuleByMonth rule)}
    else rule

longMonth :: Month -> Month
longMonth = \case
  MonthJanuary -> MonthJanuary
  MonthFebruary -> MonthMarch
  MonthMarch -> MonthMarch
  MonthApril -> MonthMay
  MonthMay -> MonthMay
  MonthJune -> MonthJuly
  MonthJuly -> MonthJuly
  MonthAugust -> MonthAugust
  MonthSeptember -> MonthOctober
  MonthOctober -> MonthOctober
  MonthNovember -> MonthDecember
  MonthDecember -> MonthDecember
