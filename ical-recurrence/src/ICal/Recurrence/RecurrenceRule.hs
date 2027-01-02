{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module ICal.Recurrence.RecurrenceRule
  ( recurRecurrenceRuleDateTimeStarts,
    recurRecurrenceRuleLocalTimes,
  )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Time as Time
import ICal.Property
import ICal.PropertyType
import ICal.Recurrence.RecurrenceRule.Daily
import ICal.Recurrence.RecurrenceRule.Hourly
import ICal.Recurrence.RecurrenceRule.Minutely
import ICal.Recurrence.RecurrenceRule.Monthly
import ICal.Recurrence.RecurrenceRule.Secondly
import ICal.Recurrence.RecurrenceRule.Weekly
import ICal.Recurrence.RecurrenceRule.Yearly
import ICal.Recurrence.Types
import ICal.WholeTime

-- [Appendix A](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A)
--
-- @
-- This appendix contains a list of changes that have been made in the
-- Internet Calendaring and Scheduling Core Object Specification from
-- RFC 2445.
-- @
--
-- [Appendix A.1](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.1)
--
-- @
-- 1.  The "DTSTART" property SHOULD be synchronized with the recurrence
--     rule, if specified.
-- @
--
-- A start that is not synchronized is still the first instance, as
-- section 3.8.5.3 requires.
--
-- [Appendix A.2](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.2)
--
-- @
-- 1.  The "DTSTART" and "DTEND" properties are no longer required to be
--     specified as date with local time and time zone reference when
--     used with a recurrence rule.
-- @
--
-- Every kind of start can recur.
--
-- [RFC 5545 section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
--
-- @
-- within the recurring component.  The "DTSTART" property defines
-- the first instance in the recurrence set.
-- @
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The BYSECOND, BYMINUTE and BYHOUR rule parts MUST NOT be specified
-- when the associated "DTSTART" property has a DATE value type.
-- @
--
-- So a rule beside a start that is a date must not have those parts here.
recurRecurrenceRuleDateTimeStarts ::
  -- | How to interpret a generated local time
  (WholeLocalTime -> WholeLocalTime) ->
  -- | Limit
  Day ->
  DateTimeStart ->
  RecurrenceRule ->
  R (Set DateTimeStart)
recurRecurrenceRuleDateTimeStarts interpret limit start recurrenceRule = do
  let localStart = case start of
        DateTimeStartDate (Date d) -> WholeLocalTime d wholeMidnight
        DateTimeStartDateTime dt -> case dt of
          DateTimeFloating lt -> lt
          DateTimeUTC ut -> wholeUTCToLocalTime utc ut
          DateTimeZoned _ lt -> lt
  localTimes <- recurRecurrenceRuleLocalTimesWith interpret limit localStart recurrenceRule
  pure $
    flip S.map localTimes $ \lt -> case start of
      DateTimeStartDate _ -> DateTimeStartDate $ Date $ wholeLocalTimeDay lt
      DateTimeStartDateTime dt -> DateTimeStartDateTime $ case dt of
        DateTimeFloating _ -> DateTimeFloating lt
        DateTimeUTC _ -> DateTimeUTC $ wholeLocalTimeToUTC utc lt
        DateTimeZoned tzid _ -> DateTimeZoned tzid lt

recurRecurrenceRuleLocalTimes ::
  -- | Limit
  Day ->
  -- | DTSTART
  WholeLocalTime ->
  RecurrenceRule ->
  R (Set WholeLocalTime)
recurRecurrenceRuleLocalTimes = recurRecurrenceRuleLocalTimesWith id

-- | As 'recurRecurrenceRuleLocalTimes', but with a given interpretation of the
-- local times that the rule generates
--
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
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- the BYxxx rule parts
-- are applied to the current set of evaluated occurrences in the
-- following order: [...] and BYSETPOS; then COUNT and UNTIL are
-- evaluated.
-- @
--
-- COUNT and UNTIL are evaluated last, so interpreting the local times comes
-- before either of them.
--
-- Two local times can have the same interpretation, and then they are the same
-- instance, which COUNT counts once.
-- DTSTART is the first instance, so nothing that is interpreted like it counts
-- again.
--
-- The interpretation is deliberately not in 'R': keeping it pure is what lets
-- the list stay lazy, so a COUNT still stops as soon as it has enough rather
-- than generating every occurrence up to the limit first.
recurRecurrenceRuleLocalTimesWith ::
  -- | How to interpret a generated local time
  (WholeLocalTime -> WholeLocalTime) ->
  -- | Limit
  Day ->
  -- | DTSTART
  WholeLocalTime ->
  RecurrenceRule ->
  R (Set WholeLocalTime)
recurRecurrenceRuleLocalTimesWith interpret limit start recurrenceRule =
  pure $ S.insert start $ case recurrenceRuleUntilCount recurrenceRule of
    Nothing -> goIndefinitely
    Just (Left u) -> goUntil u
    Just (Right c) -> goCount c
  where
    localTimes :: [WholeLocalTime]
    localTimes =
      drop 1 . nubOrd . (interpret start :) . map interpret $
        recurrenceRuleDateTimeOccurrences limit start recurrenceRule

    goUntil :: Until -> Set WholeLocalTime
    goUntil u = recurUntil u localTimes
    recurUntil :: Until -> [WholeLocalTime] -> Set WholeLocalTime
    recurUntil _ [] = S.empty
    recurUntil u (l : ls) =
      if l `lessThanUntil` u
        then S.insert l $ recurUntil u ls
        else S.empty

    goCount :: Count -> Set WholeLocalTime
    goCount (Count c) =
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The COUNT rule part defines the number of occurrences at which to
      -- range-bound the recurrence.  The "DTSTART" property value always
      -- counts as the first occurrence.
      -- @
      --
      -- Needs an erratum: The grammar allows a COUNT of zero, but the prose always
      -- counts the DTSTART as the first occurrence.
      -- We accept it, and give only the DTSTART, just like for a COUNT of one.
      -- Issue: https://github.com/NorfairKing/ical/issues/255
      -- Erratum: not submitted yet
      --
      -- This is a deliberate tradeoff.
      -- That is one more occurrence than the COUNT says, but giving none would
      -- make an event that has a date silently disappear.
      -- Other implementations do not agree on this: some give no occurrences,
      -- some recur without a bound, and some refuse the rule.
      recurCount (max 1 c - 1) localTimes
    recurCount _ [] = S.empty
    recurCount 0 _ = S.empty
    recurCount c (a : as) = S.insert a $ recurCount (pred c) as

    goIndefinitely :: Set WholeLocalTime
    goIndefinitely = S.fromList localTimes

-- | Whether a local time is within an UNTIL bound
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The UNTIL rule part defines a DATE or DATE-TIME value that bounds
-- the recurrence rule in an inclusive manner.
-- @
--
-- A UTC bound is compared as if the local time were in UTC, which is exact for
-- a UTC start.
-- For a zoned start, 'ICal.Recurrence.localiseUntil' has already put the bound
-- in local time, unless the time zone is unknown, and then this is off by the
-- offset of the zone from UTC.
lessThanUntil :: WholeLocalTime -> Until -> Bool
lessThanUntil lt = \case
  UntilDate d -> wholeLocalTimeDay lt <= unDate d
  UntilDateTimeFloating lt' -> lt <= lt'
  UntilDateTimeUTC ut -> lt <= wholeUTCToLocalTime utc ut

-- This function takes care of the 'rRuleFrequency' part.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The BYDAY rule part MUST NOT be specified with a numeric value when
-- the FREQ rule part is not set to MONTHLY or YEARLY.
-- @
--
-- So the other frequencies only need the week days.
recurrenceRuleDateTimeOccurrences :: Day -> WholeLocalTime -> RecurrenceRule -> [WholeLocalTime]
recurrenceRuleDateTimeOccurrences limit lt RecurrenceRule {..} =
  let weekDays :: Set DayOfWeek
      weekDays = S.map byDayDayOfWeek recurrenceRuleByDay
   in case recurrenceRuleFrequency of
        FrequencyDaily ->
          dailyDateTimeRecurrence
            limit
            lt
            recurrenceRuleInterval
            recurrenceRuleByMonth
            recurrenceRuleByMonthDay
            weekDays
            recurrenceRuleByHour
            recurrenceRuleByMinute
            recurrenceRuleBySecond
            recurrenceRuleBySetPos
        FrequencyWeekly ->
          weeklyDateTimeRecurrence
            limit
            lt
            recurrenceRuleInterval
            recurrenceRuleByMonth
            recurrenceRuleWeekStart
            weekDays
            recurrenceRuleByHour
            recurrenceRuleByMinute
            recurrenceRuleBySecond
            recurrenceRuleBySetPos
        FrequencyMonthly ->
          monthlyDateTimeRecurrence
            limit
            lt
            recurrenceRuleInterval
            recurrenceRuleByMonth
            recurrenceRuleByMonthDay
            recurrenceRuleByDay
            recurrenceRuleByHour
            recurrenceRuleByMinute
            recurrenceRuleBySecond
            recurrenceRuleBySetPos
        FrequencyYearly ->
          yearlyDateTimeRecurrence
            limit
            lt
            recurrenceRuleInterval
            recurrenceRuleByMonth
            recurrenceRuleWeekStart
            recurrenceRuleByWeekNo
            recurrenceRuleByYearDay
            recurrenceRuleByMonthDay
            recurrenceRuleByDay
            recurrenceRuleByHour
            recurrenceRuleByMinute
            recurrenceRuleBySecond
            recurrenceRuleBySetPos
        FrequencyHourly ->
          hourlyDateTimeRecurrence
            limit
            lt
            recurrenceRuleInterval
            recurrenceRuleByMonth
            recurrenceRuleByYearDay
            recurrenceRuleByMonthDay
            weekDays
            recurrenceRuleByHour
            recurrenceRuleByMinute
            recurrenceRuleBySecond
            recurrenceRuleBySetPos
        FrequencyMinutely ->
          minutelyDateTimeRecurrence
            limit
            lt
            recurrenceRuleInterval
            recurrenceRuleByMonth
            recurrenceRuleByYearDay
            recurrenceRuleByMonthDay
            weekDays
            recurrenceRuleByHour
            recurrenceRuleByMinute
            recurrenceRuleBySecond
            recurrenceRuleBySetPos
        FrequencySecondly ->
          secondlyDateTimeRecurrence
            limit
            lt
            recurrenceRuleInterval
            recurrenceRuleByMonth
            recurrenceRuleByYearDay
            recurrenceRuleByMonthDay
            weekDays
            recurrenceRuleByHour
            recurrenceRuleByMinute
            recurrenceRuleBySecond
            recurrenceRuleBySetPos
