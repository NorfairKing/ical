module ICal.Recurrence.RecurrenceRule.Yearly (yearlyDateTimeRecurrence) where

import Control.Monad
import Data.Bits (toIntegralSized)
import Data.List (sort)
import qualified Data.List.NonEmpty as NE
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as S
import Data.Time as Time
import Data.Time.Calendar.OrdinalDate
import ICal.PropertyType
import ICal.Recurrence.RecurrenceRule.Util
import ICal.Recurrence.RecurrenceRule.WeekDate
import ICal.WholeTime

yearlyDateTimeRecurrence ::
  Day ->
  WholeLocalTime ->
  Interval ->
  Set ByMonth ->
  WeekStart ->
  Set ByWeekNo ->
  Set ByYearDay ->
  Set ByMonthDay ->
  Set ByDay ->
  Set ByHour ->
  Set ByMinute ->
  Set BySecond ->
  Set BySetPos ->
  [WholeLocalTime]
yearlyDateTimeRecurrence
  limit
  start
  interval
  byMonths
  weekStart
  byWeekNos
  byYearDays
  byMonthDays
  byDays
  byHours
  byMinutes
  bySeconds
  bySetPoss = do
    year <- yearlyYearRecurrence limit (wholeLocalTimeDay start) interval weekStart byWeekNos
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- BYSETPOS operates on
    -- a set of recurrence instances in one interval of the recurrence
    -- rule. [...] A set of recurrence instances starts at the beginning of the
    -- interval defined by the FREQ rule part.
    -- @
    --
    -- @
    -- the BYxxx rule parts
    -- are applied to the current set of evaluated occurrences in the
    -- following order: BYMONTH, BYWEEKNO, BYYEARDAY, BYMONTHDAY, BYDAY,
    -- BYHOUR, BYMINUTE, BYSECOND and BYSETPOS; then COUNT and UNTIL are
    -- evaluated.
    -- @
    --
    -- The set is the whole year and BYSETPOS is applied before the
    -- recurrence is bounded, so neither DTSTART nor our limit may narrow
    -- what 'filterSetPos' numbers.  Both only remove instances afterwards.
    -- Need to sort because week days may not be in order: the BYWEEKNO branch
    -- of 'yearlyDayCandidate' walks Monday to Sunday whatever the week start
    -- is, so with WKST=SU it yields the Sunday of a week last.
    --
    -- @
    -- the BYxxx rule parts
    -- are applied to the current set of evaluated occurrences in the
    -- following order: [...] and BYSETPOS; then COUNT and UNTIL are
    -- evaluated.
    -- @
    --
    -- COUNT and UNTIL both range-bound the occurrences, which only means
    -- anything if they ascend.
    next <- filterSetPos bySetPoss $
      sort $ do
        d <- yearlyDayCandidate (wholeLocalTimeDay start) weekStart year byMonths byWeekNos byYearDays byMonthDays byDays
        tod <- timeOfDayExpand (wholeLocalTimeTimeOfDay start) byHours byMinutes bySeconds
        pure (WholeLocalTime d tod)
    guard (next > start) -- Don't take the current one again
    guard (next < WholeLocalTime (addDays 1 limit) wholeMidnight) -- Don't go beyond the limit
    pure next

-- | The years that the rule recurs in: calendar years, or years of whole weeks
-- if the rule selects weeks by their number.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- This corresponds to weeks according to week
-- numbering as defined in [ISO.8601.2004].
-- @
--
-- A day around New Year can be in a week of the previous or the next year.
-- Counting from its calendar year would then skip the rest of its week, or
-- apply the INTERVAL to the wrong years.
yearlyYearRecurrence ::
  Day ->
  Day ->
  Interval ->
  WeekStart ->
  Set ByWeekNo ->
  [Integer]
yearlyYearRecurrence limit d_ (Interval interval) weekStart byWeekNos = do
  let yearOf :: Day -> Integer
      yearOf d =
        if S.null byWeekNos
          then let (year, _, _) = toGregorian d in year
          else let (year, _, _) = toWeekDateWithStart weekStart d in year
  takeEvery interval $
    takeWhile (<= yearOf limit) [yearOf d_ ..]

yearlyDayCandidate ::
  Day ->
  WeekStart ->
  Integer ->
  Set ByMonth ->
  Set ByWeekNo ->
  Set ByYearDay ->
  Set ByMonthDay ->
  Set ByDay ->
  [Day]
yearlyDayCandidate
  d_
  weekStart
  year
  byMonths
  byWeekNos
  byYearDays
  byMonthDays
  byDays = do
    let (_, m_, md_) = toGregorian d_
    month_ <- maybeToList $ monthNoToMonth m_
    let mMonth = byMonthExpand byMonths
    let mWeekNos = byWeekNoExpand weekStart year byWeekNos
    let mYearDays = byYearDayExpand year byYearDays
    case mWeekNos of
      Nothing -> case mMonth of
        Nothing -> case mYearDays of
          Nothing -> case byMonthDayExpandMonth year month_ byMonthDays of
            Nothing -> case byDayExpandYear year byDays of
              Nothing -> maybeToList $ fromGregorianValid year (monthToMonthNo month_) md_
              Just ds -> ds
            Just mds -> do
              -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
              --
              -- @
              -- Similarly, if the BYMINUTE, BYHOUR, BYDAY,
              -- BYMONTHDAY, or BYMONTH rule part were missing, the appropriate
              -- minute, hour, day, or month would have been retrieved from the
              -- "DTSTART" property.
              -- @
              --
              -- So these are days of one month a year, not of every month.
              md <- mds
              d' <- maybeToList $ toIntegralSized md >>= fromGregorianValid year (monthToMonthNo month_)
              guard $ byDayLimitInYear byDays d'
              pure d'
          Just yds -> do
            yd <- NE.toList yds
            d' <- maybeToList $ toIntegralSized yd >>= fromOrdinalDateValid year
            guard $ byMonthDayLimit byMonthDays d'
            guard $ byDayLimitInYear byDays d'
            pure d'
        Just ms -> do
          month <- NE.toList ms
          md <-
            if S.null byDays && isNothing mYearDays
              then byMonthDayExpand year month md_ byMonthDays
              else case byMonthDayExpandMonth year month byMonthDays of
                Nothing -> [1 .. 31]
                Just mds -> mapMaybe toIntegralSized mds
          d' <- maybeToList $ fromGregorianValid year (monthToMonthNo month) md
          guard $ byDayLimit byDays d'
          condition <- case mYearDays of
            Nothing -> pure True
            Just yds -> do
              yd <- NE.toList yds
              let (_, yd') = toOrdinalDate d'
              pure $ toInteger yd == toInteger yd'
          guard condition
          pure d'
      Just wnos -> do
        wno <- NE.toList wnos
        -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
        --
        -- @
        --    Note: Assuming a Monday week start, week 53 can only occur when
        --    Thursday is January 1 or if it is a leap year and Wednesday is
        --    January 1.
        -- @
        --
        -- A week number is a valid value even in a year that does not have
        -- that many weeks, so it has to be ignored for such a year the way
        -- an invalid date is.  Without this, 'fromWeekDateWithStart' keeps
        -- counting weeks past the end of the year and lands in the next one.
        -- Counted from the end, the week that a year does not have is the one
        -- before its first week, which is in the previous year.
        guard $ 1 <= wno && wno <= weeksInYear weekStart year
        dow <-
          if S.null byDays
            then
              -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
              --
              -- @
              -- Similarly, if the BYMINUTE, BYHOUR, BYDAY,
              -- BYMONTHDAY, or BYMONTH rule part were missing, the appropriate
              -- minute, hour, day, or month would have been retrieved from the
              -- "DTSTART" property.
              -- @
              --
              -- A day of the month or of the year already says which day of the
              -- week it is, so then there is nothing to retrieve.
              if S.null byMonthDays && isNothing mYearDays
                then [dayOfWeek d_]
                else [Monday .. Sunday]
            else filter (\weekDay -> S.member (ByDayEvery weekDay) byDays) [Monday .. Sunday]
        d' <- maybeToList $ fromWeekDateWithStart weekStart year wno dow
        let (_, m', _) = toGregorian d'
        monthCondition <- case mMonth of
          Nothing -> pure True
          Just ms -> do
            month <- NE.toList ms
            pure $ m' == monthToMonthNo month
        guard monthCondition
        -- A week can have days of the previous or the next year, so the days of
        -- the year must be counted in the year of the day, not in that of the
        -- week.
        guard $ byYearDayLimit byYearDays d'
        guard $ byMonthDayLimit byMonthDays d'
        pure d'
