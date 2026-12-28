module ICal.Recurrence.RecurrenceRule.Weekly
  ( weeklyDateTimeRecurrence,
  )
where

import Control.Monad
import Data.List
import Data.Maybe
import Data.Set (Set)
import Data.Time as Time
import ICal.PropertyType
import ICal.Recurrence.RecurrenceRule.Util
import ICal.Recurrence.RecurrenceRule.WeekDate
import ICal.WholeTime

weeklyDateTimeRecurrence ::
  Day ->
  WholeLocalTime ->
  Interval ->
  Set ByMonth ->
  WeekStart ->
  Set DayOfWeek ->
  Set ByHour ->
  Set ByMinute ->
  Set BySecond ->
  Set BySetPos ->
  [WholeLocalTime]
weeklyDateTimeRecurrence
  limit
  start
  interval
  byMonths
  weekStart
  byDays
  byHours
  byMinutes
  bySeconds
  bySetPoss = do
    (y, w) <-
      weeklyWeekRecurrence
        limit
        (wholeLocalTimeDay start)
        interval
        weekStart
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- BYSETPOS operates on
    -- a set of recurrence instances in one interval of the recurrence
    -- rule.  For example, in a WEEKLY rule, the interval would be one
    -- week A set of recurrence instances starts at the beginning of the
    -- interval defined by the FREQ rule part.
    -- @
    --
    -- The limit is ours rather than the rule's, so it must not narrow the set
    -- that 'filterSetPos' numbers.  It only cuts off results, below.
    next <- filterSetPos bySetPoss $
      sort $ do
        -- Need to sort because week days may not be in order.
        dow <- byEveryWeekDayExpand (dayOfWeek (wholeLocalTimeDay start)) byDays
        d <- maybeToList $ fromWeekDateWithStart weekStart y w dow
        guard $ byMonthLimit byMonths d
        tod <- timeOfDayExpand (wholeLocalTimeTimeOfDay start) byHours byMinutes bySeconds
        let next = WholeLocalTime d tod
        pure next

    guard (next < WholeLocalTime (addDays 1 limit) wholeMidnight) -- Don't go beyond the limit
    guard (next > start) -- Don't take the current one again
    pure next

weeklyWeekRecurrence ::
  Day ->
  Day ->
  Interval ->
  WeekStart ->
  [(Integer, Word)]
weeklyWeekRecurrence
  limit
  d_
  (Interval interval)
  weekStart =
    do
      let (y, w, _) = toWeekDateWithStart weekStart d_
      let (limitY, limitWN, _) = toWeekDateWithStart weekStart limit
      takeEvery interval $
        takeWhile (<= (limitY, limitWN)) $
          weeksIntoTheFutureStartingFrom weekStart y w
