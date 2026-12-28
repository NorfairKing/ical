module ICal.Recurrence.RecurrenceRule.Daily
  ( dailyDateTimeRecurrence,
  )
where

import Control.Monad
import Data.Set (Set)
import Data.Time as Time
import ICal.PropertyType
import ICal.Recurrence.RecurrenceRule.Util
import ICal.WholeTime

dailyDateTimeRecurrence ::
  Day ->
  WholeLocalTime ->
  Interval ->
  Set ByMonth ->
  Set ByMonthDay ->
  Set DayOfWeek ->
  Set ByHour ->
  Set ByMinute ->
  Set BySecond ->
  Set BySetPos ->
  [WholeLocalTime]
dailyDateTimeRecurrence
  limit
  start
  interval
  byMonths
  byMonthDays
  byDays
  byHours
  byMinutes
  bySeconds
  bySetPoss = do
    d <- dailyDayRecurrence (wholeLocalTimeDay start) limit interval byMonths byMonthDays byDays
    tod <- filterSetPos bySetPoss $ timeOfDayExpand (wholeLocalTimeTimeOfDay start) byHours byMinutes bySeconds
    let next = WholeLocalTime d tod
    guard (next > start) -- Don't take the current one again
    pure next

-- | Internal: Get all the relevant days until the limit, not considering any 'Set BySetPos'
dailyDayRecurrence ::
  Day ->
  Day ->
  Interval ->
  Set ByMonth ->
  Set ByMonthDay ->
  Set DayOfWeek ->
  [Day]
dailyDayRecurrence
  d_
  limitDay
  (Interval interval)
  byMonths
  byMonthDays
  byDays = do
    d <- takeWhile (<= limitDay) $ map (\i -> addDays (fromIntegral interval * i) d_) [0 ..]
    guard $ byMonthLimit byMonths d
    guard $ byMonthDayLimit byMonthDays d
    guard $ byEveryWeekDayLimit byDays d
    pure d
