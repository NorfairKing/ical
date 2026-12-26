{-# LANGUAGE LambdaCase #-}

module ICal.Recurrence.RecurrenceRule.Monthly
  ( monthlyDateTimeRecurrence,
  )
where

import Control.Monad
import Data.List
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Time as Time
import ICal.PropertyType
import ICal.Recurrence.RecurrenceRule.Util

monthlyDateTimeRecurrence ::
  Time.Day ->
  Time.LocalTime ->
  Interval ->
  Set ByMonth ->
  Set ByMonthDay ->
  Set ByDay ->
  Set ByHour ->
  Set ByMinute ->
  Set BySecond ->
  Set BySetPos ->
  [Time.LocalTime]
monthlyDateTimeRecurrence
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
    let startDay = Time.localDay start
    (year, month) <- monthlyMonthRecurrence startDay limit interval
    m <- maybeToList $ monthNoToMonth month
    guard $ byMonthLimitMonth byMonths m
    let (_, _, md_) = Time.toGregorian startDay
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- BYSETPOS operates on
    -- a set of recurrence instances in one interval of the recurrence
    -- rule. [...] A set of recurrence instances starts at the beginning of the
    -- interval defined by the FREQ rule part.
    -- @
    --
    -- The limit is ours rather than the rule's, so it must not narrow the set
    -- that 'filterSetPos' numbers.  It only cuts off results, below.
    next <- filterSetPos bySetPoss $
      sort $ do
        d <-
          if S.null byMonthDays
            then byDayExpand year month md_ byDays
            else do
              md <- byMonthDayExpand year m md_ byMonthDays
              d' <- maybeToList $ Time.fromGregorianValid year month md
              guard $ byDayLimit byDays d'
              pure d'
        let startTime = Time.localTimeOfDay start
        tod <- timeOfDayExpand startTime byHours byMinutes bySeconds
        let next = Time.LocalTime d tod
        pure next
    guard (next > start) -- Don't take the current one again
    guard (next < Time.LocalTime (Time.addDays 1 limit) Time.midnight) -- Don't go beyond the limit
    pure next

monthlyMonthRecurrence ::
  Time.Day ->
  Time.Day ->
  Interval ->
  [(Integer, Int)]
monthlyMonthRecurrence d_ limit (Interval interval) = do
  let (year_, month_, _) = Time.toGregorian d_
  let (limitYear, limitMonth, _) = Time.toGregorian limit
  takeEvery interval $
    takeWhile (<= (limitYear, limitMonth)) $
      dropWhile (< (year_, month_)) $
        iterate nextMonth (year_, month_)
  where
    nextMonth :: (Integer, Int) -> (Integer, Int)
    nextMonth = \case
      (y, 12) -> (y + 1, 1)
      (y, m) -> (y, m + 1)
