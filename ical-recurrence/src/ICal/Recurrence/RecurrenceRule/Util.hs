{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- This module uses list as a monad a lot, make sure you understand it before reading this module.
module ICal.Recurrence.RecurrenceRule.Util where

import Control.Monad
import Data.Bits (toIntegralSized)
import Data.Fixed
import Data.List
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Time as Time
import qualified Data.Time.Calendar.MonthDay as Time
import Data.Time.Calendar.OrdinalDate as Time (isLeapYear, toOrdinalDate)
import ICal.PropertyType.RecurrenceRule
import ICal.Recurrence.RecurrenceRule.WeekDate

takeEvery :: Word -> [a] -> [a]
takeEvery i = go 0
  where
    go _ [] = []
    go 0 (l : ls) = l : go (i - 1) ls
    go j (_ : ls) = go (pred j) ls

byMonthLimitMonth :: Set ByMonth -> Month -> Bool
byMonthLimitMonth = limitBy $ \m1 (ByMonth m2) -> m1 == m2

byMonthLimit :: Set ByMonth -> Time.Day -> Bool
byMonthLimit = limitBy $ \d (ByMonth m) ->
  let (_, month, _) = Time.toGregorian d
   in month == monthToMonthNo m

byMonthDayLimit :: Set ByMonthDay -> Time.Day -> Bool
byMonthDayLimit = limitBy $ \d (ByMonthDay md) ->
  let (positiveMonthDayIndex, negativeMonthDayIndex) = monthIndices d
   in positiveMonthDayIndex == md
        || negativeMonthDayIndex == md

monthIndices :: Time.Day -> (Int, Int) -- (Positive index, Negative index)
monthIndices d =
  let (y, month, day) = Time.toGregorian d
      leap = Time.isLeapYear y
      monthLen = Time.monthLength leap month
      negativeMonthDayIndex = negate $ monthLen - day + 1
   in (day, negativeMonthDayIndex)

byDayLimit :: Set ByDay -> Time.Day -> Bool
byDayLimit = limitBy $ \d bd -> case bd of
  ByDayEvery dow -> Time.dayOfWeek d == dow
  ByDaySpecific i dow ->
    Time.dayOfWeek d == dow
      && ( let (pos, neg) = specificWeekDayIndex d
            in i == pos || i == neg
         )

byDayLimitInYear :: Set ByDay -> Time.Day -> Bool
byDayLimitInYear = limitBy $ \d bd -> case bd of
  ByDayEvery dow -> Time.dayOfWeek d == dow
  ByDaySpecific i dow ->
    Time.dayOfWeek d == dow
      && ( let (pos, neg) = specificYearWeekDayIndex d
            in i == pos || i == neg
         )

byEveryWeekDayLimit :: Set Time.DayOfWeek -> Time.Day -> Bool
byEveryWeekDayLimit = limitBy $ \d dow -> dow == Time.dayOfWeek d

-- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The BYYEARDAY rule part specifies a COMMA-separated list of days
-- of the year.  Valid values are 1 to 366 or -366 to -1.  For
-- example, -1 represents the last day of the year (December 31st)
-- and -306 represents the 306th to the last day of the year (March
-- 1st).
-- @
byYearDayLimit :: Set ByYearDay -> Time.Day -> Bool
byYearDayLimit = limitBy $ \d (ByYearDay yd) ->
  let (year, dayOfYear) = Time.toOrdinalDate d
      days = daysInYear year
   in dayOfYear == yd
        || dayOfYear == days + yd + 1

byHourLimit :: Set ByHour -> Int -> Bool
byHourLimit = limitBy $ \h byHour -> toInteger h == toInteger (unByHour byHour)

byMinuteLimit :: Set ByMinute -> Int -> Bool
byMinuteLimit = limitBy $ \m byMinute -> toInteger m == toInteger (unByMinute byMinute)

bySecondLimit :: Set BySecond -> Pico -> Bool
bySecondLimit = limitBy $ \s bySecond -> s == wordToPico (unBySecond bySecond)

-- | The local times at a fixed step from a starting one, up to a limit
--
-- The step is applied to the local time as arithmetic, without reference to any
-- time zone, which is what a recurrence rule means: an hourly rule steps by an
-- hour on the clock.
stepLocalTimes :: Time.NominalDiffTime -> Time.Day -> Time.LocalTime -> Interval -> [Time.LocalTime]
stepLocalTimes step limitDay start (Interval interval) =
  takeWhile (< Time.LocalTime (Time.addDays 1 limitDay) Time.midnight) $
    map
      (\i -> Time.addLocalTime (integerToNominalDiffTime (i * toInteger interval) * step) start)
      [0 ..]

byYearDayExpand :: Integer -> Set ByYearDay -> Maybe (NonEmpty Word)
byYearDayExpand year s = NE.nonEmpty $
  sort $
    flip mapMaybe (S.toList s) $ \(ByYearDay yd) ->
      let days = daysInYear year
       in case compare yd 0 of
            EQ -> Nothing -- Wouldn't be valid, but that's fine
            GT -> toIntegralSized yd
            LT -> toIntegralSized $ days + yd + 1

byMonthDayExpandEveryMonth :: Integer -> Set ByMonthDay -> Maybe (NonEmpty (Month, Word))
byMonthDayExpandEveryMonth year s = NE.nonEmpty $
  sort $
    flip concatMap (S.toList s) $ \(ByMonthDay md) -> do
      month <- [MonthJanuary .. MonthDecember]
      let days = Time.monthLength (Time.isLeapYear year) (monthToMonthNo month)
      case compare md 0 of
        EQ -> [] -- Wouldn't be valid, but that's fine
        GT -> (,) month <$> maybeToList (toIntegralSized md)
        LT -> (,) month <$> maybeToList (toIntegralSized $ days + md + 1)

byMonthDayExpandMonth :: Integer -> Month -> Set ByMonthDay -> Maybe (NonEmpty Word)
byMonthDayExpandMonth year month s = NE.nonEmpty $
  sort $
    flip mapMaybe (S.toList s) $ \(ByMonthDay md) ->
      let days = Time.monthLength (Time.isLeapYear year) (monthToMonthNo month)
       in case compare md 0 of
            EQ -> Nothing -- Wouldn't be valid, but that's fine
            GT -> toIntegralSized md
            LT -> toIntegralSized $ days + md + 1

-- | The week days of a 'ByDay' set, for use within a single week.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- Furthermore, the BYDAY rule part
-- MUST NOT be specified with a numeric value with the FREQ rule part
-- set to YEARLY when the BYWEEKNO rule part is specified.
-- @
--
-- A numeric value is meaningless here, because the week the days are being
-- picked out of is already fixed by BYWEEKNO.  Keep the week day and discard
-- only the number: dropping the whole rule part instead leaves no week days
-- at all, and the caller then falls back to every day of the week.
byEveryWeekDayWeek :: Set ByDay -> Maybe (NonEmpty Time.DayOfWeek)
byEveryWeekDayWeek =
  NE.nonEmpty
    . map
      ( \case
          ByDayEvery dow -> dow
          ByDaySpecific _ dow -> dow
      )
    . S.toList

byEveryWeekDayExpandYear :: WeekStart -> Integer -> Set ByDay -> Maybe (NonEmpty Time.Day)
byEveryWeekDayExpandYear weekStart year s = NE.nonEmpty $
  sort $
    flip concatMap (S.toList s) $
      \case
        ByDayEvery dow -> do
          wn <- [1 .. weeksInYear weekStart year]
          maybeToList $ fromWeekDateWithStart weekStart year wn dow
        ByDaySpecific i dow -> do
          wn <- [1 .. weeksInYear weekStart year]
          d <- maybeToList $ fromWeekDateWithStart weekStart year wn dow
          guard $ Time.dayOfWeek d == dow
          let (pn, nn) = specificYearWeekDayIndex d
          guard $ i == pn || i == nn
          pure d

byWeekNoExpand :: WeekStart -> Integer -> Set ByWeekNo -> Maybe (NonEmpty Word)
byWeekNoExpand weekStart year s =
  NE.nonEmpty $
    sort $
      flip mapMaybe (S.toList s) $ \(ByWeekNo wn) ->
        let weeks = weeksInYear weekStart year
         in case compare wn 0 of
              EQ -> Nothing -- Wouldn't be valid, but that's fine
              GT -> toIntegralSized wn
              LT -> toIntegralSized $ toInteger weeks + toInteger wn + 1

byDayExpand :: Integer -> Int -> Int -> Set ByDay -> [Time.Day]
byDayExpand y m md s =
  concat $
    expand
      ( \bd ->
          let qdrups = daysOfMonth y m
           in case bd of
                ByDayEvery dow ->
                  mapMaybe
                    ( \(d, _, _, dow') ->
                        if dow == dow' then Just d else Nothing
                    )
                    qdrups
                ByDaySpecific i dow ->
                  mapMaybe
                    ( \(d, p, n, dow') ->
                        if dow == dow' && (i == p || i == n) then Just d else Nothing
                    )
                    qdrups
      )
      (maybeToList $ Time.fromGregorianValid y m md)
      s

byMonthExpand :: Set ByMonth -> Maybe (NonEmpty Month)
byMonthExpand = NE.nonEmpty . map unByMonth . S.toList

byMonthDayExpand :: Integer -> Month -> Int -> Set ByMonthDay -> [Int]
byMonthDayExpand y m = expandM $ \(ByMonthDay md) ->
  let len = Time.monthLength (Time.isLeapYear y) (monthToMonthNo m)
   in case compare md 0 of
        EQ -> Nothing -- Should not happen
        LT ->
          -- Negative
          Just $ len + md + 1
        GT -> Just md

byEveryWeekDayExpand :: Time.DayOfWeek -> Set Time.DayOfWeek -> [Time.DayOfWeek]
byEveryWeekDayExpand = expand id

timeOfDayExpand :: Time.TimeOfDay -> Set ByHour -> Set ByMinute -> Set BySecond -> [Time.TimeOfDay]
timeOfDayExpand (Time.TimeOfDay h_ m_ s_) byHours byMinutes bySeconds = do
  h <- byHourExpand h_ byHours
  m <- byMinuteExpand m_ byMinutes
  s <- bySecondExpand s_ bySeconds
  let tod = Time.TimeOfDay h m s
  pure tod

byHourExpand :: Int -> Set ByHour -> [Int]
byHourExpand = expandM (toIntegralSized . unByHour)

byMinuteExpand :: Int -> Set ByMinute -> [Int]
byMinuteExpand = expandM (toIntegralSized . unByMinute)

bySecondExpand :: Pico -> Set BySecond -> [Pico]
bySecondExpand = expand (wordToPico . unBySecond)

expand :: (b -> a) -> a -> Set b -> [a]
expand func def bys = if S.null bys then pure def else map func (S.toList bys)

expandM :: (b -> Maybe a) -> a -> Set b -> [a]
expandM func def bys = if S.null bys then pure def else mapMaybe func (S.toList bys)

expandL :: (b -> [a]) -> a -> Set b -> [a]
expandL func def bys = if S.null bys then pure def else concatMap func (S.toList bys)

filterSetPos :: Set BySetPos -> [a] -> [a]
filterSetPos poss values =
  map snd (filter (limitBy func poss) (zip [1 ..] values))
  where
    len = length values
    func (i, _) (BySetPos pos) =
      let toNegative positive = negate $ len - positive + 1
       in i == pos || toNegative i == pos

limitBy :: (b -> a -> Bool) -> Set a -> b -> Bool
limitBy func bys b =
  if S.null bys
    then True
    else any (func b) bys

-- | The index of the day among the days of the month with the same weekday,
-- counted from the start and from the end
specificWeekDayIndex :: Time.Day -> (Int, Int)
specificWeekDayIndex d =
  let (y, month, dayOfMonth) = Time.toGregorian d
   in weekDayIndexIn (Time.gregorianMonthLength y month) dayOfMonth

-- | The index of the day among the days of the year with the same weekday,
-- counted from the start and from the end
specificYearWeekDayIndex :: Time.Day -> (Int, Int)
specificYearWeekDayIndex d =
  let (y, dayOfYear) = Time.toOrdinalDate d
   in weekDayIndexIn (if Time.isLeapYear y then 366 else 365) dayOfYear

-- | Days with the same weekday are seven days apart, so the index of a day
-- among them follows from its distance to either end of the period.
weekDayIndexIn :: Int -> Int -> (Int, Int)
weekDayIndexIn periodLength dayNumber =
  ( (dayNumber - 1) `div` 7 + 1,
    negate ((periodLength - dayNumber) `div` 7 + 1)
  )

-- Quadruples: Time.Day, Positive index, negative index, day of week
daysOfMonth :: Integer -> Int -> [(Time.Day, Int, Int, Time.DayOfWeek)]
daysOfMonth year month = map go daysOfThisMonth
  where
    firstDayOfTheMonth = Time.fromGregorian year month 1
    lastDayOfTheMonth = Time.fromGregorian year month 31 -- Will be clipped
    days = [firstDayOfTheMonth .. lastDayOfTheMonth]
    daysOfThisMonth = numberWeekdays days
    numberOfThisWeekDayInTheMonth wd = fromMaybe 1 $ M.lookup wd $ count $ map Time.dayOfWeek days
    go :: (Time.Day, (Time.DayOfWeek, Int)) -> (Time.Day, Int, Int, Time.DayOfWeek)
    go (d, (dow, p)) =
      let n = negate $ numberOfThisWeekDayInTheMonth dow - p + 1
       in (d, p, n, dow)

numberWeekdays :: [Time.Day] -> [(Time.Day, (Time.DayOfWeek, Int))]
numberWeekdays = go M.empty
  where
    go _ [] = []
    go m (d_ : ds) =
      let dow = Time.dayOfWeek d_
          (mv, m') =
            M.insertLookupWithKey
              (\_ new old -> new + old) -- If found, just increment
              dow
              1 -- If not found, insert 1
              m
       in (d_, (dow, maybe 1 succ mv)) : go m' ds

count :: forall a. (Ord a) => [a] -> Map a Int
count = foldl' go M.empty
  where
    go :: Map a Int -> a -> Map a Int
    go m a = M.alter go2 a m
    go2 :: Maybe Int -> Maybe Int
    go2 = \case
      Nothing -> Just 1
      Just i -> Just $ i + 1

-- | A 'Pico' holds every whole number exactly.
wordToPico :: Word -> Pico
wordToPico = fromIntegral

-- | A 'Time.NominalDiffTime' holds every whole number of seconds exactly.
integerToNominalDiffTime :: Integer -> Time.NominalDiffTime
integerToNominalDiffTime = fromInteger
