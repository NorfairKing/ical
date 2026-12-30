{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Generators of calendars that convert local times to UTC by a VTIMEZONE.
module ICal.Interop.Recurrence.ZonedGen
  ( genZonedCalendar,
  )
where

import Data.Set (Set)
import qualified Data.Set as S
import Data.Time (Day, DayOfWeek (..), addDays, dayOfWeek, dayOfWeekDiff, fromGregorian, gregorianMonthLength, utc)
import ICal
import Test.QuickCheck

-- | A calendar with one event in a time zone with daylight saving time, which
-- recurs often enough to have instances around an onset.
--
-- The rule is simple, because this is about the conversion of its instances to
-- UTC.
genZonedCalendar :: Gen Calendar
genZonedCalendar = do
  observances <- genObservances
  day <- (`addDays` fromGregorian (firstYear + 2) 1 1) <$> choose (0, 60 * 365)
  timeOfDay <- WholeTimeOfDay <$> choose (0, 5) <*> elements [0, 15, 30, 45] <*> pure 0
  ruleFrequency <- elements [FrequencyDaily, FrequencyWeekly]
  interval <- Interval <$> choose (1, 3)
  let start = DateTimeZoned (TimeZoneIdentifierParam "Test") (WholeLocalTime day timeOfDay)
  let stamp = DateTimeStamp (WholeUTCTime (fromGregorian 2000 1 1) 0)
  pure
    (makeCalendar (ProductIdentifier "-//Example//Example//EN"))
      { calendarTimeZones = [makeTimeZone (TimeZoneIdentifier "Test") observances],
        calendarEvents =
          [ (makeEvent (UID "0") stamp)
              { eventDateTimeStart = Just (DateTimeStartDateTime start),
                eventRecurrenceRules =
                  S.singleton (makeRecurrenceRule ruleFrequency) {recurrenceRuleInterval = interval}
              }
          ]
      }

-- | The first year with onsets.
--
-- Events start later than that, because the RFC does not define the offset
-- before the first onset.
--
-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- The offset to apply at any
-- given time is found by locating the observance that has the last
-- onset date and time before the time in question, and using the
-- offset value from that observance.
-- @
firstYear :: Integer
firstYear = 1970

-- | A time zone with one onset in the first half of each year and one in the
-- second half, for either hemisphere.
genObservances :: Gen (Set TimeZoneObservance)
genObservances = do
  -- Current offsets are from -12:00 to +14:00, in quarters of an hour.
  -- Local mean time, which old dates are in, also has seconds.
  standardOffset <-
    frequency
      [ (3, (* (15 * 60)) <$> choose (-48, 48)),
        (1, choose (-(12 * 60 * 60), 12 * 60 * 60))
      ]
  saving <- elements [30 * 60, 60 * 60, 120 * 60]
  let standard = UTCOffset standardOffset
  let daylight = UTCOffset (standardOffset + saving)
  hemisphere <- elements [HemisphereNorthern, HemisphereSouthern]
  let genEra :: Integer -> Maybe Integer -> Gen [TimeZoneObservance]
      genEra from mTo = do
        early <- genYearlyOnset [MonthMarch, MonthApril, MonthMay]
        late <- genYearlyOnset [MonthSeptember, MonthOctober, MonthNovember]
        let (daylightOnset, standardOnset) = case hemisphere of
              HemisphereNorthern -> (early, late)
              HemisphereSouthern -> (late, early)
        pure
          [ TimeZoneObservanceDaylight (Daylight (observance daylightOnset from mTo standard daylight)),
            TimeZoneObservanceStandard (Standard (observance standardOnset from mTo daylight standard))
          ]
  S.fromList
    <$> oneof
      [ genEra firstYear Nothing,
        -- Time zones that changed their rules, as in the United States in 2007.
        do
          lastYear <- choose (firstYear + 2, 2037)
          (<>) <$> genEra firstYear (Just lastYear) <*> genEra (lastYear + 1) Nothing
      ]

data Hemisphere
  = -- | Daylight saving time starts in the first half of the year
    HemisphereNorthern
  | -- | Daylight saving time starts in the second half of the year
    HemisphereSouthern

-- | An onset like "the second Sunday of March, at 02:00".
data YearlyOnset = YearlyOnset
  { yearlyOnsetMonth :: !Month,
    -- | Counted from the end of the month if it is negative
    yearlyOnsetWeek :: !Int,
    yearlyOnsetDayOfWeek :: !DayOfWeek,
    yearlyOnsetTimeOfDay :: !WholeTimeOfDay
  }

genYearlyOnset :: [Month] -> Gen YearlyOnset
genYearlyOnset months =
  YearlyOnset
    <$> elements months
    <*> elements [1, 2, 3, 4, -1]
    <*> elements [Monday, Tuesday, Wednesday, Thursday, Friday, Saturday, Sunday]
    <*> (WholeTimeOfDay <$> choose (0, 4) <*> elements [0, 30] <*> pure 0)

observance :: YearlyOnset -> Integer -> Maybe Integer -> UTCOffset -> UTCOffset -> Observance
observance onset@YearlyOnset {..} from mTo offsetFrom offsetTo =
  let localOnset :: Integer -> WholeLocalTime
      localOnset year = WholeLocalTime (onsetDay onset year) yearlyOnsetTimeOfDay
      rule =
        (makeRecurrenceRule FrequencyYearly)
          { recurrenceRuleUntilCount = Left . untilOnset offsetFrom . localOnset <$> mTo,
            recurrenceRuleByMonth = S.singleton (ByMonth yearlyOnsetMonth),
            recurrenceRuleByDay = S.singleton (ByDaySpecific yearlyOnsetWeek yearlyOnsetDayOfWeek)
          }
   in (makeObservance (localOnset from) (TimeZoneOffsetFrom offsetFrom) (TimeZoneOffsetTo offsetTo))
        { observanceRecurrenceRules = S.singleton rule
        }

-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- If observance is known to have an effective end date, the "UNTIL" recurrence
-- rule parameter MUST be used to specify the last valid onset of this
-- observance (i.e., the UNTIL DATE-TIME will be equal to the last instance
-- generated by the recurrence pattern).  It MUST be specified in UTC time.
-- @
untilOnset :: UTCOffset -> WholeLocalTime -> Until
untilOnset (UTCOffset offset) = UntilDateTimeUTC . wholeLocalTimeToUTC utc . addSecondsToLocalTime (negate (toInteger offset))

onsetDay :: YearlyOnset -> Integer -> Day
onsetDay YearlyOnset {..} year =
  let month = monthToMonthNo yearlyOnsetMonth
      firstOfMonth = fromGregorian year month 1
      lastOfMonth = fromGregorian year month (gregorianMonthLength year month)
      daysAfter :: DayOfWeek -> DayOfWeek -> Integer
      daysAfter later earlier = toInteger (dayOfWeekDiff later earlier)
      weeks = 7 * toInteger yearlyOnsetWeek
   in if yearlyOnsetWeek > 0
        then addDays (daysAfter yearlyOnsetDayOfWeek (dayOfWeek firstOfMonth) + weeks - 7) firstOfMonth
        else addDays (weeks + 7 - daysAfter (dayOfWeek lastOfMonth) yearlyOnsetDayOfWeek) lastOfMonth
