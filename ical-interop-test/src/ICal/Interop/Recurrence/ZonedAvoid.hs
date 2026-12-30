{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Changes to calendars that avoid bugs in how implementations convert local
-- times to UTC, for the exclusions of more than one implementation.
module ICal.Interop.Recurrence.ZonedAvoid
  ( gapExclusion,
    repeatedTimeExclusion,
    gapStartExclusion,
    withLaterUntilOfObservances,
    withoutChangeOfRulesAfter,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import Data.Text (Text)
import Data.Time (Day, fromGregorian, toGregorian)
import ICal
import ICal.Interop.Exclusion

-- | For implementations that use the offset after the gap.
--
-- [RFC 5545 section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- If the local time described does not occur (when
-- changing from standard to daylight time), the DATE-TIME value is
-- interpreted using the UTC offset before the gap in local times.
-- @
gapExclusion :: Exclusion
gapExclusion =
  exclusion
    "local times that do not occur"
    (changes (inNewYork ["DTSTART;TZID=Test:20200307T023000", "RRULE:FREQ=DAILY"]) :| [])
    (withoutStarts isInGap)

-- | For implementations that use the second occurrence.
--
-- [RFC 5545 section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- If, based on the definition of the referenced time zone, the local
-- time described occurs more than once (when changing from daylight
-- to standard time), the DATE-TIME value refers to the first
-- occurrence of the referenced time.
-- @
repeatedTimeExclusion :: Exclusion
repeatedTimeExclusion =
  exclusion
    "local times that occur twice"
    (changes (inNewYork ["DTSTART;TZID=Test:20201031T013000", "RRULE:FREQ=DAILY"]) :| [])
    (withoutStarts occursTwice)

inNewYork :: [Text] -> Text
inNewYork =
  withTimeZone
    [ "BEGIN:DAYLIGHT",
      "DTSTART:19700308T020000",
      "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU",
      "TZOFFSETFROM:-0500",
      "TZOFFSETTO:-0400",
      "END:DAYLIGHT",
      "BEGIN:STANDARD",
      "DTSTART:19701101T020000",
      "RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU",
      "TZOFFSETFROM:-0400",
      "TZOFFSETTO:-0500",
      "END:STANDARD"
    ]

-- | For implementations that recur from the time that they read a DTSTART as,
-- if the DTSTART is a local time that does not occur.
gapStartExclusion :: Exclusion
gapStartExclusion =
  exclusion
    "a DTSTART that does not occur"
    (changes (inNewYork ["DTSTART;TZID=Test:20200308T023000", "RRULE:FREQ=DAILY"]) :| [])
    (withoutStarts (\observance localTime -> isInGap observance localTime && isInMonthOfOnset observance localTime))

-- | Whether the time of day does not occur on a day with an onset of the
-- observance.
isInGap :: Observance -> WholeLocalTime -> Bool
isInGap observance localTime =
  let onset = secondOfDay (observanceDateTimeStart observance)
   in onset <= secondOfDay localTime && secondOfDay localTime < onset + offsetChange observance

-- | Whether the time of day occurs twice on a day with an onset of the
-- observance.
occursTwice :: Observance -> WholeLocalTime -> Bool
occursTwice observance localTime =
  let onset = secondOfDay (observanceDateTimeStart observance)
   in onset + offsetChange observance <= secondOfDay localTime && secondOfDay localTime < onset

isInMonthOfOnset :: Observance -> WholeLocalTime -> Bool
isInMonthOfOnset observance localTime =
  let monthOf :: WholeLocalTime -> Int
      monthOf (WholeLocalTime day _) = let (_, month, _) = toGregorian day in month
   in monthOf (observanceDateTimeStart observance) == monthOf localTime

-- | By how many seconds an onset moves the local time.
offsetChange :: Observance -> Integer
offsetChange Observance {..} =
  let TimeZoneOffsetTo (UTCOffset to) = observanceTimeZoneOffsetTo
      TimeZoneOffsetFrom (UTCOffset from) = observanceTimeZoneOffsetFrom
   in toInteger to - toInteger from

-- | Move the starts of events that relate to an observance like this to noon,
-- which is far from the onsets that we generate.
withoutStarts :: (Observance -> WholeLocalTime -> Bool) -> Calendar -> Calendar
withoutStarts isAvoided calendar =
  let observances = concatMap (map observanceOf . S.toList . timeZoneObservances) (calendarTimeZones calendar)
      moveStart :: DateTimeStart -> DateTimeStart
      moveStart = \case
        DateTimeStartDate date -> DateTimeStartDate date
        DateTimeStartDateTime dateTime -> DateTimeStartDateTime (moveDateTime dateTime)
      moveDateTime :: DateTime -> DateTime
      moveDateTime = \case
        DateTimeFloating localTime -> DateTimeFloating localTime
        DateTimeUTC utcTime -> DateTimeUTC utcTime
        DateTimeZoned tzid localTime ->
          DateTimeZoned tzid $
            if any (`isAvoided` localTime) observances
              then atNoon localTime
              else localTime
      moveEvent :: Event -> Event
      moveEvent event = event {eventDateTimeStart = moveStart <$> eventDateTimeStart event}
   in calendar {calendarEvents = map moveEvent (calendarEvents calendar)}

atNoon :: WholeLocalTime -> WholeLocalTime
atNoon (WholeLocalTime day _) = WholeLocalTime day (WholeTimeOfDay 12 0 0)

secondOfDay :: WholeLocalTime -> Integer
secondOfDay localTime@(WholeLocalTime day _) =
  diffLocalTimeSeconds localTime (WholeLocalTime day wholeMidnight)

-- | For implementations that take the UNTIL of an observance as a local time.
--
-- The rules that we generate for observances have one onset per year, so a day
-- later includes the last one in any time zone, and no other.
withLaterUntilOfObservances :: Calendar -> Calendar
withLaterUntilOfObservances =
  overObservances $
    map
      ( overRules
          ( \rule -> case recurrenceRuleUntilCount rule of
              Just (Left (UntilDateTimeUTC untilTime)) ->
                rule {recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (addSecondsToUTCTime (24 * 60 * 60) untilTime)))}
              _ -> rule
          )
      )

-- | For time zones whose rules change after the given year: keep the first
-- rules, without an end.
withoutChangeOfRulesAfter :: Integer -> Calendar -> Calendar
withoutChangeOfRulesAfter year =
  overObservances $ \observances ->
    let endsLater :: RecurrenceRule -> Bool
        endsLater rule = case recurrenceRuleUntilCount rule of
          Just (Left until_) -> untilDay until_ > fromGregorian year 12 31
          Just (Right _) -> False
          Nothing -> False
        hasLaterEnd :: TimeZoneObservance -> Bool
        hasLaterEnd = any endsLater . observanceRecurrenceRules . observanceOf
     in if any hasLaterEnd observances
          then map (overRules (\rule -> rule {recurrenceRuleUntilCount = Nothing})) (filter hasLaterEnd observances)
          else observances

untilDay :: Until -> Day
untilDay = \case
  UntilDate (Date day) -> day
  UntilDateTimeFloating (WholeLocalTime day _) -> day
  UntilDateTimeUTC (WholeUTCTime day _) -> day

overObservances :: ([TimeZoneObservance] -> [TimeZoneObservance]) -> Calendar -> Calendar
overObservances f calendar =
  let overTimeZone :: TimeZone -> TimeZone
      overTimeZone timeZone =
        timeZone {timeZoneObservances = S.fromList (f (S.toList (timeZoneObservances timeZone)))}
   in calendar {calendarTimeZones = map overTimeZone (calendarTimeZones calendar)}

overRules :: (RecurrenceRule -> RecurrenceRule) -> TimeZoneObservance -> TimeZoneObservance
overRules f =
  let overObservance :: Observance -> Observance
      overObservance observance =
        observance {observanceRecurrenceRules = S.map f (observanceRecurrenceRules observance)}
   in \case
        TimeZoneObservanceStandard (Standard observance) -> TimeZoneObservanceStandard (Standard (overObservance observance))
        TimeZoneObservanceDaylight (Daylight observance) -> TimeZoneObservanceDaylight (Daylight (overObservance observance))

observanceOf :: TimeZoneObservance -> Observance
observanceOf = \case
  TimeZoneObservanceStandard (Standard observance) -> observance
  TimeZoneObservanceDaylight (Daylight observance) -> observance
