{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-unused-pattern-binds #-}

-- | Make the values in a calendar fit its VTIMEZONEs, which are the list of
-- time zones.
--
-- A value in a time zone without a VTIMEZONE becomes floating, and a second 60
-- that is not a leap second at any offset of its VTIMEZONE becomes the second
-- 59.
module ICal.Component.InKnownTimeZones
  ( eventInKnownTimeZonesP,
    todoInKnownTimeZonesP,
    journalInKnownTimeZonesP,
    freeBusyInKnownTimeZonesP,
    timeZoneInKnownTimeZonesP,
    alarmInKnownTimeZonesP,
    otherPropertiesInKnownTimeZonesP,
    dateTimeInKnownTimeZonesP,
  )
where

import Conformance
import Control.Monad
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import Data.Void
import ICal.Component.Alarm
import ICal.Component.Class
import ICal.Component.Event
import ICal.Component.FreeBusy
import ICal.Component.Journal
import ICal.Component.TimeZone
import ICal.Component.Todo
import ICal.ContentLine (ContentLineName)
import ICal.Parameter (TimeZoneIdentifierParam)
import ICal.Property
import ICal.Property.Other
import ICal.PropertyType
import ICal.WholeTime

eventInKnownTimeZonesP :: [TimeZone] -> Event -> Conform Void CalendarParseFixableError Void Event
eventInKnownTimeZonesP timeZones event = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Event _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  start <- mapM (dateTimeStartInKnownTimeZonesP timeZones) (eventDateTimeStart event)
  recurrenceIdentifier <- mapM (recurrenceIdentifierInKnownTimeZonesP timeZones) (eventRecurrenceIdentifier event)
  endOrDuration <- mapM (either (fmap Left . dateTimeEndInKnownTimeZonesP timeZones) (pure . Right)) (eventDateTimeEndDuration event)
  exceptionDateTimes <- fmap S.fromList . mapM (exceptionDateTimesInKnownTimeZonesP timeZones) . S.toList $ eventExceptionDateTimes event
  recurrenceDateTimes <- fmap S.fromList . mapM (recurrenceDateTimesInKnownTimeZonesP timeZones) . S.toList $ eventRecurrenceDateTimes event
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZones (eventOtherProperties event)
  alarms <- mapM (alarmInKnownTimeZonesP timeZones) (eventAlarms event)
  pure
    event
      { eventDateTimeStart = start,
        eventRecurrenceIdentifier = recurrenceIdentifier,
        eventDateTimeEndDuration = endOrDuration,
        eventExceptionDateTimes = exceptionDateTimes,
        eventRecurrenceDateTimes = recurrenceDateTimes,
        eventOtherProperties = otherProperties,
        eventAlarms = alarms
      }

todoInKnownTimeZonesP :: [TimeZone] -> Todo -> Conform Void CalendarParseFixableError Void Todo
todoInKnownTimeZonesP timeZones todo = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Todo _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  start <- mapM (dateTimeStartInKnownTimeZonesP timeZones) (todoDateTimeStart todo)
  recurrenceIdentifier <- mapM (recurrenceIdentifierInKnownTimeZonesP timeZones) (todoRecurrenceIdentifier todo)
  dueOrDuration <- mapM (either (fmap Left . dateTimeDueInKnownTimeZonesP timeZones) (pure . Right)) (todoDateTimeDueDuration todo)
  exceptionDateTimes <- fmap S.fromList . mapM (exceptionDateTimesInKnownTimeZonesP timeZones) . S.toList $ todoExceptionDateTimes todo
  recurrenceDateTimes <- fmap S.fromList . mapM (recurrenceDateTimesInKnownTimeZonesP timeZones) . S.toList $ todoRecurrenceDateTimes todo
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZones (todoOtherProperties todo)
  alarms <- mapM (alarmInKnownTimeZonesP timeZones) (todoAlarms todo)
  pure
    todo
      { todoDateTimeStart = start,
        todoRecurrenceIdentifier = recurrenceIdentifier,
        todoDateTimeDueDuration = dueOrDuration,
        todoExceptionDateTimes = exceptionDateTimes,
        todoRecurrenceDateTimes = recurrenceDateTimes,
        todoOtherProperties = otherProperties,
        todoAlarms = alarms
      }

journalInKnownTimeZonesP :: [TimeZone] -> Journal -> Conform Void CalendarParseFixableError Void Journal
journalInKnownTimeZonesP timeZones journal = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Journal _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  start <- mapM (dateTimeStartInKnownTimeZonesP timeZones) (journalDateTimeStart journal)
  recurrenceIdentifier <- mapM (recurrenceIdentifierInKnownTimeZonesP timeZones) (journalRecurrenceIdentifier journal)
  exceptionDateTimes <- fmap S.fromList . mapM (exceptionDateTimesInKnownTimeZonesP timeZones) . S.toList $ journalExceptionDateTimes journal
  recurrenceDateTimes <- fmap S.fromList . mapM (recurrenceDateTimesInKnownTimeZonesP timeZones) . S.toList $ journalRecurrenceDateTimes journal
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZones (journalOtherProperties journal)
  pure
    journal
      { journalDateTimeStart = start,
        journalRecurrenceIdentifier = recurrenceIdentifier,
        journalExceptionDateTimes = exceptionDateTimes,
        journalRecurrenceDateTimes = recurrenceDateTimes,
        journalOtherProperties = otherProperties
      }

freeBusyInKnownTimeZonesP :: [TimeZone] -> FreeBusy -> Conform Void CalendarParseFixableError Void FreeBusy
freeBusyInKnownTimeZonesP timeZones freeBusy = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let FreeBusy _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZones (freebusyOtherProperties freeBusy)
  pure
    freeBusy {freebusyOtherProperties = otherProperties}

timeZoneInKnownTimeZonesP :: [TimeZone] -> TimeZone -> Conform Void CalendarParseFixableError Void TimeZone
timeZoneInKnownTimeZonesP timeZones timeZone = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let TimeZone _ _ _ _ _ _ _ _ _ = undefined
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZones (timeZoneOtherProperties timeZone)
  observances <- fmap S.fromList . mapM (timeZoneObservanceInKnownTimeZonesP timeZones) . S.toList $ timeZoneObservances timeZone
  pure
    timeZone
      { timeZoneOtherProperties = otherProperties,
        timeZoneObservances = observances
      }

timeZoneObservanceInKnownTimeZonesP :: [TimeZone] -> TimeZoneObservance -> Conform Void CalendarParseFixableError Void TimeZoneObservance
timeZoneObservanceInKnownTimeZonesP timeZones = \case
  TimeZoneObservanceStandard (Standard observance) -> TimeZoneObservanceStandard . Standard <$> observanceInKnownTimeZonesP timeZones observance
  TimeZoneObservanceDaylight (Daylight observance) -> TimeZoneObservanceDaylight . Daylight <$> observanceInKnownTimeZonesP timeZones observance

observanceInKnownTimeZonesP :: [TimeZone] -> Observance -> Conform Void CalendarParseFixableError Void Observance
observanceInKnownTimeZonesP timeZones observance = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Observance _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  exceptionDateTimes <- fmap S.fromList . mapM (exceptionDateTimesInKnownTimeZonesP timeZones) . S.toList $ observanceExceptionDateTimes observance
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZones (observanceOtherProperties observance)
  pure
    observance
      { observanceExceptionDateTimes = exceptionDateTimes,
        observanceOtherProperties = otherProperties
      }

alarmInKnownTimeZonesP :: [TimeZone] -> Alarm -> Conform Void CalendarParseFixableError Void Alarm
alarmInKnownTimeZonesP timeZones alarm = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Alarm _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZones (alarmOtherProperties alarm)
  pure alarm {alarmOtherProperties = otherProperties}

otherPropertiesInKnownTimeZonesP :: [TimeZone] -> Map ContentLineName (NonEmpty OtherProperty) -> Conform Void CalendarParseFixableError Void (Map ContentLineName (NonEmpty OtherProperty))
otherPropertiesInKnownTimeZonesP timeZones = mapM (mapM (otherPropertyInKnownTimeZonesP timeZones))

otherPropertyInKnownTimeZonesP :: [TimeZone] -> OtherProperty -> Conform Void CalendarParseFixableError Void OtherProperty
otherPropertyInKnownTimeZonesP timeZones otherProperty = case otherPropertyValue otherProperty of
  OtherPropertyValueDateTime dateTime -> do
    new <- dateTimeInKnownTimeZonesP timeZones dateTime
    pure $ otherProperty {otherPropertyValue = OtherPropertyValueDateTime new}
  OtherPropertyValuePeriod period -> do
    new <- NE.head <$> periodsInKnownTimeZonesP timeZones (period :| [])
    pure $ otherProperty {otherPropertyValue = OtherPropertyValuePeriod new}
  OtherPropertyValueTime time -> do
    new <- timeInKnownTimeZonesP timeZones time
    pure $ otherProperty {otherPropertyValue = OtherPropertyValueTime new}
  OtherPropertyValueBinary _ -> pure otherProperty
  OtherPropertyValueBoolean _ -> pure otherProperty
  OtherPropertyValueCalendarAddress _ -> pure otherProperty
  OtherPropertyValueDate _ -> pure otherProperty
  OtherPropertyValueDuration _ -> pure otherProperty
  OtherPropertyValueFloat _ -> pure otherProperty
  OtherPropertyValueInteger _ -> pure otherProperty
  OtherPropertyValueRecur _ -> pure otherProperty
  OtherPropertyValueText _ -> pure otherProperty
  OtherPropertyValueURI _ -> pure otherProperty
  OtherPropertyValueUTCOffset _ -> pure otherProperty
  OtherPropertyValueUID _ -> pure otherProperty
  OtherPropertyValueXMLReference _ -> pure otherProperty
  OtherPropertyValueOther _ _ -> pure otherProperty

dateTimeStartInKnownTimeZonesP :: [TimeZone] -> DateTimeStart -> Conform Void CalendarParseFixableError Void DateTimeStart
dateTimeStartInKnownTimeZonesP timeZones dateTimeStart = case dateTimeStart of
  DateTimeStartDate _ -> pure dateTimeStart
  DateTimeStartDateTime dt -> DateTimeStartDateTime <$> dateTimeInKnownTimeZonesP timeZones dt

dateTimeEndInKnownTimeZonesP :: [TimeZone] -> DateTimeEnd -> Conform Void CalendarParseFixableError Void DateTimeEnd
dateTimeEndInKnownTimeZonesP timeZones dateTimeEnd = case dateTimeEnd of
  DateTimeEndDate _ -> pure dateTimeEnd
  DateTimeEndDateTime dt -> DateTimeEndDateTime <$> dateTimeInKnownTimeZonesP timeZones dt

dateTimeDueInKnownTimeZonesP :: [TimeZone] -> DateTimeDue -> Conform Void CalendarParseFixableError Void DateTimeDue
dateTimeDueInKnownTimeZonesP timeZones dateTimeDue = case dateTimeDue of
  DateTimeDueDate _ -> pure dateTimeDue
  DateTimeDueDateTime dt -> DateTimeDueDateTime <$> dateTimeInKnownTimeZonesP timeZones dt

recurrenceIdentifierInKnownTimeZonesP :: [TimeZone] -> RecurrenceIdentifier -> Conform Void CalendarParseFixableError Void RecurrenceIdentifier
recurrenceIdentifierInKnownTimeZonesP timeZones recurrenceIdentifier = case recurrenceIdentifier of
  RecurrenceIdentifierDate _ _ -> pure recurrenceIdentifier
  RecurrenceIdentifierDateTime range dt -> RecurrenceIdentifierDateTime range <$> dateTimeInKnownTimeZonesP timeZones dt

exceptionDateTimesInKnownTimeZonesP :: [TimeZone] -> ExceptionDateTimes -> Conform Void CalendarParseFixableError Void ExceptionDateTimes
exceptionDateTimesInKnownTimeZonesP timeZones exceptionDateTimes = case exceptionDateTimes of
  ExceptionDateTimes dts -> ExceptionDateTimes <$> dateTimesInKnownTimeZonesP timeZones dts
  ExceptionDateTimesDates _ -> pure exceptionDateTimes

recurrenceDateTimesInKnownTimeZonesP :: [TimeZone] -> RecurrenceDateTimes -> Conform Void CalendarParseFixableError Void RecurrenceDateTimes
recurrenceDateTimesInKnownTimeZonesP timeZones recurrenceDateTimes = case recurrenceDateTimes of
  RecurrenceDateTimes dts -> RecurrenceDateTimes <$> dateTimesInKnownTimeZonesP timeZones dts
  RecurrenceDateTimesDates _ -> pure recurrenceDateTimes
  RecurrenceDateTimesPeriods periods -> RecurrenceDateTimesPeriods . NES.fromList <$> periodsInKnownTimeZonesP timeZones (NES.toList periods)

dateTimeInKnownTimeZonesP :: [TimeZone] -> DateTime -> Conform Void CalendarParseFixableError Void DateTime
dateTimeInKnownTimeZonesP timeZones dateTime = case dateTime of
  DateTimeFloating _ -> pure dateTime
  DateTimeUTC _ -> pure dateTime
  DateTimeZoned tzid lt -> do
    mTimeZone <- knownTimeZoneP timeZones tzid
    case mTimeZone of
      Nothing -> pure $ DateTimeFloating lt
      Just timeZone -> DateTimeZoned tzid <$> localTimeInTimeZoneP timeZone tzid lt

-- | The date-times of one property share their time zone, so this reports only
-- once that it has no VTIMEZONE.
dateTimesInKnownTimeZonesP :: [TimeZone] -> DateTimes -> Conform Void CalendarParseFixableError Void DateTimes
dateTimesInKnownTimeZonesP timeZones dateTimes = case dateTimeTimeZone (NES.findMin (unDateTimes dateTimes)) of
  Nothing -> pure dateTimes
  Just tzid -> do
    mTimeZone <- knownTimeZoneP timeZones tzid
    let floatingDateTime :: DateTime -> DateTime
        floatingDateTime dateTime = case dateTime of
          DateTimeFloating _ -> dateTime
          DateTimeUTC _ -> dateTime
          DateTimeZoned _ localTime -> DateTimeFloating localTime
    case mTimeZone of
      Nothing -> pure $ DateTimes (NES.map floatingDateTime (unDateTimes dateTimes))
      Just _ -> DateTimes . NES.fromList <$> mapM (dateTimeInKnownTimeZonesP timeZones) (NES.toList (unDateTimes dateTimes))

-- | The periods of one property share their time zone, so this reports only once
-- that it has no VTIMEZONE.
periodsInKnownTimeZonesP :: [TimeZone] -> NonEmpty Period -> Conform Void CalendarParseFixableError Void (NonEmpty Period)
periodsInKnownTimeZonesP timeZones periods = case periodTimeZone (NE.head periods) of
  Nothing -> pure periods
  Just tzid -> do
    mTimeZone <- knownTimeZoneP timeZones tzid
    let floatingPeriod :: Period -> Period
        floatingPeriod period = case period of
          PeriodFloating _ -> period
          PeriodUTC _ -> period
          PeriodZoned _ localPeriod -> PeriodFloating localPeriod
    case mTimeZone of
      Nothing -> pure $ NE.map floatingPeriod periods
      Just timeZone -> mapM (periodInTimeZoneP timeZone) periods

periodInTimeZoneP :: TimeZone -> Period -> Conform Void CalendarParseFixableError Void Period
periodInTimeZoneP timeZone period = case period of
  PeriodFloating _ -> pure period
  PeriodUTC _ -> pure period
  PeriodZoned tzid localPeriod -> PeriodZoned tzid <$> localPeriodInTimeZoneP timeZone tzid localPeriod

-- | Only a period of one second can become empty: one from a second 59 to the
-- second 60 after it.
-- It gets that second as its duration, because leaving it out would lose its
-- start too.
localPeriodInTimeZoneP :: TimeZone -> TimeZoneIdentifierParam -> LocalPeriod -> Conform Void CalendarParseFixableError Void LocalPeriod
localPeriodInTimeZoneP timeZone tzid period = case period of
  LocalPeriodStartDuration start duration -> do
    newStart <- localTimeInTimeZoneP timeZone tzid start
    pure $ LocalPeriodStartDuration newStart duration
  LocalPeriodStartEnd start end -> do
    newStart <- localTimeInTimeZoneP timeZone tzid start
    newEnd <- localTimeInTimeZoneP timeZone tzid end
    if newStart < newEnd
      then pure $ LocalPeriodStartEnd newStart newEnd
      else do
        let new :: LocalPeriod
            new = LocalPeriodStartDuration newStart $ DurationTime $ DurTime SignPositive 0 0 1
        emitFixableError $ CalendarParseFixableErrorPeriodEndReadAsDuration tzid period new
        pure new

timeInKnownTimeZonesP :: [TimeZone] -> Time -> Conform Void CalendarParseFixableError Void Time
timeInKnownTimeZonesP timeZones time = case time of
  TimeFloating _ -> pure time
  TimeUTC _ -> pure time
  TimeZoned tzid tod -> do
    mTimeZone <- knownTimeZoneP timeZones tzid
    -- Without a date, there is no telling whether a second 60 is a leap second,
    -- because that depends on the offset on that date.
    pure $ if isJust mTimeZone then time else TimeFloating tod

-- | The VTIMEZONE for this time zone, and report it if the calendar has none
knownTimeZoneP :: [TimeZone] -> TimeZoneIdentifierParam -> Conform Void CalendarParseFixableError Void (Maybe TimeZone)
knownTimeZoneP timeZones tzid = do
  let mTimeZone :: Maybe TimeZone
      mTimeZone = lookupTimeZone tzid timeZones
  when (isNothing mTimeZone) $ emitFixableError $ CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid
  pure mTimeZone

-- | Read a second 60 that is not a leap second at any offset of the time zone
-- as the second 59.
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- Implementations that do not support leap seconds SHOULD interpret
-- the second 60 as equivalent to the second 59.
-- @
localTimeInTimeZoneP :: TimeZone -> TimeZoneIdentifierParam -> WholeLocalTime -> Conform Void CalendarParseFixableError Void WholeLocalTime
localTimeInTimeZoneP timeZone tzid localTime =
  if timeZoneAllowsLocalTime timeZone localTime
    then pure localTime
    else do
      emitFixableError $ CalendarParseFixableErrorNotLeapSecond tzid localTime
      pure $ interpretLeapSecond localTime
