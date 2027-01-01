{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-unused-pattern-binds #-}

-- | Make the values in a calendar floating that are in a time zone for which the
-- calendar has no VTIMEZONE.
--
-- The list of time zone identifiers holds the TZID of each VTIMEZONE.
module ICal.Component.InKnownTimeZones
  ( eventInKnownTimeZonesP,
    todoInKnownTimeZonesP,
    journalInKnownTimeZonesP,
    freeBusyInKnownTimeZonesP,
    timeZoneInKnownTimeZonesP,
    alarmInKnownTimeZonesP,
    otherPropertiesInKnownTimeZonesP,
  )
where

import Conformance
import Control.Monad
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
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

eventInKnownTimeZonesP :: [TimeZoneIdentifier] -> Event -> Conform Void CalendarParseFixableError Void Event
eventInKnownTimeZonesP timeZoneIdentifiers event = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Event _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  start <- mapM (dateTimeStartInKnownTimeZonesP timeZoneIdentifiers) (eventDateTimeStart event)
  recurrenceIdentifier <- mapM (recurrenceIdentifierInKnownTimeZonesP timeZoneIdentifiers) (eventRecurrenceIdentifier event)
  endOrDuration <- mapM (either (fmap Left . dateTimeEndInKnownTimeZonesP timeZoneIdentifiers) (pure . Right)) (eventDateTimeEndDuration event)
  exceptionDateTimes <- fmap S.fromList . mapM (exceptionDateTimesInKnownTimeZonesP timeZoneIdentifiers) . S.toList $ eventExceptionDateTimes event
  recurrenceDateTimes <- fmap S.fromList . mapM (recurrenceDateTimesInKnownTimeZonesP timeZoneIdentifiers) . S.toList $ eventRecurrenceDateTimes event
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZoneIdentifiers (eventOtherProperties event)
  alarms <- mapM (alarmInKnownTimeZonesP timeZoneIdentifiers) (eventAlarms event)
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

todoInKnownTimeZonesP :: [TimeZoneIdentifier] -> Todo -> Conform Void CalendarParseFixableError Void Todo
todoInKnownTimeZonesP timeZoneIdentifiers todo = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Todo _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  start <- mapM (dateTimeStartInKnownTimeZonesP timeZoneIdentifiers) (todoDateTimeStart todo)
  recurrenceIdentifier <- mapM (recurrenceIdentifierInKnownTimeZonesP timeZoneIdentifiers) (todoRecurrenceIdentifier todo)
  dueOrDuration <- mapM (either (fmap Left . dateTimeDueInKnownTimeZonesP timeZoneIdentifiers) (pure . Right)) (todoDateTimeDueDuration todo)
  exceptionDateTimes <- fmap S.fromList . mapM (exceptionDateTimesInKnownTimeZonesP timeZoneIdentifiers) . S.toList $ todoExceptionDateTimes todo
  recurrenceDateTimes <- fmap S.fromList . mapM (recurrenceDateTimesInKnownTimeZonesP timeZoneIdentifiers) . S.toList $ todoRecurrenceDateTimes todo
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZoneIdentifiers (todoOtherProperties todo)
  alarms <- mapM (alarmInKnownTimeZonesP timeZoneIdentifiers) (todoAlarms todo)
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

journalInKnownTimeZonesP :: [TimeZoneIdentifier] -> Journal -> Conform Void CalendarParseFixableError Void Journal
journalInKnownTimeZonesP timeZoneIdentifiers journal = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Journal _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  start <- mapM (dateTimeStartInKnownTimeZonesP timeZoneIdentifiers) (journalDateTimeStart journal)
  recurrenceIdentifier <- mapM (recurrenceIdentifierInKnownTimeZonesP timeZoneIdentifiers) (journalRecurrenceIdentifier journal)
  exceptionDateTimes <- fmap S.fromList . mapM (exceptionDateTimesInKnownTimeZonesP timeZoneIdentifiers) . S.toList $ journalExceptionDateTimes journal
  recurrenceDateTimes <- fmap S.fromList . mapM (recurrenceDateTimesInKnownTimeZonesP timeZoneIdentifiers) . S.toList $ journalRecurrenceDateTimes journal
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZoneIdentifiers (journalOtherProperties journal)
  pure
    journal
      { journalDateTimeStart = start,
        journalRecurrenceIdentifier = recurrenceIdentifier,
        journalExceptionDateTimes = exceptionDateTimes,
        journalRecurrenceDateTimes = recurrenceDateTimes,
        journalOtherProperties = otherProperties
      }

freeBusyInKnownTimeZonesP :: [TimeZoneIdentifier] -> FreeBusy -> Conform Void CalendarParseFixableError Void FreeBusy
freeBusyInKnownTimeZonesP timeZoneIdentifiers freeBusy = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let FreeBusy _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZoneIdentifiers (freebusyOtherProperties freeBusy)
  pure
    freeBusy {freebusyOtherProperties = otherProperties}

timeZoneInKnownTimeZonesP :: [TimeZoneIdentifier] -> TimeZone -> Conform Void CalendarParseFixableError Void TimeZone
timeZoneInKnownTimeZonesP timeZoneIdentifiers timeZone = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let TimeZone _ _ _ _ _ _ _ _ _ = undefined
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZoneIdentifiers (timeZoneOtherProperties timeZone)
  observances <- fmap S.fromList . mapM (timeZoneObservanceInKnownTimeZonesP timeZoneIdentifiers) . S.toList $ timeZoneObservances timeZone
  pure
    timeZone
      { timeZoneOtherProperties = otherProperties,
        timeZoneObservances = observances
      }

timeZoneObservanceInKnownTimeZonesP :: [TimeZoneIdentifier] -> TimeZoneObservance -> Conform Void CalendarParseFixableError Void TimeZoneObservance
timeZoneObservanceInKnownTimeZonesP timeZoneIdentifiers = \case
  TimeZoneObservanceStandard (Standard observance) -> TimeZoneObservanceStandard . Standard <$> observanceInKnownTimeZonesP timeZoneIdentifiers observance
  TimeZoneObservanceDaylight (Daylight observance) -> TimeZoneObservanceDaylight . Daylight <$> observanceInKnownTimeZonesP timeZoneIdentifiers observance

observanceInKnownTimeZonesP :: [TimeZoneIdentifier] -> Observance -> Conform Void CalendarParseFixableError Void Observance
observanceInKnownTimeZonesP timeZoneIdentifiers observance = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Observance _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  exceptionDateTimes <- fmap S.fromList . mapM (exceptionDateTimesInKnownTimeZonesP timeZoneIdentifiers) . S.toList $ observanceExceptionDateTimes observance
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZoneIdentifiers (observanceOtherProperties observance)
  pure
    observance
      { observanceExceptionDateTimes = exceptionDateTimes,
        observanceOtherProperties = otherProperties
      }

alarmInKnownTimeZonesP :: [TimeZoneIdentifier] -> Alarm -> Conform Void CalendarParseFixableError Void Alarm
alarmInKnownTimeZonesP timeZoneIdentifiers alarm = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Alarm _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  otherProperties <- otherPropertiesInKnownTimeZonesP timeZoneIdentifiers (alarmOtherProperties alarm)
  pure alarm {alarmOtherProperties = otherProperties}

otherPropertiesInKnownTimeZonesP :: [TimeZoneIdentifier] -> Map ContentLineName (NonEmpty OtherProperty) -> Conform Void CalendarParseFixableError Void (Map ContentLineName (NonEmpty OtherProperty))
otherPropertiesInKnownTimeZonesP timeZoneIdentifiers = mapM (mapM (otherPropertyInKnownTimeZonesP timeZoneIdentifiers))

otherPropertyInKnownTimeZonesP :: [TimeZoneIdentifier] -> OtherProperty -> Conform Void CalendarParseFixableError Void OtherProperty
otherPropertyInKnownTimeZonesP timeZoneIdentifiers otherProperty = case otherPropertyValue otherProperty of
  OtherPropertyValueDateTime dateTimes -> do
    new <- dateTimesInKnownTimeZonesP timeZoneIdentifiers dateTimes
    pure $ otherProperty {otherPropertyValue = OtherPropertyValueDateTime new}
  OtherPropertyValuePeriod periods -> do
    new <- periodsInKnownTimeZonesP timeZoneIdentifiers periods
    pure $ otherProperty {otherPropertyValue = OtherPropertyValuePeriod new}
  OtherPropertyValueTime times -> do
    new <- timesInKnownTimeZonesP timeZoneIdentifiers times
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

dateTimeStartInKnownTimeZonesP :: [TimeZoneIdentifier] -> DateTimeStart -> Conform Void CalendarParseFixableError Void DateTimeStart
dateTimeStartInKnownTimeZonesP timeZoneIdentifiers dateTimeStart = case dateTimeStart of
  DateTimeStartDate _ -> pure dateTimeStart
  DateTimeStartDateTime dt -> DateTimeStartDateTime <$> dateTimeInKnownTimeZonesP timeZoneIdentifiers dt

dateTimeEndInKnownTimeZonesP :: [TimeZoneIdentifier] -> DateTimeEnd -> Conform Void CalendarParseFixableError Void DateTimeEnd
dateTimeEndInKnownTimeZonesP timeZoneIdentifiers dateTimeEnd = case dateTimeEnd of
  DateTimeEndDate _ -> pure dateTimeEnd
  DateTimeEndDateTime dt -> DateTimeEndDateTime <$> dateTimeInKnownTimeZonesP timeZoneIdentifiers dt

dateTimeDueInKnownTimeZonesP :: [TimeZoneIdentifier] -> DateTimeDue -> Conform Void CalendarParseFixableError Void DateTimeDue
dateTimeDueInKnownTimeZonesP timeZoneIdentifiers dateTimeDue = case dateTimeDue of
  DateTimeDueDate _ -> pure dateTimeDue
  DateTimeDueDateTime dt -> DateTimeDueDateTime <$> dateTimeInKnownTimeZonesP timeZoneIdentifiers dt

recurrenceIdentifierInKnownTimeZonesP :: [TimeZoneIdentifier] -> RecurrenceIdentifier -> Conform Void CalendarParseFixableError Void RecurrenceIdentifier
recurrenceIdentifierInKnownTimeZonesP timeZoneIdentifiers recurrenceIdentifier = case recurrenceIdentifier of
  RecurrenceIdentifierDate _ _ -> pure recurrenceIdentifier
  RecurrenceIdentifierDateTime range dt -> RecurrenceIdentifierDateTime range <$> dateTimeInKnownTimeZonesP timeZoneIdentifiers dt

exceptionDateTimesInKnownTimeZonesP :: [TimeZoneIdentifier] -> ExceptionDateTimes -> Conform Void CalendarParseFixableError Void ExceptionDateTimes
exceptionDateTimesInKnownTimeZonesP timeZoneIdentifiers exceptionDateTimes = case exceptionDateTimes of
  ExceptionDateTimes dts -> ExceptionDateTimes . DateTimes . NES.fromList <$> dateTimesInKnownTimeZonesP timeZoneIdentifiers (NES.toList (unDateTimes dts))
  ExceptionDateTimesDates _ -> pure exceptionDateTimes

recurrenceDateTimesInKnownTimeZonesP :: [TimeZoneIdentifier] -> RecurrenceDateTimes -> Conform Void CalendarParseFixableError Void RecurrenceDateTimes
recurrenceDateTimesInKnownTimeZonesP timeZoneIdentifiers recurrenceDateTimes = case recurrenceDateTimes of
  RecurrenceDateTimes dts -> RecurrenceDateTimes . DateTimes . NES.fromList <$> dateTimesInKnownTimeZonesP timeZoneIdentifiers (NES.toList (unDateTimes dts))
  RecurrenceDateTimesDates _ -> pure recurrenceDateTimes
  RecurrenceDateTimesPeriods periods -> RecurrenceDateTimesPeriods . NES.fromList <$> periodsInKnownTimeZonesP timeZoneIdentifiers (NES.toList periods)

dateTimeInKnownTimeZonesP :: [TimeZoneIdentifier] -> DateTime -> Conform Void CalendarParseFixableError Void DateTime
dateTimeInKnownTimeZonesP timeZoneIdentifiers dateTime = case dateTime of
  DateTimeFloating _ -> pure dateTime
  DateTimeUTC _ -> pure dateTime
  DateTimeZoned tzid lt -> do
    isKnown <- timeZoneIsKnownP timeZoneIdentifiers tzid
    pure $ if isKnown then dateTime else DateTimeFloating lt

-- | Make the date-times of one property floating, which share their time zone,
-- so this reports that only once.
dateTimesInKnownTimeZonesP :: [TimeZoneIdentifier] -> NonEmpty DateTime -> Conform Void CalendarParseFixableError Void (NonEmpty DateTime)
dateTimesInKnownTimeZonesP timeZoneIdentifiers dateTimes = case dateTimeTimeZone (NE.head dateTimes) of
  Nothing -> pure dateTimes
  Just tzid -> do
    isKnown <- timeZoneIsKnownP timeZoneIdentifiers tzid
    let floatingDateTime :: DateTime -> DateTime
        floatingDateTime dateTime = case dateTime of
          DateTimeFloating _ -> dateTime
          DateTimeUTC _ -> dateTime
          DateTimeZoned _ localTime -> DateTimeFloating localTime
    pure $ if isKnown then dateTimes else NE.map floatingDateTime dateTimes

-- | Make the periods of one property floating, which share their time zone, so
-- this reports that only once.
periodsInKnownTimeZonesP :: [TimeZoneIdentifier] -> NonEmpty Period -> Conform Void CalendarParseFixableError Void (NonEmpty Period)
periodsInKnownTimeZonesP timeZoneIdentifiers periods = case periodTimeZone (NE.head periods) of
  Nothing -> pure periods
  Just tzid -> do
    isKnown <- timeZoneIsKnownP timeZoneIdentifiers tzid
    let floatingPeriod :: Period -> Period
        floatingPeriod period = case period of
          PeriodFloating _ -> period
          PeriodUTC _ -> period
          PeriodZoned _ localPeriod -> PeriodFloating localPeriod
    pure $ if isKnown then periods else NE.map floatingPeriod periods

-- | Make the times of one property floating, which share their time zone, so
-- this reports that only once.
timesInKnownTimeZonesP :: [TimeZoneIdentifier] -> NonEmpty Time -> Conform Void CalendarParseFixableError Void (NonEmpty Time)
timesInKnownTimeZonesP timeZoneIdentifiers times = case timeTimeZone (NE.head times) of
  Nothing -> pure times
  Just tzid -> do
    isKnown <- timeZoneIsKnownP timeZoneIdentifiers tzid
    let floatingTime :: Time -> Time
        floatingTime time = case time of
          TimeFloating _ -> time
          TimeUTC _ -> time
          TimeZoned _ timeOfDay -> TimeFloating timeOfDay
    pure $ if isKnown then times else NE.map floatingTime times

-- | Whether the calendar has a VTIMEZONE for this time zone, and report it if not
timeZoneIsKnownP :: [TimeZoneIdentifier] -> TimeZoneIdentifierParam -> Conform Void CalendarParseFixableError Void Bool
timeZoneIsKnownP timeZoneIdentifiers tzid = do
  let isKnown :: Bool
      isKnown = any (timeZoneIdentifierParamRefersTo tzid) timeZoneIdentifiers
  unless isKnown $ emitFixableError $ CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid
  pure isKnown
