{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Recurrence.Types
  ( CalendarRecurrence (..),
    Recurring (..),
    Recurrence (..),
    RecurrenceEnd (..),
    dateTimeEndRecurrenceEnd,
    dateTimeDueRecurrenceEnd,
    recurrenceEndDateTimeEnd,
    Occurrence (..),
    Resolved (..),
    Timestamp (..),
    R (..),
    TimeZoneTransitions (..),
    ResolutionCtx,
    UnresolutionCtx,
    RecurrenceError (..),
    RecurrenceFixableError (..),
    unfixableErrorR,
    repairR,
    Resolv,
  )
where

import Conformance
import Control.Exception
import Control.Monad.Reader
import Data.Map.Strict (Map)
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Time as Time
import Data.Validity
import Data.Void
import GHC.Generics (Generic)
import ICal.Component.Event
import ICal.Component.Journal
import ICal.Component.TimeZone
import ICal.Component.Todo
import ICal.Parameter
import ICal.Property
import ICal.PropertyType
import ICal.Repair
import ICal.WholeTime

-- | The recurrence sets of a whole calendar, by UID
--
-- The VEVENTs, VTODOs and VJOURNALs of a calendar recur independently of one
-- another: a UID names a recurrence set within one of the three, not across
-- them.
data CalendarRecurrence = CalendarRecurrence
  { calendarRecurrenceEvents :: !(Map UID (Set (Occurrence Event))),
    calendarRecurrenceTodos :: !(Map UID (Set (Occurrence Todo))),
    calendarRecurrenceJournals :: !(Map UID (Set (Occurrence Journal)))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity CalendarRecurrence

-- | A component's recurrence, and the component itself
--
-- This is everything that defines a recurrence set, and nothing
-- else.  It carries the UID and the SEQUENCE because reconciling overrides
-- needs both: the UID says which components form one recurrence set, and the
-- SEQUENCE settles two overrides that name the same instance.
--
-- The component is parameterised so that a caller that has already narrowed a
-- VEVENT down to what it cares about can still recur it.
data Recurring component = Recurring
  { recurringComponent :: !component,
    recurringUID :: !UID,
    recurringSequenceNumber :: !SequenceNumber,
    recurringRecurrenceIdentifier :: !(Maybe RecurrenceIdentifier),
    recurringStart :: !(Maybe DateTimeStart),
    recurringEnd :: !(Maybe (Either RecurrenceEnd Duration)),
    recurringRecurrence :: !Recurrence
  }
  deriving (Show, Eq, Ord, Generic, Functor)

instance (Validity component) => Validity (Recurring component) where
  validate = validateRecurring

{-# ANN validateRecurring ("DisableMutations" :: String) #-}
validateRecurring :: (Validity component) => Recurring component -> Validation
validateRecurring recurring =
  mconcat
    [ genericValidate recurring,
      foldMap (foldMap validateDurationProperty) (recurringEnd recurring)
    ]

data Recurrence = Recurrence
  { recurrenceExceptionDateTimes :: !(Set ExceptionDateTimes),
    recurrenceRecurrenceDateTimes :: !(Set RecurrenceDateTimes),
    recurrenceRecurrenceRules :: !(Set RecurrenceRule)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Recurrence

-- | The explicit end of an instance
--
-- VEVENT spells this DTEND, VTODO spells it DUE, and VJOURNAL has no end at
-- all.  All three agree on the value type and on what recurrence does with it,
-- so the spelling stays in the projection functions and this is what the
-- recurrence machinery works with.
data RecurrenceEnd
  = RecurrenceEndDate !Date
  | RecurrenceEndDateTime !DateTime
  deriving (Show, Eq, Ord, Generic)

instance Validity RecurrenceEnd

dateTimeEndRecurrenceEnd :: DateTimeEnd -> RecurrenceEnd
dateTimeEndRecurrenceEnd = \case
  DateTimeEndDate date -> RecurrenceEndDate date
  DateTimeEndDateTime dateTime -> RecurrenceEndDateTime dateTime

dateTimeDueRecurrenceEnd :: DateTimeDue -> RecurrenceEnd
dateTimeDueRecurrenceEnd = \case
  DateTimeDueDate date -> RecurrenceEndDate date
  DateTimeDueDateTime dateTime -> RecurrenceEndDateTime dateTime

recurrenceEndDateTimeEnd :: RecurrenceEnd -> DateTimeEnd
recurrenceEndDateTimeEnd = \case
  RecurrenceEndDate date -> DateTimeEndDate date
  RecurrenceEndDateTime dateTime -> DateTimeEndDateTime dateTime

-- | One instance of a recurrence set, and the component it came from
--
-- The component is the override for an instance that has one, and the series
-- otherwise, so its properties are the ones that apply to this instance.
data Occurrence component = Occurrence
  { occurrenceComponent :: !component,
    occurrenceStart :: !(Maybe DateTimeStart),
    -- | An instance of a VEVENT with a start always has an end.
    -- That end can be the start itself, which a DTEND cannot say.
    --
    -- An instance of a VTODO or VJOURNAL need not have one.
    occurrenceEnd :: !(Maybe (Either RecurrenceEnd Duration))
  }
  deriving (Show, Eq, Ord, Generic, Functor)

instance (Validity component) => Validity (Occurrence component) where
  validate = validateOccurrence

{-# ANN validateOccurrence ("DisableMutations" :: String) #-}
validateOccurrence :: (Validity component) => Occurrence component -> Validation
validateOccurrence occurrence =
  mconcat
    [ genericValidate occurrence,
      foldMap (foldMap validateDurationProperty) (occurrenceEnd occurrence)
    ]

-- | An 'Occurrence' with its start and end resolved to instants
data Resolved component = Resolved
  { resolvedComponent :: !component,
    resolvedStart :: !(Maybe Timestamp),
    -- | There is no end either when there is a duration but no start, as a
    -- VTODO allows.
    -- The duration is still in the component.
    resolvedEnd :: !(Maybe Timestamp)
  }
  deriving (Show, Eq, Ord, Generic, Functor)

instance (Validity component) => Validity (Resolved component)

data Timestamp
  = TimestampDay !Time.Day
  | TimestampUTCTime !WholeUTCTime
  | TimestampLocalTime !WholeLocalTime
  deriving (Show, Eq, Ord, Generic)

instance Validity Timestamp

data RecurrenceError
  = RecurrenceErrorStartEndMismatch !DateTimeStart !RecurrenceEnd
  | -- | A RANGE=THISANDFUTURE override, the instance it names, and an instance
    -- it covers, of which the value types give no difference to reschedule by
    --
    -- There is such a difference between two dates, also for an instance with a
    -- time, and between two date-times for another date-time.
    RecurrenceErrorThisAndFutureMismatch !DateTimeStart !DateTimeStart !DateTimeStart
  | RecurrenceErrorExactDurationMismatch !DateTime !DateTime
  | RecurrenceErrorTimeZoneNotFound !TimeZoneIdentifierParam
  | RecurrenceErrorFailedToResolveLocalTime !TimeZone !WholeLocalTime
  | RecurrenceErrorFailedToResolveLocalTimeCached !ResolutionCtx !WholeLocalTime
  | RecurrenceErrorFailedToUnresolveUTCTime !TimeZone !WholeUTCTime
  | RecurrenceErrorFailedToUnresolveUTCTimeCached !UnresolutionCtx !WholeUTCTime
  deriving (Show, Eq, Ord)

instance Exception RecurrenceError where
  displayException = \case
    -- [check:ref RecurrenceErrorStartEndMismatch]
    RecurrenceErrorStartEndMismatch start end ->
      unlines
        [ "The start and the end have different value types.",
          unwords ["start:", show @DateTimeStart start],
          unwords ["end:  ", show @RecurrenceEnd end]
        ]
    -- [check:ref RecurrenceErrorThisAndFutureMismatch]
    RecurrenceErrorThisAndFutureMismatch named overrideStart start ->
      unlines
        [ "An override of this and future instances, the instance that it names, and an instance that it covers have different value types.",
          unwords ["override:", show @DateTimeStart overrideStart],
          unwords ["named:   ", show @DateTimeStart named],
          unwords ["covered: ", show @DateTimeStart start]
        ]
    -- [check:ref RecurrenceErrorExactDurationMismatch]
    RecurrenceErrorExactDurationMismatch start end ->
      unlines
        [ "There is no exact duration between a floating time and a time that is not floating.",
          unwords ["start:", show @DateTime start],
          unwords ["end:  ", show @DateTime end]
        ]
    -- [check:ref RecurrenceErrorTimeZoneNotFound]
    RecurrenceErrorTimeZoneNotFound tzid ->
      unwords ["No time zone found with identifier", show @TimeZoneIdentifierParam tzid]
    -- [check:ref RecurrenceErrorFailedToResolveLocalTime]
    RecurrenceErrorFailedToResolveLocalTime zone localTime ->
      unwords ["Time zone", show @TimeZoneIdentifier (timeZoneId zone), "has no UTC offset for the local time", show @WholeLocalTime localTime]
    -- [check:ref RecurrenceErrorFailedToResolveLocalTimeCached]
    RecurrenceErrorFailedToResolveLocalTimeCached _ localTime ->
      unwords ["The time zone has no UTC offset for the local time", show @WholeLocalTime localTime]
    -- [check:ref RecurrenceErrorFailedToUnresolveUTCTime]
    RecurrenceErrorFailedToUnresolveUTCTime zone utcTime ->
      unwords ["Time zone", show @TimeZoneIdentifier (timeZoneId zone), "has no UTC offset for the UTC time", show @WholeUTCTime utcTime]
    -- [check:ref RecurrenceErrorFailedToUnresolveUTCTimeCached]
    RecurrenceErrorFailedToUnresolveUTCTimeCached _ utcTime ->
      unwords ["The time zone has no UTC offset for the UTC time", show @WholeUTCTime utcTime]

data RecurrenceFixableError
  = RecurrenceFixableErrorMultipleRecurrenceRules !(Set RecurrenceRule)
  | RecurrenceFixableErrorByDayNumeric !ByDay
  | -- | A RECURRENCE-ID that names no instance of its UID's series
    --
    -- If the UID has a series, this only concerns instances up to the limit.
    -- The series is not expanded further, so it may well have a later one.
    RecurrenceFixableErrorIdentifierUnmatched !UID !DateTimeStart
  | -- | Two components of one UID overriding the same instance at the same SEQUENCE
    RecurrenceFixableErrorIdentifierDuplicate !UID !DateTimeStart
  | -- | Two components of one UID with no RECURRENCE-ID between them
    RecurrenceFixableErrorMultipleSeries !UID
  | -- | A local time with the second 60 that is not a leap second at its offset
    -- from UTC, which was read as the second 59
    --
    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- A time value MUST only specify the second 60 when specifying a
    -- positive leap second.
    -- @
    RecurrenceFixableErrorNotLeapSecond !UTCOffset !WholeLocalTime
  deriving (Show, Eq, Ord)

instance Exception RecurrenceFixableError where
  displayException = \case
    -- [check:ref RecurrenceFixableErrorMultipleRecurrenceRules]
    RecurrenceFixableErrorMultipleRecurrenceRules rules ->
      unlines $ "Multiple recurrence rules, of which the instances were combined:" : map (show @RecurrenceRule) (S.toList rules)
    -- [check:ref RecurrenceFixableErrorByDayNumeric]
    RecurrenceFixableErrorByDayNumeric byDay ->
      unwords ["The number of a week day was ignored, because its recurrence rule cannot have one:", show @ByDay byDay]
    -- [check:ref RecurrenceFixableErrorIdentifierUnmatched]
    RecurrenceFixableErrorIdentifierUnmatched uid start ->
      unwords ["The component with", show @UID uid, "overrides an instance that is not in its series:", show @DateTimeStart start]
    -- [check:ref RecurrenceFixableErrorIdentifierDuplicate]
    RecurrenceFixableErrorIdentifierDuplicate uid start ->
      unwords ["Multiple components with", show @UID uid, "override the same instance:", show @DateTimeStart start]
    -- [check:ref RecurrenceFixableErrorNotLeapSecond]
    RecurrenceFixableErrorNotLeapSecond offset localTime ->
      unwords
        [ "The local time has the second 60, but is not a leap second, because those are at 23:59:60 in UTC, so it was read as the second 59:",
          show @WholeLocalTime localTime,
          "at the offset",
          show @UTCOffset offset
        ]
    -- [check:ref RecurrenceFixableErrorMultipleSeries]
    RecurrenceFixableErrorMultipleSeries uid ->
      unwords ["Multiple components with", show @UID uid, "have no RECURRENCE-ID."]

newtype R a = R {unR :: ReaderT TimeZoneCtx (Conform RecurrenceError RecurrenceFixableError Void) a}
  deriving (Functor, Applicative, Monad, MonadReader TimeZoneCtx)

type TimeZoneCtx = Map TimeZoneIdentifierParam TimeZoneTransitions

-- | The transitions of a time zone up to a given day, and how to get later ones
--
-- A time zone can have transitions forever, so there is always a later one of
-- these.
-- It is a field so that expanding the time zone further happens at most once,
-- however many date-times need it.
data TimeZoneTransitions = TimeZoneTransitions
  { -- | The last local day of which the transitions are included
    timeZoneTransitionsLimit :: !Time.Day,
    -- [allow:HsStrictFields] Expanding a time zone takes time, and nothing may
    -- need it this far.
    timeZoneTransitionsResolutionCtx :: ResolutionCtx,
    -- [allow:HsStrictFields] Expanding a time zone takes time, and nothing may
    -- need it this far.
    timeZoneTransitionsUnresolutionCtx :: UnresolutionCtx,
    -- | The same time zone with a later limit
    --
    -- [allow:HsStrictFields] There is always a later one, so forcing them all
    -- would never end.
    timeZoneTransitionsLater :: TimeZoneTransitions
  }

type ResolutionCtx = Map WholeLocalTime (UTCOffset, UTCOffset)

type UnresolutionCtx = Map WholeUTCTime (UTCOffset, UTCOffset)

unfixableErrorR :: RecurrenceError -> R a
unfixableErrorR = R . lift . unfixableError

-- | Use a repair, which cannot fail.
repairR :: Conform Void RecurrenceFixableError Void a -> R a
repairR = R . lift . infallible

-- Timezone resolution must not require the same timezone map.
-- Otherwise it might infinitely loop.
type Resolv = Conform RecurrenceError RecurrenceFixableError Void
