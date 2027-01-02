{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-unused-pattern-binds #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.Component
  ( -- * Streams of calendars
    parseICalendarFromContentLines,
    parseVCalendarFromContentLines,
    iCalendarB,

    -- * Calendars
    Calendar (..),
    makeCalendar,
    methodAllowsEvent,
    calendarHasComponents,
    calendarTimeZoneMap,
    calendarTimeZoneIdentifierParams,

    -- * Components
    module ICal.Component.Alarm,
    module ICal.Component.Class,
    module ICal.Component.Event,
    module ICal.Component.FreeBusy,
    module ICal.Component.Journal,
    module ICal.Component.TimeZone,
    module ICal.Component.Todo,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad
import Data.DList (DList (..))
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, isJust, isNothing, maybeToList)
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Traversable (mapAccumM)
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.Component.Alarm hiding (omitAlarmWithoutAnchor)
-- These only repair what a component parser has parsed, so this module does not
-- export them again.
import ICal.Component.Class hiding
  ( TimeZoneOffsets (..),
    dateTimeDueBesideStartP,
    dateTimeDueLaterThanStartP,
    dateTimeEndBesideStartP,
    dateTimeEndLaterThanStartP,
    durationBesideStartP,
    lookupTimeZoneOffsets,
    omitDurationBesideEnd,
    recurrenceRulesBesideStartP,
  )
import ICal.Component.Event hiding (eventAlarmsWithAnchors, eventEndLaterThanStartP)
import qualified ICal.Component.Event as Event
import ICal.Component.FreeBusy hiding (freeBusyTimeInWritableYearsP)
import ICal.Component.InKnownTimeZones
import ICal.Component.Journal
import ICal.Component.TimeZone
import ICal.Component.Todo hiding (todoAlarmsWithAnchors, todoDueLaterThanStartP)
import qualified ICal.Component.Todo as Todo
import ICal.ContentLine
import ICal.Parameter
import ICal.Property
import ICal.Property.Other (OtherProperty)
import ICal.PropertyType
import ICal.Repair
import ICal.WholeTime

-- | [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- The Calendaring and Scheduling Core Object is a collection of
-- calendaring and scheduling information.  Typically, this information
-- will consist of an iCalendar stream with a single iCalendar object.
-- However, multiple iCalendar objects can be sequentially grouped
-- together in an iCalendar stream.  The first line and last line of the
-- iCalendar object MUST contain a pair of iCalendar object delimiter
-- strings.  The syntax for an iCalendar stream is as follows:
--
--     icalstream = 1*icalobject
--
--     icalobject = "BEGIN" ":" "VCALENDAR" CRLF
--                  icalbody
--                  "END" ":" "VCALENDAR" CRLF
-- @
parseICalendarFromContentLines ::
  [ContentLine] ->
  Conform
    CalendarParseError
    CalendarParseFixableError
    CalendarParseWarning
    (NonEmpty Calendar)
parseICalendarFromContentLines contentLines = do
  components <- parseGeneralComponents contentLines
  calendars <- subComponentsP components
  case NE.nonEmpty calendars of
    Nothing -> unfixableError CalendarParseErrorStreamWithoutCalendars
    Just nonEmptyCalendars -> do
      infallible $ omitComponentsOutsideCalendar components
      pure nonEmptyCalendars

-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
--              icalbody
--              "END" ":" "VCALENDAR" CRLF
-- @
parseVCalendarFromContentLines ::
  [ContentLine] ->
  Conform
    CalendarParseError
    CalendarParseFixableError
    CalendarParseWarning
    Calendar
parseVCalendarFromContentLines =
  parseGeneralComponent >=> uncurry namedComponentP

-- | Leave out every component that is not in a calendar.
omitComponentsOutsideCalendar ::
  Map ComponentName (NonEmpty Component) ->
  Conform Void CalendarParseFixableError Void ()
omitComponentsOutsideCalendar components = do
  let calendarName = componentName (Proxy :: Proxy Calendar)
  mapM_ (emitFixableError . CalendarParseFixableErrorComponentOutsideCalendarOmitted) $
    M.keys (M.delete calendarName components)

-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
iCalendarB :: NonEmpty Calendar -> DList ContentLine
iCalendarB = foldMap (uncurry renderGeneralComponent . namedComponentB)

-- |
--
-- === [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- The body of the iCalendar object consists of a sequence of calendar
-- properties and one or more calendar components.  The calendar
-- properties are attributes that apply to the calendar object as a
-- whole.  The calendar components are collections of properties that
-- express a particular calendar semantic.  For example, the calendar
-- component can specify an event, a to-do, a journal entry, time zone
-- information, free/busy time information, or an alarm.
--
-- The body of the iCalendar object is defined by the following
-- notation:
--
--     icalbody   = calprops component
--
--     calprops   = *(
--                ;
--                ; The following are REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                prodid / version /
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                calscale / method /
--                ;
--                ; The following are OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                x-prop / iana-prop
--                ;
--                )
--
--     component  = 1*(eventc / todoc / journalc / freebusyc /
--                  timezonec / iana-comp / x-comp)
--
--     iana-comp  = "BEGIN" ":" iana-token CRLF
--                  1*contentline
--                  "END" ":" iana-token CRLF
--
--     x-comp     = "BEGIN" ":" x-name CRLF
--                  1*contentline
--                  "END" ":" x-name CRLF
--
-- An iCalendar object MUST include the "PRODID" and "VERSION" calendar
-- properties.  In addition, it MUST include at least one calendar
-- component.  Special forms of iCalendar objects are possible to
-- publish just busy time (i.e., only a "VFREEBUSY" calendar component)
-- or time zone (i.e., only a "VTIMEZONE" calendar component)
-- information.  In addition, a complex iCalendar object that is used to
-- capture a complete snapshot of the contents of a calendar is possible
-- (e.g., composite of many different calendar components).  More
-- commonly, an iCalendar object will consist of just a single "VEVENT",
-- "VTODO", or "VJOURNAL" calendar component.  Applications MUST ignore
-- x-comp and iana-comp values they don't recognize.  Applications that
-- support importing iCalendar objects SHOULD support all of the
-- component types defined in this document, and SHOULD NOT silently
-- drop any components as that can lead to user data loss.
-- @
--
-- Note that the spec says:
--
-- @
-- Applications that
-- support importing iCalendar objects SHOULD support all of the
-- component types defined in this document, and SHOULD NOT silently
-- drop any components as that can lead to user data loss.
-- @
--
-- This typed 'Calendar' may silently drop unknown data, so if you want to
-- keep those around, make sure to use a 'Component' instead.
data Calendar = Calendar
  { -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    --                ; The following are REQUIRED,
    --                ; but MUST NOT occur more than once.
    --                ;
    --                prodid / version /
    -- @
    calendarProductIdentifier :: !ProductIdentifier,
    calendarVersion :: !Version,
    -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    --                ;
    --                ; The following are OPTIONAL,
    --                ; but MUST NOT occur more than once.
    --                ;
    --                calscale / method /
    -- @
    calendarCalendarScale :: !CalendarScale,
    calendarMethod :: !(Maybe Method),
    -- | The non-standard @X-WR-TIMEZONE@ property: the calendar's default
    -- display time zone. Not part of any specification, but ubiquitous in the wild.
    calendarTimeZoneIdentifier :: !(Maybe CalendarTimeZoneIdentifier),
    -- From [Section 4 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-4):
    --
    -- @
    -- This section details changes to the syntax defined in iCalendar
    -- [RFC5545].  New elements are defined in subsequent sections.
    --
    -- calprops =/ *(
    --              ;
    --              ; The following are OPTIONAL,
    --              ; but MUST NOT occur more than once.
    --              ;
    --              uid / last-mod / url /
    --              refresh / source / color
    --              ;
    --              ; The following are OPTIONAL,
    --              ; and MAY occur more than once.
    --              ;
    --              name / description / categories /
    --              image
    --              ;
    --              )
    -- @

    -- | [RFC 7986 section 5.3](https://datatracker.ietf.org/doc/html/rfc7986#section-5.3)
    --
    -- @
    -- Purpose:  This property specifies the persistent, globally unique
    --    identifier for the iCalendar object.  This can be used, for
    --    example, to identify duplicate calendar streams that a client may
    --    have been given access to.  It can be used in conjunction with the
    --    "LAST-MODIFIED" property also specified on the "VCALENDAR" object
    --    to identify the most recent version of a calendar.
    -- @
    calendarUID :: !(Maybe UID),
    -- | [RFC 7986 section 5.4](https://datatracker.ietf.org/doc/html/rfc7986#section-5.4)
    --
    -- @
    -- Purpose:  This property specifies the date and time that the
    --    information associated with the calendar was last revised.
    -- @
    calendarLastModified :: !(Maybe LastModified),
    -- | [RFC 7986 section 5.5](https://datatracker.ietf.org/doc/html/rfc7986#section-5.5)
    --
    -- @
    -- Purpose:  This property may be used to convey a location where a more
    --    dynamic rendition of the calendar information can be found.
    -- @
    calendarURL :: !(Maybe URL),
    -- | [RFC 7986 section 5.7](https://datatracker.ietf.org/doc/html/rfc7986#section-5.7)
    --
    -- @
    -- Purpose:  This property specifies a suggested minimum interval for
    --    polling for changes of the calendar data from the original source
    --    of that data.
    -- @
    calendarRefreshInterval :: !(Maybe RefreshInterval),
    -- | [RFC 7986 section 5.8](https://datatracker.ietf.org/doc/html/rfc7986#section-5.8)
    --
    -- @
    -- Purpose:  This property identifies a URI where calendar data can be
    --    refreshed from.
    -- @
    calendarSource :: !(Maybe Source),
    -- | [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
    --
    -- @
    -- Purpose:  This property specifies a color used for displaying the
    --    calendar, event, todo, or journal data.
    -- @
    calendarColor :: !(Maybe Color),
    -- | [RFC 7986 section 5.1](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
    --
    -- @
    -- Purpose:  This property specifies the name of the calendar.
    -- @
    calendarNames :: ![Name],
    -- | [RFC 7986 section 5.2](https://datatracker.ietf.org/doc/html/rfc7986#section-5.2)
    --
    -- @
    -- Purpose:  This property specifies the description of the calendar.
    -- @
    calendarDescriptions :: ![Description],
    -- | [RFC 7986 section 5.6](https://datatracker.ietf.org/doc/html/rfc7986#section-5.6)
    --
    -- @
    -- Purpose:  This property defines the categories for an entire
    --    calendar.
    -- @
    calendarCategories :: !(Set Categories),
    -- | [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
    --
    -- @
    -- Purpose:  This property specifies an image associated with the
    --    calendar or a calendar component.
    -- @
    calendarImages :: ![Image],
    -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    --                ;
    --                ; The following are OPTIONAL,
    --                ; and MAY occur more than once.
    --                ;
    --                x-prop / iana-prop
    --                ;
    --                )
    -- @
    calendarOtherProperties :: !(Map ContentLineName (NonEmpty OtherProperty)),
    -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    --     component  = 1*(eventc / todoc / journalc / freebusyc /
    --                  timezonec / iana-comp / x-comp)
    -- @
    calendarEvents :: ![Event],
    calendarTodos :: ![Todo],
    calendarJournals :: ![Journal],
    calendarFreeBusys :: ![FreeBusy],
    calendarTimeZones :: ![TimeZone]
  }
  deriving (Show, Eq, Generic)

instance Validity Calendar where
  validate = validateCalendar

{-# ANN validateCalendar ("DisableMutations" :: String) #-}
validateCalendar :: Calendar -> Validation
validateCalendar calendar =
  mconcat
    [ genericValidate calendar,
      -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
      --
      -- @
      -- An individual "VTIMEZONE" calendar component MUST be specified for
      -- each unique "TZID" parameter value specified in the iCalendar
      -- object.
      -- @
      decorateList (S.toList (calendarTimeZoneIdentifierParams calendar)) $ \tzid ->
        declare "There is a VTIMEZONE for this TZID" $
          isJust (lookupTimeZone tzid (calendarTimeZones calendar)),
      -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
      --
      -- @
      -- A time value MUST only specify the second 60 when specifying a
      -- positive leap second.
      -- @
      --
      -- A time without a date has no offset from UTC, so nothing tells whether
      -- its second 60 is a leap second.
      decorateList (S.toList (calendarTimesInTimeZones calendar)) $ \case
        TimeInTimeZoneTime _ -> valid
        TimeInTimeZoneDateTime tzid localTime ->
          declare "The second is at most 59, or an offset of the VTIMEZONE makes this the leap second 23:59:60 in UTC" $
            all (`timeZoneAllowsLocalTime` localTime) (lookupTimeZone tzid (calendarTimeZones calendar)),
      -- [section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
      --
      -- @
      -- This property specifies the text value that uniquely
      -- identifies the "VTIMEZONE" calendar component in the scope of an
      -- iCalendar object.
      -- @
      declare "No two VTIMEZONEs have TZIDs that one TZID parameter refers to" $
        distinctOn (tzidParam . timeZoneId) (calendarTimeZones calendar),
      -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
      --
      -- @
      -- This property MUST have the same
      -- value type as the "DTSTART" property contained within the
      -- recurring component.
      -- @
      declare "Each RECURRENCE-ID has the same form as the DTSTART of its series" $
        all (uncurry recurrenceIdentifierHasFormOf) (calendarRecurrenceIdentifiersInSeries calendar),
      -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
      --
      -- @
      --     component  = 1*(eventc / todoc / journalc / freebusyc /
      --                  timezonec / iana-comp / x-comp)
      -- @
      declare "The calendar has at least one component" $ calendarHasComponents calendar,
      -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
      --
      -- @
      --                ; The following is REQUIRED if the component
      --                ; appears in an iCalendar object that doesn't
      --                ; specify the "METHOD" property; otherwise, it
      --                ; is OPTIONAL; in any case, it MUST NOT occur
      --                ; more than once.
      --                ;
      --                dtstart /
      -- @
      declare "Every event has a DTSTART, unless the calendar has a METHOD" $
        all (methodAllowsEvent (calendarMethod calendar)) (calendarEvents calendar),
      -- [section 3.8.4.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.7)
      --
      -- @
      -- The "UID" itself MUST be a globally unique identifier.
      -- @
      --
      -- @
      -- The full range of calendar components specified by a recurrence
      -- set is referenced by referring to just the "UID" property value
      -- corresponding to the calendar component.  The "RECURRENCE-ID"
      -- property allows the reference to an individual instance within the
      -- recurrence set.
      -- @
      --
      -- [tag:UIDPerKind] A UID names a recurrence set within one kind of
      -- component, so we allow, for example, an event and a to-do to share one.
      declare "No two events without a RECURRENCE-ID have the same UID" $
        distinctOn eventUID $
          filter (isNothing . eventRecurrenceIdentifier) (calendarEvents calendar),
      declare "No two to-dos without a RECURRENCE-ID have the same UID" $
        distinctOn todoUID $
          filter (isNothing . todoRecurrenceIdentifier) (calendarTodos calendar),
      declare "No two journals without a RECURRENCE-ID have the same UID" $
        distinctOn journalUID $
          filter (isNothing . journalRecurrenceIdentifier) (calendarJournals calendar),
      declare "No two free/busy components have the same UID" $
        distinctOn freebusyUID (calendarFreeBusys calendar),
      -- [RFC 7986 section 5.1](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
      --
      -- @
      -- However, each property MUST represent the name
      -- of the calendar in a different language.
      -- @
      declare "No two NAMEs are in the same language" $
        distinctOn (fmap languageTag . nameLanguage) (calendarNames calendar),
      -- [RFC 7986 section 5.2](https://datatracker.ietf.org/doc/html/rfc7986#section-5.2)
      --
      -- @
      -- However, each property MUST represent the
      -- description of the calendar in a different language.
      -- @
      declare "No two DESCRIPTIONs are in the same language" $
        distinctOn (fmap languageTag . descriptionLanguage) (calendarDescriptions calendar),
      validateOtherProperties (calendarOtherProperties calendar)
    ]

instance NFData Calendar

instance IsComponent Calendar where
  componentName Proxy = ComponentName "VCALENDAR"

  -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
  --
  -- @
  -- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
  --              icalbody
  --              "END" ":" "VCALENDAR" CRLF
  -- @
  --
  -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
  --
  -- @
  -- icalbody   = calprops component
  --
  -- calprops   = *(
  -- [...]
  -- component  = 1*(eventc / todoc / journalc / freebusyc /
  --              timezonec / iana-comp / x-comp)
  -- @
  --
  -- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
  --
  -- @
  -- calprops =/ *(
  -- [...]
  -- @
  --
  -- Needs an erratum: The grammar adds the new properties as an alternative to
  -- the others, so next to those they are only IANA properties, without limits on
  -- how often each occurs, but the prose means that they go together.
  -- We follow the prose, also for the properties of an event, a to-do and a
  -- journal.
  -- Issue: https://github.com/NorfairKing/ical/issues/246
  -- Erratum: not submitted yet
  componentP Component {..} = do
    -- TODO implement a warning for this SHOULD:
    -- [section 3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7)
    --
    -- @
    -- The Calendar Properties are attributes that apply to the iCalendar
    -- object, as a whole.  These properties do not appear within a calendar
    -- component.  They SHOULD be specified after the "BEGIN:VCALENDAR"
    -- delimiter string and prior to any calendar component.
    -- @
    --
    -- Needs an erratum: The grammar puts the calendar properties before the
    -- components, but the prose only recommends that.
    -- We follow the prose: we accept any order, and render the properties first.
    -- Issue: https://github.com/NorfairKing/ical/issues/241
    -- Erratum: not submitted yet

    calendarProductIdentifier <- optionalPropertyP componentProperties >>= infallible . addMissingProductIdentifier
    calendarVersion <- requiredPropertyP componentProperties

    calendarCalendarScale <- optionalPropertyWithDefaultP defaultCalendarScale componentProperties
    calendarMethod <- optionalPropertyP componentProperties
    calendarTimeZoneIdentifier <- optionalPropertyP componentProperties

    calendarUID <- optionalPropertyP componentProperties
    calendarURL <- optionalPropertyP componentProperties
    calendarLastModified <- optionalPropertyP componentProperties
    calendarRefreshInterval <- optionalPropertyP componentProperties
    calendarSource <- optionalPropertyP componentProperties
    calendarColor <- optionalPropertyP componentProperties
    calendarNames <- listOfPropertiesP componentProperties >>= infallible . uniqueNamesP
    calendarDescriptions <- listOfPropertiesP componentProperties >>= infallible . uniqueDescriptionsP
    calendarCategories <- setOfPropertiesP componentProperties
    calendarImages <- listOfPropertiesP componentProperties
    calendarOtherProperties <- otherPropertiesP calendarPropertyNames componentProperties

    calendarTimeZones <- subComponentsP componentSubcomponents >>= infallible . uniqueTimeZonesP
    let timeZones :: CalendarTimeZones
        timeZones = CalendarTimeZones $ map (\timeZone -> (timeZoneId timeZone, timeZoneUTCOffsets timeZone)) calendarTimeZones
    calendarEvents <- subComponentsWithP (vEventP timeZones) componentSubcomponents >>= infallible . omitEventsWithoutStart calendarMethod
    calendarTodos <- subComponentsWithP (vTodoP timeZones) componentSubcomponents
    calendarJournals <- subComponentsWithP (vJournalP timeZones) componentSubcomponents
    calendarFreeBusys <- subComponentsWithP (vFreeBusyP timeZones) componentSubcomponents

    let calendar = Calendar {..}
    unless (calendarHasComponents calendar) $ unfixableError CalendarParseErrorCalendarWithoutComponents
    infallible $
      withoutCopiesP calendar
        >>= uniqueUIDsP
        >>= calendarInKnownTimeZonesP
        >>= endsLaterThanStartsP
        >>= recurrenceIdentifiersBesideSeriesP

  -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
  --
  -- @
  -- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
  --              icalbody
  --              "END" ":" "VCALENDAR" CRLF
  -- @
  --
  -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
  --
  -- @
  -- icalbody   = calprops component
  --
  -- calprops   = *(
  -- [...]
  -- component  = 1*(eventc / todoc / journalc / freebusyc /
  --              timezonec / iana-comp / x-comp)
  -- @
  --
  -- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
  --
  -- @
  -- calprops =/ *(
  -- [...]
  -- @
  componentB Calendar {..} =
    Component
      { componentProperties =
          M.unionsWith
            (<>)
            [ requiredPropertyB calendarProductIdentifier,
              requiredPropertyB calendarVersion,
              calendarScaleB calendarCalendarScale,
              optionalPropertyB calendarMethod,
              optionalPropertyB calendarTimeZoneIdentifier,
              optionalPropertyB calendarUID,
              optionalPropertyB calendarLastModified,
              optionalPropertyB calendarURL,
              optionalPropertyB calendarRefreshInterval,
              optionalPropertyB calendarSource,
              optionalPropertyB calendarColor,
              listOfPropertiesB calendarNames,
              listOfPropertiesB calendarDescriptions,
              setOfPropertiesB calendarCategories,
              listOfPropertiesB calendarImages,
              otherPropertiesB calendarOtherProperties
            ],
        componentSubcomponents =
          M.unionsWith
            (<>)
            [ subComponentsB calendarEvents,
              subComponentsB calendarTodos,
              subComponentsB calendarJournals,
              subComponentsB calendarFreeBusys,
              subComponentsB calendarTimeZones
            ]
      }

-- [check:tag CalendarPropertyNames]
-- Name every property that the calendar has a field for,
-- so that it does not parse into the other properties as well.
calendarPropertyNames :: Set ContentLineName
calendarPropertyNames =
  S.fromList
    [ propertyName (Proxy @ProductIdentifier),
      propertyName (Proxy @Version),
      propertyName (Proxy @CalendarScale),
      propertyName (Proxy @Method),
      propertyName (Proxy @CalendarTimeZoneIdentifier),
      propertyName (Proxy @UID),
      propertyName (Proxy @LastModified),
      propertyName (Proxy @URL),
      propertyName (Proxy @RefreshInterval),
      propertyName (Proxy @Source),
      propertyName (Proxy @Color),
      propertyName (Proxy @Name),
      propertyName (Proxy @Description),
      propertyName (Proxy @Categories),
      propertyName (Proxy @Image)
    ]

-- [check:ref CalendarPropertyNames]

-- | A calendar with only the required properties.
--
-- It is valid only once it has a component.
--
-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
--     component  = 1*(eventc / todoc / journalc / freebusyc /
--                  timezonec / iana-comp / x-comp)
-- @
makeCalendar :: ProductIdentifier -> Calendar
makeCalendar prodId =
  Calendar
    { calendarProductIdentifier = prodId,
      calendarVersion = version20,
      calendarCalendarScale = defaultCalendarScale,
      calendarMethod = Nothing,
      calendarTimeZoneIdentifier = Nothing,
      calendarUID = Nothing,
      calendarLastModified = Nothing,
      calendarURL = Nothing,
      calendarRefreshInterval = Nothing,
      calendarSource = Nothing,
      calendarColor = Nothing,
      calendarNames = [],
      calendarDescriptions = [],
      calendarCategories = S.empty,
      calendarImages = [],
      calendarOtherProperties = M.empty,
      calendarEvents = [],
      calendarTodos = [],
      calendarJournals = [],
      calendarFreeBusys = [],
      calendarTimeZones = []
    }

-- | Whether an event may occur in a calendar with this METHOD, if any.
methodAllowsEvent :: Maybe Method -> Event -> Bool
methodAllowsEvent mMethod event = isJust mMethod || isJust (eventDateTimeStart event)

-- | Give a calendar without a PRODID one that says that it was missing.
--
-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
--     ; The following are REQUIRED,
--     ; but MUST NOT occur more than once.
--     ;
--     prodid
-- @
--
-- ICloud still produced a calendar without a PRODID on 2023-04-28, for example.
addMissingProductIdentifier ::
  Maybe ProductIdentifier ->
  Conform Void CalendarParseFixableError Void ProductIdentifier
addMissingProductIdentifier = \case
  Just productIdentifier -> pure productIdentifier
  Nothing -> do
    let added = ProductIdentifier "-//CompanyThatOutputsInvalidIcal/AppThatOutputsInvalidIcal//EN"
    emitFixableError $ CalendarParseFixableErrorMissingProductIdentifier added
    pure added

-- | Omit, with a fixable error, each event that needs a DTSTART but has none.
omitEventsWithoutStart :: Maybe Method -> [Event] -> Conform Void CalendarParseFixableError Void [Event]
omitEventsWithoutStart mMethod =
  filterM $ \event -> do
    let allowed = methodAllowsEvent mMethod event
    unless allowed $
      emitFixableError $
        CalendarParseFixableErrorEventWithoutStartOmitted (eventUID event) (eventRecurrenceIdentifier event)
    pure allowed

-- | Omit, with a fixable error, each VTIMEZONE that a TZID parameter value
-- for an earlier one would also refer to.
uniqueTimeZonesP :: [TimeZone] -> Conform Void CalendarParseFixableError Void [TimeZone]
uniqueTimeZonesP timeZones = do
  let (kept, duplicates) = separateDuplicates [(tzidParam (timeZoneId timeZone), timeZone) | timeZone <- timeZones]
  forM_ duplicates $ emitFixableError . CalendarParseFixableErrorDuplicateTimeZoneOmitted . tzidParam . timeZoneId
  pure kept

-- | Omit, with a fixable error, each name in the same language as an earlier
-- one.
--
-- [section 3.2.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.10)
--
-- @
-- Otherwise, no default language is assumed.
-- @
--
-- So a name without a language may be in a different language than each of the
-- others, but nothing tells two names without a language apart.
uniqueNamesP :: [Name] -> Conform Void CalendarParseFixableError Void [Name]
uniqueNamesP names = do
  let (kept, duplicates) = separateDuplicates [(languageTag <$> nameLanguage name, name) | name <- names]
  forM_ duplicates $ emitFixableError . CalendarParseFixableErrorDuplicateLanguageOmitted . propertyContentLineB
  pure kept

-- | Omit, with a fixable error, each description in the same language as an
-- earlier one, like 'uniqueNamesP'.
uniqueDescriptionsP :: [Description] -> Conform Void CalendarParseFixableError Void [Description]
uniqueDescriptionsP descriptions = do
  let (kept, duplicates) = separateDuplicates [(languageTag <$> descriptionLanguage description, description) | description <- descriptions]
  forM_ duplicates $ emitFixableError . CalendarParseFixableErrorDuplicateLanguageOmitted . propertyContentLineB
  pure kept

-- | The first value with each key, and the other values
separateDuplicates :: (Ord key) => [(key, a)] -> ([a], [a])
separateDuplicates keyed =
  let go :: (Ord key) => Set key -> [(key, a)] -> [Either a a]
      go seen = \case
        [] -> []
        (key, value) : rest ->
          if S.member key seen
            then Right value : go seen rest
            else Left value : go (S.insert key seen) rest
   in partitionEithers (go S.empty keyed)

distinctOn :: (Ord key) => (a -> key) -> [a] -> Bool
distinctOn key values = length values == S.size (S.fromList (map key values))

-- | The VTIMEZONE that each TZID parameter value in a calendar refers to.
calendarTimeZoneMap :: Calendar -> Map TimeZoneIdentifierParam TimeZone
calendarTimeZoneMap calendar =
  M.fromList
    [ (tzid, timeZone)
    | tzid <- S.toList (calendarTimeZoneIdentifierParams calendar),
      timeZone <- maybeToList (lookupTimeZone tzid (calendarTimeZones calendar))
    ]

calendarHasComponents :: Calendar -> Bool
calendarHasComponents calendar =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new kind of component counts too.
  let Calendar _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in or
        [ not (null (calendarEvents calendar)),
          not (null (calendarTodos calendar)),
          not (null (calendarJournals calendar)),
          not (null (calendarFreeBusys calendar)),
          not (null (calendarTimeZones calendar))
        ]

-- | The TZID parameter values of the date-times in a calendar.
calendarTimeZoneIdentifierParams :: Calendar -> Set TimeZoneIdentifierParam
calendarTimeZoneIdentifierParams = S.map timeInTimeZoneIdentifierParam . calendarTimesInTimeZones

-- | The times in a calendar that are in a time zone
calendarTimesInTimeZones :: Calendar -> Set TimeInTimeZone
calendarTimesInTimeZones calendar =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Calendar _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in S.unions
        [ foldMap eventTimesInTimeZones (calendarEvents calendar),
          foldMap todoTimesInTimeZones (calendarTodos calendar),
          foldMap journalTimesInTimeZones (calendarJournals calendar),
          foldMap freeBusyTimesInTimeZones (calendarFreeBusys calendar),
          foldMap timeZoneTimesInTimeZones (calendarTimeZones calendar),
          otherPropertiesTimesInTimeZones (calendarOtherProperties calendar)
        ]

-- | Whether a recurrence identifier has the form of the DTSTART of the series
-- that it identifies an instance of
--
-- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
--
-- @
-- This property MUST have the same
-- value type as the "DTSTART" property contained within the
-- recurring component.
-- Furthermore, this property MUST be specified
-- as a date with local time if and only if the "DTSTART" property
-- contained within the recurring component is specified as a date
-- with local time.
-- @
--
-- The recurring component is the series, rather than the component with the
-- recurrence identifier, because the identifier is the original start of the
-- instance:
--
-- @
-- The property value is the original value of the "DTSTART" property
-- of the recurrence instance.
-- @
{-# ANN recurrenceIdentifierHasFormOf ("DisableMutations" :: String) #-}
recurrenceIdentifierHasFormOf :: DateTimeStart -> RecurrenceIdentifier -> Bool
recurrenceIdentifierHasFormOf seriesStart recurrenceIdentifier =
  case (seriesStart, recurrenceIdentifier) of
    (DateTimeStartDate _, RecurrenceIdentifierDate _ _) -> True
    (DateTimeStartDate _, RecurrenceIdentifierDateTime _ _) -> False
    (DateTimeStartDateTime _, RecurrenceIdentifierDate _ _) -> False
    (DateTimeStartDateTime start, RecurrenceIdentifierDateTime _ dateTime) ->
      dateTimeIsFloating start == dateTimeIsFloating dateTime

-- | Give a recurrence identifier the form of the DTSTART of its series.
--
-- See 'recurrenceIdentifierHasFormOf'.
--
-- Most instances start at the same time of day as the series, or at midnight
-- when it starts on a date.
-- So that is the guess for a date, and for a time in UTC of which the offset
-- from UTC is unknown.
recurrenceIdentifierBesideSeriesP :: [TimeZone] -> DateTimeStart -> RecurrenceIdentifier -> Conform Void CalendarParseFixableError Void RecurrenceIdentifier
recurrenceIdentifierBesideSeriesP timeZones seriesStart recurrenceIdentifier =
  let keep :: Conform Void CalendarParseFixableError Void RecurrenceIdentifier
      keep = pure recurrenceIdentifier
      replaceWith :: RecurrenceIdentifier -> Conform Void CalendarParseFixableError Void RecurrenceIdentifier
      replaceWith new = do
        emitFixableError $ CalendarParseFixableErrorRecurrenceIdentifierGuess seriesStart recurrenceIdentifier new
        pure new
      -- The local time with this time of day that a time in UTC is, somewhere.
      --
      -- Offsets from UTC span more than a day, so for some times of day there
      -- are two such local times.
      -- This leaves out the offsets below -1000, where hardly anyone lives.
      --
      -- If the local time is in a year that cannot be written, this is the
      -- clock time in UTC.
      localTimeAtTimeOfDay :: WholeTimeOfDay -> WholeUTCTime -> WholeLocalTime
      localTimeAtTimeOfDay timeOfDay ut =
        let WholeLocalTime earliestDay earliestTimeOfDay = utcOffsetUTCToLocalTime (UTCOffset (negate (10 * 60 * 60))) ut
            day :: Time.Day
            day = if timeOfDay >= earliestTimeOfDay then earliestDay else Time.addDays 1 earliestDay
            localTime :: WholeLocalTime
            localTime = WholeLocalTime day timeOfDay
         in if isValid localTime
              then localTime
              else wholeUTCToLocalTime Time.utc ut
   in case seriesStart of
        DateTimeStartDate _ -> case recurrenceIdentifier of
          RecurrenceIdentifierDate _ _ -> keep
          RecurrenceIdentifierDateTime range dateTime ->
            replaceWith $ RecurrenceIdentifierDate range $ Date $ case dateTime of
              DateTimeFloating lt -> wholeLocalTimeDay lt
              DateTimeUTC ut -> wholeLocalTimeDay $ localTimeAtTimeOfDay wholeMidnight ut
              DateTimeZoned _ lt -> wholeLocalTimeDay lt
        DateTimeStartDateTime (DateTimeFloating (WholeLocalTime _ tod)) -> case recurrenceIdentifier of
          RecurrenceIdentifierDate range (Date day) -> replaceWith $ RecurrenceIdentifierDateTime range $ DateTimeFloating $ WholeLocalTime day tod
          RecurrenceIdentifierDateTime range dateTime -> case dateTime of
            DateTimeFloating _ -> keep
            DateTimeUTC ut -> replaceWith $ RecurrenceIdentifierDateTime range $ DateTimeFloating $ localTimeAtTimeOfDay tod ut
            DateTimeZoned _ lt -> replaceWith $ RecurrenceIdentifierDateTime range $ DateTimeFloating lt
        DateTimeStartDateTime (DateTimeUTC (WholeUTCTime _ secondOfDay)) -> case recurrenceIdentifier of
          RecurrenceIdentifierDate range (Date day) -> replaceWith $ RecurrenceIdentifierDateTime range $ DateTimeUTC $ WholeUTCTime day secondOfDay
          RecurrenceIdentifierDateTime range dateTime -> case dateTime of
            DateTimeFloating lt -> replaceWith $ RecurrenceIdentifierDateTime range $ DateTimeUTC $ wholeLocalTimeToUTC Time.utc lt
            DateTimeUTC _ -> keep
            DateTimeZoned _ _ -> keep
        DateTimeStartDateTime (DateTimeZoned tzid (WholeLocalTime _ tod)) -> case recurrenceIdentifier of
          RecurrenceIdentifierDate range (Date day) -> replaceWith $ RecurrenceIdentifierDateTime range $ DateTimeZoned tzid $ WholeLocalTime day tod
          RecurrenceIdentifierDateTime range dateTime -> case dateTime of
            DateTimeFloating lt -> do
              zoned <- dateTimeInKnownTimeZonesP timeZones $ DateTimeZoned tzid lt
              replaceWith $ RecurrenceIdentifierDateTime range zoned
            DateTimeUTC _ -> keep
            DateTimeZoned _ _ -> keep

-- | The DTSTART of the series with each UID, among components of one kind.
--
-- The series is the first component with the UID and a DTSTART, but without a
-- recurrence identifier.
seriesStarts :: [(UID, Maybe RecurrenceIdentifier, Maybe DateTimeStart)] -> Map UID DateTimeStart
seriesStarts components =
  M.fromListWith
    (\_ earlier -> earlier)
    [(uid, start) | (uid, Nothing, Just start) <- components]

-- | Every recurrence identifier in a calendar of which the series is in the
-- calendar too, with the DTSTART of that series.
calendarRecurrenceIdentifiersInSeries :: Calendar -> [(DateTimeStart, RecurrenceIdentifier)]
calendarRecurrenceIdentifiersInSeries calendar =
  let inSeries :: [(UID, Maybe RecurrenceIdentifier, Maybe DateTimeStart)] -> [(DateTimeStart, RecurrenceIdentifier)]
      inSeries components =
        [ (start, recurrenceIdentifier)
        | (uid, Just recurrenceIdentifier, _) <- components,
          Just start <- [M.lookup uid (seriesStarts components)]
        ]
   in concat
        [ inSeries [(eventUID event, eventRecurrenceIdentifier event, eventDateTimeStart event) | event <- calendarEvents calendar],
          inSeries [(todoUID todo, todoRecurrenceIdentifier todo, todoDateTimeStart todo) | todo <- calendarTodos calendar],
          inSeries [(journalUID journal, journalRecurrenceIdentifier journal, journalDateTimeStart journal) | journal <- calendarJournals calendar]
        ]

-- | Give every recurrence identifier the form of the DTSTART of its series, if
-- the series is in the calendar too.
recurrenceIdentifiersBesideSeriesP :: Calendar -> Conform Void CalendarParseFixableError Void Calendar
recurrenceIdentifiersBesideSeriesP calendar = do
  let timeZones = calendarTimeZones calendar
  let eventStarts = seriesStarts [(eventUID event, eventRecurrenceIdentifier event, eventDateTimeStart event) | event <- calendarEvents calendar]
  events <- forM (calendarEvents calendar) $ \event -> do
    recurrenceIdentifier <- mRecurrenceIdentifierBesideSeriesP timeZones (M.lookup (eventUID event) eventStarts) (eventRecurrenceIdentifier event)
    pure event {eventRecurrenceIdentifier = recurrenceIdentifier}
  let todoStarts = seriesStarts [(todoUID todo, todoRecurrenceIdentifier todo, todoDateTimeStart todo) | todo <- calendarTodos calendar]
  todos <- forM (calendarTodos calendar) $ \todo -> do
    recurrenceIdentifier <- mRecurrenceIdentifierBesideSeriesP timeZones (M.lookup (todoUID todo) todoStarts) (todoRecurrenceIdentifier todo)
    pure todo {todoRecurrenceIdentifier = recurrenceIdentifier}
  let journalStarts = seriesStarts [(journalUID journal, journalRecurrenceIdentifier journal, journalDateTimeStart journal) | journal <- calendarJournals calendar]
  journals <- forM (calendarJournals calendar) $ \journal -> do
    recurrenceIdentifier <- mRecurrenceIdentifierBesideSeriesP timeZones (M.lookup (journalUID journal) journalStarts) (journalRecurrenceIdentifier journal)
    pure journal {journalRecurrenceIdentifier = recurrenceIdentifier}
  pure
    calendar
      { calendarEvents = events,
        calendarTodos = todos,
        calendarJournals = journals
      }

-- | Without a series or without a recurrence identifier, there is nothing to
-- fit.
mRecurrenceIdentifierBesideSeriesP :: [TimeZone] -> Maybe DateTimeStart -> Maybe RecurrenceIdentifier -> Conform Void CalendarParseFixableError Void (Maybe RecurrenceIdentifier)
mRecurrenceIdentifierBesideSeriesP timeZones mSeriesStart mRecurrenceIdentifier =
  case mSeriesStart of
    Nothing -> pure mRecurrenceIdentifier
    Just seriesStart -> mapM (recurrenceIdentifierBesideSeriesP timeZones seriesStart) mRecurrenceIdentifier

-- | Leave out every component that equals an earlier one, while its UID must be
-- unique.
--
-- With a new UID, the copy would show up as another component.
withoutCopiesP :: Calendar -> Conform Void CalendarParseFixableError Void Calendar
withoutCopiesP calendar = do
  events <- omitCopiesP [(eventUniqueUID event, event) | event <- calendarEvents calendar]
  todos <- omitCopiesP [(todoUniqueUID todo, todo) | todo <- calendarTodos calendar]
  journals <- omitCopiesP [(journalUniqueUID journal, journal) | journal <- calendarJournals calendar]
  freeBusys <- omitCopiesP [(Just (freebusyUID freeBusy), freeBusy) | freeBusy <- calendarFreeBusys calendar]
  pure
    calendar
      { calendarEvents = events,
        calendarTodos = todos,
        calendarJournals = journals,
        calendarFreeBusys = freeBusys
      }

-- | Omit each component that equals an earlier one, given each component with
-- its UID if that must be unique.
omitCopiesP ::
  forall component.
  (Ord component) =>
  [(Maybe UID, component)] ->
  Conform Void CalendarParseFixableError Void [component]
omitCopiesP components = do
  let omitCopy :: Set component -> (Maybe UID, component) -> Conform Void CalendarParseFixableError Void (Set component, Maybe component)
      omitCopy seen (mUniqueUID, component) =
        case mUniqueUID of
          Nothing -> pure (seen, Just component)
          Just uid ->
            if S.member component seen
              then do
                emitFixableError $ CalendarParseFixableErrorCopyOmitted uid
                pure (seen, Nothing)
              else pure (S.insert component seen, Just component)
  (_, kept) <- mapAccumM omitCopy S.empty components
  pure (catMaybes kept)

-- | Give each component without a recurrence identifier that has the UID of an
-- earlier one of the same kind a new UID.
--
-- See [ref:UIDPerKind].
--
-- Components with a recurrence identifier keep their UID, so they stay with the
-- first component that has it.
uniqueUIDsP :: Calendar -> Conform Void CalendarParseFixableError Void Calendar
uniqueUIDsP calendar = do
  let allUIDs :: Set UID
      allUIDs =
        S.fromList $
          concat
            [ map eventUID (calendarEvents calendar),
              map todoUID (calendarTodos calendar),
              map journalUID (calendarJournals calendar),
              map freebusyUID (calendarFreeBusys calendar)
            ]
  (uids1, eventUIDs) <- replaceDuplicateUIDsP allUIDs [(eventUID event, eventRecurrenceIdentifier event) | event <- calendarEvents calendar]
  (uids2, todoUIDs) <- replaceDuplicateUIDsP uids1 [(todoUID todo, todoRecurrenceIdentifier todo) | todo <- calendarTodos calendar]
  (uids3, journalUIDs) <- replaceDuplicateUIDsP uids2 [(journalUID journal, journalRecurrenceIdentifier journal) | journal <- calendarJournals calendar]
  (_, freeBusyUIDs) <- replaceDuplicateUIDsP uids3 [(freebusyUID freeBusy, Nothing) | freeBusy <- calendarFreeBusys calendar]
  pure
    calendar
      { calendarEvents = zipWith (\event uid -> event {eventUID = uid}) (calendarEvents calendar) eventUIDs,
        calendarTodos = zipWith (\todo uid -> todo {todoUID = uid}) (calendarTodos calendar) todoUIDs,
        calendarJournals = zipWith (\journal uid -> journal {journalUID = uid}) (calendarJournals calendar) journalUIDs,
        calendarFreeBusys = zipWith (\freeBusy uid -> freeBusy {freebusyUID = uid}) (calendarFreeBusys calendar) freeBusyUIDs
      }

eventUniqueUID :: Event -> Maybe UID
eventUniqueUID event = uniqueUID (eventUID event) (eventRecurrenceIdentifier event)

todoUniqueUID :: Todo -> Maybe UID
todoUniqueUID todo = uniqueUID (todoUID todo) (todoRecurrenceIdentifier todo)

journalUniqueUID :: Journal -> Maybe UID
journalUniqueUID journal = uniqueUID (journalUID journal) (journalRecurrenceIdentifier journal)

-- | The UID of a component, if no other component of its kind may have it.
uniqueUID :: UID -> Maybe RecurrenceIdentifier -> Maybe UID
uniqueUID uid = \case
  Nothing -> Just uid
  Just _ -> Nothing

-- | Replace each UID that an earlier component has too by a new one that is not
-- taken, except beside a recurrence identifier.
--
-- This also gives the UIDs that are taken afterwards.
replaceDuplicateUIDsP ::
  Set UID ->
  [(UID, Maybe RecurrenceIdentifier)] ->
  Conform Void CalendarParseFixableError Void (Set UID, [UID])
replaceDuplicateUIDsP takenBefore components = do
  let unusedUID :: Set UID -> Word -> UID -> UID
      unusedUID taken suffix (UID uid) =
        let candidate = UID (T.concat [uid, "-", T.pack (show @Word suffix)])
         in if S.member candidate taken
              then unusedUID taken suffix candidate
              else candidate
  -- The first component with a UID keeps it, the second one gets the suffix 2,
  -- and so on.
  -- Counting them, rather than looking for the first free suffix, keeps this
  -- fast for a producer that gives every component the same UID.
  let replaceOne :: (Map UID Word, Set UID) -> (UID, Maybe RecurrenceIdentifier) -> Conform Void CalendarParseFixableError Void ((Map UID Word, Set UID), UID)
      replaceOne (nextSuffixes, taken) (uid, mRecurrenceIdentifier) =
        case mRecurrenceIdentifier of
          Just _ -> pure ((nextSuffixes, taken), uid)
          Nothing -> case M.lookup uid nextSuffixes of
            Nothing -> pure ((M.insert uid 2 nextSuffixes, taken), uid)
            Just suffix -> do
              let new = unusedUID taken suffix uid
              emitFixableError $ CalendarParseFixableErrorDuplicateUIDReplaced uid new
              pure ((M.insert uid (suffix + 1) nextSuffixes, S.insert new taken), new)
  ((_, takenAfter), replaced) <- mapAccumM replaceOne (M.empty, takenBefore) components
  pure (takenAfter, replaced)

-- | Make every value floating that is in a time zone without a VTIMEZONE, and
-- read every second 60 that its VTIMEZONE does not make a leap second as the
-- second 59.
--
-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- An individual "VTIMEZONE" calendar component MUST be specified for
-- each unique "TZID" parameter value specified in the iCalendar
-- object.
-- @
calendarInKnownTimeZonesP :: Calendar -> Conform Void CalendarParseFixableError Void Calendar
calendarInKnownTimeZonesP calendar = do
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Calendar _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  let definitions :: [TimeZone]
      definitions = calendarTimeZones calendar
  events <- mapM (eventInKnownTimeZonesP definitions) (calendarEvents calendar)
  todos <- mapM (todoInKnownTimeZonesP definitions) (calendarTodos calendar)
  journals <- mapM (journalInKnownTimeZonesP definitions) (calendarJournals calendar)
  freeBusys <- mapM (freeBusyInKnownTimeZonesP definitions) (calendarFreeBusys calendar)
  timeZones <- mapM (timeZoneInKnownTimeZonesP definitions) (calendarTimeZones calendar)
  otherProperties <- otherPropertiesInKnownTimeZonesP definitions (calendarOtherProperties calendar)
  pure
    calendar
      { calendarEvents = events,
        calendarTodos = todos,
        calendarJournals = journals,
        calendarFreeBusys = freeBusys,
        calendarTimeZones = timeZones,
        calendarOtherProperties = otherProperties
      }

-- | Leave out every end that is not later than its start, and repair the alarms
-- that are relative to it.
--
-- Parsing each component already does this, but the repairs of date-times in a
-- time zone can change how an end compares to its start since then: some became
-- floating, and some lost a second 60.
-- A free/busy component has only times in UTC, so nothing in it changed.
endsLaterThanStartsP :: Calendar -> Conform Void CalendarParseFixableError Void Calendar
endsLaterThanStartsP calendar = do
  events <- mapM (Event.eventEndLaterThanStartP >=> Event.eventAlarmsWithAnchors) (calendarEvents calendar)
  todos <- mapM (Todo.todoDueLaterThanStartP >=> Todo.todoAlarmsWithAnchors) (calendarTodos calendar)
  pure
    calendar
      { calendarEvents = events,
        calendarTodos = todos
      }

-- Gregorian is the only calendar scale, so this never renders anything and
-- every mutation of it is an equivalent one.
{-# ANN calendarScaleB ("DisableMutations" :: String) #-}
-- [section 3.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.1)
--
-- @
-- calscale   = "CALSCALE" calparam ":" calvalue CRLF
-- @
calendarScaleB :: CalendarScale -> Map ContentLineName (NonEmpty ContentLineValue)
calendarScaleB = optionalPropertyWithDefaultB defaultCalendarScale
