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
  ( module ICal.Component,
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
import Data.Functor.Const (Const (..))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe, maybeToList)
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Traversable (mapAccumM)
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import GHC.Generics (Generic)
import ICal.Component.Alarm
import ICal.Component.Class
import ICal.Component.Event
import ICal.Component.FreeBusy
import ICal.Component.Journal
import ICal.Component.TimeZone
import ICal.Component.Todo
import ICal.ContentLine
import ICal.Parameter
import ICal.Property
import ICal.Property.Other (OtherProperty)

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
      let calendarName = componentName (Proxy :: Proxy Calendar)
      mapM_ (emitFixableError . CalendarParseFixableErrorComponentOutsideCalendarOmitted) $
        M.keys (M.delete calendarName components)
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
          any (timeZoneIdentifierParamRefersTo tzid . timeZoneId) (calendarTimeZones calendar),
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
      getConst $
        traverseCalendarRecurrenceIdentifiers
          ( \seriesStart recurrenceIdentifier ->
              Const $
                declare "The RECURRENCE-ID has the same form as the DTSTART of its series" $
                  matchRecurrenceIdentifier seriesStart recurrenceIdentifier == recurrenceIdentifier
          )
          calendar,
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

    mProductIdentifier <- optionalPropertyP componentProperties
    calendarProductIdentifier <- case mProductIdentifier of
      Just pid -> pure pid
      -- The spec specifically says that prodid is required:
      -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
      --
      -- @
      --     ; The following are REQUIRED,
      --     ; but MUST NOT occur more than once.
      --     ;
      --     prodid
      -- @
      -- However, ICloud still produced a calendar without a prodid on 2023-04-28, for example.
      --
      Nothing -> do
        let added = ProductIdentifier "-//CompanyThatOutputsInvalidIcal/AppThatOutputsInvalidIcal//EN"
        emitFixableError $ CalendarParseFixableErrorMissingProductIdentifier added
        pure added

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
    calendarNames <- listOfPropertiesP componentProperties >>= uniqueLanguagesP nameLanguage
    calendarDescriptions <- listOfPropertiesP componentProperties >>= uniqueLanguagesP descriptionLanguage
    calendarCategories <- setOfPropertiesP componentProperties
    calendarImages <- listOfPropertiesP componentProperties
    calendarOtherProperties <- otherPropertiesP calendarPropertyNames componentProperties

    calendarTimeZones <- subComponentsP componentSubcomponents >>= uniqueTimeZonesP
    let timeZones :: CalendarTimeZones
        timeZones = CalendarTimeZones $ map (\timeZone -> (timeZoneId timeZone, timeZoneUTCOffsets timeZone)) calendarTimeZones
    calendarEvents <- subComponentsWithP (vEventP timeZones) componentSubcomponents >>= omitEventsWithoutStart calendarMethod
    calendarTodos <- subComponentsWithP (vTodoP timeZones) componentSubcomponents
    calendarJournals <- subComponentsWithP (vJournalP timeZones) componentSubcomponents
    calendarFreeBusys <- subComponentsP componentSubcomponents

    let calendar = Calendar {..}
    unless (calendarHasComponents calendar) $ unfixableError CalendarParseErrorCalendarWithoutComponents
    withoutCopies <- omitCalendarCopies (emitFixableError . CalendarParseFixableErrorCopyOmitted) calendar
    withUniqueUIDs <- replaceDuplicateUIDs (\old new -> emitFixableError (CalendarParseFixableErrorDuplicateUIDReplaced old new)) withoutCopies
    withFloatingTimes <-
      traverseCalendarTimeZones
        ( \tzid ->
            if any (timeZoneIdentifierParamRefersTo tzid . timeZoneId) calendarTimeZones
              then pure (Just tzid)
              else do
                emitFixableError $ CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid
                pure Nothing
        )
        withUniqueUIDs
    -- Date-times that became floating can be compared when they could not before.
    withLaterEnds <- omitCalendarEndsNotLater emitFixableError withFloatingTimes
    traverseCalendarRecurrenceIdentifiers fixRecurrenceIdentifier withLaterEnds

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

-- | Omit, with a fixable error, each event that needs a DTSTART but has none.
omitEventsWithoutStart :: Maybe Method -> [Event] -> CP [Event]
omitEventsWithoutStart mMethod =
  filterM $ \event -> do
    let allowed = methodAllowsEvent mMethod event
    unless allowed $
      emitFixableError $
        CalendarParseFixableErrorEventWithoutStartOmitted (eventUID event) (eventRecurrenceIdentifier event)
    pure allowed

-- | Omit, with a fixable error, each VTIMEZONE that a TZID parameter value
-- for an earlier one would also refer to.
uniqueTimeZonesP :: [TimeZone] -> CP [TimeZone]
uniqueTimeZonesP =
  uniqueOnP
    (tzidParam . timeZoneId)
    (CalendarParseFixableErrorDuplicateTimeZoneOmitted . tzidParam . timeZoneId)

-- | Omit, with a fixable error, each property in the same language as an
-- earlier one.
--
-- [section 3.2.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.10)
--
-- @
-- Otherwise, no default language is assumed.
-- @
--
-- So a property without a language may be in a different language than each of
-- the others, but nothing tells two properties without a language apart.
uniqueLanguagesP :: (IsProperty property) => (property -> Maybe Language) -> [property] -> CP [property]
uniqueLanguagesP language =
  uniqueOnP
    (fmap languageTag . language)
    (CalendarParseFixableErrorDuplicateLanguageOmitted . propertyContentLineB)

-- | Omit, with a fixable error, each value with the same key as an earlier one.
uniqueOnP :: forall a key. (Ord key) => (a -> key) -> (a -> CalendarParseFixableError) -> [a] -> CP [a]
uniqueOnP key duplicateError values = do
  let keep :: (Set key, [a]) -> a -> CP (Set key, [a])
      keep (seen, kept) value =
        if S.member (key value) seen
          then do
            emitFixableError $ duplicateError value
            pure (seen, kept)
          else pure (S.insert (key value) seen, value : kept)
  reverse . snd <$> foldM keep (S.empty, []) values

distinctOn :: (Ord key) => (a -> key) -> [a] -> Bool
distinctOn key values = length values == S.size (S.fromList (map key values))

-- | The VTIMEZONE that each TZID parameter value in a calendar refers to.
calendarTimeZoneMap :: Calendar -> Map TimeZoneIdentifierParam TimeZone
calendarTimeZoneMap calendar =
  M.fromList
    [ (tzid, timeZone)
    | tzid <- S.toList (calendarTimeZoneIdentifierParams calendar),
      timeZone <- maybeToList (find (timeZoneIdentifierParamRefersTo tzid . timeZoneId) (calendarTimeZones calendar))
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
calendarTimeZoneIdentifierParams =
  getConst . traverseCalendarTimeZones (Const . S.singleton)

-- | Make a recurrence identifier match the DTSTART of its series.
fixRecurrenceIdentifier :: DateTimeStart -> RecurrenceIdentifier -> CP RecurrenceIdentifier
fixRecurrenceIdentifier seriesStart recurrenceIdentifier = do
  let matching = matchRecurrenceIdentifier seriesStart recurrenceIdentifier
  when (matching /= recurrenceIdentifier) $
    emitFixableError $
      CalendarParseFixableErrorRecurrenceIdentifierGuess seriesStart recurrenceIdentifier matching
  pure matching

-- | Visit every recurrence identifier in a calendar of which the series is in
-- the calendar too, with the DTSTART of that series.
--
-- The series is the first component of the same kind with the same UID and a
-- DTSTART, but without a recurrence identifier.
traverseCalendarRecurrenceIdentifiers ::
  forall f.
  (Applicative f) =>
  (DateTimeStart -> RecurrenceIdentifier -> f RecurrenceIdentifier) ->
  Calendar ->
  f Calendar
traverseCalendarRecurrenceIdentifiers visit calendar =
  let visitComponents ::
        forall component.
        (component -> UID) ->
        (component -> Maybe DateTimeStart) ->
        (component -> Maybe RecurrenceIdentifier) ->
        (Maybe RecurrenceIdentifier -> component -> component) ->
        [component] ->
        f [component]
      visitComponents uidOf startOf recurrenceIdentifierOf withRecurrenceIdentifier components =
        let seriesStarts :: Map UID DateTimeStart
            seriesStarts =
              M.fromListWith (\_ earlier -> earlier) $
                mapMaybe
                  ( \component -> case recurrenceIdentifierOf component of
                      Nothing -> (,) (uidOf component) <$> startOf component
                      Just _ -> Nothing
                  )
                  components
            visitComponent :: component -> f component
            visitComponent component =
              case (,) <$> recurrenceIdentifierOf component <*> M.lookup (uidOf component) seriesStarts of
                Nothing -> pure component
                Just (recurrenceIdentifier, seriesStart) ->
                  (\new -> withRecurrenceIdentifier (Just new) component) <$> visit seriesStart recurrenceIdentifier
         in traverse visitComponent components
   in ( \events todos journals ->
          calendar
            { calendarEvents = events,
              calendarTodos = todos,
              calendarJournals = journals
            }
      )
        <$> visitComponents eventUID eventDateTimeStart eventRecurrenceIdentifier (\rid event -> event {eventRecurrenceIdentifier = rid}) (calendarEvents calendar)
        <*> visitComponents todoUID todoDateTimeStart todoRecurrenceIdentifier (\rid todo -> todo {todoRecurrenceIdentifier = rid}) (calendarTodos calendar)
        <*> visitComponents journalUID journalDateTimeStart journalRecurrenceIdentifier (\rid journal -> journal {journalRecurrenceIdentifier = rid}) (calendarJournals calendar)

-- | Leave out every component that equals an earlier one, while its UID must be
-- unique, and report that UID.
--
-- With a new UID, the copy would show up as another component.
omitCalendarCopies :: (Monad m) => (UID -> m ()) -> Calendar -> m Calendar
omitCalendarCopies report calendar = do
  events <- omitCopies report eventUniqueUID (calendarEvents calendar)
  todos <- omitCopies report todoUniqueUID (calendarTodos calendar)
  journals <- omitCopies report journalUniqueUID (calendarJournals calendar)
  freeBusys <- omitCopies report (Just . freebusyUID) (calendarFreeBusys calendar)
  pure
    calendar
      { calendarEvents = events,
        calendarTodos = todos,
        calendarJournals = journals,
        calendarFreeBusys = freeBusys
      }

omitCopies ::
  forall m component.
  (Monad m, Ord component) =>
  (UID -> m ()) ->
  -- | The UID, if it must be unique
  (component -> Maybe UID) ->
  [component] ->
  m [component]
omitCopies report uniqueUIDOf components = do
  let omitCopy :: Set component -> component -> m (Set component, Maybe component)
      omitCopy seen component =
        case uniqueUIDOf component of
          Nothing -> pure (seen, Just component)
          Just uid ->
            if S.member component seen
              then do
                report uid
                pure (seen, Nothing)
              else pure (S.insert component seen, Just component)
  (_, kept) <- mapAccumM omitCopy S.empty components
  pure (catMaybes kept)

-- | Give each component without a recurrence identifier that has the UID of an
-- earlier one of the same kind a new UID, and report the old and the new one.
--
-- See [ref:UIDPerKind].
--
-- Components with a recurrence identifier keep their UID, so they stay with the
-- first component that has it.
replaceDuplicateUIDs :: (Monad m) => (UID -> UID -> m ()) -> Calendar -> m Calendar
replaceDuplicateUIDs report calendar = do
  let allUIDs :: Set UID
      allUIDs =
        S.fromList $
          concat
            [ map eventUID (calendarEvents calendar),
              map todoUID (calendarTodos calendar),
              map journalUID (calendarJournals calendar),
              map freebusyUID (calendarFreeBusys calendar)
            ]
  (uids1, events) <- replaceDuplicateUIDsIn report eventUniqueUID (\uid event -> event {eventUID = uid}) allUIDs (calendarEvents calendar)
  (uids2, todos) <- replaceDuplicateUIDsIn report todoUniqueUID (\uid todo -> todo {todoUID = uid}) uids1 (calendarTodos calendar)
  (uids3, journals) <- replaceDuplicateUIDsIn report journalUniqueUID (\uid journal -> journal {journalUID = uid}) uids2 (calendarJournals calendar)
  (_, freeBusys) <- replaceDuplicateUIDsIn report (Just . freebusyUID) (\uid freeBusy -> freeBusy {freebusyUID = uid}) uids3 (calendarFreeBusys calendar)
  pure
    calendar
      { calendarEvents = events,
        calendarTodos = todos,
        calendarJournals = journals,
        calendarFreeBusys = freeBusys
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

-- | Give each component that has the UID of an earlier one, while it must be
-- unique, a new UID that is not taken.
--
-- This also gives the UIDs that are taken afterwards.
replaceDuplicateUIDsIn ::
  forall m component.
  (Monad m) =>
  (UID -> UID -> m ()) ->
  -- | The UID, if it must be unique
  (component -> Maybe UID) ->
  (UID -> component -> component) ->
  Set UID ->
  [component] ->
  m (Set UID, [component])
replaceDuplicateUIDsIn report uniqueUIDOf withUID takenBefore components = do
  -- The first component with a UID keeps it, the second one gets the suffix 2,
  -- and so on.
  -- Counting them, rather than looking for the first free suffix, keeps this
  -- fast for a producer that gives every component the same UID.
  let replaceOne :: (Map UID Word, Set UID) -> component -> m ((Map UID Word, Set UID), component)
      replaceOne (nextSuffixes, taken) component =
        case uniqueUIDOf component of
          Nothing -> pure ((nextSuffixes, taken), component)
          Just uid -> case M.lookup uid nextSuffixes of
            Nothing -> pure ((M.insert uid 2 nextSuffixes, taken), component)
            Just suffix -> do
              let new = unusedUID taken suffix uid
              report uid new
              pure ((M.insert uid (suffix + 1) nextSuffixes, S.insert new taken), withUID new component)
  ((_, takenAfter), replaced) <- mapAccumM replaceOne (M.empty, takenBefore) components
  pure (takenAfter, replaced)

-- | Add a suffix to a UID, as often as it takes to get one that is not taken.
unusedUID :: Set UID -> Word -> UID -> UID
unusedUID taken suffix (UID uid) =
  let candidate = UID (T.concat [uid, "-", T.pack (show @Word suffix)])
   in if S.member candidate taken
        then unusedUID taken suffix candidate
        else candidate

-- | Leave out every end that is not later than its start, and report it
omitCalendarEndsNotLater :: (Applicative f) => (CalendarParseFixableError -> f ()) -> Calendar -> f Calendar
omitCalendarEndsNotLater report calendar =
  ( \events todos freeBusys ->
      calendar
        { calendarEvents = events,
          calendarTodos = todos,
          calendarFreeBusys = freeBusys
        }
  )
    <$> traverse (omitEventEndNotLater report) (calendarEvents calendar)
    <*> traverse (omitTodoDueNotLater report) (calendarTodos calendar)
    <*> traverse (omitFreeBusyEndNotLater report) (calendarFreeBusys calendar)

-- | Visit the time zones of a calendar, whose date-times become floating when
-- the visit gives no time zone.
traverseCalendarTimeZones ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  Calendar ->
  f Calendar
traverseCalendarTimeZones visit calendar =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new field that holds date-times gets visited too.
  let Calendar _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in ( \events todos journals freeBusys timeZones others ->
          calendar
            { calendarEvents = events,
              calendarTodos = todos,
              calendarJournals = journals,
              calendarFreeBusys = freeBusys,
              calendarTimeZones = timeZones,
              calendarOtherProperties = others
            }
      )
        <$> traverse (traverseEventTimeZones visit) (calendarEvents calendar)
        <*> traverse (traverseTodoTimeZones visit) (calendarTodos calendar)
        <*> traverse (traverseJournalTimeZones visit) (calendarJournals calendar)
        <*> traverse (traverseFreeBusyTimeZones visit) (calendarFreeBusys calendar)
        <*> traverse (traverseTimeZoneTimeZones visit) (calendarTimeZones calendar)
        <*> traverseOtherPropertiesTimeZones visit (calendarOtherProperties calendar)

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
