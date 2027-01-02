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

module ICal.Component.TimeZone
  ( TimeZone (..),
    makeTimeZone,
    timeZonePropertyNames,
    timeZoneTimesInTimeZones,
    lookupTimeZone,
    timeZoneAllowsLocalTime,
    timeZoneUTCOffsets,
    TimeZoneObservance (..),
    Daylight (..),
    Standard (..),
    Observance (..),
    makeObservance,
    observancePropertyNames,
    isObservanceRecurrenceDateTimes,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad
import Data.List (find)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe)
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.Component.Class
import ICal.ContentLine (ContentLineName)
import ICal.Parameter (TimeZoneIdentifierParam)
import ICal.Property
import ICal.Property.Other (OtherProperty)
import ICal.PropertyType.Date (Date (..))
import ICal.PropertyType.DateTime
import ICal.PropertyType.DateTimes (DateTimes (..))
import ICal.PropertyType.RecurrenceRule
import ICal.PropertyType.Time (TimeInTimeZone)
import ICal.PropertyType.UTCOffset (UTCOffset, utcOffsetAllowsLocalTime, utcOffsetLocalTimeToUTC)
import ICal.Repair
import ICal.WholeTime

-- |
--
-- === [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- Component Name:  VTIMEZONE
--
-- Purpose:  Provide a grouping of component properties that defines a
--    time zone.
--
-- Format Definition:  A "VTIMEZONE" calendar component is defined by
--    the following notation:
--
--     timezonec  = "BEGIN" ":" "VTIMEZONE" CRLF
--                  *(
--                  ;
--                  ; 'tzid' is REQUIRED, but MUST NOT occur more
--                  ; than once.
--                  ;
--                  tzid /
--                  ;
--                  ; 'last-mod' and 'tzurl' are OPTIONAL,
--                  ; but MUST NOT occur more than once.
--                  ;
--                  last-mod / tzurl /
--                  ;
--                  ; One of 'standardc' or 'daylightc' MUST occur
--                  ; and each MAY occur more than once.
--                  ;
--                  standardc / daylightc /
--                  ;
--                  ; The following are OPTIONAL,
--                  ; and MAY occur more than once.
--                  ;
--                  x-prop / iana-prop
--                  ;
--                  )
--                  "END" ":" "VTIMEZONE" CRLF
--
--     standardc  = "BEGIN" ":" "STANDARD" CRLF
--                  tzprop
--                  "END" ":" "STANDARD" CRLF
--
--     daylightc  = "BEGIN" ":" "DAYLIGHT" CRLF
--                  tzprop
--                  "END" ":" "DAYLIGHT" CRLF
--
--     tzprop     = *(
--                  ;
--                  ; The following are REQUIRED,
--                  ; but MUST NOT occur more than once.
--                  ;
--                  dtstart / tzoffsetto / tzoffsetfrom /
--                  ;
--                  ; The following is OPTIONAL,
--                  ; but SHOULD NOT occur more than once.
--                  ;
--                  rrule /
--                  ;
--                  ; The following are OPTIONAL,
--                  ; and MAY occur more than once.
--                  ;
--                  comment / rdate / tzname / x-prop / iana-prop
--                  ;
--                  )
--
-- Description:  A time zone is unambiguously defined by the set of time
--    measurement rules determined by the governing body for a given
--    geographic area.  These rules describe, at a minimum, the base
--
--    offset from UTC for the time zone, often referred to as the
--    Standard Time offset.  Many locations adjust their Standard Time
--    forward or backward by one hour, in order to accommodate seasonal
--    changes in number of daylight hours, often referred to as Daylight
--    Saving Time.  Some locations adjust their time by a fraction of an
--    hour.  Standard Time is also known as Winter Time.  Daylight
--    Saving Time is also known as Advanced Time, Summer Time, or Legal
--    Time in certain countries.  The following table shows the changes
--    in time zone rules in effect for New York City starting from 1967.
--    Each line represents a description or rule for a particular
--    observance.
--
--                       Effective Observance Rule
--
--   +-----------+--------------------------+--------+--------------+
--   | Date      | (Date-Time)              | Offset | Abbreviation |
--   +-----------+--------------------------+--------+--------------+
--   | 1967-1973 | last Sun in Apr, 02:00   | -0400  | EDT          |
--   |           |                          |        |              |
--   | 1967-2006 | last Sun in Oct, 02:00   | -0500  | EST          |
--   |           |                          |        |              |
--   | 1974-1974 | Jan 6, 02:00             | -0400  | EDT          |
--   |           |                          |        |              |
--   | 1975-1975 | Feb 23, 02:00            | -0400  | EDT          |
--   |           |                          |        |              |
--   | 1976-1986 | last Sun in Apr, 02:00   | -0400  | EDT          |
--   |           |                          |        |              |
--   | 1987-2006 | first Sun in Apr, 02:00  | -0400  | EDT          |
--   |           |                          |        |              |
--   | 2007-*    | second Sun in Mar, 02:00 | -0400  | EDT          |
--   |           |                          |        |              |
--   | 2007-*    | first Sun in Nov, 02:00  | -0500  | EST          |
--   +-----------+--------------------------+--------+--------------+
--
-- Note: The specification of a global time zone registry is not
--       addressed by this document and is left for future study.
--       However, implementers may find the TZ database [TZDB] a useful
--       reference.  It is an informal, public-domain collection of time
--       zone information, which is currently being maintained by
--       volunteer Internet participants, and is used in several
--       operating systems.  This database contains current and
--       historical time zone information for a wide variety of
--       locations around the globe; it provides a time zone identifier
--       for every unique time zone rule set in actual use since 1970,
--       with historical data going back to the introduction of standard
--       time.
--
--    Interoperability between two calendaring and scheduling
--    applications, especially for recurring events, to-dos or journal
--    entries, is dependent on the ability to capture and convey date
--    and time information in an unambiguous format.  The specification
--    of current time zone information is integral to this behavior.
--
--    If present, the "VTIMEZONE" calendar component defines the set of
--    Standard Time and Daylight Saving Time observances (or rules) for
--    a particular time zone for a given interval of time.  The
--    "VTIMEZONE" calendar component cannot be nested within other
--    calendar components.  Multiple "VTIMEZONE" calendar components can
--    exist in an iCalendar object.  In this situation, each "VTIMEZONE"
--    MUST represent a unique time zone definition.  This is necessary
--    for some classes of events, such as airline flights, that start in
--    one time zone and end in another.
--
--    The "VTIMEZONE" calendar component MUST include the "TZID"
--    property and at least one definition of a "STANDARD" or "DAYLIGHT"
--    sub-component.  The "STANDARD" or "DAYLIGHT" sub-component MUST
--    include the "DTSTART", "TZOFFSETFROM", and "TZOFFSETTO"
--    properties.
--
--    An individual "VTIMEZONE" calendar component MUST be specified for
--    each unique "TZID" parameter value specified in the iCalendar
--    object.  In addition, a "VTIMEZONE" calendar component, referred
--    to by a recurring calendar component, MUST provide valid time zone
--    information for all recurrence instances.
--
--    Each "VTIMEZONE" calendar component consists of a collection of
--    one or more sub-components that describe the rule for a particular
--    observance (either a Standard Time or a Daylight Saving Time
--    observance).  The "STANDARD" sub-component consists of a
--    collection of properties that describe Standard Time.  The
--    "DAYLIGHT" sub-component consists of a collection of properties
--    that describe Daylight Saving Time.  In general, this collection
--    of properties consists of:
--
--    *  the first onset DATE-TIME for the observance;
--
--    *  the last onset DATE-TIME for the observance, if a last onset is
--       known;
--
--    *  the offset to be applied for the observance;
--
--    *  a rule that describes the day and time when the observance
--       takes effect;
--
--    *  an optional name for the observance.
--
--    For a given time zone, there may be multiple unique definitions of
--    the observances over a period of time.  Each observance is
--    described using either a "STANDARD" or "DAYLIGHT" sub-component.
--    The collection of these sub-components is used to describe the
--    time zone for a given period of time.  The offset to apply at any
--    given time is found by locating the observance that has the last
--    onset date and time before the time in question, and using the
--    offset value from that observance.
--
--    The top-level properties in a "VTIMEZONE" calendar component are:
--
--    The mandatory "TZID" property is a text value that uniquely
--    identifies the "VTIMEZONE" calendar component within the scope of
--    an iCalendar object.
--
--    The optional "LAST-MODIFIED" property is a UTC value that
--    specifies the date and time that this time zone definition was
--    last updated.
--
--    The optional "TZURL" property is a url value that points to a
--    published "VTIMEZONE" definition.  "TZURL" SHOULD refer to a
--    resource that is accessible by anyone who might need to interpret
--    the object.  This SHOULD NOT normally be a "file" URL or other URL
--    that is not widely accessible.
--
--    The collection of properties that are used to define the
--    "STANDARD" and "DAYLIGHT" sub-components include:
--
--    The mandatory "DTSTART" property gives the effective onset date
--    and local time for the time zone sub-component definition.
--    "DTSTART" in this usage MUST be specified as a date with a local
--    time value.
--
--    The mandatory "TZOFFSETFROM" property gives the UTC offset that is
--    in use when the onset of this time zone observance begins.
--    "TZOFFSETFROM" is combined with "DTSTART" to define the effective
--    onset for the time zone sub-component definition.  For example,
--    the following represents the time at which the observance of
--    Standard Time took effect in Fall 1967 for New York City:
--
--     DTSTART:19671029T020000
--
--     TZOFFSETFROM:-0400
--
--    The mandatory "TZOFFSETTO" property gives the UTC offset for the
--    time zone sub-component (Standard Time or Daylight Saving Time)
--    when this observance is in use.
--
--    The optional "TZNAME" property is the customary name for the time
--    zone.  This could be used for displaying dates.
--
--    The onset DATE-TIME values for the observance defined by the time
--    zone sub-component is defined by the "DTSTART", "RRULE", and
--    "RDATE" properties.
--
--    The "RRULE" property defines the recurrence rule for the onset of
--    the observance defined by this time zone sub-component.  Some
--    specific requirements for the usage of "RRULE" for this purpose
--    include:
--
--    *  If observance is known to have an effective end date, the
--       "UNTIL" recurrence rule parameter MUST be used to specify the
--       last valid onset of this observance (i.e., the UNTIL DATE-TIME
--       will be equal to the last instance generated by the recurrence
--       pattern).  It MUST be specified in UTC time.
--
--    *  The "DTSTART" and the "TZOFFSETFROM" properties MUST be used
--       when generating the onset DATE-TIME values (instances) from the
--       "RRULE".
--
--    The "RDATE" property can also be used to define the onset of the
--    observance by giving the individual onset date and times.  "RDATE"
--    in this usage MUST be specified as a date with local time value,
--    relative to the UTC offset specified in the "TZOFFSETFROM"
--    property.
--
--    The optional "COMMENT" property is also allowed for descriptive
--    explanatory text.
--
-- Example:  The following are examples of the "VTIMEZONE" calendar
--    component:
--
--    This is an example showing all the time zone rules for New York
--    City since April 30, 1967 at 03:00:00 EDT.
--
--     BEGIN:VTIMEZONE
--     TZID:America/New_York
--     LAST-MODIFIED:20050809T050000Z
--     BEGIN:DAYLIGHT
--     DTSTART:19670430T020000
--     RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=-1SU;UNTIL=19730429T070000Z
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     BEGIN:STANDARD
--
--     DTSTART:19671029T020000
--     RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU;UNTIL=20061029T060000Z
--     TZOFFSETFROM:-0400
--     TZOFFSETTO:-0500
--     TZNAME:EST
--     END:STANDARD
--     BEGIN:DAYLIGHT
--     DTSTART:19740106T020000
--     RDATE:19750223T020000
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     BEGIN:DAYLIGHT
--     DTSTART:19760425T020000
--     RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=-1SU;UNTIL=19860427T070000Z
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     BEGIN:DAYLIGHT
--     DTSTART:19870405T020000
--     RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=1SU;UNTIL=20060402T070000Z
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     BEGIN:DAYLIGHT
--     DTSTART:20070311T020000
--     RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     BEGIN:STANDARD
--     DTSTART:20071104T020000
--     RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU
--     TZOFFSETFROM:-0400
--     TZOFFSETTO:-0500
--     TZNAME:EST
--     END:STANDARD
--     END:VTIMEZONE
--
--    This is an example showing time zone information for New York City
--    using only the "DTSTART" property.  Note that this is only
--    suitable for a recurring event that starts on or later than March
--    11, 2007 at 03:00:00 EDT (i.e., the earliest effective transition
--    date and time) and ends no later than March 9, 2008 at 01:59:59
--    EST (i.e., latest valid date and time for EST in this scenario).
--    For example, this can be used for a recurring event that occurs
--    every Friday, 8:00 A.M.-9:00 A.M., starting June 1, 2007, ending
--    December 31, 2007,
--
--     BEGIN:VTIMEZONE
--     TZID:America/New_York
--     LAST-MODIFIED:20050809T050000Z
--     BEGIN:STANDARD
--     DTSTART:20071104T020000
--     TZOFFSETFROM:-0400
--     TZOFFSETTO:-0500
--     TZNAME:EST
--     END:STANDARD
--     BEGIN:DAYLIGHT
--     DTSTART:20070311T020000
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     END:VTIMEZONE
--
--    This is a simple example showing the current time zone rules for
--    New York City using a "RRULE" recurrence pattern.  Note that there
--    is no effective end date to either of the Standard Time or
--    Daylight Time rules.  This information would be valid for a
--    recurring event starting today and continuing indefinitely.
--
--     BEGIN:VTIMEZONE
--     TZID:America/New_York
--     LAST-MODIFIED:20050809T050000Z
--     TZURL:http://zones.example.com/tz/America-New_York.ics
--     BEGIN:STANDARD
--     DTSTART:20071104T020000
--     RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU
--     TZOFFSETFROM:-0400
--     TZOFFSETTO:-0500
--     TZNAME:EST
--     END:STANDARD
--     BEGIN:DAYLIGHT
--     DTSTART:20070311T020000
--     RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     END:VTIMEZONE
--
--    This is an example showing a set of rules for a fictitious time
--    zone where the Daylight Time rule has an effective end date (i.e.,
--    after that date, Daylight Time is no longer observed).
--
--     BEGIN:VTIMEZONE
--     TZID:Fictitious
--     LAST-MODIFIED:19870101T000000Z
--     BEGIN:STANDARD
--     DTSTART:19671029T020000
--     RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=10
--     TZOFFSETFROM:-0400
--     TZOFFSETTO:-0500
--     TZNAME:EST
--     END:STANDARD
--     BEGIN:DAYLIGHT
--     DTSTART:19870405T020000
--     RRULE:FREQ=YEARLY;BYDAY=1SU;BYMONTH=4;UNTIL=19980404T070000Z
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     END:VTIMEZONE
--
--    This is an example showing a set of rules for a fictitious time
--    zone where the first Daylight Time rule has an effective end date.
--    There is a second Daylight Time rule that picks up where the other
--    left off.
--
--     BEGIN:VTIMEZONE
--     TZID:Fictitious
--     LAST-MODIFIED:19870101T000000Z
--     BEGIN:STANDARD
--     DTSTART:19671029T020000
--     RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=10
--     TZOFFSETFROM:-0400
--     TZOFFSETTO:-0500
--     TZNAME:EST
--     END:STANDARD
--     BEGIN:DAYLIGHT
--     DTSTART:19870405T020000
--     RRULE:FREQ=YEARLY;BYDAY=1SU;BYMONTH=4;UNTIL=19980404T070000Z
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     BEGIN:DAYLIGHT
--     DTSTART:19990424T020000
--     RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=4
--     TZOFFSETFROM:-0500
--     TZOFFSETTO:-0400
--     TZNAME:EDT
--     END:DAYLIGHT
--     END:VTIMEZONE
-- @
--
-- [Erratum 8398](https://www.rfc-editor.org/errata/eid8398)
--
-- @
-- It should say:
--
-- tzprop     = *(
--              ;
--              ; The following are REQUIRED,
--              ; but MUST NOT occur more than once.
--              ;
--              dtstart / tzoffsetto / tzoffsetfrom /
--              ;
--              ; The following is OPTIONAL,
--              ; but SHOULD NOT occur more than once.
--              ;
--              rrule /
--              ;
--              ; The following are OPTIONAL,
--              ; and MAY occur more than once.
--              ;
--              comment / exdate / rdate / tzname / x-prop / iana-prop
--              ;
--              )
-- @
--
-- That erratum is only reported, but we follow it, because the definition of
-- EXDATE allows it in STANDARD and DAYLIGHT.
-- All implementations that we test with accept it there.
data TimeZone = TimeZone
  { -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- ; 'tzid' is REQUIRED, but MUST NOT occur more
    -- ; than once.
    -- ;
    -- tzid /
    -- @
    timeZoneId :: !TimeZoneIdentifier,
    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- ; 'last-mod' and 'tzurl' are OPTIONAL,
    -- ; but MUST NOT occur more than once.
    -- ;
    -- last-mod / tzurl /
    -- @
    timeZoneLastModified :: !(Maybe LastModified),
    timeZoneURL :: !(Maybe TimeZoneURL),
    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- ; One of 'standardc' or 'daylightc' MUST occur
    -- ; and each MAY occur more than once.
    -- ;
    -- standardc / daylightc /
    -- @
    timeZoneObservances :: !(Set TimeZoneObservance),
    -- | RFC 5545 does not allow RELATED-TO in this component, but RFC 9253 does.
    --
    -- [RFC 5545 section 3.8.4.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.5)
    --
    -- @
    -- Conformance:  This property can be specified in the "VEVENT",
    --    "VTODO", and "VJOURNAL" calendar components.
    -- @
    --
    -- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- Conformance:  This property MAY be specified in any iCalendar
    --    component.
    -- @
    timeZoneRelatedTos :: !(Set RelatedTo),
    -- | [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Purpose:  This property defines the formal categories for a calendar
    --    component.
    -- @
    timeZoneConcepts :: !(Set Concept),
    -- | [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Purpose:  This property provides a reference to external information
    --    related to a component.
    -- @
    timeZoneLinks :: !(Set Link),
    -- | [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- Purpose:  This property value acts as a key for associated iCalendar
    --    entities.
    -- @
    timeZoneReferenceIdentifiers :: !(Set ReferenceIdentifier),
    -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; and MAY occur more than once.
    -- ;
    -- x-prop / iana-prop
    -- @
    timeZoneOtherProperties :: !(Map ContentLineName (NonEmpty OtherProperty))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity TimeZone where
  validate = validateTimeZone

{-# ANN validateTimeZone ("DisableMutations" :: String) #-}
validateTimeZone :: TimeZone -> Validation
validateTimeZone tz@TimeZone {..} =
  mconcat
    [ genericValidate tz,
      declare "there is at least one timezone observance" $
        not $
          S.null timeZoneObservances,
      validateOtherProperties timeZoneOtherProperties
    ]

instance NFData TimeZone

instance IsComponent TimeZone where
  componentName Proxy = ComponentName "VTIMEZONE"
  componentP = vTimeZoneP
  componentB = vTimeZoneB

makeTimeZone :: TimeZoneIdentifier -> Set TimeZoneObservance -> TimeZone
makeTimeZone tzid observances =
  TimeZone
    { timeZoneId = tzid,
      timeZoneLastModified = Nothing,
      timeZoneURL = Nothing,
      timeZoneObservances = observances,
      timeZoneRelatedTos = S.empty,
      timeZoneConcepts = S.empty,
      timeZoneLinks = S.empty,
      timeZoneReferenceIdentifiers = S.empty,
      timeZoneOtherProperties = M.empty
    }

-- [check:tag TimeZonePropertyNames]
-- Name every property that the time zone has a field for,
-- so that it does not parse into the other properties as well.
timeZonePropertyNames :: Set ContentLineName
timeZonePropertyNames =
  S.fromList
    [ propertyName (Proxy @TimeZoneIdentifier),
      propertyName (Proxy @LastModified),
      propertyName (Proxy @TimeZoneURL),
      propertyName (Proxy @RelatedTo),
      propertyName (Proxy @Concept),
      propertyName (Proxy @Link),
      propertyName (Proxy @ReferenceIdentifier)
    ]

-- [check:ref TimeZonePropertyNames]
--
-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- timezonec  = "BEGIN" ":" "VTIMEZONE" CRLF
--              *(
--              ;
--              ; 'tzid' is REQUIRED, but MUST NOT occur more
--              ; than once.
--              ;
--              tzid /
--              ;
--
--              ; 'last-mod' and 'tzurl' are OPTIONAL,
--              ; but MUST NOT occur more than once.
--              ;
--              last-mod / tzurl /
--              ;
--              ; One of 'standardc' or 'daylightc' MUST occur
--              ; and each MAY occur more than once.
--              ;
--              standardc / daylightc /
--              ;
--              ; The following are OPTIONAL,
--              ; and MAY occur more than once.
--              ;
--              x-prop / iana-prop
--              ;
--              )
--              "END" ":" "VTIMEZONE" CRLF
-- @
vTimeZoneP :: Component -> CP TimeZone
vTimeZoneP Component {..} = do
  timeZoneId <- requiredPropertyP componentProperties

  timeZoneLastModified <- optionalPropertyP componentProperties
  timeZoneURL <- optionalPropertyP componentProperties

  standards <- subComponentsP componentSubcomponents
  daylights <- subComponentsP componentSubcomponents
  let os = map TimeZoneObservanceStandard standards <> map TimeZoneObservanceDaylight daylights
  timeZoneObservances <- case NE.nonEmpty os of
    Nothing -> unfixableError $ CalendarParseErrorTimeZone TimeZoneParseErrorNoObservances
    Just ne -> pure $ S.fromList $ NE.toList ne

  timeZoneRelatedTos <- setOfPropertiesP componentProperties
  timeZoneConcepts <- setOfPropertiesP componentProperties
  timeZoneLinks <- setOfPropertiesP componentProperties
  timeZoneReferenceIdentifiers <- setOfPropertiesP componentProperties
  timeZoneOtherProperties <- otherPropertiesP timeZonePropertyNames componentProperties
  pure TimeZone {..}

-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- timezonec  = "BEGIN" ":" "VTIMEZONE" CRLF
--              *(
--              ;
--              ; 'tzid' is REQUIRED, but MUST NOT occur more
--              ; than once.
--              ;
--              tzid /
--              ;
--
--              ; 'last-mod' and 'tzurl' are OPTIONAL,
--              ; but MUST NOT occur more than once.
--              ;
--              last-mod / tzurl /
--              ;
--              ; One of 'standardc' or 'daylightc' MUST occur
--              ; and each MAY occur more than once.
--              ;
--              standardc / daylightc /
--              ;
--              ; The following are OPTIONAL,
--              ; and MAY occur more than once.
--              ;
--              x-prop / iana-prop
--              ;
--              )
--              "END" ":" "VTIMEZONE" CRLF
-- @
vTimeZoneB :: TimeZone -> Component
vTimeZoneB TimeZone {..} =
  Component
    { componentProperties =
        mconcat
          [ requiredPropertyB timeZoneId,
            optionalPropertyB timeZoneLastModified,
            optionalPropertyB timeZoneURL,
            setOfPropertiesB timeZoneRelatedTos,
            setOfPropertiesB timeZoneConcepts,
            setOfPropertiesB timeZoneLinks,
            setOfPropertiesB timeZoneReferenceIdentifiers,
            otherPropertiesB timeZoneOtherProperties
          ],
      componentSubcomponents =
        M.unionsWith (<>) $
          map
            ( \case
                TimeZoneObservanceStandard s -> namedComponentMapB s
                TimeZoneObservanceDaylight d -> namedComponentMapB d
            )
            (S.toList timeZoneObservances)
    }

data TimeZoneObservance
  = TimeZoneObservanceStandard !Standard
  | TimeZoneObservanceDaylight !Daylight
  deriving (Show, Eq, Ord, Generic)

instance Validity TimeZoneObservance

instance NFData TimeZoneObservance

newtype Standard = Standard {unStandard :: Observance}
  deriving (Show, Eq, Ord, Generic)

instance Validity Standard

instance NFData Standard

instance IsComponent Standard where
  componentName Proxy = ComponentName "STANDARD"

  -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
  --
  -- @
  -- standardc  = "BEGIN" ":" "STANDARD" CRLF
  --              tzprop
  --              "END" ":" "STANDARD" CRLF
  -- @
  componentP = fmap Standard . observanceP

  -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
  --
  -- @
  -- standardc  = "BEGIN" ":" "STANDARD" CRLF
  --              tzprop
  --              "END" ":" "STANDARD" CRLF
  -- @
  componentB = observanceB . unStandard

newtype Daylight = Daylight {unDaylight :: Observance}
  deriving (Show, Eq, Ord, Generic)

instance Validity Daylight

instance NFData Daylight

instance IsComponent Daylight where
  componentName Proxy = ComponentName "DAYLIGHT"

  -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
  --
  -- @
  -- daylightc  = "BEGIN" ":" "DAYLIGHT" CRLF
  --              tzprop
  --              "END" ":" "DAYLIGHT" CRLF
  -- @
  componentP = fmap Daylight . observanceP

  -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
  --
  -- @
  -- daylightc  = "BEGIN" ":" "DAYLIGHT" CRLF
  --              tzprop
  --              "END" ":" "DAYLIGHT" CRLF
  -- @
  componentB = observanceB . unDaylight

data Observance = Observance
  { -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- ; The following are REQUIRED,
    -- ; but MUST NOT occur more than once.
    -- ;
    -- dtstart / tzoffsetto / tzoffsetfrom /
    -- @
    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- The mandatory "DTSTART" property gives the effective onset date
    -- and local time for the time zone sub-component definition.
    -- "DTSTART" in this usage MUST be specified as a date with a local
    -- time value.
    -- @
    observanceDateTimeStart :: !WholeLocalTime,
    observanceTimeZoneOffsetTo :: !TimeZoneOffsetTo,
    observanceTimeZoneOffsetFrom :: !TimeZoneOffsetFrom,
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- ; The following is OPTIONAL,
    -- ; but SHOULD NOT occur more than once.
    -- ;
    -- rrule /
    -- @
    observanceRecurrenceRules :: !(Set RecurrenceRule),
    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; and MAY occur more than once.
    -- ;
    -- comment / rdate / tzname / x-prop / iana-prop
    -- @
    --
    -- [Erratum 8398](https://www.rfc-editor.org/errata/eid8398)
    --
    -- @
    -- It should say:
    --
    -- tzprop     = *(
    --              ;
    --              ; The following are REQUIRED,
    --              ; but MUST NOT occur more than once.
    --              ;
    --              dtstart / tzoffsetto / tzoffsetfrom /
    --              ;
    --              ; The following is OPTIONAL,
    --              ; but SHOULD NOT occur more than once.
    --              ;
    --              rrule /
    --              ;
    --              ; The following are OPTIONAL,
    --              ; and MAY occur more than once.
    --              ;
    --              comment / exdate / rdate / tzname / x-prop / iana-prop
    --              ;
    --              )
    -- @
    observanceComment :: !(Set Comment),
    observanceExceptionDateTimes :: !(Set ExceptionDateTimes),
    observanceRecurrenceDateTimes :: !(Set RecurrenceDateTimes),
    observanceTimeZoneName :: !(Set TimeZoneName),
    -- | RFC 5545 does not allow RELATED-TO in this component, but RFC 9253 does.
    --
    -- [RFC 5545 section 3.8.4.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.5)
    --
    -- @
    -- Conformance:  This property can be specified in the "VEVENT",
    --    "VTODO", and "VJOURNAL" calendar components.
    -- @
    --
    -- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- Conformance:  This property MAY be specified in any iCalendar
    --    component.
    -- @
    observanceRelatedTos :: !(Set RelatedTo),
    -- | [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Purpose:  This property defines the formal categories for a calendar
    --    component.
    -- @
    observanceConcepts :: !(Set Concept),
    -- | [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Purpose:  This property provides a reference to external information
    --    related to a component.
    -- @
    observanceLinks :: !(Set Link),
    -- | [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- Purpose:  This property value acts as a key for associated iCalendar
    --    entities.
    -- @
    observanceReferenceIdentifiers :: !(Set ReferenceIdentifier),
    -- | The properties that the observance has no field for.
    observanceOtherProperties :: !(Map ContentLineName (NonEmpty OtherProperty))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Observance where
  validate = validateObservance

{-# ANN validateObservance ("DisableMutations" :: String) #-}
validateObservance :: Observance -> Validation
validateObservance o@Observance {..} =
  mconcat
    [ genericValidate o,
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- In the case of the "STANDARD" and "DAYLIGHT"
      -- sub-components the UNTIL rule part MUST always be specified as a
      -- date with UTC time.
      -- @
      decorateList (S.toList observanceRecurrenceRules) $ \recurrenceRule ->
        declare "The UNTIL is a date with UTC time" $
          case recurrenceRuleUntilCount recurrenceRule of
            Just (Left (UntilDateTimeUTC _)) -> True
            Just (Left (UntilDateTimeFloating _)) -> False
            Just (Left (UntilDate _)) -> False
            Just (Right _) -> True
            Nothing -> True,
      decorateList (S.toList observanceRecurrenceDateTimes) $ \rdate ->
        declare "The RDATE is a date with local time" $ isObservanceRecurrenceDateTimes rdate,
      -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
      --
      -- @
      -- A time value MUST only specify the second 60 when specifying a
      -- positive leap second.
      -- @
      decorateList (observanceWrittenOnsets o) $ \onset ->
        declare "The onset has the second 60 only for a leap second at the TZOFFSETFROM" $
          utcOffsetAllowsLocalTime (unTimeZoneOffsetFrom observanceTimeZoneOffsetFrom) onset,
      validateOtherProperties observanceOtherProperties
    ]

instance NFData Observance

-- | The onsets that the DTSTART and the RDATEs of an observance give, without
-- those that its rules generate
--
-- They are all in local time at the TZOFFSETFROM.
--
-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- The "RDATE" property can also be used to define the onset of the
-- observance by giving the individual onset date and times.  "RDATE"
-- in this usage MUST be specified as a date with local time value,
-- relative to the UTC offset specified in the "TZOFFSETFROM"
-- property.
-- @
observanceWrittenOnsets :: Observance -> [WholeLocalTime]
observanceWrittenOnsets Observance {..} =
  observanceDateTimeStart
    : concatMap NE.toList (mapMaybe recurrenceDateTimesLocalTimes (S.toList observanceRecurrenceDateTimes))

makeObservance :: WholeLocalTime -> TimeZoneOffsetFrom -> TimeZoneOffsetTo -> Observance
makeObservance start from to =
  Observance
    { observanceDateTimeStart = start,
      observanceTimeZoneOffsetFrom = from,
      observanceTimeZoneOffsetTo = to,
      observanceRecurrenceRules = S.empty,
      observanceComment = S.empty,
      observanceExceptionDateTimes = S.empty,
      observanceRecurrenceDateTimes = S.empty,
      observanceTimeZoneName = S.empty,
      observanceRelatedTos = S.empty,
      observanceConcepts = S.empty,
      observanceLinks = S.empty,
      observanceReferenceIdentifiers = S.empty,
      observanceOtherProperties = M.empty
    }

-- [check:tag ObservancePropertyNames]
-- Name every property that the observance has a field for,
-- so that it does not parse into the other properties as well.
observancePropertyNames :: Set ContentLineName
observancePropertyNames =
  S.fromList
    [ propertyName (Proxy @DateTimeStart),
      propertyName (Proxy @TimeZoneOffsetTo),
      propertyName (Proxy @TimeZoneOffsetFrom),
      propertyName (Proxy @RecurrenceRule),
      propertyName (Proxy @Comment),
      propertyName (Proxy @ExceptionDateTimes),
      propertyName (Proxy @RecurrenceDateTimes),
      propertyName (Proxy @TimeZoneName),
      propertyName (Proxy @RelatedTo),
      propertyName (Proxy @Concept),
      propertyName (Proxy @Link),
      propertyName (Proxy @ReferenceIdentifier)
    ]

-- [check:ref ObservancePropertyNames]
--
-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- tzprop     = *(
-- [...]
-- @
observanceP :: Component -> CP Observance
observanceP Component {..} = do
  -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
  --
  -- @
  -- The mandatory "DTSTART" property gives the effective onset date
  -- and local time for the time zone sub-component definition.
  -- "DTSTART" in this usage MUST be specified as a date with a local
  -- time value.
  -- @
  dtstart <- requiredPropertyP componentProperties
  writtenStart <- case dtstart of
    DateTimeStartDateTime dt -> case dt of
      DateTimeFloating lt -> pure lt
      DateTimeUTC _ -> unfixableError $ CalendarParseErrorTimeZone $ TimeZoneParseErrorDTStartNotDateTime dtstart
      DateTimeZoned _ _ -> unfixableError $ CalendarParseErrorTimeZone $ TimeZoneParseErrorDTStartNotDateTime dtstart
    DateTimeStartDate _ -> unfixableError $ CalendarParseErrorTimeZone $ TimeZoneParseErrorDTStartNotDateTime dtstart

  observanceTimeZoneOffsetTo <- requiredPropertyP componentProperties
  observanceTimeZoneOffsetFrom <- requiredPropertyP componentProperties
  observanceDateTimeStart <- infallible $ onsetAtOffsetFrom observanceTimeZoneOffsetFrom writtenStart
  observanceRecurrenceRules <-
    S.fromList
      <$> (listOfPropertiesP componentProperties >>= traverse (conformMapAll id id absurd . observanceUntilP observanceDateTimeStart observanceTimeZoneOffsetFrom))
  when (S.size observanceRecurrenceRules > 1) $
    emitWarning $
      CalendarParseWarningMultipleRecurrenceRules observanceRecurrenceRules

  observanceComment <- setOfPropertiesP componentProperties
  observanceExceptionDateTimes <- setOfPropertiesP componentProperties
  writtenRecurrenceDateTimes <- setOfPropertiesP componentProperties >>= infallible . omitRecurrenceDateTimesNotLocal
  onsets <- infallible $ mapM (mapM (onsetAtOffsetFrom observanceTimeZoneOffsetFrom)) writtenRecurrenceDateTimes
  let observanceRecurrenceDateTimes :: Set RecurrenceDateTimes
      observanceRecurrenceDateTimes =
        S.fromList $ map (RecurrenceDateTimes . DateTimes . NES.fromList . NE.map DateTimeFloating) onsets
  observanceTimeZoneName <- setOfPropertiesP componentProperties
  observanceRelatedTos <- setOfPropertiesP componentProperties
  observanceConcepts <- setOfPropertiesP componentProperties
  observanceLinks <- setOfPropertiesP componentProperties
  observanceReferenceIdentifiers <- setOfPropertiesP componentProperties
  observanceOtherProperties <- otherPropertiesP observancePropertyNames componentProperties
  pure Observance {..}

-- | Leave out every RDATE of an observance that is not in local time.
--
-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- The "RDATE" property can also be used to define the onset of the
-- observance by giving the individual onset date and times.  "RDATE"
-- in this usage MUST be specified as a date with local time value,
-- relative to the UTC offset specified in the "TZOFFSETFROM"
-- property.
-- @
omitRecurrenceDateTimesNotLocal ::
  Set RecurrenceDateTimes ->
  Conform Void CalendarParseFixableError Void [NonEmpty WholeLocalTime]
omitRecurrenceDateTimesNotLocal recurrenceDateTimes =
  fmap catMaybes $
    forM (S.toList recurrenceDateTimes) $ \rdate -> do
      let mLocalTimes :: Maybe (NonEmpty WholeLocalTime)
          mLocalTimes = recurrenceDateTimesLocalTimes rdate
      when (isNothing mLocalTimes) $
        emitFixableError $
          CalendarParseFixableErrorInvalidPropertyOmitted $
            propertyContentLineB rdate
      pure mLocalTimes

-- | Read a second 60 that is not a leap second as the second 59.
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- A time value MUST only specify the second 60 when specifying a
-- positive leap second.
-- @
--
-- The onset has no offset of its own, but the observance says which one it is
-- at.
--
-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- The mandatory "TZOFFSETFROM" property gives the UTC offset that is
-- in use when the onset of this time zone observance begins.
-- "TZOFFSETFROM" is combined with "DTSTART" to define the effective
-- onset for the time zone sub-component definition.
-- @
onsetAtOffsetFrom :: TimeZoneOffsetFrom -> WholeLocalTime -> Conform Void CalendarParseFixableError Void WholeLocalTime
onsetAtOffsetFrom offsetFrom onset =
  if utcOffsetAllowsLocalTime (unTimeZoneOffsetFrom offsetFrom) onset
    then pure onset
    else do
      emitFixableError $ CalendarParseFixableErrorOnsetNotLeapSecond offsetFrom onset
      pure $ interpretLeapSecond onset

isObservanceRecurrenceDateTimes :: RecurrenceDateTimes -> Bool
isObservanceRecurrenceDateTimes = isJust . recurrenceDateTimesLocalTimes

-- | The local times of an RDATE, if it has nothing else
recurrenceDateTimesLocalTimes :: RecurrenceDateTimes -> Maybe (NonEmpty WholeLocalTime)
recurrenceDateTimesLocalTimes = \case
  RecurrenceDateTimes dateTimes -> mapM floatingLocalTime (NES.toList (unDateTimes dateTimes))
  RecurrenceDateTimesDates _ -> Nothing
  RecurrenceDateTimesPeriods _ -> Nothing

floatingLocalTime :: DateTime -> Maybe WholeLocalTime
floatingLocalTime = \case
  DateTimeFloating localTime -> Just localTime
  DateTimeUTC _ -> Nothing
  DateTimeZoned _ _ -> Nothing

-- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- tzprop     = *(
-- [...]
-- @
observanceB :: Observance -> Component
observanceB Observance {..} =
  Component
    { componentProperties =
        M.unionsWith
          (<>)
          [ requiredPropertyB (DateTimeStartDateTime (DateTimeFloating observanceDateTimeStart)),
            requiredPropertyB observanceTimeZoneOffsetTo,
            requiredPropertyB observanceTimeZoneOffsetFrom,
            setOfPropertiesB observanceRecurrenceRules,
            setOfPropertiesB observanceComment,
            setOfPropertiesB observanceExceptionDateTimes,
            setOfPropertiesB observanceRecurrenceDateTimes,
            setOfPropertiesB observanceTimeZoneName,
            setOfPropertiesB observanceRelatedTos,
            setOfPropertiesB observanceConcepts,
            setOfPropertiesB observanceLinks,
            setOfPropertiesB observanceReferenceIdentifiers,
            otherPropertiesB observanceOtherProperties
          ],
      componentSubcomponents = M.empty
    }

-- | The time zone that a TZID parameter value refers to
lookupTimeZone :: TimeZoneIdentifierParam -> [TimeZone] -> Maybe TimeZone
lookupTimeZone tzid = find (timeZoneIdentifierParamRefersTo tzid . timeZoneId)

-- | Whether a local time can be one in this time zone, as far as the offsets
-- from UTC in its definition tell
--
-- Which of them applies at that time takes expanding the recurrence of the
-- observances, which this library does not do.
timeZoneAllowsLocalTime :: TimeZone -> WholeLocalTime -> Bool
timeZoneAllowsLocalTime timeZone localTime =
  any (`utcOffsetAllowsLocalTime` localTime) (timeZoneUTCOffsets timeZone)

-- | Every offset from UTC that a time zone can have
timeZoneUTCOffsets :: TimeZone -> [UTCOffset]
timeZoneUTCOffsets timeZone =
  let observanceOffsets :: Observance -> [UTCOffset]
      observanceOffsets observance =
        [ unTimeZoneOffsetFrom (observanceTimeZoneOffsetFrom observance),
          unTimeZoneOffsetTo (observanceTimeZoneOffsetTo observance)
        ]
   in concatMap
        ( \case
            TimeZoneObservanceStandard (Standard o) -> observanceOffsets o
            TimeZoneObservanceDaylight (Daylight o) -> observanceOffsets o
        )
        (S.toList (timeZoneObservances timeZone))

-- | The times in a time zone that the definition of a time zone holds, in the
-- exception date-times of its observances and in the properties that it and its
-- observances have no field for
timeZoneTimesInTimeZones :: TimeZone -> Set TimeInTimeZone
timeZoneTimesInTimeZones timeZone =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let TimeZone _ _ _ _ _ _ _ _ _ = undefined
      timeZoneObservanceTimesInTimeZones :: TimeZoneObservance -> Set TimeInTimeZone
      timeZoneObservanceTimesInTimeZones = \case
        TimeZoneObservanceStandard (Standard observance) -> observanceTimesInTimeZones observance
        TimeZoneObservanceDaylight (Daylight observance) -> observanceTimesInTimeZones observance
   in S.unions
        [ otherPropertiesTimesInTimeZones (timeZoneOtherProperties timeZone),
          foldMap timeZoneObservanceTimesInTimeZones (timeZoneObservances timeZone)
        ]

observanceTimesInTimeZones :: Observance -> Set TimeInTimeZone
observanceTimesInTimeZones observance =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Observance _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in S.unions
        [ foldMap exceptionDateTimesTimesInTimeZones (observanceExceptionDateTimes observance),
          otherPropertiesTimesInTimeZones (observanceOtherProperties observance)
        ]

-- | Put the UNTIL of an observance's rule in UTC.
--
-- An UNTIL in local time is relative to TZOFFSETFROM, like the onsets it
-- bounds, so converting it is exact.
-- An UNTIL date gets the local time of DTSTART, which is a guess.
--
-- An UNTIL close to either end of the years that four digits can write may have
-- no counterpart in UTC, and then this fails.
observanceUntilP :: WholeLocalTime -> TimeZoneOffsetFrom -> RecurrenceRule -> Conform CalendarParseError CalendarParseFixableError Void RecurrenceRule
observanceUntilP start offsetFrom rrule =
  case recurrenceRuleUntilCount rrule of
    Just (Left u) -> do
      let toUTC :: WholeLocalTime -> WholeUTCTime
          toUTC = utcOffsetLocalTimeToUTC (unTimeZoneOffsetFrom offsetFrom)
      let mNewUntil = case u of
            UntilDateTimeUTC _ -> Nothing
            UntilDateTimeFloating lt -> Just $ UntilDateTimeUTC $ toUTC lt
            UntilDate date -> Just $ UntilDateTimeUTC $ toUTC $ WholeLocalTime (unDate date) (wholeLocalTimeTimeOfDay start)
      case mNewUntil of
        Nothing -> pure rrule
        Just newUntil ->
          if isValid newUntil
            then do
              emitFixableError $ CalendarParseFixableErrorObservanceUntilNotUTC offsetFrom u newUntil
              pure $ rrule {recurrenceRuleUntilCount = Just $ Left newUntil}
            else unfixableError $ CalendarParseErrorObservanceUntilUnfixable offsetFrom u
    Just (Right _) -> pure rrule
    Nothing -> pure rrule
