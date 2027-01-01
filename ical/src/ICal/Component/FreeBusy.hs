{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- The undefined trick binds a pattern without variables.
{-# OPTIONS_GHC -Wno-unused-pattern-binds #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.Component.FreeBusy
  ( FreeBusy (..),
    makeFreeBusy,
    traverseFreeBusyTimeZones,
    omitFreeBusyEndNotLater,
    freebusyPropertyNames,
  )
where

import Conformance
import Control.DeepSeq
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import GHC.Generics (Generic)
import ICal.Component.Class
import ICal.ContentLine (ContentLineName)
import ICal.Parameter (TimeZoneIdentifierParam)
import ICal.Property
import ICal.Property.Other (OtherProperty)
import ICal.PropertyType (UTCPeriod (..), durationSeconds)
import ICal.WholeTime (WholeUTCTime, addSecondsToUTCTime)

-- | Free/Busy component
--
-- === [section 3.6.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.4)
--
-- @
-- Component Name:  VFREEBUSY
--
-- Purpose:  Provide a grouping of component properties that describe
--    either a request for free/busy time, describe a response to a
--    request for free/busy time, or describe a published set of busy
--    time.
--
-- Format Definition:  A "VFREEBUSY" calendar component is defined by
--    the following notation:
--
--     freebusyc  = "BEGIN" ":" "VFREEBUSY" CRLF
--                  fbprop
--                  "END" ":" "VFREEBUSY" CRLF
--
--     fbprop     = *(
--                ;
--                ; The following are REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                dtstamp / uid /
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                contact / dtstart / dtend /
--                organizer / url /
--                ;
--                ; The following are OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                attendee / comment / freebusy / rstatus / x-prop /
--                iana-prop
--                ;
--                )
--
-- Description:  A "VFREEBUSY" calendar component is a grouping of
--    component properties that represents either a request for free or
--    busy time information, a reply to a request for free or busy time
--    information, or a published set of busy time information.
--
--    When used to request free/busy time information, the "ATTENDEE"
--    property specifies the calendar users whose free/busy time is
--    being requested; the "ORGANIZER" property specifies the calendar
--    user who is requesting the free/busy time; the "DTSTART" and
--    "DTEND" properties specify the window of time for which the free/
--    busy time is being requested; the "UID" and "DTSTAMP" properties
--    are specified to assist in proper sequencing of multiple free/busy
--    time requests.
--
--    When used to reply to a request for free/busy time, the "ATTENDEE"
--    property specifies the calendar user responding to the free/busy
--    time request; the "ORGANIZER" property specifies the calendar user
--    that originally requested the free/busy time; the "FREEBUSY"
--    property specifies the free/busy time information (if it exists);
--    and the "UID" and "DTSTAMP" properties are specified to assist in
--    proper sequencing of multiple free/busy time replies.
--
--    When used to publish busy time, the "ORGANIZER" property specifies
--    the calendar user associated with the published busy time; the
--    "DTSTART" and "DTEND" properties specify an inclusive time window
--    that surrounds the busy time information; the "FREEBUSY" property
--    specifies the published busy time information; and the "DTSTAMP"
--    property specifies the DATE-TIME that iCalendar object was
--    created.
--
--    The "VFREEBUSY" calendar component cannot be nested within another
--    calendar component.  Multiple "VFREEBUSY" calendar components can
--    be specified within an iCalendar object.  This permits the
--    grouping of free/busy information into logical collections, such
--    as monthly groups of busy time information.
--
--    The "VFREEBUSY" calendar component is intended for use in
--    iCalendar object methods involving requests for free time,
--    requests for busy time, requests for both free and busy, and the
--    associated replies.
--
--    Free/Busy information is represented with the "FREEBUSY" property.
--    This property provides a terse representation of time periods.
--    One or more "FREEBUSY" properties can be specified in the
--    "VFREEBUSY" calendar component.
--
--    When present in a "VFREEBUSY" calendar component, the "DTSTART"
--    and "DTEND" properties SHOULD be specified prior to any "FREEBUSY"
--    properties.
--
--    The recurrence properties ("RRULE", "RDATE", "EXDATE") are not
--    permitted within a "VFREEBUSY" calendar component.  Any recurring
--    events are resolved into their individual busy time periods using
--    the "FREEBUSY" property.
--
-- Example:  The following is an example of a "VFREEBUSY" calendar
--    component used to request free or busy time information:
--
--     BEGIN:VFREEBUSY
--     UID:19970901T082949Z-FA43EF@example.com
--     ORGANIZER:mailto:jane_doe@example.com
--     ATTENDEE:mailto:john_public@example.com
--     DTSTART:19971015T050000Z
--     DTEND:19971016T050000Z
--     DTSTAMP:19970901T083000Z
--     END:VFREEBUSY
--
--    The following is an example of a "VFREEBUSY" calendar component
--    used to reply to the request with busy time information:
--
--     BEGIN:VFREEBUSY
--     UID:19970901T095957Z-76A912@example.com
--     ORGANIZER:mailto:jane_doe@example.com
--     ATTENDEE:mailto:john_public@example.com
--     DTSTAMP:19970901T100000Z
--     FREEBUSY:19971015T050000Z/PT8H30M,
--      19971015T160000Z/PT5H30M,19971015T223000Z/PT6H30M
--     URL:http://example.com/pub/busy/jpublic-01.ifb
--     COMMENT:This iCalendar file contains busy time information for
--       the next three months.
--     END:VFREEBUSY
--
--    The following is an example of a "VFREEBUSY" calendar component
--    used to publish busy time information:
--
--     BEGIN:VFREEBUSY
--     UID:19970901T115957Z-76A912@example.com
--     DTSTAMP:19970901T120000Z
--     ORGANIZER:jsmith@example.com
--     DTSTART:19980313T141711Z
--     DTEND:19980410T141711Z
--     FREEBUSY:19980314T233000Z/19980315T003000Z
--     FREEBUSY:19980316T153000Z/19980316T163000Z
--     FREEBUSY:19980318T030000Z/19980318T040000Z
--     URL:http://www.example.com/calendar/busytime/jsmith.ifb
--     END:VFREEBUSY
-- @
--
-- [Erratum 1916](https://www.rfc-editor.org/errata/eid1916)
--
-- @
-- It should say:
--
-- BEGIN:VFREEBUSY
-- UID:19970901T115957Z-76A912@example.com
-- DTSTAMP:19970901T120000Z
-- ORGANIZER:mailto:jsmith@example.com
--           ^^^^^^^
-- @
--
-- [Appendix A.1](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.1)
--
-- @
-- 5.  The "DURATION" property can no longer appear in "VFREEBUSY"
--     components.
-- @
--
-- [Erratum 2038](https://www.rfc-editor.org/errata/eid2038)
--
-- @
-- It should say:
--
--    5.  The "DURATION" property can no longer appear in "VFREEBUSY"
--        components.
--
--    6.  Use of the "charset" Content-Type parameter in MIME transports
--        is now mandatory.
--
-- A.2. Restrictions Removed
-- @
--
-- A free/busy component has no duration, so a DURATION is ignored.
data FreeBusy = FreeBusy
  { -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --                ;
    --                ; The following are REQUIRED,
    --                ; but MUST NOT occur more than once.
    --                ;
    --                dtstamp / uid /
    -- @
    freebusyDateTimeStamp :: !DateTimeStamp,
    freebusyUID :: !UID,
    -- [section 3.6.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.4)
    --
    -- @
    --                ;
    --                ; The following are OPTIONAL,
    --                ; but MUST NOT occur more than once.
    --                ;
    --                contact / dtstart / dtend /
    --                organizer / url /
    -- @
    freebusyContact :: !(Maybe Contact),
    freebusyDateTimeStart :: !(Maybe DateTimeStart),
    freebusyDateTimeEnd :: !(Maybe DateTimeEnd),
    freebusyOrganizer :: !(Maybe Organizer),
    freebusyURL :: !(Maybe URL),
    -- [section 3.6.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.4)
    --
    -- @
    --                ;
    --                ; The following are OPTIONAL,
    --                ; and MAY occur more than once.
    --                ;
    --                attendee / comment / freebusy / rstatus / x-prop /
    --                iana-prop
    -- @
    freebusyAttendees :: !(Set BareAttendee),
    freebusyComments :: !(Set Comment),
    freebusyFreeBusyIntervals :: !(Set FreeBusyIntervals),
    freebusyRequestStatuses :: !(Set RequestStatus),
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
    freebusyRelatedTos :: !(Set RelatedTo),
    -- | [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Purpose:  This property defines the formal categories for a calendar
    --    component.
    -- @
    freebusyConcepts :: !(Set Concept),
    -- | [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Purpose:  This property provides a reference to external information
    --    related to a component.
    -- @
    freebusyLinks :: !(Set Link),
    -- | [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- Purpose:  This property value acts as a key for associated iCalendar
    --    entities.
    -- @
    freebusyReferenceIdentifiers :: !(Set ReferenceIdentifier),
    -- | The properties that the free/busy component has no field for.
    freebusyOtherProperties :: !(Map ContentLineName (NonEmpty OtherProperty))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity FreeBusy where
  validate = validateFreeBusy

{-# ANN validateFreeBusy ("DisableMutations" :: String) #-}
validateFreeBusy :: FreeBusy -> Validation
validateFreeBusy v@FreeBusy {..} =
  mconcat
    [ genericValidate v,
      validateMDateTimeStartEndLater freebusyDateTimeStart (dateTimeEndToEither <$> freebusyDateTimeEnd),
      validateOtherProperties freebusyOtherProperties
    ]

instance NFData FreeBusy

instance IsComponent FreeBusy where
  componentName Proxy = ComponentName "VFREEBUSY"
  componentP = vFreeBusyP
  componentB = vFreeBusyB

-- [check:tag FreeBusyPropertyNames]
-- Name every property that the free/busy component has a field for,
-- so that it does not parse into the other properties as well.
freebusyPropertyNames :: Set ContentLineName
freebusyPropertyNames =
  S.fromList
    [ propertyName (Proxy @DateTimeStamp),
      propertyName (Proxy @UID),
      propertyName (Proxy @Contact),
      propertyName (Proxy @DateTimeStart),
      propertyName (Proxy @DateTimeEnd),
      propertyName (Proxy @Organizer),
      propertyName (Proxy @URL),
      propertyName (Proxy @BareAttendee),
      propertyName (Proxy @Comment),
      propertyName (Proxy @FreeBusyIntervals),
      propertyName (Proxy @RequestStatus),
      propertyName (Proxy @RelatedTo),
      propertyName (Proxy @Concept),
      propertyName (Proxy @Link),
      propertyName (Proxy @ReferenceIdentifier)
    ]

-- [check:ref FreeBusyPropertyNames]
--
-- [section 3.6.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.4)
--
-- @
-- freebusyc  = "BEGIN" ":" "VFREEBUSY" CRLF
--              fbprop
--              "END" ":" "VFREEBUSY" CRLF
--
-- fbprop     = *(
-- [...]
-- @
vFreeBusyP :: Component -> CP FreeBusy
vFreeBusyP Component {..} = do
  freebusyDateTimeStamp <- requiredPropertyP componentProperties
  freebusyUID <- requiredPropertyP componentProperties

  freebusyContact <- optionalPropertyP componentProperties
  freebusyDateTimeStart <- optionalPropertyP componentProperties
  freebusyDateTimeEnd <- optionalPropertyP componentProperties
  freebusyOrganizer <- optionalPropertyP componentProperties
  freebusyURL <- optionalPropertyP componentProperties

  freebusyAttendees <- setOfPropertiesP componentProperties
  freebusyComments <- setOfPropertiesP componentProperties
  freebusyFreeBusyIntervals <- setOfPropertiesP componentProperties
  freebusyRequestStatuses <- setOfPropertiesP componentProperties

  freebusyRelatedTos <- setOfPropertiesP componentProperties
  freebusyConcepts <- setOfPropertiesP componentProperties
  freebusyLinks <- setOfPropertiesP componentProperties
  freebusyReferenceIdentifiers <- setOfPropertiesP componentProperties
  freebusyOtherProperties <- otherPropertiesP freebusyPropertyNames componentProperties
  omitFreeBusyEndNotLater emitFixableError FreeBusy {..}

-- | Leave out a DTEND that is not later than the DTSTART, and report it
--
-- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
--
-- @
-- Within the "VFREEBUSY" calendar component, this property defines
-- the end date and time for the free or busy time information.  The
-- time MUST be specified in the UTC time format.  The value MUST be
-- later in time than the value of the "DTSTART" property.
-- @
omitFreeBusyEndNotLater :: (Applicative f) => (CalendarParseFixableError -> f ()) -> FreeBusy -> f FreeBusy
omitFreeBusyEndNotLater report freeBusy = case freebusyDateTimeEnd freeBusy of
  Just end ->
    (\mEnd -> freeBusy {freebusyDateTimeEnd = mEnd})
      <$> omitEndNotLater report "DTEND" dateTimeEndToEither (freebusyDateTimeStart freeBusy) end
  Nothing -> pure freeBusy

-- [section 3.6.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.4)
--
-- @
-- freebusyc  = "BEGIN" ":" "VFREEBUSY" CRLF
--              fbprop
--              "END" ":" "VFREEBUSY" CRLF
--
-- fbprop     = *(
-- [...]
-- @
vFreeBusyB :: FreeBusy -> Component
vFreeBusyB FreeBusy {..} =
  Component
    { componentProperties =
        M.unionsWith
          (<>)
          [ requiredPropertyB freebusyDateTimeStamp,
            requiredPropertyB freebusyUID,
            optionalPropertyB freebusyContact,
            optionalPropertyB freebusyDateTimeStart,
            optionalPropertyB freebusyDateTimeEnd,
            optionalPropertyB freebusyOrganizer,
            optionalPropertyB freebusyURL,
            setOfPropertiesB freebusyAttendees,
            setOfPropertiesB freebusyComments,
            listOfPropertiesB (sortFreeBusyIntervals freebusyFreeBusyIntervals),
            setOfPropertiesB freebusyRequestStatuses,
            setOfPropertiesB freebusyRelatedTos,
            setOfPropertiesB freebusyConcepts,
            setOfPropertiesB freebusyLinks,
            setOfPropertiesB freebusyReferenceIdentifiers,
            otherPropertiesB freebusyOtherProperties
          ],
      componentSubcomponents = M.empty
    }

-- | Sort by the earliest period of each property
--
-- [section 3.8.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.6)
--
-- @
-- "FREEBUSY" properties within the "VFREEBUSY" calendar component
-- SHOULD be sorted in ascending order, based on start time and then
-- end time, with the earliest periods first.
-- @
--
-- The order of a set of these properties is not chronological, because it tells
-- a period with an end apart from the same period with a duration.
sortFreeBusyIntervals :: Set FreeBusyIntervals -> [FreeBusyIntervals]
sortFreeBusyIntervals =
  sortOn (minimum . NE.map periodStartAndEnd . freeBusyIntervals) . S.toList

periodStartAndEnd :: UTCPeriod -> (WholeUTCTime, WholeUTCTime)
periodStartAndEnd = \case
  UTCPeriodStartEnd start end -> (start, end)
  UTCPeriodStartDuration start duration -> (start, addSecondsToUTCTime (durationSeconds duration) start)

makeFreeBusy :: UID -> DateTimeStamp -> FreeBusy
makeFreeBusy uid dateTimeStamp =
  FreeBusy
    { freebusyUID = uid,
      freebusyDateTimeStamp = dateTimeStamp,
      freebusyContact = Nothing,
      freebusyDateTimeStart = Nothing,
      freebusyDateTimeEnd = Nothing,
      freebusyOrganizer = Nothing,
      freebusyURL = Nothing,
      freebusyAttendees = S.empty,
      freebusyComments = S.empty,
      freebusyFreeBusyIntervals = S.empty,
      freebusyRequestStatuses = S.empty,
      freebusyRelatedTos = S.empty,
      freebusyConcepts = S.empty,
      freebusyLinks = S.empty,
      freebusyReferenceIdentifiers = S.empty,
      freebusyOtherProperties = M.empty
    }

-- | Visit the time zones of a free/busy component, whose date-times become floating when the
-- visit gives no time zone.
traverseFreeBusyTimeZones ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  FreeBusy ->
  f FreeBusy
traverseFreeBusyTimeZones visit freeBusy =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets visited too.
  let FreeBusy _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in ( \start end others ->
          freeBusy
            { freebusyDateTimeStart = start,
              freebusyDateTimeEnd = end,
              freebusyOtherProperties = others
            }
      )
        <$> traverse (traverseDateTimeStartTimeZone visit) (freebusyDateTimeStart freeBusy)
        <*> traverse (traverseDateTimeEndTimeZone visit) (freebusyDateTimeEnd freeBusy)
        <*> traverseOtherPropertiesTimeZones visit (freebusyOtherProperties freeBusy)
