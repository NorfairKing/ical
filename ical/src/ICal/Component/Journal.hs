{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- The undefined trick binds a pattern without variables.
{-# OPTIONS_GHC -Wno-unused-pattern-binds #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.Component.Journal
  ( Journal (..),
    makeJournal,
    vJournalP,
    traverseJournalTimeZones,
    journalPropertyNames,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad
import Data.List.NonEmpty (NonEmpty)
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
import ICal.PropertyType

-- | Journal Component
--
-- === [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
--
-- @
-- Component Name:  VJOURNAL
--
-- Purpose:  Provide a grouping of component properties that describe a
--    journal entry.
--
-- Format Definition:  A "VJOURNAL" calendar component is defined by the
--    following notation:
--
--     journalc   = "BEGIN" ":" "VJOURNAL" CRLF
--                  jourprop
--                  "END" ":" "VJOURNAL" CRLF
--
--     jourprop   = *(
--                ;
--                ; The following are REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                dtstamp / uid /
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                class / created / dtstart /
--                last-mod / organizer / recurid / seq /
--                status / summary / url /
--                ;
--                ; The following is OPTIONAL,
--                ; but SHOULD NOT occur more than once.
--                ;
--                rrule /
--                ;
--                ; The following are OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                attach / attendee / categories / comment /
--                contact / description / exdate / related / rdate /
--                rstatus / x-prop / iana-prop
--                ;
--                )
--
-- Description:  A "VJOURNAL" calendar component is a grouping of
--    component properties that represent one or more descriptive text
--    notes associated with a particular calendar date.  The "DTSTART"
--    property is used to specify the calendar date with which the
--    journal entry is associated.  Generally, it will have a DATE value
--    data type, but it can also be used to specify a DATE-TIME value
--    data type.  Examples of a journal entry include a daily record of
--    a legislative body or a journal entry of individual telephone
--    contacts for the day or an ordered list of accomplishments for the
--    day.  The "VJOURNAL" calendar component can also be used to
--    associate a document with a calendar date.
--
--    The "VJOURNAL" calendar component does not take up time on a
--    calendar.  Hence, it does not play a role in free or busy time
--    searches -- it is as though it has a time transparency value of
--    TRANSPARENT.  It is transparent to any such searches.
--
--    The "VJOURNAL" calendar component cannot be nested within another
--    calendar component.  However, "VJOURNAL" calendar components can
--    be related to each other or to a "VEVENT" or to a "VTODO" calendar
--    component, with the "RELATED-TO" property.
--
-- Example:  The following is an example of the "VJOURNAL" calendar
--    component:
--
--     BEGIN:VJOURNAL
--     UID:19970901T130000Z-123405@example.com
--     DTSTAMP:19970901T130000Z
--     DTSTART;VALUE=DATE:19970317
--     SUMMARY:Staff meeting minutes
--     DESCRIPTION:1. Staff meeting: Participants include Joe\,
--       Lisa\, and Bob. Aurora project plans were reviewed.
--       There is currently no budget reserves for this project.
--       Lisa will escalate to management. Next meeting on Tuesday.\n
--      2. Telephone Conference: ABC Corp. sales representative
--       called to discuss new printer. Promised to get us a demo by
--       Friday.\n3. Henry Miller (Handsoff Insurance): Car was
--       totaled by tree. Is looking into a loaner car. 555-2323
--       (tel).
--     END:VJOURNAL
-- @
data Journal = Journal
  { -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --                ;
    --                ; The following are REQUIRED,
    --                ; but MUST NOT occur more than once.
    --                ;
    --                dtstamp / uid /
    -- @
    journalDateTimeStamp :: !DateTimeStamp,
    journalUID :: !UID,
    -- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
    --
    -- @
    --                ;
    --                ; The following are OPTIONAL,
    --                ; but MUST NOT occur more than once.
    --                ;
    --                class / created / dtstart /
    -- @
    --
    -- Needs an erratum: The prose about DTSTART leaves out VJOURNAL, but the
    -- grammar of a VJOURNAL has it.
    -- We follow the grammar.
    -- Issue: https://github.com/NorfairKing/ical/issues/237
    -- Erratum: not submitted yet
    journalClassification :: !Classification,
    journalCreated :: !(Maybe Created),
    journalDateTimeStart :: !(Maybe DateTimeStart),
    -- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
    --
    -- @
    --                last-mod / organizer / recurid / seq /
    -- @
    journalLastModified :: !(Maybe LastModified),
    journalOrganizer :: !(Maybe Organizer),
    journalRecurrenceIdentifier :: !(Maybe RecurrenceIdentifier),
    journalSequenceNumber :: !SequenceNumber,
    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    --                status / summary / url /
    -- @
    journalStatus :: !(Maybe JournalStatus),
    journalSummary :: !(Maybe Summary),
    journalURL :: !(Maybe URL),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --                ;
    --                ; The following is OPTIONAL,
    --                ; but SHOULD NOT occur more than once.
    --                ;
    --                rrule /
    -- @
    journalRecurrenceRules :: !(Set RecurrenceRule),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --                ;
    --                ; The following are OPTIONAL,
    --                ; and MAY occur more than once.
    --                ;
    --                attach / attendee / categories / comment /
    -- @
    journalAttachments :: !(Set Attachment),
    journalAttendees :: !(Set Attendee),
    journalCategories :: !(Set Categories),
    journalComments :: !(Set Comment),
    -- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
    --
    -- @
    --                contact / description / exdate / related / rdate /
    -- @
    journalContacts :: !(Set Contact),
    journalDescriptions :: !(Set Description),
    journalExceptionDateTimes :: !(Set ExceptionDateTimes),
    journalRelatedTos :: !(Set RelatedTo),
    journalRecurrenceDateTimes :: !(Set RecurrenceDateTimes),
    -- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
    --
    -- @
    --                rstatus / x-prop / iana-prop
    -- @
    journalRequestStatusses :: !(Set RequestStatus),
    -- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
    --
    -- @
    -- jourprop =/ *(
    --              ;
    --              ; The following are OPTIONAL,
    --              ; but MUST NOT occur more than once.
    --              ;
    --              color /
    --              ;
    --              ; The following are OPTIONAL,
    --              ; and MAY occur more than once.
    --              ;
    --              image
    --              ;
    --              )
    -- @

    -- | [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
    --
    -- @
    -- Purpose:  This property specifies a color used for displaying the
    --    calendar, event, todo, or journal data.
    -- @
    journalColor :: !(Maybe Color),
    -- | [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
    --
    -- @
    -- Purpose:  This property specifies an image associated with the
    --    calendar or a calendar component.
    -- @
    journalImages :: ![Image],
    -- | [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Purpose:  This property defines the formal categories for a calendar
    --    component.
    -- @
    journalConcepts :: !(Set Concept),
    -- | [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Purpose:  This property provides a reference to external information
    --    related to a component.
    -- @
    journalLinks :: !(Set Link),
    -- | [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- Purpose:  This property value acts as a key for associated iCalendar
    --    entities.
    -- @
    journalReferenceIdentifiers :: !(Set ReferenceIdentifier),
    -- | The properties that the journal has no field for.
    journalOtherProperties :: !(Map ContentLineName (NonEmpty OtherProperty))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Journal where
  validate = validateJournal

{-# ANN validateJournal ("DisableMutations" :: String) #-}
validateJournal :: Journal -> Validation
validateJournal t@Journal {..} =
  mconcat
    [ genericValidate t,
      validateMDateTimeStartRRule journalDateTimeStart journalRecurrenceRules,
      validateOtherProperties journalOtherProperties
    ]

instance NFData Journal

instance IsComponent Journal where
  componentName Proxy = ComponentName "VJOURNAL"

  -- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
  --
  -- @
  -- journalc   = "BEGIN" ":" "VJOURNAL" CRLF
  --              jourprop
  --              "END" ":" "VJOURNAL" CRLF
  -- @
  componentP = vJournalP CalendarTimeZonesUnknown
  componentB = vJournalB

-- [check:tag JournalPropertyNames]
-- Name every property that the journal has a field for,
-- so that it does not parse into the other properties as well.
journalPropertyNames :: Set ContentLineName
journalPropertyNames =
  S.fromList
    [ propertyName (Proxy @DateTimeStamp),
      propertyName (Proxy @UID),
      propertyName (Proxy @Classification),
      propertyName (Proxy @Created),
      propertyName (Proxy @DateTimeStart),
      propertyName (Proxy @LastModified),
      propertyName (Proxy @Organizer),
      propertyName (Proxy @RecurrenceIdentifier),
      propertyName (Proxy @SequenceNumber),
      propertyName (Proxy @JournalStatus),
      propertyName (Proxy @Summary),
      propertyName (Proxy @URL),
      propertyName (Proxy @RecurrenceRule),
      propertyName (Proxy @Attachment),
      propertyName (Proxy @Attendee),
      propertyName (Proxy @Categories),
      propertyName (Proxy @Comment),
      propertyName (Proxy @Contact),
      propertyName (Proxy @Description),
      propertyName (Proxy @ExceptionDateTimes),
      propertyName (Proxy @RequestStatus),
      propertyName (Proxy @RelatedTo),
      propertyName (Proxy @RecurrenceDateTimes),
      propertyName (Proxy @Color),
      propertyName (Proxy @Image),
      propertyName (Proxy @Concept),
      propertyName (Proxy @Link),
      propertyName (Proxy @ReferenceIdentifier)
    ]

-- [check:ref JournalPropertyNames]

-- | Parse this component, given the time zones of its calendar.
--
-- Beside a DTSTART with a TZID that the calendar has no VTIMEZONE for, an UNTIL
-- becomes floating, so the result is valid only once the DTSTART is too.
--
-- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
--
-- @
-- journalc   = "BEGIN" ":" "VJOURNAL" CRLF
--              jourprop
--              "END" ":" "VJOURNAL" CRLF
--
-- jourprop   = *(
-- [...]
-- @
--
-- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
--
-- @
-- jourprop =/ *(
-- [...]
-- @
vJournalP :: CalendarTimeZones -> Component -> CP Journal
vJournalP timeZones Component {..} = do
  journalDateTimeStamp <- requiredPropertyP componentProperties
  journalUID <- requiredPropertyP componentProperties

  journalClassification <- optionalPropertyWithDefaultP defaultClassification componentProperties
  journalCreated <- optionalPropertyP componentProperties
  journalDateTimeStart <- optionalPropertyP componentProperties
  journalLastModified <- optionalPropertyP componentProperties
  journalOrganizer <- optionalPropertyP componentProperties
  journalRecurrenceIdentifier <- optionalPropertyP componentProperties
  journalSequenceNumber <- optionalPropertyWithDefaultP defaultSequenceNumber componentProperties
  journalStatus <- optionalPropertyP componentProperties
  journalSummary <- optionalPropertyP componentProperties
  journalURL <- optionalPropertyP componentProperties

  journalRecurrenceRules <- listOfPropertiesP componentProperties >>= fixRecurrenceRules timeZones journalDateTimeStart
  when (S.size journalRecurrenceRules > 1) $ emitWarning $ CalendarParseWarningMultipleRecurrenceRules journalRecurrenceRules

  journalAttachments <- setOfPropertiesP componentProperties
  journalAttendees <- setOfPropertiesP componentProperties
  journalCategories <- setOfPropertiesP componentProperties
  journalComments <- setOfPropertiesP componentProperties
  journalContacts <- setOfPropertiesP componentProperties
  journalDescriptions <- setOfPropertiesP componentProperties
  journalExceptionDateTimes <- setOfPropertiesP componentProperties
  journalRequestStatusses <- setOfPropertiesP componentProperties
  journalRelatedTos <- setOfPropertiesP componentProperties
  journalRecurrenceDateTimes <- setOfPropertiesP componentProperties
  journalColor <- optionalPropertyP componentProperties
  journalImages <- listOfPropertiesP componentProperties

  journalConcepts <- setOfPropertiesP componentProperties
  journalLinks <- setOfPropertiesP componentProperties
  journalReferenceIdentifiers <- setOfPropertiesP componentProperties
  journalOtherProperties <- otherPropertiesP journalPropertyNames componentProperties
  pure Journal {..}

-- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
--
-- @
-- journalc   = "BEGIN" ":" "VJOURNAL" CRLF
--              jourprop
--              "END" ":" "VJOURNAL" CRLF
--
-- jourprop   = *(
-- [...]
-- @
--
-- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
--
-- @
-- jourprop =/ *(
-- [...]
-- @
vJournalB :: Journal -> Component
vJournalB Journal {..} =
  Component
    { componentProperties =
        M.unionsWith
          (<>)
          [ requiredPropertyB journalDateTimeStamp,
            requiredPropertyB journalUID,
            optionalPropertyWithDefaultB defaultClassification journalClassification,
            optionalPropertyB journalCreated,
            optionalPropertyB journalDateTimeStart,
            optionalPropertyB journalLastModified,
            optionalPropertyB journalOrganizer,
            optionalPropertyB journalRecurrenceIdentifier,
            optionalPropertyWithDefaultB defaultSequenceNumber journalSequenceNumber,
            optionalPropertyB journalStatus,
            optionalPropertyB journalSummary,
            optionalPropertyB journalURL,
            setOfPropertiesB journalRecurrenceRules,
            setOfPropertiesB journalAttachments,
            setOfPropertiesB journalAttendees,
            setOfPropertiesB journalCategories,
            setOfPropertiesB journalComments,
            setOfPropertiesB journalContacts,
            setOfPropertiesB journalDescriptions,
            setOfPropertiesB journalExceptionDateTimes,
            setOfPropertiesB journalRequestStatusses,
            setOfPropertiesB journalRelatedTos,
            setOfPropertiesB journalRecurrenceDateTimes,
            optionalPropertyB journalColor,
            listOfPropertiesB journalImages,
            setOfPropertiesB journalConcepts,
            setOfPropertiesB journalLinks,
            setOfPropertiesB journalReferenceIdentifiers,
            otherPropertiesB journalOtherProperties
          ],
      componentSubcomponents = mempty
    }

makeJournal :: UID -> DateTimeStamp -> Journal
makeJournal uid dateTimeStamp =
  Journal
    { journalUID = uid,
      journalDateTimeStamp = dateTimeStamp,
      journalClassification = defaultClassification,
      journalCreated = Nothing,
      journalDateTimeStart = Nothing,
      journalLastModified = Nothing,
      journalOrganizer = Nothing,
      journalRecurrenceIdentifier = Nothing,
      journalSequenceNumber = defaultSequenceNumber,
      journalStatus = Nothing,
      journalSummary = Nothing,
      journalURL = Nothing,
      journalRecurrenceRules = S.empty,
      journalAttachments = S.empty,
      journalAttendees = S.empty,
      journalCategories = S.empty,
      journalComments = S.empty,
      journalContacts = S.empty,
      journalDescriptions = S.empty,
      journalExceptionDateTimes = S.empty,
      journalRequestStatusses = S.empty,
      journalRelatedTos = S.empty,
      journalRecurrenceDateTimes = S.empty,
      journalColor = Nothing,
      journalImages = [],
      journalConcepts = S.empty,
      journalLinks = S.empty,
      journalReferenceIdentifiers = S.empty,
      journalOtherProperties = M.empty
    }

-- | Visit the time zones of a journal, whose date-times become floating when the
-- visit gives no time zone.
traverseJournalTimeZones ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  Journal ->
  f Journal
traverseJournalTimeZones visit journal =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets visited too.
  let Journal _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in ( \start rid exdates rdates others ->
          journal
            { journalDateTimeStart = start,
              journalRecurrenceIdentifier = rid,
              journalExceptionDateTimes = exdates,
              journalRecurrenceDateTimes = rdates,
              journalOtherProperties = others
            }
      )
        <$> traverse (traverseDateTimeStartTimeZone visit) (journalDateTimeStart journal)
        <*> traverse (traverseRecurrenceIdentifierTimeZone visit) (journalRecurrenceIdentifier journal)
        <*> (S.fromList <$> traverse (traverseExceptionDateTimesTimeZone visit) (S.toList (journalExceptionDateTimes journal)))
        <*> (S.fromList <$> traverse (traverseRecurrenceDateTimesTimeZone visit) (S.toList (journalRecurrenceDateTimes journal)))
        <*> traverseOtherPropertiesTimeZones visit (journalOtherProperties journal)
