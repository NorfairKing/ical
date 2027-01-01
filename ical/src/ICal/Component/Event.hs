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

module ICal.Component.Event
  ( Event (..),
    makeEvent,
    vEventP,
    traverseEventTimeZones,
    omitEventEndNotLater,
    eventPropertyNames,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad
import Data.Bitraversable (bitraverse)
import Data.Functor.Identity (Identity (..))
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import GHC.Generics (Generic)
import ICal.Component.Alarm
import ICal.Component.Class
import ICal.ContentLine (ContentLineName)
import ICal.Parameter (AlarmTriggerRelationship (..), TimeZoneIdentifierParam)
import ICal.Property
import ICal.Property.Other (OtherProperty)
import ICal.PropertyType

-- |
--
-- === [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
--
-- @
-- Component Name:  VEVENT
--
-- Purpose:  Provide a grouping of component properties that describe an
--    event.
--
-- Format Definition:  A "VEVENT" calendar component is defined by the
--    following notation:
--
--     eventc     = "BEGIN" ":" "VEVENT" CRLF
--                  eventprop *alarmc
--                  "END" ":" "VEVENT" CRLF
--
--     eventprop  = *(
--                ;
--                ; The following are REQUIRED,
--                ; but MUST NOT occur more than once.
--
--                ;
--                dtstamp / uid /
--                ;
--                ; The following is REQUIRED if the component
--                ; appears in an iCalendar object that doesn't
--                ; specify the "METHOD" property; otherwise, it
--                ; is OPTIONAL; in any case, it MUST NOT occur
--                ; more than once.
--                ;
--                dtstart /
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                class / created / description / geo /
--                last-mod / location / organizer / priority /
--                seq / status / summary / transp /
--                url / recurid /
--                ;
--                ; The following is OPTIONAL,
--                ; but SHOULD NOT occur more than once.
--                ;
--                rrule /
--                ;
--                ; Either 'dtend' or 'duration' MAY appear in
--                ; a 'eventprop', but 'dtend' and 'duration'
--                ; MUST NOT occur in the same 'eventprop'.
--                ;
--                dtend / duration /
--                ;
--                ; The following are OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                attach / attendee / categories / comment /
--                contact / exdate / rstatus / related /
--                resources / rdate / x-prop / iana-prop
--                ;
--                )
--
-- Description:  A "VEVENT" calendar component is a grouping of
--    component properties, possibly including "VALARM" calendar
--    components, that represents a scheduled amount of time on a
--    calendar.  For example, it can be an activity; such as a one-hour
--    long, department meeting from 8:00 AM to 9:00 AM, tomorrow.
--    Generally, an event will take up time on an individual calendar.
--    Hence, the event will appear as an opaque interval in a search for
--    busy time.  Alternately, the event can have its Time Transparency
--
--
--
--    set to "TRANSPARENT" in order to prevent blocking of the event in
--    searches for busy time.
--
--    The "VEVENT" is also the calendar component used to specify an
--    anniversary or daily reminder within a calendar.  These events
--    have a DATE value type for the "DTSTART" property instead of the
--    default value type of DATE-TIME.  If such a "VEVENT" has a "DTEND"
--    property, it MUST be specified as a DATE value also.  The
--    anniversary type of "VEVENT" can span more than one date (i.e.,
--    "DTEND" property value is set to a calendar date after the
--    "DTSTART" property value).  If such a "VEVENT" has a "DURATION"
--    property, it MUST be specified as a "dur-day" or "dur-week" value.
--
--    The "DTSTART" property for a "VEVENT" specifies the inclusive
--    start of the event.  For recurring events, it also specifies the
--    very first instance in the recurrence set.  The "DTEND" property
--    for a "VEVENT" calendar component specifies the non-inclusive end
--    of the event.  For cases where a "VEVENT" calendar component
--    specifies a "DTSTART" property with a DATE value type but no
--    "DTEND" nor "DURATION" property, the event's duration is taken to
--    be one day.  For cases where a "VEVENT" calendar component
--    specifies a "DTSTART" property with a DATE-TIME value type but no
--    "DTEND" property, the event ends on the same calendar date and
--    time of day specified by the "DTSTART" property.
--
--    The "VEVENT" calendar component cannot be nested within another
--    calendar component.  However, "VEVENT" calendar components can be
--    related to each other or to a "VTODO" or to a "VJOURNAL" calendar
--    component with the "RELATED-TO" property.
--
-- Example:  The following is an example of the "VEVENT" calendar
--    component used to represent a meeting that will also be opaque to
--    searches for busy time:
--
--     BEGIN:VEVENT
--     UID:19970901T130000Z-123401@example.com
--     DTSTAMP:19970901T130000Z
--     DTSTART:19970903T163000Z
--     DTEND:19970903T190000Z
--     SUMMARY:Annual Employee Review
--     CLASS:PRIVATE
--     CATEGORIES:BUSINESS,HUMAN RESOURCES
--     END:VEVENT
--
--    The following is an example of the "VEVENT" calendar component
--    used to represent a reminder that will not be opaque, but rather
--    transparent, to searches for busy time:
--
--     BEGIN:VEVENT
--     UID:19970901T130000Z-123402@example.com
--     DTSTAMP:19970901T130000Z
--     DTSTART:19970401T163000Z
--     DTEND:19970402T010000Z
--     SUMMARY:Laurel is in sensitivity awareness class.
--     CLASS:PUBLIC
--     CATEGORIES:BUSINESS,HUMAN RESOURCES
--     TRANSP:TRANSPARENT
--     END:VEVENT
--
--    The following is an example of the "VEVENT" calendar component
--    used to represent an anniversary that will occur annually:
--
--     BEGIN:VEVENT
--     UID:19970901T130000Z-123403@example.com
--     DTSTAMP:19970901T130000Z
--     DTSTART;VALUE=DATE:19971102
--     SUMMARY:Our Blissful Anniversary
--     TRANSP:TRANSPARENT
--     CLASS:CONFIDENTIAL
--     CATEGORIES:ANNIVERSARY,PERSONAL,SPECIAL OCCASION
--     RRULE:FREQ=YEARLY
--     END:VEVENT
--
--    The following is an example of the "VEVENT" calendar component
--    used to represent a multi-day event scheduled from June 28th, 2007
--    to July 8th, 2007 inclusively.  Note that the "DTEND" property is
--    set to July 9th, 2007, since the "DTEND" property specifies the
--    non-inclusive end of the event.
--
--     BEGIN:VEVENT
--     UID:20070423T123432Z-541111@example.com
--     DTSTAMP:20070423T123432Z
--     DTSTART;VALUE=DATE:20070628
--     DTEND;VALUE=DATE:20070709
--     SUMMARY:Festival International de Jazz de Montreal
--     TRANSP:TRANSPARENT
--     END:VEVENT
-- @
--
-- [Erratum 6109](https://www.rfc-editor.org/errata/eid6109)
--
-- @
-- It should say:
--
-- The anniversary type of "VEVENT" can span more than one date (i.e., "DTEND"
-- property value is set to a calendar date at least two days after the "DTSTART"
-- property value).
-- @
data Event = Event
  { -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- ; The following are REQUIRED,
    -- ; but MUST NOT occur more than once.
    -- ;
    -- dtstamp / uid /
    -- @
    eventDateTimeStamp :: !DateTimeStamp,
    eventUID :: !UID,
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- ;
    -- ; The following is REQUIRED if the component
    -- ; appears in an iCalendar object that doesn't
    -- ; specify the "METHOD" property; otherwise, it
    -- ; is OPTIONAL; in any case, it MUST NOT occur
    -- ; more than once.
    -- ;
    -- dtstart /
    -- @
    eventDateTimeStart :: !(Maybe DateTimeStart),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- ;
    -- ; The following are OPTIONAL,
    -- ; but MUST NOT occur more than once.
    -- ;
    -- class / created / description / geo /
    -- @
    eventClassification :: !Classification,
    eventCreated :: !(Maybe Created),
    eventDescription :: !(Maybe Description),
    eventGeographicPosition :: !(Maybe GeographicPosition),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- last-mod / location / organizer / priority /
    -- @
    eventLastModified :: !(Maybe LastModified),
    eventLocation :: !(Maybe Location),
    eventOrganizer :: !(Maybe Organizer),
    eventPriority :: !Priority,
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- seq / status / summary / transp /
    -- @
    eventSequenceNumber :: !SequenceNumber,
    eventStatus :: !(Maybe EventStatus),
    eventSummary :: !(Maybe Summary),
    eventTransparency :: !Transparency,
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- url / recurid /
    -- @
    eventURL :: !(Maybe URL),
    eventRecurrenceIdentifier :: !(Maybe RecurrenceIdentifier),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- ;
    -- ; The following is OPTIONAL,
    -- ; but SHOULD NOT occur more than once.
    -- ;
    -- rrule /
    -- @
    --
    -- [Appendix A.1](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.1)
    --
    -- @
    -- 2.  The "RRULE" property SHOULD NOT occur more than once in a
    --     component.
    -- @
    --
    -- Several are accepted, and their recurrence sets are combined.
    --
    -- [Appendix A.3](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.3)
    --
    -- @
    -- 1.  The "EXRULE" property can no longer be specified in a component.
    -- @
    --
    -- An EXRULE is ignored like any other property that a component does not
    -- know.
    eventRecurrenceRules :: !(Set RecurrenceRule),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- ;
    -- ; Either 'dtend' or 'duration' MAY appear in
    -- ; a 'eventprop', but 'dtend' and 'duration'
    -- ; MUST NOT occur in the same 'eventprop'.
    -- ;
    -- dtend / duration /
    -- @
    eventDateTimeEndDuration :: !(Maybe (Either DateTimeEnd Duration)),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- ;
    -- ; The following are OPTIONAL,
    -- ; and MAY occur more than once.
    -- ;
    -- attach / attendee / categories / comment /
    -- contact / exdate / rstatus / related /
    -- resources / rdate / x-prop / iana-prop
    -- ;
    -- @
    eventAttachments :: !(Set Attachment),
    eventAttendees :: !(Set Attendee),
    eventCategories :: !(Set Categories),
    eventComments :: !(Set Comment),
    eventContacts :: !(Set Contact),
    eventExceptionDateTimes :: !(Set ExceptionDateTimes),
    eventRequestStatuses :: !(Set RequestStatus),
    eventRelatedTos :: !(Set RelatedTo),
    eventResources :: !(Set Resources),
    eventRecurrenceDateTimes :: !(Set RecurrenceDateTimes),
    -- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
    --
    -- @
    -- eventprop =/ *(
    --              ;
    --              ; The following are OPTIONAL,
    --              ; but MUST NOT occur more than once.
    --              ;
    --              color /
    --              ;
    --              ; The following are OPTIONAL,
    --              ; and MAY occur more than once.
    --              ;
    --              conference / image
    --              ;
    --              )
    -- @

    -- | [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
    --
    -- @
    -- Purpose:  This property specifies a color used for displaying the
    --    calendar, event, todo, or journal data.
    -- @
    eventColor :: !(Maybe Color),
    -- | [RFC 7986 section 5.11](https://datatracker.ietf.org/doc/html/rfc7986#section-5.11)
    --
    -- @
    -- Purpose:  This property specifies information for accessing a
    --    conferencing system.
    -- @
    eventConferences :: ![Conference],
    -- | [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
    --
    -- @
    -- Purpose:  This property specifies an image associated with the
    --    calendar or a calendar component.
    -- @
    eventImages :: ![Image],
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --     eventc     = "BEGIN" ":" "VEVENT" CRLF
    --                  eventprop *alarmc
    --                  "END" ":" "VEVENT" CRLF
    -- @
    eventAlarms :: ![Alarm],
    -- | [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Purpose:  This property defines the formal categories for a calendar
    --    component.
    -- @
    eventConcepts :: !(Set Concept),
    -- | [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Purpose:  This property provides a reference to external information
    --    related to a component.
    -- @
    eventLinks :: !(Set Link),
    -- | [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- Purpose:  This property value acts as a key for associated iCalendar
    --    entities.
    -- @
    eventReferenceIdentifiers :: !(Set ReferenceIdentifier),
    -- | The properties that the event has no field for.
    eventOtherProperties :: !(Map ContentLineName (NonEmpty OtherProperty))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Event where
  validate = validateEvent

{-# ANN validateEvent ("DisableMutations" :: String) #-}
validateEvent :: Event -> Validation
validateEvent e@Event {..} =
  mconcat
    [ genericValidate e,
      validateMDateTimeStartRRule eventDateTimeStart eventRecurrenceRules,
      validateMDateTimeStartEndValueType eventDateTimeStart (eventDateTimeEndDuration >>= either (Just . dateTimeEndToEither) (const Nothing)),
      validateMDateTimeStartEndForm eventDateTimeStart (eventDateTimeEndDuration >>= either (Just . dateTimeEndToEither) (const Nothing)),
      validateMDateTimeStartEndLater eventDateTimeStart (eventDateTimeEndDuration >>= either (Just . dateTimeEndToEither) (const Nothing)),
      foldMap (foldMap validateDurationProperty) eventDateTimeEndDuration,
      validateAlarmAnchors (alarmAnchors eventDateTimeStart eventDateTimeEndDuration) eventAlarms,
      validateOtherProperties eventOtherProperties
    ]

instance NFData Event

instance IsComponent Event where
  componentName Proxy = ComponentName "VEVENT"

  -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
  --
  -- @
  -- eventc     = "BEGIN" ":" "VEVENT" CRLF
  --              eventprop *alarmc
  --              "END" ":" "VEVENT" CRLF
  -- @
  componentP = vEventP CalendarTimeZonesUnknown
  componentB = vEventB

-- [check:tag EventPropertyNames]
-- Name every property that the event has a field for,
-- so that it does not parse into the other properties as well.
eventPropertyNames :: Set ContentLineName
eventPropertyNames =
  S.fromList
    [ propertyName (Proxy @DateTimeStamp),
      propertyName (Proxy @UID),
      propertyName (Proxy @DateTimeStart),
      propertyName (Proxy @Classification),
      propertyName (Proxy @Created),
      propertyName (Proxy @Description),
      propertyName (Proxy @GeographicPosition),
      propertyName (Proxy @LastModified),
      propertyName (Proxy @Location),
      propertyName (Proxy @Organizer),
      propertyName (Proxy @Priority),
      propertyName (Proxy @SequenceNumber),
      propertyName (Proxy @EventStatus),
      propertyName (Proxy @Summary),
      propertyName (Proxy @Transparency),
      propertyName (Proxy @URL),
      propertyName (Proxy @RecurrenceIdentifier),
      propertyName (Proxy @RecurrenceRule),
      propertyName (Proxy @DateTimeEnd),
      propertyName (Proxy @Duration),
      propertyName (Proxy @Attachment),
      propertyName (Proxy @Attendee),
      propertyName (Proxy @Categories),
      propertyName (Proxy @Comment),
      propertyName (Proxy @Contact),
      propertyName (Proxy @ExceptionDateTimes),
      propertyName (Proxy @RequestStatus),
      propertyName (Proxy @RelatedTo),
      propertyName (Proxy @Resources),
      propertyName (Proxy @RecurrenceDateTimes),
      propertyName (Proxy @Color),
      propertyName (Proxy @Conference),
      propertyName (Proxy @Image),
      propertyName (Proxy @Concept),
      propertyName (Proxy @Link),
      propertyName (Proxy @ReferenceIdentifier)
    ]

-- [check:ref EventPropertyNames]

-- | Parse this component, given the time zones of its calendar.
--
-- Beside a DTSTART with a TZID that the calendar has no VTIMEZONE for, an UNTIL
-- becomes floating, so the result is valid only once the DTSTART is too.
--
-- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
--
-- @
-- eventc     = "BEGIN" ":" "VEVENT" CRLF
--              eventprop *alarmc
--              "END" ":" "VEVENT" CRLF
--
-- eventprop  = *(
-- [...]
-- @
--
-- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
--
-- @
-- eventprop =/ *(
-- [...]
-- @
vEventP :: CalendarTimeZones -> Component -> CP Event
vEventP timeZones Component {..} = do
  eventDateTimeStamp <- requiredPropertyP componentProperties
  eventUID <- requiredPropertyP componentProperties
  eventDateTimeStart <- optionalPropertyP componentProperties
  eventClassification <- optionalPropertyWithDefaultP defaultClassification componentProperties
  eventCreated <- optionalPropertyP componentProperties
  eventDescription <- optionalPropertyP componentProperties
  eventGeographicPosition <- optionalPropertyP componentProperties
  eventLastModified <- optionalPropertyP componentProperties
  eventLocation <- optionalPropertyP componentProperties
  eventOrganizer <- optionalPropertyP componentProperties
  eventPriority <- optionalPropertyWithDefaultP defaultPriority componentProperties
  eventSequenceNumber <- optionalPropertyWithDefaultP defaultSequenceNumber componentProperties
  eventStatus <- optionalPropertyP componentProperties
  eventSummary <- optionalPropertyP componentProperties
  eventTransparency <- optionalPropertyWithDefaultP defaultTransparency componentProperties
  eventURL <- optionalPropertyP componentProperties
  eventRecurrenceIdentifier <- optionalPropertyP componentProperties

  eventRecurrenceRules <- listOfPropertiesP componentProperties >>= fixRecurrenceRules timeZones eventDateTimeStart
  when (S.size eventRecurrenceRules > 1) $ emitWarning $ CalendarParseWarningMultipleRecurrenceRules eventRecurrenceRules

  mEnd <- optionalPropertyP componentProperties >>= maybe (pure Nothing) (fixDateTimeEnd timeZones eventDateTimeStart)
  mDuration <- optionalPropertyP componentProperties
  eventDateTimeEndDuration <- case (mEnd, mDuration) of
    (Nothing, Nothing) -> pure Nothing
    (Nothing, Just d) -> pure $ Just (Right d)
    (Just e, Nothing) -> pure $ Just (Left e)
    (Just e, Just d) -> do
      emitFixableError $ CalendarParseFixableErrorDurationOmittedBesideEnd "DTEND" d
      pure $ Just (Left e)
  eventAttachments <- setOfPropertiesP componentProperties
  eventAttendees <- setOfPropertiesP componentProperties
  eventCategories <- setOfPropertiesP componentProperties
  eventComments <- setOfPropertiesP componentProperties
  eventContacts <- setOfPropertiesP componentProperties
  eventExceptionDateTimes <- setOfPropertiesP componentProperties
  eventRequestStatuses <- setOfPropertiesP componentProperties
  eventRelatedTos <- setOfPropertiesP componentProperties
  eventResources <- setOfPropertiesP componentProperties
  eventRecurrenceDateTimes <- setOfPropertiesP componentProperties
  eventColor <- optionalPropertyP componentProperties
  eventConferences <- listOfPropertiesP componentProperties
  eventImages <- listOfPropertiesP componentProperties
  eventAlarms <- subComponentsP componentSubcomponents
  eventConcepts <- setOfPropertiesP componentProperties
  eventLinks <- setOfPropertiesP componentProperties
  eventReferenceIdentifiers <- setOfPropertiesP componentProperties
  eventOtherProperties <- otherPropertiesP eventPropertyNames componentProperties
  event@Event {eventDateTimeEndDuration = keptEndOrDuration} <- omitEventEndNotLater emitFixableError Event {..}

  -- Leaving out the end can take away what an alarm is relative to.
  -- The calendar can still do that after this, because it makes the date-times
  -- without a VTIMEZONE floating, and only then the end may turn out not to be
  -- later than the start.
  -- So this looks at the start and the end as they will be in the calendar.
  let inCalendar :: TimeZoneIdentifierParam -> Identity (Maybe TimeZoneIdentifierParam)
      inCalendar = Identity . knownTimeZone timeZones
  let mStart :: Maybe DateTimeStart
      mStart = runIdentity $ traverse (traverseDateTimeStartTimeZone inCalendar) eventDateTimeStart
  let mEndOrDuration :: Maybe (Either DateTimeEnd Duration)
      mEndOrDuration = runIdentity $ traverse (bitraverse (traverseDateTimeEndTimeZone inCalendar) pure) keptEndOrDuration
  let mLaterEndOrDuration :: Maybe (Either DateTimeEnd Duration)
      mLaterEndOrDuration = case (mStart, mEndOrDuration) of
        (Just start, Just (Left end)) | not (endIsLaterThanStart start (dateTimeEndToEither end)) -> Nothing
        _ -> mEndOrDuration
  let anchors :: Set AlarmTriggerRelationship
      anchors = alarmAnchors mStart mLaterEndOrDuration
  -- An event with only a DTSTART does have a moment at which it ends, so an alarm
  -- relative to that end can say the same relative to the start.
  --
  -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
  --
  -- @
  -- For cases where a "VEVENT" calendar component
  -- specifies a "DTSTART" property with a DATE value type but no
  -- "DTEND" nor "DURATION" property, the event's duration is taken to
  -- be one day.  For cases where a "VEVENT" calendar component
  -- specifies a "DTSTART" property with a DATE-TIME value type but no
  -- "DTEND" property, the event ends on the same calendar date and
  -- time of day specified by the "DTSTART" property.
  -- @
  let fixAlarm :: Alarm -> CP (Maybe Alarm)
      fixAlarm alarm = case alarmTrigger alarm of
        TriggerDateTime _ -> pure (Just alarm)
        TriggerDuration relationship duration
          | S.member relationship anchors -> pure (Just alarm)
          | otherwise -> case eventDateTimeStart of
              -- With a start, the only thing that can be missing is the end.
              Just start -> do
                let fixed = TriggerDuration AlarmTriggerRelationshipStart $ case start of
                      DateTimeStartDate _ -> addOneDay duration
                      DateTimeStartDateTime _ -> duration
                emitFixableError $ CalendarParseFixableErrorTriggerWithoutEndRelatedToStart start (alarmTrigger alarm) fixed
                pure $ Just alarm {alarmTrigger = fixed}
              Nothing -> do
                emitFixableError $ CalendarParseFixableErrorAlarmWithoutAnchorOmitted (alarmTrigger alarm)
                pure Nothing
  alarms <- catMaybes <$> traverse fixAlarm eventAlarms
  pure event {eventAlarms = alarms}

-- | Leave out a DTEND that is not later than the DTSTART, and report it
omitEventEndNotLater :: (Applicative f) => (CalendarParseFixableError -> f ()) -> Event -> f Event
omitEventEndNotLater report event = case eventDateTimeEndDuration event of
  Just (Left end) ->
    (\mEnd -> event {eventDateTimeEndDuration = Left <$> mEnd})
      <$> omitEndNotLater report "DTEND" dateTimeEndToEither (eventDateTimeStart event) end
  Just (Right _) -> pure event
  Nothing -> pure event

-- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
--
-- @
-- eventc     = "BEGIN" ":" "VEVENT" CRLF
--              eventprop *alarmc
--              "END" ":" "VEVENT" CRLF
--
-- eventprop  = *(
-- [...]
-- @
--
-- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
--
-- @
-- eventprop =/ *(
-- [...]
-- @
vEventB :: Event -> Component
vEventB Event {..} =
  Component
    { componentProperties =
        M.unionsWith
          (<>)
          [ requiredPropertyB eventDateTimeStamp,
            requiredPropertyB eventUID,
            optionalPropertyB eventDateTimeStart,
            optionalPropertyWithDefaultB defaultClassification eventClassification,
            optionalPropertyB eventCreated,
            optionalPropertyB eventDescription,
            optionalPropertyB eventGeographicPosition,
            optionalPropertyB eventLastModified,
            optionalPropertyB eventLocation,
            optionalPropertyB eventOrganizer,
            optionalPropertyWithDefaultB defaultPriority eventPriority,
            optionalPropertyWithDefaultB defaultSequenceNumber eventSequenceNumber,
            optionalPropertyB eventStatus,
            optionalPropertyB eventSummary,
            optionalPropertyWithDefaultB defaultTransparency eventTransparency,
            optionalPropertyB eventURL,
            optionalPropertyB eventRecurrenceIdentifier,
            setOfPropertiesB eventRecurrenceRules,
            case eventDateTimeEndDuration of
              Nothing -> mempty
              Just endOrDuration -> case endOrDuration of
                Left e -> requiredPropertyB e
                Right d -> requiredPropertyB d,
            setOfPropertiesB eventAttachments,
            setOfPropertiesB eventAttendees,
            setOfPropertiesB eventCategories,
            setOfPropertiesB eventComments,
            setOfPropertiesB eventContacts,
            setOfPropertiesB eventExceptionDateTimes,
            setOfPropertiesB eventRequestStatuses,
            setOfPropertiesB eventRelatedTos,
            setOfPropertiesB eventResources,
            setOfPropertiesB eventRecurrenceDateTimes,
            optionalPropertyB eventColor,
            listOfPropertiesB eventConferences,
            listOfPropertiesB eventImages,
            setOfPropertiesB eventConcepts,
            setOfPropertiesB eventLinks,
            setOfPropertiesB eventReferenceIdentifiers,
            otherPropertiesB eventOtherProperties
          ],
      componentSubcomponents =
        M.unionsWith (<>) $
          map namedComponentMapB eventAlarms
    }

makeEvent :: UID -> DateTimeStamp -> Event
makeEvent uid dateTimeStamp =
  Event
    { eventUID = uid,
      eventDateTimeStamp = dateTimeStamp,
      eventDateTimeStart = Nothing,
      eventClassification = defaultClassification,
      eventCreated = Nothing,
      eventDescription = Nothing,
      eventGeographicPosition = Nothing,
      eventLastModified = Nothing,
      eventLocation = Nothing,
      eventOrganizer = Nothing,
      eventPriority = defaultPriority,
      eventSequenceNumber = defaultSequenceNumber,
      eventStatus = Nothing,
      eventSummary = Nothing,
      eventTransparency = defaultTransparency,
      eventURL = Nothing,
      eventRecurrenceIdentifier = Nothing,
      eventRecurrenceRules = S.empty,
      eventDateTimeEndDuration = Nothing,
      eventAttachments = S.empty,
      eventAttendees = S.empty,
      eventCategories = S.empty,
      eventComments = S.empty,
      eventContacts = S.empty,
      eventExceptionDateTimes = S.empty,
      eventRequestStatuses = S.empty,
      eventRelatedTos = S.empty,
      eventResources = S.empty,
      eventRecurrenceDateTimes = S.empty,
      eventColor = Nothing,
      eventConferences = [],
      eventImages = [],
      eventAlarms = [],
      eventConcepts = S.empty,
      eventLinks = S.empty,
      eventReferenceIdentifiers = S.empty,
      eventOtherProperties = M.empty
    }

-- | Visit the time zones of an event, whose date-times become floating when the
-- visit gives no time zone.
traverseEventTimeZones ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  Event ->
  f Event
traverseEventTimeZones visit event =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets visited too.
  let Event _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in ( \start rid endDuration exdates rdates others alarms ->
          event
            { eventDateTimeStart = start,
              eventRecurrenceIdentifier = rid,
              eventDateTimeEndDuration = endDuration,
              eventExceptionDateTimes = exdates,
              eventRecurrenceDateTimes = rdates,
              eventOtherProperties = others,
              eventAlarms = alarms
            }
      )
        <$> traverse (traverseDateTimeStartTimeZone visit) (eventDateTimeStart event)
        <*> traverse (traverseRecurrenceIdentifierTimeZone visit) (eventRecurrenceIdentifier event)
        <*> traverse (bitraverse (traverseDateTimeEndTimeZone visit) pure) (eventDateTimeEndDuration event)
        <*> (S.fromList <$> traverse (traverseExceptionDateTimesTimeZone visit) (S.toList (eventExceptionDateTimes event)))
        <*> (S.fromList <$> traverse (traverseRecurrenceDateTimesTimeZone visit) (S.toList (eventRecurrenceDateTimes event)))
        <*> traverseOtherPropertiesTimeZones visit (eventOtherProperties event)
        <*> traverse (traverseAlarmTimeZones visit) (eventAlarms event)
