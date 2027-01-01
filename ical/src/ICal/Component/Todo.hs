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

module ICal.Component.Todo
  ( Todo (..),
    makeTodo,
    vTodoP,
    traverseTodoTimeZones,
    omitTodoDueNotLater,
    todoPropertyNames,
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

-- | To-Do Component
--
-- === [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
--
-- @
-- Component Name:  VTODO
--
-- Purpose:  Provide a grouping of calendar properties that describe a
--    to-do.
-- Format Definition:  A "VTODO" calendar component is defined by the
--    following notation:
--
--     todoc      = "BEGIN" ":" "VTODO" CRLF
--                  todoprop *alarmc
--                  "END" ":" "VTODO" CRLF
--
--     todoprop   = *(
--                ;
--                ; The following are REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                dtstamp / uid /
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                class / completed / created / description /
--                dtstart / geo / last-mod / location / organizer /
--                percent / priority / recurid / seq / status /
--                summary / url /
--                ;
--                ; The following is OPTIONAL,
--                ; but SHOULD NOT occur more than once.
--                ;
--                rrule /
--                ;
--                ; Either 'due' or 'duration' MAY appear in
--                ; a 'todoprop', but 'due' and 'duration'
--                ; MUST NOT occur in the same 'todoprop'.
--                ; If 'duration' appear in a 'todoprop',
--                ; then 'dtstart' MUST also appear in
--                ; the same 'todoprop'.
--                ;
--                due / duration /
--                ;
--                ; The following are OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                attach / attendee / categories / comment / contact /
--                exdate / rstatus / related / resources /
--                rdate / x-prop / iana-prop
--                ;
--                )
--
-- Description:  A "VTODO" calendar component is a grouping of component
--    properties and possibly "VALARM" calendar components that
--    represent an action-item or assignment.  For example, it can be
--    used to represent an item of work assigned to an individual; such
--    as "turn in travel expense today".
--
--    The "VTODO" calendar component cannot be nested within another
--    calendar component.  However, "VTODO" calendar components can be
--    related to each other or to a "VEVENT" or to a "VJOURNAL" calendar
--    component with the "RELATED-TO" property.
--
--    A "VTODO" calendar component without the "DTSTART" and "DUE" (or
--    "DURATION") properties specifies a to-do that will be associated
--    with each successive calendar date, until it is completed.
--
-- Examples:  The following is an example of a "VTODO" calendar
--    component that needs to be completed before May 1st, 2007.  On
--    midnight May 1st, 2007 this to-do would be considered overdue.
--
--     BEGIN:VTODO
--     UID:20070313T123432Z-456553@example.com
--     DTSTAMP:20070313T123432Z
--     DUE;VALUE=DATE:20070501
--     SUMMARY:Submit Quebec Income Tax Return for 2006
--     CLASS:CONFIDENTIAL
--     CATEGORIES:FAMILY,FINANCE
--     STATUS:NEEDS-ACTION
--     END:VTODO
--
--    The following is an example of a "VTODO" calendar component that
--    was due before 1:00 P.M. UTC on July 9th, 2007 and was completed
--    on July 7th, 2007 at 10:00 A.M. UTC.
--
--     BEGIN:VTODO
--     UID:20070514T103211Z-123404@example.com
--     DTSTAMP:20070514T103211Z
--     DTSTART:20070514T110000Z
--     DUE:20070709T130000Z
--     COMPLETED:20070707T100000Z
--     SUMMARY:Submit Revised Internet-Draft
--     PRIORITY:1
--     STATUS:NEEDS-ACTION
--     END:VTODO
-- @
--
-- === [RFC 10051 section 11.1](https://datatracker.ietf.org/doc/html/rfc10051#section-11.1)
--
-- This replaces the requirement above that a DURATION comes with a DTSTART, and
-- the description of a to-do without a DTSTART and DUE.
--
-- @
-- Section 3.6.2 of [RFC5545] introduces a constraint on the use of the
-- "DURATION" property in the "VTODO" calendar component, requiring that
-- a "DURATION" property MUST be accompanied by a "DTSTART" property.
-- This constraint is now dropped, reverting to the situation as
-- specified previously.  Thus, Section 3.6.2 of [RFC5545] is updated as
-- follows:
-- @
--
-- @
-- NEW TEXT:
--
-- ; Either 'due' or 'duration' MAY appear in
-- ; a 'todoprop', but 'due' and 'duration'
-- ; MUST NOT occur in the same 'todoprop'.
--
-- Note: This allows a "VTODO" calendar component to only have a
-- "DURATION" property.
-- @
--
-- @
-- NEW TEXT:
--
-- |  A "VTODO" calendar component without the "DTSTART" and "DUE"
-- |  properties specifies a to-do that will be associated with each
-- |  successive calendar date, until it is completed.
-- @
data Todo = Todo
  { -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --                ;
    --                ; The following are REQUIRED,
    --                ; but MUST NOT occur more than once.
    --                ;
    --                dtstamp / uid /
    -- @
    todoDateTimeStamp :: !DateTimeStamp,
    todoUID :: !UID,
    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    --                ;
    --                ; The following are OPTIONAL,
    --                ; but MUST NOT occur more than once.
    --                ;
    --                class / completed / created / description /
    -- @
    todoClassification :: !Classification,
    todoCompleted :: !(Maybe DateTimeCompleted),
    todoCreated :: !(Maybe Created),
    todoDescription :: !(Maybe Description),
    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    --                dtstart / geo / last-mod / location / organizer /
    -- @
    todoDateTimeStart :: !(Maybe DateTimeStart),
    todoGeographicPosition :: !(Maybe GeographicPosition),
    todoLastModified :: !(Maybe LastModified),
    todoLocation :: !(Maybe Location),
    todoOrganizer :: !(Maybe Organizer),
    todoPercentComplete :: !(Maybe PercentComplete),
    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    --                percent / priority / recurid / seq / status /
    -- @
    todoPriority :: !Priority,
    todoRecurrenceIdentifier :: !(Maybe RecurrenceIdentifier),
    todoSequenceNumber :: !SequenceNumber,
    todoStatus :: !(Maybe TodoStatus),
    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    --                summary / url /
    -- @
    todoSummary :: !(Maybe Summary),
    todoURL :: !(Maybe URL),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --                ;
    --                ; The following is OPTIONAL,
    --                ; but SHOULD NOT occur more than once.
    --                ;
    --                rrule /
    -- @
    todoRecurrenceRules :: !(Set RecurrenceRule),
    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    --                ;
    --                ; Either 'due' or 'duration' MAY appear in
    --                ; a 'todoprop', but 'due' and 'duration'
    --                ; MUST NOT occur in the same 'todoprop'.
    --                ; If 'duration' appear in a 'todoprop',
    --                ; then 'dtstart' MUST also appear in
    --                ; the same 'todoprop'.
    --                ;
    --                due / duration /
    -- @
    todoDateTimeDueDuration :: !(Maybe (Either DateTimeDue Duration)),
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --                ;
    --                ; The following are OPTIONAL,
    --                ; and MAY occur more than once.
    --                ;
    --                attach / attendee / categories / comment / contact /
    --                exdate / rstatus / related / resources /
    --                rdate / x-prop / iana-prop
    -- @
    todoAttachments :: !(Set Attachment),
    todoAttendees :: !(Set Attendee),
    todoCategories :: !(Set Categories),
    todoComments :: !(Set Comment),
    todoContacts :: !(Set Contact),
    todoExceptionDateTimes :: !(Set ExceptionDateTimes),
    todoRequestStatusses :: !(Set RequestStatus),
    todoRelatedTos :: !(Set RelatedTo),
    todoResources :: !(Set Resources),
    todoRecurrenceDateTimes :: !(Set RecurrenceDateTimes),
    -- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
    --
    -- @
    -- todoprop =/ *(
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
    todoColor :: !(Maybe Color),
    -- | [RFC 7986 section 5.11](https://datatracker.ietf.org/doc/html/rfc7986#section-5.11)
    --
    -- @
    -- Purpose:  This property specifies information for accessing a
    --    conferencing system.
    -- @
    todoConferences :: ![Conference],
    -- | [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
    --
    -- @
    -- Purpose:  This property specifies an image associated with the
    --    calendar or a calendar component.
    -- @
    todoImages :: ![Image],
    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    --     todoc      = "BEGIN" ":" "VTODO" CRLF
    --                  todoprop *alarmc
    --                  "END" ":" "VTODO" CRLF
    -- @
    todoAlarms :: ![Alarm],
    -- | [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Purpose:  This property defines the formal categories for a calendar
    --    component.
    -- @
    todoConcepts :: !(Set Concept),
    -- | [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Purpose:  This property provides a reference to external information
    --    related to a component.
    -- @
    todoLinks :: !(Set Link),
    -- | [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- Purpose:  This property value acts as a key for associated iCalendar
    --    entities.
    -- @
    todoReferenceIdentifiers :: !(Set ReferenceIdentifier),
    -- | The properties that the todo has no field for.
    todoOtherProperties :: !(Map ContentLineName (NonEmpty OtherProperty))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Todo where
  validate = validateTodo

{-# ANN validateTodo ("DisableMutations" :: String) #-}
validateTodo :: Todo -> Validation
validateTodo t@Todo {..} =
  mconcat
    [ genericValidate t,
      validateMDateTimeStartRRule todoDateTimeStart todoRecurrenceRules,
      validateMDateTimeStartEndValueType todoDateTimeStart (todoDateTimeDueDuration >>= either (Just . dateTimeDueToEither) (const Nothing)),
      validateMDateTimeStartEndForm todoDateTimeStart (todoDateTimeDueDuration >>= either (Just . dateTimeDueToEither) (const Nothing)),
      validateMDateTimeStartEndLater todoDateTimeStart (todoDateTimeDueDuration >>= either (Just . dateTimeDueToEither) (const Nothing)),
      foldMap (foldMap validateDurationProperty) todoDateTimeDueDuration,
      validateAlarmAnchors (alarmAnchors todoDateTimeStart todoDateTimeDueDuration) todoAlarms,
      validateOtherProperties todoOtherProperties
    ]

instance NFData Todo

instance IsComponent Todo where
  componentName Proxy = ComponentName "VTODO"

  -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
  --
  -- @
  -- todoc      = "BEGIN" ":" "VTODO" CRLF
  --              todoprop *alarmc
  --              "END" ":" "VTODO" CRLF
  -- @
  componentP = vTodoP CalendarTimeZonesUnknown
  componentB = vTodoB

-- [check:tag TodoPropertyNames]
-- Name every property that the todo has a field for,
-- so that it does not parse into the other properties as well.
todoPropertyNames :: Set ContentLineName
todoPropertyNames =
  S.fromList
    [ propertyName (Proxy @DateTimeStamp),
      propertyName (Proxy @UID),
      propertyName (Proxy @Classification),
      propertyName (Proxy @DateTimeCompleted),
      propertyName (Proxy @Created),
      propertyName (Proxy @Description),
      propertyName (Proxy @DateTimeStart),
      propertyName (Proxy @GeographicPosition),
      propertyName (Proxy @LastModified),
      propertyName (Proxy @Location),
      propertyName (Proxy @Organizer),
      propertyName (Proxy @PercentComplete),
      propertyName (Proxy @Priority),
      propertyName (Proxy @RecurrenceIdentifier),
      propertyName (Proxy @SequenceNumber),
      propertyName (Proxy @TodoStatus),
      propertyName (Proxy @Summary),
      propertyName (Proxy @URL),
      propertyName (Proxy @RecurrenceRule),
      propertyName (Proxy @DateTimeDue),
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

-- [check:ref TodoPropertyNames]

-- | Parse this component, given the time zones of its calendar.
--
-- Beside a DTSTART with a TZID that the calendar has no VTIMEZONE for, an UNTIL
-- becomes floating, so the result is valid only once the DTSTART is too.
--
-- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
--
-- @
-- todoc      = "BEGIN" ":" "VTODO" CRLF
--              todoprop *alarmc
--              "END" ":" "VTODO" CRLF
--
-- todoprop   = *(
-- [...]
-- @
--
-- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
--
-- @
-- todoprop =/ *(
-- [...]
-- @
vTodoP :: CalendarTimeZones -> Component -> CP Todo
vTodoP timeZones Component {..} = do
  todoDateTimeStamp <- requiredPropertyP componentProperties
  todoUID <- requiredPropertyP componentProperties

  todoClassification <- optionalPropertyWithDefaultP defaultClassification componentProperties
  todoCompleted <- optionalPropertyP componentProperties
  todoCreated <- optionalPropertyP componentProperties
  todoDescription <- optionalPropertyP componentProperties
  todoDateTimeStart <- optionalPropertyP componentProperties
  todoGeographicPosition <- optionalPropertyP componentProperties
  todoLastModified <- optionalPropertyP componentProperties
  todoLocation <- optionalPropertyP componentProperties
  todoOrganizer <- optionalPropertyP componentProperties
  todoPercentComplete <- optionalPropertyP componentProperties
  todoPriority <- optionalPropertyWithDefaultP defaultPriority componentProperties
  todoRecurrenceIdentifier <- optionalPropertyP componentProperties
  todoSequenceNumber <- optionalPropertyWithDefaultP defaultSequenceNumber componentProperties
  todoStatus <- optionalPropertyP componentProperties
  todoSummary <- optionalPropertyP componentProperties
  todoURL <- optionalPropertyP componentProperties

  todoRecurrenceRules <- listOfPropertiesP componentProperties >>= fixRecurrenceRules timeZones todoDateTimeStart
  when (S.size todoRecurrenceRules > 1) $ emitWarning $ CalendarParseWarningMultipleRecurrenceRules todoRecurrenceRules

  mDue <- optionalPropertyP componentProperties >>= maybe (pure Nothing) (fixDateTimeDue timeZones todoDateTimeStart)
  mDuration <- optionalPropertyP componentProperties
  todoDateTimeDueDuration <- case (mDue, mDuration) of
    (Nothing, Nothing) -> pure Nothing
    (Nothing, Just d) -> pure $ Just (Right d)
    (Just e, Nothing) -> pure $ Just (Left e)
    (Just e, Just d) -> do
      emitFixableError $ CalendarParseFixableErrorDurationOmittedBesideEnd "DUE" d
      pure $ Just (Left e)

  todoAttachments <- setOfPropertiesP componentProperties
  todoAttendees <- setOfPropertiesP componentProperties
  todoCategories <- setOfPropertiesP componentProperties
  todoComments <- setOfPropertiesP componentProperties
  todoContacts <- setOfPropertiesP componentProperties
  todoExceptionDateTimes <- setOfPropertiesP componentProperties
  todoRequestStatusses <- setOfPropertiesP componentProperties
  todoRelatedTos <- setOfPropertiesP componentProperties
  todoResources <- setOfPropertiesP componentProperties
  todoRecurrenceDateTimes <- setOfPropertiesP componentProperties
  todoColor <- optionalPropertyP componentProperties
  todoConferences <- listOfPropertiesP componentProperties
  todoImages <- listOfPropertiesP componentProperties
  todoAlarms <- subComponentsP componentSubcomponents

  todoConcepts <- setOfPropertiesP componentProperties
  todoLinks <- setOfPropertiesP componentProperties
  todoReferenceIdentifiers <- setOfPropertiesP componentProperties
  todoOtherProperties <- otherPropertiesP todoPropertyNames componentProperties
  todo@Todo {todoDateTimeDueDuration = keptDueOrDuration} <- omitTodoDueNotLater emitFixableError Todo {..}

  -- Leaving out the end can take away what an alarm is relative to.
  -- The calendar can still do that after this, because it makes the date-times
  -- without a VTIMEZONE floating, and only then the end may turn out not to be
  -- later than the start.
  -- So this looks at the start and the end as they will be in the calendar.
  let inCalendar :: TimeZoneIdentifierParam -> Identity (Maybe TimeZoneIdentifierParam)
      inCalendar = Identity . knownTimeZone timeZones
  let mStart :: Maybe DateTimeStart
      mStart = runIdentity $ traverse (traverseDateTimeStartTimeZone inCalendar) todoDateTimeStart
  let mEndOrDuration :: Maybe (Either DateTimeDue Duration)
      mEndOrDuration = runIdentity $ traverse (bitraverse (traverseDateTimeDueTimeZone inCalendar) pure) keptDueOrDuration
  let mLaterEndOrDuration :: Maybe (Either DateTimeDue Duration)
      mLaterEndOrDuration = case (mStart, mEndOrDuration) of
        (Just start, Just (Left end)) | not (endIsLaterThanStart start (dateTimeDueToEither end)) -> Nothing
        _ -> mEndOrDuration
  let anchors :: Set AlarmTriggerRelationship
      anchors = alarmAnchors mStart mLaterEndOrDuration
  let omitAlarm :: Trigger -> CP (Maybe Alarm)
      omitAlarm trigger = do
        emitFixableError $ CalendarParseFixableErrorAlarmWithoutAnchorOmitted trigger
        pure Nothing
  -- An alarm relative to the start of a to-do with only a DUE most likely forgot
  -- to say that it is relative to the DUE, because START is the default.
  --
  -- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
  --
  -- @
  -- If the parameter is not specified on an allowable
  -- property, then the default is START.
  -- @
  let fixAlarm :: Alarm -> CP (Maybe Alarm)
      fixAlarm alarm = case alarmTrigger alarm of
        TriggerDateTime _ -> pure (Just alarm)
        TriggerDuration relationship duration
          | S.member relationship anchors -> pure (Just alarm)
          | otherwise -> case (todoDateTimeStart, keptDueOrDuration) of
              (Nothing, Just (Left due)) -> do
                let fixed = TriggerDuration AlarmTriggerRelationshipEnd duration
                emitFixableError $ CalendarParseFixableErrorTriggerWithoutStartRelatedToDueGuess due (alarmTrigger alarm) fixed
                pure $ Just alarm {alarmTrigger = fixed}
              (Nothing, Just (Right _)) -> omitAlarm (alarmTrigger alarm)
              (Nothing, Nothing) -> omitAlarm (alarmTrigger alarm)
              (Just _, _) -> omitAlarm (alarmTrigger alarm)
  alarms <- catMaybes <$> traverse fixAlarm todoAlarms
  pure todo {todoAlarms = alarms}

-- | Leave out a DUE that is not later than the DTSTART, and report it
omitTodoDueNotLater :: (Applicative f) => (CalendarParseFixableError -> f ()) -> Todo -> f Todo
omitTodoDueNotLater report todo = case todoDateTimeDueDuration todo of
  Just (Left due) ->
    (\mDue -> todo {todoDateTimeDueDuration = Left <$> mDue})
      <$> omitEndNotLater report "DUE" dateTimeDueToEither (todoDateTimeStart todo) due
  Just (Right _) -> pure todo
  Nothing -> pure todo

-- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
--
-- @
-- todoc      = "BEGIN" ":" "VTODO" CRLF
--              todoprop *alarmc
--              "END" ":" "VTODO" CRLF
--
-- todoprop   = *(
-- [...]
-- @
--
-- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
--
-- @
-- todoprop =/ *(
-- [...]
-- @
vTodoB :: Todo -> Component
vTodoB Todo {..} =
  Component
    { componentProperties =
        M.unionsWith
          (<>)
          [ requiredPropertyB todoDateTimeStamp,
            requiredPropertyB todoUID,
            optionalPropertyWithDefaultB defaultClassification todoClassification,
            optionalPropertyB todoCompleted,
            optionalPropertyB todoCreated,
            optionalPropertyB todoDescription,
            optionalPropertyB todoDateTimeStart,
            optionalPropertyB todoGeographicPosition,
            optionalPropertyB todoLastModified,
            optionalPropertyB todoLocation,
            optionalPropertyB todoOrganizer,
            optionalPropertyB todoPercentComplete,
            optionalPropertyWithDefaultB defaultPriority todoPriority,
            optionalPropertyB todoRecurrenceIdentifier,
            optionalPropertyWithDefaultB defaultSequenceNumber todoSequenceNumber,
            optionalPropertyB todoStatus,
            optionalPropertyB todoSummary,
            optionalPropertyB todoURL,
            setOfPropertiesB todoRecurrenceRules,
            case todoDateTimeDueDuration of
              Nothing -> mempty
              Just (Left due) -> requiredPropertyB due
              Just (Right duration) -> requiredPropertyB duration,
            setOfPropertiesB todoAttachments,
            setOfPropertiesB todoAttendees,
            setOfPropertiesB todoCategories,
            setOfPropertiesB todoComments,
            setOfPropertiesB todoContacts,
            setOfPropertiesB todoExceptionDateTimes,
            setOfPropertiesB todoRequestStatusses,
            setOfPropertiesB todoRelatedTos,
            setOfPropertiesB todoResources,
            setOfPropertiesB todoRecurrenceDateTimes,
            optionalPropertyB todoColor,
            listOfPropertiesB todoConferences,
            listOfPropertiesB todoImages,
            setOfPropertiesB todoConcepts,
            setOfPropertiesB todoLinks,
            setOfPropertiesB todoReferenceIdentifiers,
            otherPropertiesB todoOtherProperties
          ],
      componentSubcomponents =
        M.unionsWith (<>) $
          map namedComponentMapB todoAlarms
    }

makeTodo :: UID -> DateTimeStamp -> Todo
makeTodo uid dateTimeStamp =
  Todo
    { todoUID = uid,
      todoDateTimeStamp = dateTimeStamp,
      todoClassification = defaultClassification,
      todoCompleted = Nothing,
      todoCreated = Nothing,
      todoDescription = Nothing,
      todoDateTimeStart = Nothing,
      todoGeographicPosition = Nothing,
      todoLastModified = Nothing,
      todoLocation = Nothing,
      todoOrganizer = Nothing,
      todoPercentComplete = Nothing,
      todoPriority = defaultPriority,
      todoRecurrenceIdentifier = Nothing,
      todoSequenceNumber = defaultSequenceNumber,
      todoStatus = Nothing,
      todoSummary = Nothing,
      todoURL = Nothing,
      todoRecurrenceRules = S.empty,
      todoDateTimeDueDuration = Nothing,
      todoAttachments = S.empty,
      todoAttendees = S.empty,
      todoCategories = S.empty,
      todoComments = S.empty,
      todoContacts = S.empty,
      todoExceptionDateTimes = S.empty,
      todoRequestStatusses = S.empty,
      todoRelatedTos = S.empty,
      todoResources = S.empty,
      todoRecurrenceDateTimes = S.empty,
      todoColor = Nothing,
      todoConferences = [],
      todoImages = [],
      todoAlarms = [],
      todoConcepts = S.empty,
      todoLinks = S.empty,
      todoReferenceIdentifiers = S.empty,
      todoOtherProperties = M.empty
    }

-- | Visit the time zones of a to-do, whose date-times become floating when the
-- visit gives no time zone.
traverseTodoTimeZones ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  Todo ->
  f Todo
traverseTodoTimeZones visit todo =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets visited too.
  let Todo _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in ( \start rid dueDuration exdates rdates others alarms ->
          todo
            { todoDateTimeStart = start,
              todoRecurrenceIdentifier = rid,
              todoDateTimeDueDuration = dueDuration,
              todoExceptionDateTimes = exdates,
              todoRecurrenceDateTimes = rdates,
              todoOtherProperties = others,
              todoAlarms = alarms
            }
      )
        <$> traverse (traverseDateTimeStartTimeZone visit) (todoDateTimeStart todo)
        <*> traverse (traverseRecurrenceIdentifierTimeZone visit) (todoRecurrenceIdentifier todo)
        <*> traverse (bitraverse (traverseDateTimeDueTimeZone visit) pure) (todoDateTimeDueDuration todo)
        <*> (S.fromList <$> traverse (traverseExceptionDateTimesTimeZone visit) (S.toList (todoExceptionDateTimes todo)))
        <*> (S.fromList <$> traverse (traverseRecurrenceDateTimesTimeZone visit) (S.toList (todoRecurrenceDateTimes todo)))
        <*> traverseOtherPropertiesTimeZones visit (todoOtherProperties todo)
        <*> traverse (traverseAlarmTimeZones visit) (todoAlarms todo)
