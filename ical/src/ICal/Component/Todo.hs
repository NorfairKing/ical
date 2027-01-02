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

module ICal.Component.Todo
  ( Todo (..),
    makeTodo,
    vTodoP,
    todoTimeZoneIdentifierParams,
    todoDueLaterThanStartP,
    todoPropertyNames,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad
import Data.Either (lefts)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, maybeToList)
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.Component.Alarm
import ICal.Component.Class
import ICal.ContentLine (ContentLineName)
import ICal.Parameter (AlarmTriggerRelationship (..), TimeZoneIdentifierParam)
import ICal.Property
import ICal.Property.Other (OtherProperty)
import ICal.PropertyType
import ICal.Repair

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
      validateMDateTimeStartDuration todoDateTimeStart (todoDateTimeDueDuration >>= either (const Nothing) Just),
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

  todoRecurrenceRules <- listOfPropertiesP componentProperties >>= infallible . recurrenceRulesBesideStartP timeZones todoDateTimeStart
  when (S.size todoRecurrenceRules > 1) $ emitWarning $ CalendarParseWarningMultipleRecurrenceRules todoRecurrenceRules

  -- The end is a single DUE or a single DURATION.
  --
  -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
  --
  -- @
  -- ; Either 'due' or 'duration' MAY appear in
  -- ; a 'todoprop', but 'due' and 'duration'
  -- ; MUST NOT occur in the same 'todoprop'.
  -- @
  --
  -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
  --
  -- @
  -- Conformance:  The property can be specified once in a "VTODO"
  --    calendar component.
  -- @
  mDue <- optionalPropertyP componentProperties >>= maybe (pure Nothing) (conformMapAll id id absurd . dateTimeDueBesideStartP timeZones todoDateTimeStart)
  mDuration <- optionalPropertyP componentProperties
  todoDateTimeDueDuration <-
    infallible $
      omitDurationBesideEnd "DUE" mDue mDuration
        >>= traverse (traverse (durationBesideStartP todoDateTimeStart componentProperties))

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
  infallible $ todoDueLaterThanStartP Todo {..} >>= todoAlarmsWithAnchors timeZones

-- | Repair or leave out each alarm that is relative to what the to-do does not
-- have.
--
-- The calendar can still leave out the end after this, because it makes the
-- date-times without a VTIMEZONE floating, and only then the end may turn out
-- not to be later than the start.
todoAlarmsWithAnchors :: CalendarTimeZones -> Todo -> Conform Void CalendarParseFixableError Void Todo
todoAlarmsWithAnchors timeZones todo = do
  let staysInCalendar :: Either DateTimeDue Duration -> Bool
      staysInCalendar = \case
        Left end -> all (\start -> endIsLaterThanStartInCalendar timeZones start (dateTimeDueToEither end)) (todoDateTimeStart todo)
        Right _ -> True
  let anchors :: Set AlarmTriggerRelationship
      anchors = alarmAnchors (todoDateTimeStart todo) (mfilter staysInCalendar (todoDateTimeDueDuration todo))
  alarms <- catMaybes <$> traverse (todoAlarmWithAnchor (todoDateTimeStart todo) (todoDateTimeDueDuration todo) anchors) (todoAlarms todo)
  pure todo {todoAlarms = alarms}

-- | Make an alarm relative to the DUE if the to-do has nothing else, or leave it
-- out.
--
-- An alarm relative to the start of a to-do with only a DUE most likely forgot
-- to say that it is relative to the DUE, because START is the default.
--
-- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
--
-- @
-- If the parameter is not specified on an allowable
-- property, then the default is START.
-- @
todoAlarmWithAnchor ::
  Maybe DateTimeStart ->
  Maybe (Either DateTimeDue Duration) ->
  Set AlarmTriggerRelationship ->
  Alarm ->
  Conform Void CalendarParseFixableError Void (Maybe Alarm)
todoAlarmWithAnchor mStart mDueOrDuration anchors alarm = case alarmTrigger alarm of
  TriggerDateTime _ -> pure (Just alarm)
  TriggerDuration relationship duration
    | S.member relationship anchors -> pure (Just alarm)
    | otherwise -> case (mStart, mDueOrDuration) of
        (Nothing, Just (Left due)) -> do
          let fixed = TriggerDuration AlarmTriggerRelationshipEnd duration
          emitFixableError $ CalendarParseFixableErrorTriggerWithoutStartRelatedToDueGuess due (alarmTrigger alarm) fixed
          pure $ Just alarm {alarmTrigger = fixed}
        (Nothing, Just (Right _)) -> omitAlarmWithoutAnchor (alarmTrigger alarm)
        (Nothing, Nothing) -> omitAlarmWithoutAnchor (alarmTrigger alarm)
        (Just _, _) -> omitAlarmWithoutAnchor (alarmTrigger alarm)

-- | Leave out a DUE that is not later than the DTSTART.
--
-- This does not suffice for a calendar, where date-times still become floating
-- when there is no VTIMEZONE for their TZID.
todoDueLaterThanStartP :: Todo -> Conform Void CalendarParseFixableError Void Todo
todoDueLaterThanStartP todo = case todoDateTimeDueDuration todo of
  Just (Left due) -> do
    mDue <- dateTimeDueLaterThanStartP (todoDateTimeStart todo) due
    pure $ todo {todoDateTimeDueDuration = Left <$> mDue}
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

-- | The time zones that a to-do refers to
todoTimeZoneIdentifierParams :: Todo -> Set TimeZoneIdentifierParam
todoTimeZoneIdentifierParams todo =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Todo _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in S.unions
        [ foldMap dateTimeStartTimeZoneIdentifierParams (todoDateTimeStart todo),
          foldMap recurrenceIdentifierTimeZoneIdentifierParams (todoRecurrenceIdentifier todo),
          foldMap dateTimeDueTimeZoneIdentifierParams (lefts (maybeToList (todoDateTimeDueDuration todo))),
          foldMap exceptionDateTimesTimeZoneIdentifierParams (todoExceptionDateTimes todo),
          foldMap recurrenceDateTimesTimeZoneIdentifierParams (todoRecurrenceDateTimes todo),
          otherPropertiesTimeZoneIdentifierParams (todoOtherProperties todo),
          foldMap alarmTimeZoneIdentifierParams (todoAlarms todo)
        ]
