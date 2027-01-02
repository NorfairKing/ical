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

module ICal.Component.Alarm
  ( Alarm (..),
    makeAudioAlarm,
    makeDisplayAlarm,
    makeEmailAlarm,
    alarmPropertyNames,
    alarmTimeZoneIdentifierParams,
    alarmsP,
    alarmAnchors,
    omitAlarmWithoutAnchor,
    validateAlarmAnchors,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.Component.Class
import ICal.ContentLine (ContentLineName)
import ICal.Parameter (AlarmTriggerRelationship (..), TimeZoneIdentifierParam)
import ICal.Property
import ICal.Property.Other (OtherProperty)
import ICal.PropertyType
import ICal.Repair

-- | Alarm
--
-- === [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
-- Component Name:  VALARM
--
-- Purpose:  Provide a grouping of component properties that define an
--    alarm.
--
-- Format Definition:  A "VALARM" calendar component is defined by the
--    following notation:
--
--     alarmc     = "BEGIN" ":" "VALARM" CRLF
--                  (audioprop / dispprop / emailprop)
--                  "END" ":" "VALARM" CRLF
--
--     audioprop  = *(
--                ;
--                ; 'action' and 'trigger' are both REQUIRED,
--
--
--                ; but MUST NOT occur more than once.
--                ;
--                action / trigger /
--                ;
--                ; 'duration' and 'repeat' are both OPTIONAL,
--                ; and MUST NOT occur more than once each;
--                ; but if one occurs, so MUST the other.
--                ;
--                duration / repeat /
--                ;
--                ; The following is OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                attach /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                x-prop / iana-prop
--                ;
--                )
--
--     dispprop   = *(
--                ;
--                ; The following are REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                action / description / trigger /
--                ;
--                ; 'duration' and 'repeat' are both OPTIONAL,
--                ; and MUST NOT occur more than once each;
--                ; but if one occurs, so MUST the other.
--                ;
--                duration / repeat /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                x-prop / iana-prop
--                ;
--                )
--
--     emailprop  = *(
--                ;
--                ; The following are all REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                action / description / trigger / summary /
--
--                ;
--                ; The following is REQUIRED,
--                ; and MAY occur more than once.
--                ;
--                attendee /
--                ;
--                ; 'duration' and 'repeat' are both OPTIONAL,
--                ; and MUST NOT occur more than once each;
--                ; but if one occurs, so MUST the other.
--                ;
--                duration / repeat /
--                ;
--                ; The following are OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                attach / x-prop / iana-prop
--                ;
--                )
--
-- Description:  A "VALARM" calendar component is a grouping of
--    component properties that is a reminder or alarm for an event or a
--    to-do.  For example, it may be used to define a reminder for a
--    pending event or an overdue to-do.
--
--    The "VALARM" calendar component MUST include the "ACTION" and
--    "TRIGGER" properties.  The "ACTION" property further constrains
--    the "VALARM" calendar component in the following ways:
--
--    When the action is "AUDIO", the alarm can also include one and
--    only one "ATTACH" property, which MUST point to a sound resource,
--    which is rendered when the alarm is triggered.
--
--    When the action is "DISPLAY", the alarm MUST also include a
--    "DESCRIPTION" property, which contains the text to be displayed
--    when the alarm is triggered.
--
--    When the action is "EMAIL", the alarm MUST include a "DESCRIPTION"
--    property, which contains the text to be used as the message body,
--    a "SUMMARY" property, which contains the text to be used as the
--    message subject, and one or more "ATTENDEE" properties, which
--    contain the email address of attendees to receive the message.  It
--    can also include one or more "ATTACH" properties, which are
--    intended to be sent as message attachments.  When the alarm is
--    triggered, the email message is sent.
--
--    The "VALARM" calendar component MUST only appear within either a
--    "VEVENT" or "VTODO" calendar component.  "VALARM" calendar
--    components cannot be nested.  Multiple mutually independent
--
--    "VALARM" calendar components can be specified for a single
--    "VEVENT" or "VTODO" calendar component.
--
--    The "TRIGGER" property specifies when the alarm will be triggered.
--    The "TRIGGER" property specifies a duration prior to the start of
--    an event or a to-do.  The "TRIGGER" edge may be explicitly set to
--    be relative to the "START" or "END" of the event or to-do with the
--    "RELATED" parameter of the "TRIGGER" property.  The "TRIGGER"
--    property value type can alternatively be set to an absolute
--    calendar date with UTC time.
--
--    In an alarm set to trigger on the "START" of an event or to-do,
--    the "DTSTART" property MUST be present in the associated event or
--    to-do.  In an alarm in a "VEVENT" calendar component set to
--    trigger on the "END" of the event, either the "DTEND" property
--    MUST be present, or the "DTSTART" and "DURATION" properties MUST
--    both be present.  In an alarm in a "VTODO" calendar component set
--    to trigger on the "END" of the to-do, either the "DUE" property
--    MUST be present, or the "DTSTART" and "DURATION" properties MUST
--    both be present.
--
--    The alarm can be defined such that it triggers repeatedly.  A
--    definition of an alarm with a repeating trigger MUST include both
--    the "DURATION" and "REPEAT" properties.  The "DURATION" property
--    specifies the delay period, after which the alarm will repeat.
--    The "REPEAT" property specifies the number of additional
--    repetitions that the alarm will be triggered.  This repetition
--    count is in addition to the initial triggering of the alarm.  Both
--    of these properties MUST be present in order to specify a
--    repeating alarm.  If one of these two properties is absent, then
--    the alarm will not repeat beyond the initial trigger.
--
--    The "ACTION" property is used within the "VALARM" calendar
--    component to specify the type of action invoked when the alarm is
--    triggered.  The "VALARM" properties provide enough information for
--    a specific action to be invoked.  It is typically the
--    responsibility of a "Calendar User Agent" (CUA) to deliver the
--    alarm in the specified fashion.  An "ACTION" property value of
--    AUDIO specifies an alarm that causes a sound to be played to alert
--    the user; DISPLAY specifies an alarm that causes a text message to
--    be displayed to the user; and EMAIL specifies an alarm that causes
--    an electronic email message to be delivered to one or more email
--    addresses.
--
--    In an AUDIO alarm, if the optional "ATTACH" property is included,
--    it MUST specify an audio sound resource.  The intention is that
--    the sound will be played as the alarm effect.  If an "ATTACH"
--    property is specified that does not refer to a sound resource, or
--
--    if the specified sound resource cannot be rendered (because its
--    format is unsupported, or because it cannot be retrieved), then
--    the CUA or other entity responsible for playing the sound may
--    choose a fallback action, such as playing a built-in default
--    sound, or playing no sound at all.
--
--    In a DISPLAY alarm, the intended alarm effect is for the text
--    value of the "DESCRIPTION" property to be displayed to the user.
--
--    In an EMAIL alarm, the intended alarm effect is for an email
--    message to be composed and delivered to all the addresses
--    specified by the "ATTENDEE" properties in the "VALARM" calendar
--    component.  The "DESCRIPTION" property of the "VALARM" calendar
--    component MUST be used as the body text of the message, and the
--    "SUMMARY" property MUST be used as the subject text.  Any "ATTACH"
--    properties in the "VALARM" calendar component SHOULD be sent as
--    attachments to the message.
--
--       Note: Implementations should carefully consider whether they
--       accept alarm components from untrusted sources, e.g., when
--       importing calendar objects from external sources.  One
--       reasonable policy is to always ignore alarm components that the
--       calendar user has not set herself, or at least ask for
--       confirmation in such a case.
--
-- Example:  The following example is for a "VALARM" calendar component
--    that specifies an audio alarm that will sound at a precise time
--    and repeat 4 more times at 15-minute intervals:
--
--     BEGIN:VALARM
--     TRIGGER;VALUE=DATE-TIME:19970317T133000Z
--     REPEAT:4
--     DURATION:PT15M
--     ACTION:AUDIO
--     ATTACH;FMTTYPE=audio/basic:ftp://example.com/pub/
--      sounds/bell-01.aud
--     END:VALARM
--
--    The following example is for a "VALARM" calendar component that
--    specifies a display alarm that will trigger 30 minutes before the
--    scheduled start of the event or of the to-do it is associated with
--    and will repeat 2 more times at 15-minute intervals:
--
--     BEGIN:VALARM
--     TRIGGER:-PT30M
--     REPEAT:2
--     DURATION:PT15M
--     ACTION:DISPLAY
--     DESCRIPTION:Breakfast meeting with executive\n
--      team at 8:30 AM EST.
--     END:VALARM
--
--    The following example is for a "VALARM" calendar component that
--    specifies an email alarm that will trigger 2 days before the
--    scheduled due DATE-TIME of a to-do with which it is associated.
--    It does not repeat.  The email has a subject, body, and attachment
--    link.
--
--     BEGIN:VALARM
--     TRIGGER;RELATED=END:-P2D
--     ACTION:EMAIL
--     ATTENDEE:mailto:john_doe@example.com
--     SUMMARY:*** REMINDER: SEND AGENDA FOR WEEKLY STAFF MEETING ***
--     DESCRIPTION:A draft agenda needs to be sent out to the attendees
--       to the weekly managers meeting (MGR-LIST). Attached is a
--       pointer the document template for the agenda file.
--     ATTACH;FMTTYPE=application/msword:http://example.com/
--      templates/agenda.doc
--     END:VALARM
-- @
data Alarm = Alarm
  { alarmAction :: !Action,
    alarmTrigger :: !Trigger,
    alarmDescription :: !(Maybe Description),
    alarmSummary :: !(Maybe Summary),
    -- | One field for both DURATION and REPEAT, because they occur together.
    --
    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
    --                ; 'duration' and 'repeat' are both OPTIONAL,
    --                ; and MUST NOT occur more than once each;
    --                ; but if one occurs, so MUST the other.
    -- @
    alarmRepeatDuration :: !(Maybe (Repeat, Duration)),
    alarmAttendees :: !(Set BareAttendee),
    alarmAttachments :: !(Set Attachment),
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
    alarmRelatedTos :: !(Set RelatedTo),
    -- | [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Purpose:  This property defines the formal categories for a calendar
    --    component.
    -- @
    alarmConcepts :: !(Set Concept),
    -- | [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Purpose:  This property provides a reference to external information
    --    related to a component.
    -- @
    alarmLinks :: !(Set Link),
    -- | [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- Purpose:  This property value acts as a key for associated iCalendar
    --    entities.
    -- @
    alarmReferenceIdentifiers :: !(Set ReferenceIdentifier),
    -- | The properties that the alarm has no field for.
    alarmOtherProperties :: !(Map ContentLineName (NonEmpty OtherProperty))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Alarm where
  validate = validateAlarm

{-# ANN validateAlarm ("DisableMutations" :: String) #-}
validateAlarm :: Alarm -> Validation
validateAlarm alarm@Alarm {..} =
  mconcat
    [ genericValidate alarm,
      foldMap (validateDurationProperty . snd) alarmRepeatDuration,
      case alarmAction of
        -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
        --
        -- @
        --     audioprop  = *(
        --                ;
        --                ; 'action' and 'trigger' are both REQUIRED,
        --                ; but MUST NOT occur more than once.
        --                ;
        --                action / trigger /
        --                ;
        --                ; 'duration' and 'repeat' are both OPTIONAL,
        --                ; and MUST NOT occur more than once each;
        --                ; but if one occurs, so MUST the other.
        --                ;
        --                duration / repeat /
        --                ;
        --                ; The following is OPTIONAL,
        --                ; but MUST NOT occur more than once.
        --                ;
        --                attach /
        --                ;
        --                ; The following is OPTIONAL,
        --                ; and MAY occur more than once.
        --                ;
        --                x-prop / iana-prop
        --                ;
        --                )
        -- @
        ActionAudio -> declare "Has at most one attachment" $ S.size alarmAttachments <= 1
        -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
        --
        -- @
        --     dispprop   = *(
        --                ;
        --                ; The following are REQUIRED,
        --                ; but MUST NOT occur more than once.
        --                ;
        --                action / description / trigger /
        --                ;
        --                ; 'duration' and 'repeat' are both OPTIONAL,
        --                ; and MUST NOT occur more than once each;
        --                ; but if one occurs, so MUST the other.
        --                ;
        --                duration / repeat /
        --                ;
        --                ; The following is OPTIONAL,
        --                ; and MAY occur more than once.
        --                ;
        --                x-prop / iana-prop
        --                ;
        --                )
        -- @
        ActionDisplay ->
          mconcat
            [ declare "Has a description" $ isJust alarmDescription
            ]
        -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
        --
        -- @
        --     emailprop  = *(
        --                ;
        --                ; The following are all REQUIRED,
        --                ; but MUST NOT occur more than once.
        --                ;
        --                action / description / trigger / summary /
        --
        --                ;
        --                ; The following is REQUIRED,
        --                ; and MAY occur more than once.
        --                ;
        --                attendee /
        --                ;
        --                ; 'duration' and 'repeat' are both OPTIONAL,
        --                ; and MUST NOT occur more than once each;
        --                ; but if one occurs, so MUST the other.
        --                ;
        --                duration / repeat /
        --                ;
        --                ; The following are OPTIONAL,
        --                ; and MAY occur more than once.
        --                ;
        --                attach / x-prop / iana-prop
        --                ;
        --                )
        -- @
        ActionEmail ->
          mconcat
            [ declare "Has a description" $ isJust alarmDescription,
              declare "Has a summary" $ isJust alarmSummary,
              declare "Has attendees" $ not $ S.null alarmAttendees,
              -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
              --
              -- @
              -- one or more "ATTENDEE" properties, which
              -- contain the email address of attendees to receive the message.
              -- @
              declare "Every attendee has an email address" $ all (calAddressHasEmailAddress . bareAttendeeCalAddress) alarmAttendees
            ]
        ActionOther _ -> mempty,
      validateOtherProperties alarmOtherProperties
    ]

instance NFData Alarm

instance IsComponent Alarm where
  componentName Proxy = ComponentName "VALARM"
  componentP = vAlarmP
  componentB = vAlarmB

-- [check:tag AlarmPropertyNames]
-- Name every property that the alarm has a field for,
-- so that it does not parse into the other properties as well.
alarmPropertyNames :: Set ContentLineName
alarmPropertyNames =
  S.fromList
    [ propertyName (Proxy @Action),
      propertyName (Proxy @Trigger),
      propertyName (Proxy @Description),
      propertyName (Proxy @Summary),
      propertyName (Proxy @Repeat),
      propertyName (Proxy @Duration),
      propertyName (Proxy @BareAttendee),
      propertyName (Proxy @Attachment),
      propertyName (Proxy @RelatedTo),
      propertyName (Proxy @Concept),
      propertyName (Proxy @Link),
      propertyName (Proxy @ReferenceIdentifier)
    ]

-- [check:ref AlarmPropertyNames]
--
-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
-- alarmc     = "BEGIN" ":" "VALARM" CRLF
--              (audioprop / dispprop / emailprop)
--              "END" ":" "VALARM" CRLF
--
-- audioprop  = *(
-- [...]
-- dispprop   = *(
-- [...]
-- emailprop  = *(
-- [...]
-- @
vAlarmP :: Component -> CP Alarm
vAlarmP Component {..} = do
  alarmAction <- requiredPropertyP componentProperties

  alarmTrigger <- requiredPropertyP componentProperties

  alarmDescription <- case alarmAction of
    ActionDisplay -> Just <$> requiredPropertyP componentProperties
    ActionEmail -> Just <$> requiredPropertyP componentProperties
    ActionAudio -> optionalPropertyP componentProperties
    ActionOther _ -> optionalPropertyP componentProperties

  alarmSummary <- case alarmAction of
    ActionEmail -> Just <$> requiredPropertyP componentProperties
    ActionAudio -> optionalPropertyP componentProperties
    ActionDisplay -> optionalPropertyP componentProperties
    ActionOther _ -> optionalPropertyP componentProperties

  -- REPEAT and DURATION
  mRepeat <- optionalPropertyP componentProperties
  mDuration <- optionalPropertyP componentProperties
  alarmRepeatDuration <- infallible $ omitIncompleteRepeat mRepeat mDuration

  -- ATTENDEE
  alarmAttendees <- case alarmAction of
    ActionEmail -> listOfPropertiesP componentProperties >>= infallible . attendeesWithEmailAddress
    ActionAudio -> setOfPropertiesP componentProperties
    ActionDisplay -> setOfPropertiesP componentProperties
    ActionOther _ -> setOfPropertiesP componentProperties
  when (alarmAction == ActionEmail && S.null alarmAttendees) $ unfixableError $ CalendarParseErrorAlarm AlarmParseErrorMissingAttendees

  -- ATTACH
  alarmAttachments <- case alarmAction of
    -- Exact copies count too, so look for them before they collapse in a set.
    ActionAudio -> listOfPropertiesP componentProperties >>= infallible . firstAudioAttachment
    ActionDisplay -> setOfPropertiesP componentProperties
    ActionEmail -> setOfPropertiesP componentProperties
    ActionOther _ -> setOfPropertiesP componentProperties

  alarmRelatedTos <- setOfPropertiesP componentProperties
  alarmConcepts <- setOfPropertiesP componentProperties
  alarmLinks <- setOfPropertiesP componentProperties
  alarmReferenceIdentifiers <- setOfPropertiesP componentProperties
  alarmOtherProperties <- otherPropertiesP alarmPropertyNames componentProperties
  pure Alarm {..}

-- | The alarms among the components inside an event or a to-do
--
-- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
--
-- @
-- eventc     = "BEGIN" ":" "VEVENT" CRLF
--              eventprop *alarmc
--              "END" ":" "VEVENT" CRLF
-- @
--
-- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
--
-- @
-- todoc      = "BEGIN" ":" "VTODO" CRLF
--              todoprop *alarmc
--              "END" ":" "VTODO" CRLF
-- @
alarmsP :: Map ComponentName (NonEmpty Component) -> CP [Alarm]
alarmsP subcomponents = do
  let components :: [Component]
      components = maybe [] NE.toList $ M.lookup (componentName (Proxy :: Proxy Alarm)) subcomponents
  catMaybes <$> traverse parsableAlarmP components

-- | Parse an alarm, or leave it out if it has a mistake that cannot be fixed.
--
-- An unfixable error would refuse the whole calendar instead.
--
-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
-- alarmc     = "BEGIN" ":" "VALARM" CRLF
--              (audioprop / dispprop / emailprop)
--              "END" ":" "VALARM" CRLF
-- @
parsableAlarmP :: Component -> CP (Maybe Alarm)
parsableAlarmP component =
  let alarm :: CP Alarm
      alarm = componentP component
   in case runConformLenient alarm of
        Left err -> infallible $ omitUnparsableAlarm component err
        -- This parses the alarm again, because the lenient run above would fix
        -- mistakes that the caller may want to refuse.
        Right _ -> Just <$> alarm

-- | Leave out an alarm that did not parse.
--
-- What was reported while parsing it does not matter any more, so the report
-- has the whole alarm instead.
--
-- The RFC does not say what to do with such an alarm, but it does say to ignore
-- only the alarm in a similar case.
--
-- [section 3.8.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.1)
--
-- @
-- Applications MUST ignore alarms with x-name
-- and iana-token values they don't recognize.
-- @
omitUnparsableAlarm :: Component -> CalendarParseError -> Conform Void CalendarParseFixableError Void (Maybe Alarm)
omitUnparsableAlarm component err = do
  emitFixableError $ CalendarParseFixableErrorUnparsableAlarmOmitted component err
  pure Nothing

-- | Leave out a REPEAT without a DURATION, or the other way around.
--
-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
-- ; 'duration' and 'repeat' are both OPTIONAL,
-- ; and MUST NOT occur more than once each;
-- ; but if one occurs, so MUST the other.
-- @
omitIncompleteRepeat ::
  Maybe Repeat ->
  Maybe Duration ->
  Conform Void CalendarParseFixableError Void (Maybe (Repeat, Duration))
omitIncompleteRepeat mRepeat mDuration = case (mRepeat, mDuration) of
  (Just r, Just d) -> pure $ Just (r, d)
  (Nothing, Nothing) -> pure Nothing
  (Just r, Nothing) -> do
    emitFixableError $ CalendarParseFixableErrorAlarmRepeatWithoutDurationOmitted r
    pure Nothing
  (Nothing, Just d) -> do
    emitFixableError $ CalendarParseFixableErrorAlarmDurationWithoutRepeatOmitted d
    pure Nothing

-- | Leave out every attendee of an email alarm without an email address.
--
-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
-- When the action is "EMAIL", the alarm MUST include a "DESCRIPTION"
-- property, which contains the text to be used as the message body,
-- a "SUMMARY" property, which contains the text to be used as the
-- message subject, and one or more "ATTENDEE" properties, which
-- contain the email address of attendees to receive the message.
-- @
--
-- [section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
--
-- @
-- When used to address an Internet
-- email transport address for a calendar user, the value MUST be a
-- mailto URI, as defined by [RFC2368].
-- @
attendeesWithEmailAddress :: [BareAttendee] -> Conform Void CalendarParseFixableError Void (Set BareAttendee)
attendeesWithEmailAddress attendees = do
  let (kept, omitted) = partition (calAddressHasEmailAddress . bareAttendeeCalAddress) attendees
  forM_ omitted $ emitFixableError . CalendarParseFixableErrorEmailAlarmAttendeeOmitted
  pure $ S.fromList kept

-- | Leave out every attachment of an audio alarm except for the first.
--
-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
-- When the action is "AUDIO", the alarm can also include one and
-- only one "ATTACH" property,
-- @
firstAudioAttachment :: [Attachment] -> Conform Void CalendarParseFixableError Void (Set Attachment)
firstAudioAttachment = \case
  [] -> pure S.empty
  attachment : omittedAttachments -> do
    forM_ omittedAttachments $ emitFixableError . CalendarParseFixableErrorAudioAlarmAttachmentOmitted
    pure $ S.singleton attachment

-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
-- alarmc     = "BEGIN" ":" "VALARM" CRLF
--              (audioprop / dispprop / emailprop)
--              "END" ":" "VALARM" CRLF
--
-- audioprop  = *(
-- [...]
-- dispprop   = *(
-- [...]
-- emailprop  = *(
-- [...]
-- @
vAlarmB :: Alarm -> Component
vAlarmB Alarm {..} =
  Component
    { componentProperties =
        M.unionsWith
          (<>)
          [ requiredPropertyB alarmAction,
            requiredPropertyB alarmTrigger,
            optionalPropertyB alarmDescription,
            optionalPropertyB alarmSummary,
            case alarmRepeatDuration of
              Nothing -> M.empty
              Just (r, d) ->
                M.unionsWith
                  (<>)
                  [ requiredPropertyB r,
                    requiredPropertyB d
                  ],
            setOfPropertiesB alarmAttendees,
            setOfPropertiesB alarmAttachments,
            setOfPropertiesB alarmRelatedTos,
            setOfPropertiesB alarmConcepts,
            setOfPropertiesB alarmLinks,
            setOfPropertiesB alarmReferenceIdentifiers,
            otherPropertiesB alarmOtherProperties
          ],
      componentSubcomponents = M.empty
    }

-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
--     audioprop  = *(
--                ;
--                ; 'action' and 'trigger' are both REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                action / trigger /
--                ;
--                ; 'duration' and 'repeat' are both OPTIONAL,
--                ; and MUST NOT occur more than once each;
--                ; but if one occurs, so MUST the other.
--                ;
--                duration / repeat /
--                ;
--                ; The following is OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                attach /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                x-prop / iana-prop
--                ;
--                )
-- @
makeAudioAlarm :: Trigger -> Alarm
makeAudioAlarm alarmTrigger =
  Alarm
    { alarmTrigger = alarmTrigger,
      alarmAction = ActionAudio,
      alarmDescription = Nothing,
      alarmSummary = Nothing,
      alarmRepeatDuration = Nothing,
      alarmAttendees = S.empty,
      alarmAttachments = S.empty,
      alarmRelatedTos = S.empty,
      alarmConcepts = S.empty,
      alarmLinks = S.empty,
      alarmReferenceIdentifiers = S.empty,
      alarmOtherProperties = M.empty
    }

-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
--     dispprop   = *(
--                ;
--                ; The following are REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                action / description / trigger /
--                ;
--                ; 'duration' and 'repeat' are both OPTIONAL,
--                ; and MUST NOT occur more than once each;
--                ; but if one occurs, so MUST the other.
--                ;
--                duration / repeat /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                x-prop / iana-prop
--                ;
--                )
-- @
makeDisplayAlarm :: Description -> Trigger -> Alarm
makeDisplayAlarm description alarmTrigger =
  Alarm
    { alarmTrigger = alarmTrigger,
      alarmAction = ActionDisplay,
      alarmDescription = Just description,
      alarmSummary = Nothing,
      alarmRepeatDuration = Nothing,
      alarmAttendees = S.empty,
      alarmAttachments = S.empty,
      alarmRelatedTos = S.empty,
      alarmConcepts = S.empty,
      alarmLinks = S.empty,
      alarmReferenceIdentifiers = S.empty,
      alarmOtherProperties = M.empty
    }

-- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
--     emailprop  = *(
--                ;
--                ; The following are all REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                action / description / trigger / summary /
--
--                ;
--                ; The following is REQUIRED,
--                ; and MAY occur more than once.
--                ;
--                attendee /
--                ;
--                ; 'duration' and 'repeat' are both OPTIONAL,
--                ; and MUST NOT occur more than once each;
--                ; but if one occurs, so MUST the other.
--                ;
--                duration / repeat /
--                ;
--                ; The following are OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                attach / x-prop / iana-prop
--                ;
--                )
-- @
--
-- The attendee must have an email address, otherwise the alarm is not valid.
makeEmailAlarm :: Description -> Trigger -> Summary -> BareAttendee -> Alarm
makeEmailAlarm description alarmTrigger summary attendee =
  Alarm
    { alarmTrigger = alarmTrigger,
      alarmAction = ActionEmail,
      alarmDescription = Just description,
      alarmSummary = Just summary,
      alarmRepeatDuration = Nothing,
      alarmAttendees = S.singleton attendee,
      alarmAttachments = S.empty,
      alarmRelatedTos = S.empty,
      alarmConcepts = S.empty,
      alarmLinks = S.empty,
      alarmReferenceIdentifiers = S.empty,
      alarmOtherProperties = M.empty
    }

-- | The time zones that an alarm refers to
alarmTimeZoneIdentifierParams :: Alarm -> Set TimeZoneIdentifierParam
alarmTimeZoneIdentifierParams alarm =
  -- The undefined trick makes a new field a compile error here, so that
  -- a new date-time field gets looked at too.
  let Alarm _ _ _ _ _ _ _ _ _ _ _ _ = undefined
   in otherPropertiesTimeZoneIdentifierParams (alarmOtherProperties alarm)

-- | What the alarms of an event or a to-do can be relative to, given its start
-- and its end or duration
--
-- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
--
-- @
-- If the trigger is set relative to START, then the "DTSTART"
-- property MUST be present in the associated "VEVENT" or "VTODO"
-- calendar component.  If an alarm is specified for an event with
-- the trigger set relative to the END, then the "DTEND" property or
-- the "DTSTART" and "DURATION " properties MUST be present in the
-- associated "VEVENT" calendar component.  If the alarm is specified
-- for a to-do with a trigger set relative to the END, then either
-- the "DUE" property or the "DTSTART" and "DURATION " properties
-- MUST be present in the associated "VTODO" calendar component.
-- @
--
-- RFC 10051 lets a to-do have a DURATION without a DTSTART, but it does not
-- change this, so such a to-do has no end that an alarm can be relative to.
--
-- [RFC 10051 section 11.1](https://datatracker.ietf.org/doc/html/rfc10051#section-11.1)
--
-- @
-- Note: This allows a "VTODO" calendar component to only have a
-- "DURATION" property.
-- @
alarmAnchors :: Maybe DateTimeStart -> Maybe (Either end Duration) -> Set AlarmTriggerRelationship
alarmAnchors mStart mEndOrDuration =
  let hasEnd :: Bool
      hasEnd = case mEndOrDuration of
        Nothing -> False
        Just (Left _) -> True
        Just (Right _) -> isJust mStart
   in S.fromList $
        concat
          [ [AlarmTriggerRelationshipStart | isJust mStart],
            [AlarmTriggerRelationshipEnd | hasEnd]
          ]

-- | Leave out an alarm with this trigger, because its component does not have
-- what the trigger is relative to.
omitAlarmWithoutAnchor :: Trigger -> Conform Void CalendarParseFixableError Void (Maybe Alarm)
omitAlarmWithoutAnchor trigger = do
  emitFixableError $ CalendarParseFixableErrorAlarmWithoutAnchorOmitted trigger
  pure Nothing

{-# ANN validateAlarmAnchors ("DisableMutations" :: String) #-}
validateAlarmAnchors :: Set AlarmTriggerRelationship -> [Alarm] -> Validation
validateAlarmAnchors anchors alarms =
  decorateList alarms $ \alarm ->
    declare "The component has what the trigger is relative to" $
      case alarmTrigger alarm of
        TriggerDuration relationship _ -> S.member relationship anchors
        TriggerDateTime _ -> True
