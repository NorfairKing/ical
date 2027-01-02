{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-unused-pattern-binds #-}

-- | A calendar with a value in every field that ical has.
--
-- The undefined pattern in each generator makes a new field of the type a
-- compile error there, and the case expression does that for a new constructor.
-- The values are never ones that rendering leaves out, such as defaults.
-- A parameter that can occur more than once always does.
-- They also follow some of the rules of the specifications that ical does not
-- check yet.
module ICal.EveryProperty.Gen where

import Data.GenValidity hiding (Location)
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Containers ()
import Data.GenValidity.Text ()
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (DayOfWeek (..))
import ICal
import ICal.ContentLine.Gen (genNameChar, genNonEmptyTextBy)
import ICal.Parameter.Gen ()
import ICal.Property.Gen ()
import ICal.PropertyType.Duration.Gen (genPositiveDuration)
import ICal.PropertyType.Gen ()
import ICal.WholeTime.Gen (genDay)
import Test.QuickCheck

-- | The names of the parameters that the specifications give each property.
--
-- A calendar made of our types cannot show a parameter that they have no field
-- for.
-- That is how RESOURCES lost its ALTREP without any test noticing.
-- So this comes from the grammars and the prose of the specifications, which are
-- quoted at the type of each property, and never from what ical renders.
specifiedParameters :: Map ContentLineName (Set ParamName)
specifiedParameters =
  M.map S.fromList $
    M.fromList
      [ ("ACTION", []),
        ("ATTACH", ["ENCODING", "FMTTYPE", "VALUE"]),
        ("ATTENDEE", ["CN", "CUTYPE", "DELEGATED-FROM", "DELEGATED-TO", "DIR", "EMAIL", "LANGUAGE", "MEMBER", "PARTSTAT", "ROLE", "RSVP", "SENT-BY"]),
        ("BEGIN", []),
        ("CALSCALE", []),
        ("CATEGORIES", ["LANGUAGE"]),
        ("CLASS", []),
        ("COLOR", []),
        ("COMMENT", ["ALTREP", "LANGUAGE"]),
        ("COMPLETED", []),
        -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
        --
        -- @
        -- To avoid this problem, this specification recommends that all
        -- properties not defined in [RFC5545] always include a "VALUE"
        -- parameter if the type is other than "TEXT".
        -- @
        ("CONCEPT", ["VALUE"]),
        ("CONFERENCE", ["FEATURE", "LABEL", "LANGUAGE", "VALUE"]),
        ("CONTACT", ["ALTREP", "LANGUAGE"]),
        ("CREATED", []),
        ("DESCRIPTION", ["ALTREP", "LANGUAGE"]),
        ("DTEND", ["TZID", "VALUE"]),
        ("DTSTAMP", []),
        ("DTSTART", ["TZID", "VALUE"]),
        ("DUE", ["TZID", "VALUE"]),
        ("DURATION", []),
        ("END", []),
        ("EXDATE", ["TZID", "VALUE"]),
        ("FREEBUSY", ["FBTYPE"]),
        ("GEO", []),
        ("IMAGE", ["ALTREP", "DISPLAY", "ENCODING", "FMTTYPE", "VALUE"]),
        ("LAST-MODIFIED", []),
        ("LINK", ["FMTTYPE", "LABEL", "LANGUAGE", "LINKREL", "VALUE"]),
        ("LOCATION", ["ALTREP", "LANGUAGE"]),
        ("METHOD", []),
        ("NAME", ["ALTREP", "LANGUAGE"]),
        ("ORGANIZER", ["CN", "DIR", "EMAIL", "LANGUAGE", "SENT-BY"]),
        ("PERCENT-COMPLETE", []),
        ("PRIORITY", []),
        ("PRODID", []),
        ("RDATE", ["TZID", "VALUE"]),
        ("RECURRENCE-ID", ["RANGE", "TZID", "VALUE"]),
        ("REFID", []),
        ("REFRESH-INTERVAL", ["VALUE"]),
        ("RELATED-TO", ["GAP", "RELTYPE", "VALUE"]),
        ("REPEAT", []),
        ("REQUEST-STATUS", ["LANGUAGE"]),
        ("RESOURCES", ["ALTREP", "LANGUAGE"]),
        ("RRULE", []),
        ("SEQUENCE", []),
        -- The grammar does not name this VALUE, but the property has no default
        -- value type, and its example has one.
        --
        -- [RFC 7986 section 5.8](https://datatracker.ietf.org/doc/html/rfc7986#section-5.8)
        --
        -- @
        -- Value Type:  URI -- no default
        -- [...]
        -- sourceparam = *(";" other-param)
        -- [...]
        -- SOURCE;VALUE=URI:https://example.com/holidays.ics
        -- @
        ("SOURCE", ["VALUE"]),
        ("STATUS", []),
        ("SUMMARY", ["ALTREP", "LANGUAGE"]),
        ("TRANSP", []),
        -- There is no TZID here, because only the prose allows one, and the
        -- grammar does not.
        -- Issue: https://github.com/NorfairKing/ical/issues/235
        --
        -- [RFC 5545 section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
        --
        -- @
        -- Property Parameters:  IANA, non-standard, value data type, time zone
        --    identifier, or trigger relationship property parameters can be
        --    specified on this property.
        -- [...]
        -- trigrel    = *(
        -- [...]
        --            (";" "VALUE" "=" "DURATION") /
        --            (";" trigrelparam) /
        -- [...]
        -- trigabs    = *(
        -- [...]
        --            (";" "VALUE" "=" "DATE-TIME") /
        -- [...]
        -- @
        ("TRIGGER", ["RELATED", "VALUE"]),
        ("TZID", []),
        ("TZNAME", ["LANGUAGE"]),
        ("TZOFFSETFROM", []),
        ("TZOFFSETTO", []),
        ("TZURL", []),
        ("UID", []),
        ("URL", []),
        ("VERSION", []),
        -- No specification has this one, but ical has a type for it.
        ("X-WR-TIMEZONE", [])
      ]

-- | A property that no specification has, for the components to keep.
genFullOtherProperties :: Gen (Map ContentLineName (NonEmpty OtherProperty))
genFullOtherProperties = do
  let OtherProperty _ _ = undefined
  text <- genValid `suchThat` (isValid . OtherPropertyValueText)
  values <- genRepeated
  pure $ M.singleton "X-OTHER" (OtherProperty (OtherPropertyValueText text) (M.singleton "X-PARAMETER" values) :| [])

-- | A calendar with every component, which share its size
genFullCalendar :: Gen Calendar
genFullCalendar = do
  let Calendar _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  -- These have a single field, so every value of them is full.
  -- One that gets another field needs a generator like those of the other types.
  let CalendarTimeZoneIdentifier _ = undefined
  let Color _ = undefined
  let Concept _ = undefined
  let Created _ = undefined
  let DateTimeCompleted _ = undefined
  let DateTimeStamp _ = undefined
  let LastModified _ = undefined
  let Method _ = undefined
  let PercentComplete _ = undefined
  let Priority _ = undefined
  let ProductIdentifier _ = undefined
  let ReferenceIdentifier _ = undefined
  let RefreshInterval _ = undefined
  let Repeat _ = undefined
  let SequenceNumber _ = undefined
  let Source _ = undefined
  let TimeZoneIdentifier _ = undefined
  let TimeZoneOffsetFrom _ = undefined
  let TimeZoneOffsetTo _ = undefined
  let TimeZoneURL _ = undefined
  let UID _ = undefined
  let URL _ = undefined
  (propertiesSize, componentsSize) <- sized genSplit
  timeZoneIdentifier <- resize propertiesSize genValid
  let tzid = tzidParam timeZoneIdentifier
  startsAndEnds <- resize propertiesSize $ genStartsAndEnds tzid
  (eventsSize, todosSize, journalsSize, freeBusySize, timeZoneSize) <- genSplit5 componentsSize
  calendarEvents <- resize eventsSize $ genFullEvents tzid startsAndEnds
  calendarTodos <- resize todosSize $ genFullTodos tzid startsAndEnds
  calendarJournals <- resize journalsSize $ genFullJournals tzid startsAndEnds
  calendarFreeBusys <- pure <$> resize freeBusySize genFullFreeBusy
  calendarTimeZones <- pure <$> resize timeZoneSize (genFullTimeZone timeZoneIdentifier)
  resize propertiesSize $ do
    calendarProductIdentifier <- genValid
    calendarVersion <- genFullVersion
    calendarCalendarScale <- genValid
    calendarMethod <- Just <$> genValid
    calendarTimeZoneIdentifier <- Just <$> genValid
    calendarUID <- Just <$> genUID
    calendarLastModified <- Just <$> genValid
    calendarURL <- Just <$> genValid
    calendarRefreshInterval <- Just <$> genValid
    calendarSource <- Just <$> genValid
    calendarColor <- Just <$> genValid
    calendarNames <- pure <$> genFullName
    calendarDescriptions <- pure <$> genFullDescription
    calendarCategories <- S.singleton <$> genFullCategories
    calendarImages <- genFullImages
    calendarOtherProperties <- genFullOtherProperties
    pure Calendar {..}

-- | A start, with a later end and a duration that fits it
data StartAndEnd = StartAndEnd
  { startAndEndStart :: !DateTimeStart,
    startAndEndEnd :: !(Either Date DateTime),
    startAndEndDuration :: !Duration
  }

-- | One for each form that a start can have
--
-- Match on the constructor without naming the fields, so that another form is a
-- compile error wherever there has to be a component for it.
data StartsAndEnds = StartsAndEnds
  { startsAndEndsDate :: !StartAndEnd,
    startsAndEndsFloating :: !StartAndEnd,
    startsAndEndsUTC :: !StartAndEnd,
    startsAndEndsZoned :: !StartAndEnd
  }

-- | A start with a later end and a duration, in each form that a start can have
--
-- [RFC 5545 section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
--
-- @
-- When the "DURATION" property relates to a
-- "DTSTART" property that is specified as a DATE value, then the
-- "DURATION" property MUST be specified as a "dur-day" or "dur-week"
-- value.
-- @
genStartsAndEnds :: TimeZoneIdentifierParam -> Gen StartsAndEnds
genStartsAndEnds tzid = do
  let _ = \case
        DateTimeStartDate _ -> ()
        DateTimeStartDateTime (DateTimeFloating _) -> ()
        DateTimeStartDateTime (DateTimeUTC _) -> ()
        DateTimeStartDateTime (DateTimeZoned _ _) -> ()
  (startDate, endDate) <- genValid `suchThat` uncurry (<)
  (startLocal, endLocal) <- ((,) <$> genLocalTime <*> genLocalTime) `suchThat` uncurry (<)
  (startUTC, endUTC) <- genValid `suchThat` uncurry (<)
  weeks <- DurationWeek . DurWeek SignPositive <$> choose (1, 100)
  duration <- genPositiveDuration
  let startsAndEndsDate =
        StartAndEnd
          { startAndEndStart = DateTimeStartDate startDate,
            startAndEndEnd = Left endDate,
            startAndEndDuration = weeks
          }
  let startsAndEndsFloating =
        StartAndEnd
          { startAndEndStart = DateTimeStartDateTime (DateTimeFloating startLocal),
            startAndEndEnd = Right (DateTimeFloating endLocal),
            startAndEndDuration = duration
          }
  let startsAndEndsUTC =
        StartAndEnd
          { startAndEndStart = DateTimeStartDateTime (DateTimeUTC startUTC),
            startAndEndEnd = Right (DateTimeUTC endUTC),
            startAndEndDuration = duration
          }
  let startsAndEndsZoned =
        StartAndEnd
          { startAndEndStart = DateTimeStartDateTime (DateTimeZoned tzid startLocal),
            startAndEndEnd = Right (DateTimeZoned tzid endLocal),
            startAndEndDuration = duration
          }
  pure StartsAndEnds {..}

-- | A local time without a leap second, because a time zone decides which ones
-- there are.
--
-- [RFC 5545 section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- The seconds value of
-- 60 MUST only be used to account for positive "leap" seconds.
-- @
genLocalTime :: Gen WholeLocalTime
genLocalTime = WholeLocalTime <$> genDay <*> (WholeTimeOfDay <$> choose (0, 23) <*> choose (0, 59) <*> choose (0, 59))

-- | A random token of 32 hexadecimal digits
--
-- [RFC 7986 section 5.3](https://datatracker.ietf.org/doc/html/rfc7986#section-5.3)
--
-- @
-- It is RECOMMENDED that calendar user
-- agents now generate "UID" values that are hex-encoded random
-- Universally Unique Identifier (UUID) values as defined in
-- Sections 4.4 and 4.5 of [RFC4122].
-- [...]
-- Additionally, if calendar user agents choose to use other forms of
-- opaque identifiers for the "UID" value, they MUST have a length less
-- than 255 octets and MUST conform to the "iana-token" ABNF syntax
-- defined in Section 3.1 of [RFC5545].
-- @
genUID :: Gen UID
genUID = UID . T.pack <$> vectorOf 32 (elements "0123456789abcdef")

-- | The values of a parameter that occurs more than once
genRepeated :: (GenValid a) => Gen (NonEmpty a)
genRepeated = (:|) <$> genValid <*> (NE.toList <$> genValid)

genToken :: Gen Text
genToken = genNonEmptyTextBy genNameChar

-- | Two events for each form of start
genFullEvents :: TimeZoneIdentifierParam -> StartsAndEnds -> Gen [Event]
genFullEvents tzid (StartsAndEnds date floating utc zoned) = do
  (dateSize, floatingSize, utcSize, zonedSize) <- sized genSplit4
  concat
    <$> sequence
      [ resize dateSize $ genFullEventsAt tzid date,
        resize floatingSize $ genFullEventsAt tzid floating,
        resize utcSize $ genFullEventsAt tzid utc,
        resize zonedSize $ genFullEventsAt tzid zoned
      ]

-- | An event with the DTEND and one with the DURATION, because those cannot be
-- together
genFullEventsAt :: TimeZoneIdentifierParam -> StartAndEnd -> Gen [Event]
genFullEventsAt tzid StartAndEnd {..} = do
  (endSize, durationSize) <- sized genSplit
  sequence
    [ resize endSize $ genFullEvent tzid startAndEndStart (Left startAndEndEnd),
      resize durationSize $ genFullEvent tzid startAndEndStart (Right startAndEndDuration)
    ]

genFullEvent :: TimeZoneIdentifierParam -> DateTimeStart -> Either (Either Date DateTime) Duration -> Gen Event
genFullEvent tzid start endOrDuration = do
  let Event _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  let _ = \case
        DateTimeEndDate _ -> ()
        DateTimeEndDateTime _ -> ()
  (propertiesSize, alarmsSize) <- sized genSplit
  eventAlarms <- resize alarmsSize genFullAlarms
  resize propertiesSize $ do
    eventDateTimeStamp <- genValid
    eventUID <- genUID
    let eventDateTimeStart = Just start
    eventClassification <- genFullClassification
    eventCreated <- Just <$> genValid
    eventDescription <- Just <$> genFullDescription
    eventGeographicPosition <- Just <$> genFullGeographicPosition
    eventLastModified <- Just <$> genValid
    eventLocation <- Just <$> genFullLocation
    eventOrganizer <- Just <$> genFullOrganizer
    eventPriority <- genValid `suchThat` (/= defaultPriority)
    eventSequenceNumber <- genValid `suchThat` (/= defaultSequenceNumber)
    eventStatus <- Just <$> genValid
    eventSummary <- Just <$> genFullSummary
    eventTransparency <- genValid `suchThat` (/= defaultTransparency)
    eventURL <- Just <$> genValid
    let eventRecurrenceIdentifier = Just $ fullRecurrenceIdentifier start
    eventRecurrenceRules <- S.singleton <$> (genFullUntilFor start >>= genFullRecurrenceRule start)
    let eventDateTimeEndDuration = Just $ either (Left . dateTimeEndFromEither) Right endOrDuration
    eventAttachments <- genFullAttachments
    eventAttendees <- S.singleton <$> genFullEventAttendee
    eventCategories <- S.singleton <$> genFullCategories
    eventComments <- S.singleton <$> genFullComment
    eventContacts <- S.singleton <$> genFullContact
    eventExceptionDateTimes <- genFullExceptionDateTimes tzid
    eventRequestStatuses <- S.singleton <$> genFullRequestStatus
    eventRelatedTos <- genFullRelatedTos
    eventResources <- S.singleton <$> genFullResources
    eventRecurrenceDateTimes <- genFullRecurrenceDateTimes tzid
    eventColor <- Just <$> genValid
    eventConferences <- pure <$> genFullConference
    eventImages <- genFullImages
    eventConcepts <- S.singleton <$> genValid
    eventLinks <- genFullLinks
    eventReferenceIdentifiers <- S.singleton <$> genValid
    eventOtherProperties <- genFullOtherProperties
    pure Event {..}

-- | Two to-dos for each form of start
genFullTodos :: TimeZoneIdentifierParam -> StartsAndEnds -> Gen [Todo]
genFullTodos tzid (StartsAndEnds date floating utc zoned) = do
  (dateSize, floatingSize, utcSize, zonedSize) <- sized genSplit4
  concat
    <$> sequence
      [ resize dateSize $ genFullTodosAt tzid date,
        resize floatingSize $ genFullTodosAt tzid floating,
        resize utcSize $ genFullTodosAt tzid utc,
        resize zonedSize $ genFullTodosAt tzid zoned
      ]

-- | A to-do with the DUE and one with the DURATION, because those cannot be
-- together
genFullTodosAt :: TimeZoneIdentifierParam -> StartAndEnd -> Gen [Todo]
genFullTodosAt tzid StartAndEnd {..} = do
  (endSize, durationSize) <- sized genSplit
  sequence
    [ resize endSize $ genFullTodo tzid startAndEndStart (Left startAndEndEnd),
      resize durationSize $ genFullTodo tzid startAndEndStart (Right startAndEndDuration)
    ]

genFullTodo :: TimeZoneIdentifierParam -> DateTimeStart -> Either (Either Date DateTime) Duration -> Gen Todo
genFullTodo tzid start dueOrDuration = do
  let Todo _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  let _ = \case
        DateTimeDueDate _ -> ()
        DateTimeDueDateTime _ -> ()
  (propertiesSize, alarmsSize) <- sized genSplit
  todoAlarms <- resize alarmsSize genFullAlarms
  resize propertiesSize $ do
    todoDateTimeStamp <- genValid
    todoUID <- genUID
    todoClassification <- genFullClassification
    todoCompleted <- Just <$> genValid
    todoCreated <- Just <$> genValid
    todoDescription <- Just <$> genFullDescription
    let todoDateTimeStart = Just start
    todoGeographicPosition <- Just <$> genFullGeographicPosition
    todoLastModified <- Just <$> genValid
    todoLocation <- Just <$> genFullLocation
    todoOrganizer <- Just <$> genFullOrganizer
    todoPercentComplete <- Just <$> genValid
    todoPriority <- genValid `suchThat` (/= defaultPriority)
    let todoRecurrenceIdentifier = Just $ fullRecurrenceIdentifier start
    todoSequenceNumber <- genValid `suchThat` (/= defaultSequenceNumber)
    todoStatus <- Just <$> genValid
    todoSummary <- Just <$> genFullSummary
    todoURL <- Just <$> genValid
    todoRecurrenceRules <- S.singleton <$> (genFullUntilFor start >>= genFullRecurrenceRule start)
    let todoDateTimeDueDuration = Just $ either (Left . dateTimeDueFromEither) Right dueOrDuration
    todoAttachments <- genFullAttachments
    todoAttendees <- S.singleton <$> genFullTodoAttendee
    todoCategories <- S.singleton <$> genFullCategories
    todoComments <- S.singleton <$> genFullComment
    todoContacts <- S.singleton <$> genFullContact
    todoExceptionDateTimes <- genFullExceptionDateTimes tzid
    todoRequestStatusses <- S.singleton <$> genFullRequestStatus
    todoRelatedTos <- genFullRelatedTos
    todoResources <- S.singleton <$> genFullResources
    todoRecurrenceDateTimes <- genFullRecurrenceDateTimes tzid
    todoColor <- Just <$> genValid
    todoConferences <- pure <$> genFullConference
    todoImages <- genFullImages
    todoConcepts <- S.singleton <$> genValid
    todoLinks <- genFullLinks
    todoReferenceIdentifiers <- S.singleton <$> genValid
    todoOtherProperties <- genFullOtherProperties
    pure Todo {..}

-- | A journal for each form of start
genFullJournals :: TimeZoneIdentifierParam -> StartsAndEnds -> Gen [Journal]
genFullJournals tzid (StartsAndEnds date floating utc zoned) = do
  (dateSize, floatingSize, utcSize, zonedSize) <- sized genSplit4
  sequence
    [ resize dateSize $ genFullJournal tzid (startAndEndStart date),
      resize floatingSize $ genFullJournal tzid (startAndEndStart floating),
      resize utcSize $ genFullJournal tzid (startAndEndStart utc),
      resize zonedSize $ genFullJournal tzid (startAndEndStart zoned)
    ]

genFullJournal :: TimeZoneIdentifierParam -> DateTimeStart -> Gen Journal
genFullJournal tzid start = do
  let Journal _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  journalDateTimeStamp <- genValid
  journalUID <- genUID
  journalClassification <- genFullClassification
  journalCreated <- Just <$> genValid
  let journalDateTimeStart = Just start
  journalLastModified <- Just <$> genValid
  journalOrganizer <- Just <$> genFullOrganizer
  let journalRecurrenceIdentifier = Just $ fullRecurrenceIdentifier start
  journalSequenceNumber <- genValid `suchThat` (/= defaultSequenceNumber)
  journalStatus <- Just <$> genValid
  journalSummary <- Just <$> genFullSummary
  journalURL <- Just <$> genValid
  journalRecurrenceRules <- S.singleton <$> (genFullUntilFor start >>= genFullRecurrenceRule start)
  journalAttachments <- genFullAttachments
  journalAttendees <- S.singleton <$> genFullJournalAttendee
  journalCategories <- S.singleton <$> genFullCategories
  journalComments <- S.singleton <$> genFullComment
  journalContacts <- S.singleton <$> genFullContact
  journalDescriptions <- S.singleton <$> genFullDescription
  journalExceptionDateTimes <- genFullExceptionDateTimes tzid
  journalRelatedTos <- genFullRelatedTos
  journalRecurrenceDateTimes <- genFullRecurrenceDateTimes tzid
  journalRequestStatusses <- S.singleton <$> genFullRequestStatus
  journalColor <- Just <$> genValid
  journalImages <- genFullImages
  journalConcepts <- S.singleton <$> genValid
  journalLinks <- genFullLinks
  journalReferenceIdentifiers <- S.singleton <$> genValid
  journalOtherProperties <- genFullOtherProperties
  pure Journal {..}

genFullFreeBusy :: Gen FreeBusy
genFullFreeBusy = do
  let FreeBusy _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  (start, end) <- genValid `suchThat` uncurry (<)
  freebusyDateTimeStamp <- genValid
  freebusyUID <- genUID
  freebusyContact <- Just <$> genFullContact
  let freebusyDateTimeStart = Just start
  let freebusyDateTimeEnd = Just end
  freebusyOrganizer <- Just <$> genFullOrganizer
  freebusyURL <- Just <$> genValid
  freebusyAttendees <- S.singleton <$> genFullBareAttendee
  freebusyComments <- S.singleton <$> genFullComment
  freebusyFreeBusyIntervals <- S.singleton <$> genFullFreeBusyIntervals
  freebusyRequestStatuses <- S.singleton <$> genFullRequestStatus
  freebusyRelatedTos <- genFullRelatedTos
  freebusyConcepts <- S.singleton <$> genValid
  freebusyLinks <- genFullLinks
  freebusyReferenceIdentifiers <- S.singleton <$> genValid
  freebusyOtherProperties <- genFullOtherProperties
  pure FreeBusy {..}

genFullTimeZone :: TimeZoneIdentifier -> Gen TimeZone
genFullTimeZone timeZoneId = do
  let TimeZone _ _ _ _ _ _ _ _ _ = undefined
  let _ = \case
        TimeZoneObservanceStandard (Standard _) -> ()
        TimeZoneObservanceDaylight (Daylight _) -> ()
  (propertiesSize, standardSize, daylightSize) <- sized genSplit3
  standard <- resize standardSize $ genFullObservance (tzidParam timeZoneId)
  daylight <- resize daylightSize $ genFullObservance (tzidParam timeZoneId)
  let timeZoneObservances =
        S.fromList
          [ TimeZoneObservanceStandard (Standard standard),
            TimeZoneObservanceDaylight (Daylight daylight)
          ]
  resize propertiesSize $ do
    timeZoneLastModified <- Just <$> genValid
    timeZoneURL <- Just <$> genValid
    timeZoneRelatedTos <- genFullRelatedTos
    timeZoneConcepts <- S.singleton <$> genValid
    timeZoneLinks <- genFullLinks
    timeZoneReferenceIdentifiers <- S.singleton <$> genValid
    timeZoneOtherProperties <- genFullOtherProperties
    pure TimeZone {..}

genFullObservance :: TimeZoneIdentifierParam -> Gen Observance
genFullObservance tzid = do
  let Observance _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  observanceDateTimeStart <- genLocalTime
  observanceTimeZoneOffsetTo <- genValid
  observanceTimeZoneOffsetFrom <- genValid
  observanceRecurrenceRules <- S.singleton <$> (genValid >>= genFullRecurrenceRule (DateTimeStartDateTime (DateTimeFloating observanceDateTimeStart)) . UntilDateTimeUTC)
  observanceComment <- S.singleton <$> genFullComment
  observanceExceptionDateTimes <- genFullExceptionDateTimes tzid
  observanceRecurrenceDateTimes <- S.singleton . RecurrenceDateTimes . DateTimes . NES.map DateTimeFloating <$> genLocalTimes
  observanceTimeZoneName <- S.singleton <$> genFullTimeZoneName
  observanceRelatedTos <- genFullRelatedTos
  observanceConcepts <- S.singleton <$> genValid
  observanceLinks <- genFullLinks
  observanceReferenceIdentifiers <- S.singleton <$> genValid
  observanceOtherProperties <- genFullOtherProperties
  pure Observance {..}

-- | An alarm for each action, with both kinds of trigger
genFullAlarms :: Gen [Alarm]
genFullAlarms = do
  let _ = \case
        ActionAudio -> ()
        ActionDisplay -> ()
        ActionEmail -> ()
        ActionOther _ -> ()
  let _ = \case
        TriggerDuration _ _ -> ()
        TriggerDateTime _ -> ()
  (valuesSize, audioSize, displaySize, emailSize, otherSize) <- sized genSplit5
  relative <- resize valuesSize $ TriggerDuration AlarmTriggerRelationshipEnd <$> genValid
  absolute <- resize valuesSize $ TriggerDateTime <$> genValid
  attachments <- resize valuesSize genFullAttachments
  other <- resize valuesSize $ (ActionOther <$> genToken) `suchThat` isValid
  -- [RFC 5545 section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
  --
  -- @
  -- When the action is "AUDIO", the alarm can also include one and
  -- only one "ATTACH" property, which MUST point to a sound resource,
  -- which is rendered when the alarm is triggered.
  -- @
  sound <- resize valuesSize $ AttachmentURI . Just . FormatType (RegName "audio") <$> genValid <*> genValid
  sequence
    [ resize audioSize $ genFullAlarm ActionAudio relative (S.singleton sound),
      resize displaySize $ genFullAlarm ActionDisplay absolute attachments,
      resize emailSize $ genFullAlarm ActionEmail relative attachments,
      resize otherSize $ genFullAlarm other absolute attachments
    ]

genFullAlarm :: Action -> Trigger -> Set Attachment -> Gen Alarm
genFullAlarm alarmAction alarmTrigger alarmAttachments = do
  let Alarm _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  alarmDescription <- Just <$> genFullDescription
  alarmSummary <- Just <$> genFullSummary
  alarmRepeatDuration <- curry Just <$> genValid <*> genPositiveDuration
  alarmAttendees <- S.singleton <$> genFullBareAttendee
  alarmRelatedTos <- genFullRelatedTos
  alarmConcepts <- S.singleton <$> genValid
  alarmLinks <- genFullLinks
  alarmReferenceIdentifiers <- S.singleton <$> genValid
  alarmOtherProperties <- genFullOtherProperties
  pure Alarm {..}

genFullClassification :: Gen Classification
genFullClassification =
  oneof
    [ pure ClassificationPrivate,
      pure ClassificationConfidential,
      (ClassificationOther <$> genToken) `suchThat` isValid
    ]

genFullFormatType :: Gen FormatType
genFullFormatType = do
  let FormatType _ _ = undefined
  genValid

genFullVersion :: Gen Version
genFullVersion = do
  let Version _ _ = undefined
  let VersionIdentifier _ = undefined
  Version . Just <$> genValid <*> genValid

genFullAttachments :: Gen (Set Attachment)
genFullAttachments = do
  let _ = \case
        AttachmentURI _ _ -> ()
        AttachmentBinary _ _ -> ()
  uri <- AttachmentURI . Just <$> genFullFormatType <*> genValid
  binary <- AttachmentBinary . Just <$> genFullFormatType <*> genValid
  pure $ S.fromList [uri, binary]

genFullName :: Gen Name
genFullName = do
  let Name _ _ _ = undefined
  Name . nameContents <$> genValid <*> (Just <$> genValid) <*> (Just <$> genValid)

genFullCategories :: Gen Categories
genFullCategories = do
  let Categories _ _ = undefined
  Categories . categories <$> genValid <*> (Just <$> genValid)

genFullComment :: Gen Comment
genFullComment = do
  let Comment _ _ _ = undefined
  Comment . commentContents <$> genValid <*> (Just <$> genValid) <*> (Just <$> genValid)

genFullDescription :: Gen Description
genFullDescription = do
  let Description _ _ _ = undefined
  Description . descriptionContents <$> genValid <*> (Just <$> genValid) <*> (Just <$> genValid)

genFullLocation :: Gen Location
genFullLocation = do
  let Location _ _ _ = undefined
  Location . locationContents <$> genValid <*> (Just <$> genValid) <*> (Just <$> genValid)

genFullResources :: Gen Resources
genFullResources = do
  let Resources _ _ _ = undefined
  Resources . resources <$> genValid <*> (Just <$> genValid) <*> (Just <$> genValid)

genFullSummary :: Gen Summary
genFullSummary = do
  let Summary _ _ _ = undefined
  Summary . summaryContents <$> genValid <*> (Just <$> genValid) <*> (Just <$> genValid)

genFullContact :: Gen Contact
genFullContact = do
  let Contact _ _ _ = undefined
  Contact . contactInfo <$> genValid <*> (Just <$> genValid) <*> (Just <$> genValid)

genFullTimeZoneName :: Gen TimeZoneName
genFullTimeZoneName = do
  let TimeZoneName _ _ = undefined
  TimeZoneName . timeZoneNameContents <$> genValid <*> (Just <$> genValid)

genFullGeographicPosition :: Gen GeographicPosition
genFullGeographicPosition = do
  let GeographicPosition _ _ = undefined
  genValid

-- | A yearly rule, because only that can have all the rule parts at once, and
-- only with days of the week that have no number.
--
-- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The BYSECOND, BYMINUTE and BYHOUR rule parts MUST NOT be specified
-- when the associated "DTSTART" property has a DATE value type.
-- @
genFullRecurrenceRule :: DateTimeStart -> Until -> Gen RecurrenceRule
genFullRecurrenceRule start until' = do
  let RecurrenceRule _ _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  let recurrenceRuleFrequency = FrequencyYearly
  recurrenceRuleInterval <- genValid `suchThat` (/= Interval 1)
  recurrenceRuleUntilCount <- Just <$> oneof [pure (Left until'), Right <$> genValid]
  (recurrenceRuleBySecond, recurrenceRuleByMinute, recurrenceRuleByHour) <- case start of
    DateTimeStartDate _ -> pure (S.empty, S.empty, S.empty)
    DateTimeStartDateTime _ -> (,,) . S.singleton <$> genValid <*> (S.singleton <$> genValid) <*> (S.singleton <$> genValid)
  recurrenceRuleByDay <- S.singleton . ByDayEvery <$> genValid
  recurrenceRuleByMonthDay <- S.singleton <$> genValid
  recurrenceRuleByYearDay <- S.singleton <$> genValid
  recurrenceRuleByWeekNo <- S.singleton <$> genValid
  recurrenceRuleByMonth <- S.singleton <$> genValid
  recurrenceRuleWeekStart <- genValid `suchThat` (/= WeekStart Monday)
  recurrenceRuleBySetPos <- S.singleton <$> genValid
  pure RecurrenceRule {..}

genFullUntilFor :: DateTimeStart -> Gen Until
genFullUntilFor = \case
  DateTimeStartDate _ -> UntilDate <$> genValid
  DateTimeStartDateTime (DateTimeFloating _) -> UntilDateTimeFloating <$> genLocalTime
  DateTimeStartDateTime (DateTimeUTC _) -> UntilDateTimeUTC <$> genValid
  DateTimeStartDateTime (DateTimeZoned _ _) -> UntilDateTimeUTC <$> genValid

genFullFreeBusyIntervals :: Gen FreeBusyIntervals
genFullFreeBusyIntervals = do
  let FreeBusyIntervals _ _ = undefined
  FreeBusyIntervals <$> genValid <*> genValid `suchThat` (/= defaultFreeBusyTimeType)

genFullEventAttendee :: Gen EventAttendee
genFullEventAttendee = do
  let EventAttendee _ _ = undefined
  EventAttendee <$> genFullAttendee <*> genValid `suchThat` (/= defaultEventParticipationStatus)

genFullTodoAttendee :: Gen TodoAttendee
genFullTodoAttendee = do
  let TodoAttendee _ _ = undefined
  TodoAttendee <$> genFullAttendee <*> genValid `suchThat` (/= defaultTodoParticipationStatus)

genFullJournalAttendee :: Gen JournalAttendee
genFullJournalAttendee = do
  let JournalAttendee _ _ = undefined
  JournalAttendee <$> genFullAttendee <*> genValid `suchThat` (/= defaultJournalParticipationStatus)

genFullAttendee :: Gen Attendee
genFullAttendee = do
  let Attendee _ _ _ _ _ _ _ _ _ _ _ _ = undefined
  attendeeCalAddress <- genValid
  attendeeCommonName <- Just <$> genValid
  attendeeCalendarUserType <- genValid `suchThat` (/= defaultCalendarUserType)
  attendeeDelegators <- NE.toList <$> genValid
  attendeeDelegatees <- NE.toList <$> genValid
  attendeeDirectoryEntryReference <- Just <$> genValid
  attendeeLanguage <- Just <$> genValid
  attendeeMemberships <- NE.toList <$> genValid
  attendeeParticipationRole <- genValid `suchThat` (/= defaultParticipationRole)
  attendeeRSVPExpectation <- genValid `suchThat` (/= defaultRSVPExpectation)
  attendeeSentBy <- Just <$> genValid
  attendeeEmails <- NE.toList <$> genRepeated
  pure Attendee {..}

-- | An attendee with a mailto URI, which an alarm that sends an email needs
--
-- The address comes from a SENT-BY, because that is always a mailto URI too.
--
-- [RFC 5545 section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
--
-- @
-- When used to address an Internet email transport
-- address for a calendar user, the value MUST be a mailto URI, as
-- defined by [RFC2368].
-- @
genFullBareAttendee :: Gen BareAttendee
genFullBareAttendee = do
  let BareAttendee _ _ _ = undefined
  BareAttendee . unSentBy <$> genValid <*> (Just <$> genValid) <*> (NE.toList <$> genRepeated)

genFullOrganizer :: Gen Organizer
genFullOrganizer = do
  let Organizer _ _ _ _ _ _ = undefined
  organizerCalAddress <- genValid
  organizerCommonName <- Just <$> genValid
  organizerDirectoryEntryReference <- Just <$> genValid
  organizerLanguage <- Just <$> genValid
  organizerSentBy <- Just <$> genValid
  organizerEmails <- NE.toList <$> genRepeated
  pure Organizer {..}

-- | The recurrence identifier of the instance that starts then
fullRecurrenceIdentifier :: DateTimeStart -> RecurrenceIdentifier
fullRecurrenceIdentifier start =
  let _ = \case
        RecurrenceIdentifierDate _ _ -> ()
        RecurrenceIdentifierDateTime _ _ -> ()
   in case start of
        DateTimeStartDate date -> RecurrenceIdentifierDate (Just RecurrenceIdentifierRangeThisAndFuture) date
        DateTimeStartDateTime dateTime -> RecurrenceIdentifierDateTime (Just RecurrenceIdentifierRangeThisAndFuture) dateTime

genFullRelatedTos :: Gen (Set RelatedTo)
genFullRelatedTos = do
  let RelatedTo _ _ _ = undefined
  let _ = \case
        RelativeUID _ -> ()
        RelativeURI _ -> ()
        RelativeText _ -> ()
  text <- genValid `suchThat` (isValid . RelativeText)
  relatives <- sequence [RelativeUID <$> genUID, RelativeURI <$> genValid, pure (RelativeText text)]
  -- The default is hierarchical, and a hierarchical relationship has a UID.
  relationshipType <- genValid `suchThat` (not . isHierarchicalRelationshipType)
  gap <- genValid
  pure $ S.fromList [RelatedTo relative relationshipType (Just gap) | relative <- relatives]

genFullExceptionDateTimes :: TimeZoneIdentifierParam -> Gen (Set ExceptionDateTimes)
genFullExceptionDateTimes tzid = do
  let _ = \case
        ExceptionDateTimes _ -> ()
        ExceptionDateTimesDates _ -> ()
  dateTimes <- genFullDateTimes tzid
  dates <- genValid
  pure $ S.fromList $ ExceptionDateTimesDates dates : map ExceptionDateTimes dateTimes

genFullRecurrenceDateTimes :: TimeZoneIdentifierParam -> Gen (Set RecurrenceDateTimes)
genFullRecurrenceDateTimes tzid = do
  let _ = \case
        RecurrenceDateTimes _ -> ()
        RecurrenceDateTimesDates _ -> ()
        RecurrenceDateTimesPeriods _ -> ()
  dateTimes <- genFullDateTimes tzid
  dates <- genValid
  periods <- genFullPeriods tzid
  pure $ S.fromList $ RecurrenceDateTimesDates dates : map RecurrenceDateTimesPeriods periods ++ map RecurrenceDateTimes dateTimes

genFullPeriods :: TimeZoneIdentifierParam -> Gen [NESet Period]
genFullPeriods tzid = do
  let _ = \case
        PeriodFloating _ -> ()
        PeriodUTC _ -> ()
        PeriodZoned _ _ -> ()
  sequence
    [ NES.map PeriodFloating <$> genFullLocalPeriods,
      NES.map PeriodUTC <$> genValid,
      NES.map (PeriodZoned tzid) <$> genFullLocalPeriods
    ]

genFullLocalPeriods :: Gen (NESet LocalPeriod)
genFullLocalPeriods = do
  let _ = \case
        LocalPeriodStartEnd _ _ -> ()
        LocalPeriodStartDuration _ _ -> ()
  (start, end) <- ((,) <$> genLocalTime <*> genLocalTime) `suchThat` uncurry (<)
  withDuration <- LocalPeriodStartDuration <$> genLocalTime <*> genPositiveDuration
  pure $ NES.fromList $ LocalPeriodStartEnd start end :| [withDuration]

genFullDateTimes :: TimeZoneIdentifierParam -> Gen [DateTimes]
genFullDateTimes tzid = do
  let _ = \case
        DateTimeFloating _ -> ()
        DateTimeUTC _ -> ()
        DateTimeZoned _ _ -> ()
  sequence
    [ DateTimes . NES.map DateTimeFloating <$> genLocalTimes,
      DateTimes . NES.map DateTimeUTC <$> genValid,
      DateTimes . NES.map (DateTimeZoned tzid) <$> genLocalTimes
    ]

genLocalTimes :: Gen (NESet WholeLocalTime)
genLocalTimes = NES.fromList <$> genNonEmptyOf genLocalTime

genFullRequestStatus :: Gen RequestStatus
genFullRequestStatus = do
  let RequestStatus _ _ _ _ = undefined
  let RequestStatusCode _ _ _ = undefined
  code <- RequestStatusCode <$> genValid <*> genValid <*> (Just <$> genValid)
  description <- requestStatusDescription <$> genValid
  -- Every text that can describe a status can be exception data too.
  exceptionData <- requestStatusDescription <$> genValid
  RequestStatus code description (Just exceptionData) . Just <$> genValid

genFullImages :: Gen [Image]
genFullImages = sequence [genValid >>= genFullImage . Left, genValid >>= genFullImage . Right]

genFullImage :: Either URI Binary -> Gen Image
genFullImage contents = do
  let Image _ _ _ _ = undefined
  formatType <- FormatType (RegName "image") <$> genValid
  Image contents (Just formatType) . Just <$> genValid <*> genValid `suchThat` (/= defaultDisplay)

genFullConference :: Gen Conference
genFullConference = do
  let Conference _ _ _ _ = undefined
  Conference <$> genValid <*> (NE.toList <$> genValid) <*> (Just <$> genValid) <*> (Just <$> genValid)

genFullLinks :: Gen (Set Link)
genFullLinks = do
  let _ = \case
        LinkTargetURI _ -> ()
        LinkTargetUID _ -> ()
        LinkTargetXMLReference _ -> ()
  targets <- sequence [LinkTargetURI <$> genValid, LinkTargetUID <$> genUID, LinkTargetXMLReference <$> genValid]
  S.fromList <$> mapM genFullLink targets

genFullLink :: LinkTarget -> Gen Link
genFullLink target = do
  let Link _ _ _ _ _ = undefined
  Link target <$> genRepeated <*> (Just <$> genFullFormatType) <*> (Just <$> genValid) <*> (Just <$> genValid)
