{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.Component.Gen where

import Conformance
import Conformance.TestUtils
import Control.Arrow (left)
import Control.Exception
import Control.Monad
import qualified Data.ByteString as SB
import qualified Data.CaseInsensitive as CI
import qualified Data.DList as DList
import Data.GenValidity
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Containers
import Data.GenValidity.Text ()
import Data.GenValidity.Time ()
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void
import ICal
import ICal.ContentLine.Gen (genNameChar, genNonEmptyTextBy)
import ICal.Property.Gen
import ICal.PropertyType.Duration.Gen (genPositiveDuration, genPositiveWholeDaysDuration)
import ICal.PropertyType.Gen ()
import ICal.PropertyType.RecurrenceRule.Gen (genRecurrenceRuleWith)
import ICal.Shrink.Gen
import Path
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

instance GenValid ComponentName where
  genValid = ComponentName . CI.mk <$> genNonEmptyTextBy genNameChar

instance GenValid Component where
  shrinkValid = shrinkValidFieldByField
  genValid = sized $ \s -> do
    (a, b, c) <- genSplit3 s
    componentProperties <-
      resize (a + b) $
        genMapOf $
          (,)
            <$> (genValid `suchThat` (`S.notMember` componentDelimiterNames))
            <*> genValid
    componentSubcomponents <- resize c genValid
    pure Component {..}

instance GenValid Calendar where
  shrinkValid = shrinkValidFieldByField

  genValid = do
    (propertiesSize, componentsSize) <- sized genSplit
    resize componentsSize genComponentSizes >>= resize propertiesSize . genCalendarOf

-- | A calendar with components of these sizes, of which there must be at least
-- one
--
-- This goes in the order in which the parts depend on each other: first the
-- time zones that everything else refers to, and the METHOD that decides what
-- an event needs.
genCalendarOf :: ComponentSizes -> Gen Calendar
genCalendarOf ComponentSizes {..} = do
  calendarMethod <- genValid
  calendarTimeZones <- genTimeZones componentSizesTimeZones
  let timeZones = map timeZoneId calendarTimeZones
  events <- genEntriesIn timeZones (eventStartRequirement calendarMethod) componentSizesEvents
  calendarEvents <- forM events $ \(size, entry) -> resize size $ genEventOf timeZones entry
  todos <- genEntriesIn timeZones StartRequirementOptional componentSizesTodos
  calendarTodos <- forM todos $ \(size, entry) -> resize size $ genTodoOf timeZones entry
  journals <- genEntriesIn timeZones StartRequirementOptional componentSizesJournals
  calendarJournals <- forM journals $ \(size, entry) -> resize size $ genJournalOf timeZones entry
  freeBusyUIDs <- genDistinctUIDs componentSizesFreeBusys
  calendarFreeBusys <- forM (zip componentSizesFreeBusys freeBusyUIDs) $ \(size, uid) -> resize size $ genFreeBusyOf timeZones uid
  calendarProductIdentifier <- genValid
  calendarVersion <- genValid
  calendarCalendarScale <- genValid
  calendarTimeZoneIdentifier <- genValid
  calendarUID <- genValid
  calendarLastModified <- genValid
  calendarURL <- genValid
  calendarRefreshInterval <- genValid
  calendarSource <- genValid
  calendarColor <- genValid
  calendarNames <- genNames
  calendarDescriptions <- genDescriptions
  calendarCategories <- genValid
  calendarImages <- genValid
  calendarOtherProperties <- genOtherPropertiesIn timeZones
  calendarOtherComponents <- genOtherComponentsOf OtherComponentsAllowedUnknown componentSizesOthers
  pure Calendar {..}

-- | The size of each of the components of a calendar, of which there is at
-- least one
data ComponentSizes = ComponentSizes
  { componentSizesEvents :: ![Int],
    componentSizesTodos :: ![Int],
    componentSizesJournals :: ![Int],
    componentSizesFreeBusys :: ![Int],
    componentSizesTimeZones :: ![Int],
    -- | The components that the calendar has no field for
    componentSizesOthers :: ![Int]
  }

noComponentSizes :: ComponentSizes
noComponentSizes =
  ComponentSizes
    { componentSizesEvents = [],
      componentSizesTodos = [],
      componentSizesJournals = [],
      componentSizesFreeBusys = [],
      componentSizesTimeZones = [],
      componentSizesOthers = []
    }

-- | Divide the size between the components.
--
-- Giving each of them the whole size would make a calendar much larger than
-- the size asks for.
genComponentSizes :: Gen ComponentSizes
genComponentSizes = do
  (a, b, c, d, e) <- sized genSplit5
  componentSizesEvents <- arbPartition a
  componentSizesTodos <- arbPartition b
  componentSizesJournals <- arbPartition c
  componentSizesFreeBusys <- arbPartition d
  -- A time zone is what makes many of the interesting cases possible, so there
  -- is usually one, even if there is no size left for it.
  componentSizesTimeZones <- arbPartition e >>= \sizes -> if null sizes then elements [[], [0], [0, 0], [0, 0]] else pure sizes
  componentSizesOthers <- genOtherComponentSizes
  let sizes = ComponentSizes {..}
  if all null [componentSizesEvents, componentSizesTodos, componentSizesJournals, componentSizesFreeBusys, componentSizesTimeZones, componentSizesOthers]
    then
      elements
        [ noComponentSizes {componentSizesEvents = [0]},
          noComponentSizes {componentSizesTodos = [0]},
          noComponentSizes {componentSizesJournals = [0]},
          noComponentSizes {componentSizesFreeBusys = [0]},
          noComponentSizes {componentSizesTimeZones = [0]},
          noComponentSizes {componentSizesOthers = [0]}
        ]
    else pure sizes

-- | Names in different languages
--
-- [RFC 7986 section 5.1](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
--
-- @
-- Conformance:  This property can be specified multiple times in an
--    iCalendar object.  However, each property MUST represent the name
--    of the calendar in a different language.
-- @
genNames :: Gen [Name]
genNames = do
  sizes <- sized arbPartition
  languages <- genDistinctLanguages sizes
  forM (zip sizes languages) $ \(size, language) -> resize size $ genNameIn language

genNameIn :: Maybe Language -> Gen Name
genNameIn nameLanguage =
  let genAny :: Gen Name
      genAny = do
        nameContents <- genValid
        nameAlternateTextRepresentation <- genValid
        pure Name {..}
   in genAny `suchThat` isValid

-- | Descriptions in different languages
--
-- [RFC 7986 section 5.2](https://datatracker.ietf.org/doc/html/rfc7986#section-5.2)
--
-- @
-- Conformance:  This property can be specified multiple times in an
--    iCalendar object.  However, each property MUST represent the
--    description of the calendar in a different language.
-- @
genDescriptions :: Gen [Description]
genDescriptions = do
  sizes <- sized arbPartition
  languages <- genDistinctLanguages sizes
  forM (zip sizes languages) $ \(size, language) -> resize size $ genDescriptionIn language

genDescriptionIn :: Maybe Language -> Gen Description
genDescriptionIn descriptionLanguage =
  let genAny :: Gen Description
      genAny = do
        descriptionContents <- genValid
        descriptionAlternateTextRepresentation <- genValid
        pure Description {..}
   in genAny `suchThat` isValid

-- | A language of each of these sizes, or none, and all of them different
genDistinctLanguages :: [Int] -> Gen [Maybe Language]
genDistinctLanguages =
  let genAnother :: [Maybe Language] -> Int -> Gen [Maybe Language]
      genAnother earlier size = do
        language <- resize size $ genValid `suchThat` ((`notElem` map (fmap languageTag) earlier) . fmap languageTag)
        pure (language : earlier)
   in foldM genAnother []

-- | A UID of each of these sizes, all different
--
-- [section 3.8.4.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.7)
--
-- @
-- The "UID" itself MUST be a globally unique identifier.
-- @
genDistinctUIDs :: [Int] -> Gen [UID]
genDistinctUIDs =
  let genAnother :: [UID] -> Int -> Gen [UID]
      genAnother earlier size = do
        uid <- resize size $ genUIDExcept earlier
        pure (uid : earlier)
   in foldM genAnother []

genUIDExcept :: [UID] -> Gen UID
genUIDExcept taken = genValid `suchThat` (`notElem` taken)

-- | A TZID of each of these sizes, such that no TZID parameter value refers to
-- two of them
--
-- [RFC 5545 section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
--
-- @
-- Purpose:  This property specifies the text value that uniquely
--    identifies the "VTIMEZONE" calendar component in the scope of an
--    iCalendar object.
-- @
genDistinctTimeZoneIdentifiers :: [Int] -> Gen [TimeZoneIdentifier]
genDistinctTimeZoneIdentifiers =
  let genAnother :: [TimeZoneIdentifier] -> Int -> Gen [TimeZoneIdentifier]
      genAnother earlier size = do
        identifier <- resize size $ genValid `suchThat` ((`notElem` map tzidParam earlier) . tzidParam)
        pure (identifier : earlier)
   in foldM genAnother []

-- | The time zones of a calendar, one of each of these sizes, whose date-times
-- refer only to each other
--
-- [RFC 5545 section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- An individual "VTIMEZONE" calendar component MUST be specified for
-- each unique "TZID" parameter value specified in the iCalendar
-- object.
-- @
genTimeZones :: [Int] -> Gen [TimeZone]
genTimeZones sizes = do
  timeZones <- genDistinctTimeZoneIdentifiers sizes
  forM (zip sizes timeZones) $ \(size, identifier) -> resize size $ genTimeZoneOf timeZones identifier

-- | What sets an event, a to-do or a journal apart from the others in its
-- calendar: a component of a series, or an override of one of its instances
data CalendarEntry = CalendarEntry
  { calendarEntryUID :: !UID,
    calendarEntryDateTimeStart :: !(Maybe DateTimeStart),
    calendarEntryRecurrenceIdentifier :: !(Maybe RecurrenceIdentifier)
  }

data StartRequirement
  = StartRequirementRequired
  | StartRequirementOptional

-- | Whether an event in a calendar with this METHOD, if any, needs a DTSTART
--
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
eventStartRequirement :: Maybe Method -> StartRequirement
eventStartRequirement = \case
  Nothing -> StartRequirementRequired
  Just _ -> StartRequirementOptional

-- | An entry of each of these sizes, with its size, that can go together in a
-- calendar
--
-- The UIDs of the series are all different, and the overrides of a series have
-- a RECURRENCE-ID that fits its DTSTART.
-- An override can also have a UID that no series has.
genEntriesIn :: [TimeZoneIdentifier] -> StartRequirement -> [Int] -> Gen [(Int, CalendarEntry)]
genEntriesIn timeZones requirement sizes =
  let genAnother :: [(Int, CalendarEntry)] -> Int -> Gen [(Int, CalendarEntry)]
      genAnother earlier size = do
        let entries = map snd earlier
        let genWithNewUID = genUIDExcept (map calendarEntryUID entries) >>= genEntryIn timeZones requirement
        entry <-
          resize size $
            frequency $
              (2, genWithNewUID)
                : [(1, elements entries >>= genOverrideIn timeZones requirement entries . calendarEntryUID) | not (null entries)]
        pure ((size, entry) : earlier)
   in foldM genAnother [] sizes >>= shuffle

genEntryIn :: [TimeZoneIdentifier] -> StartRequirement -> UID -> Gen CalendarEntry
genEntryIn timeZones requirement calendarEntryUID = do
  calendarEntryDateTimeStart <- genEntryStartIn timeZones requirement
  calendarEntryRecurrenceIdentifier <- genMaybe $ genRecurrenceIdentifierIn timeZones
  pure CalendarEntry {..}

-- | An override with this UID, which fits the series among these entries if
-- that is there
genOverrideIn :: [TimeZoneIdentifier] -> StartRequirement -> [CalendarEntry] -> UID -> Gen CalendarEntry
genOverrideIn timeZones requirement entries calendarEntryUID = do
  let seriesStarts =
        [ start
        | CalendarEntry uid (Just start) Nothing <- entries,
          uid == calendarEntryUID
        ]
  calendarEntryDateTimeStart <- genEntryStartIn timeZones requirement
  calendarEntryRecurrenceIdentifier <-
    Just <$> case seriesStarts of
      [] -> genRecurrenceIdentifierIn timeZones
      start : _ -> genRecurrenceIdentifierFor timeZones start
  pure CalendarEntry {..}

genEntryStartIn :: [TimeZoneIdentifier] -> StartRequirement -> Gen (Maybe DateTimeStart)
genEntryStartIn timeZones = \case
  StartRequirementRequired -> Just <$> genDateTimeStartIn timeZones
  StartRequirementOptional -> genMaybe $ genDateTimeStartIn timeZones

instance GenValid Event where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    timeZones <- NE.toList <$> genValid
    genValid >>= genEntryIn timeZones StartRequirementOptional >>= genEventOf timeZones

-- | An event in one of these time zones
genEventOf :: [TimeZoneIdentifier] -> CalendarEntry -> Gen Event
genEventOf timeZones CalendarEntry {..} = do
  (propertiesSize, alarmsSize) <- sized genSplit
  let eventUID = calendarEntryUID
  let eventDateTimeStart = calendarEntryDateTimeStart
  let eventRecurrenceIdentifier = calendarEntryRecurrenceIdentifier
  eventDateTimeEndDuration <- fmap (left dateTimeEndFromEither) <$> resize propertiesSize (genEndOrDurationFor timeZones eventDateTimeStart)
  eventAlarms <- resize alarmsSize $ genListOf $ genAlarmIn timeZones $ alarmAnchors eventDateTimeStart eventDateTimeEndDuration
  resize propertiesSize $ do
    eventDateTimeStamp <- genValid
    eventClassification <- genValid
    eventCreated <- genValid
    eventDescription <- genValid
    eventGeographicPosition <- genValid
    eventLastModified <- genValid
    eventLocation <- genValid
    eventOrganizer <- genValid
    eventPriority <- genValid
    eventSequenceNumber <- genValid
    eventStatus <- genValid
    eventSummary <- genValid
    eventTransparency <- genValid
    eventURL <- genValid
    eventRecurrenceRules <- genRecurrenceRulesBeside eventDateTimeStart
    eventAttachments <- genValid
    eventAttendees <- genValid
    eventCategories <- genValid
    eventComments <- genValid
    eventContacts <- genValid
    eventExceptionDateTimes <- genSetOf $ genExceptionDateTimesIn timeZones
    eventRequestStatuses <- genValid
    eventRelatedTos <- genValid
    eventResources <- genValid
    eventRecurrenceDateTimes <- genSetOf $ genRecurrenceDateTimesIn timeZones
    eventColor <- genValid
    eventConferences <- genValid
    eventImages <- genValid
    eventConcepts <- genValid
    eventLinks <- genValid
    eventReferenceIdentifiers <- genValid
    eventOtherProperties <- genOtherPropertiesIn timeZones
    eventOtherComponents <- genOtherComponents OtherComponentsAllowedExtensions
    pure Event {..}

-- | The end or the DURATION, if any, of an event or a to-do with this DTSTART
genEndOrDurationFor :: [TimeZoneIdentifier] -> Maybe DateTimeStart -> Gen (Maybe (Either (Either Date DateTime) Duration))
genEndOrDurationFor timeZones mStart =
  let genDuration :: Gen Duration
      genDuration = case mStart of
        Just (DateTimeStartDate _) -> genPositiveWholeDaysDuration
        Just (DateTimeStartDateTime _) -> genPositiveDuration
        Nothing -> genPositiveDuration
   in join
        <$> genMaybe
          ( oneof
              [ fmap Left <$> maybe (Just <$> genDateOrDateTimeIn timeZones) (genEndFor timeZones) mStart,
                Just . Right <$> genDuration
              ]
          )

-- | An end that fits this DTSTART, of which there may be none, because nothing
-- is later than the last date-time that we can write
--
-- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
--
-- @
-- The value type
-- of this property MUST be the same as the "DTSTART" property, and
-- its value MUST be later in time than the value of the "DTSTART"
-- property.  Furthermore, this property MUST be specified as a date
-- with local time if and only if the "DTSTART" property is also
-- specified as a date with local time.
-- @
genEndFor :: [TimeZoneIdentifier] -> DateTimeStart -> Gen (Maybe (Either Date DateTime))
genEndFor timeZones start =
  let genEnd :: Gen (Either Date DateTime)
      genEnd = case start of
        DateTimeStartDate _ -> Left <$> genValid
        DateTimeStartDateTime (DateTimeFloating _) -> Right . DateTimeFloating <$> genValid
        DateTimeStartDateTime (DateTimeUTC _) -> Right <$> genDateTimeNotFloatingIn timeZones
        DateTimeStartDateTime (DateTimeZoned timeZone _) -> Right <$> genDateTimeBeside timeZone timeZones
   in genEnd `suchThatMaybe` endIsLaterThanStart start

instance GenValid Todo where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    timeZones <- NE.toList <$> genValid
    genValid >>= genEntryIn timeZones StartRequirementOptional >>= genTodoOf timeZones

-- | A to-do in one of these time zones
genTodoOf :: [TimeZoneIdentifier] -> CalendarEntry -> Gen Todo
genTodoOf timeZones CalendarEntry {..} = do
  (propertiesSize, alarmsSize) <- sized genSplit
  let todoUID = calendarEntryUID
  let todoDateTimeStart = calendarEntryDateTimeStart
  let todoRecurrenceIdentifier = calendarEntryRecurrenceIdentifier
  todoDateTimeDueDuration <- fmap (left dateTimeDueFromEither) <$> resize propertiesSize (genEndOrDurationFor timeZones todoDateTimeStart)
  todoAlarms <- resize alarmsSize $ genListOf $ genAlarmIn timeZones $ alarmAnchors todoDateTimeStart todoDateTimeDueDuration
  resize propertiesSize $ do
    todoDateTimeStamp <- genValid
    todoClassification <- genValid
    todoCompleted <- genValid
    todoCreated <- genValid
    todoDescription <- genValid
    todoGeographicPosition <- genValid
    todoLastModified <- genValid
    todoLocation <- genValid
    todoOrganizer <- genValid
    todoPercentComplete <- genValid
    todoPriority <- genValid
    todoSequenceNumber <- genValid
    todoStatus <- genValid
    todoSummary <- genValid
    todoURL <- genValid
    todoRecurrenceRules <- genRecurrenceRulesBeside todoDateTimeStart
    todoAttachments <- genValid
    todoAttendees <- genValid
    todoCategories <- genValid
    todoComments <- genValid
    todoContacts <- genValid
    todoExceptionDateTimes <- genSetOf $ genExceptionDateTimesIn timeZones
    todoRequestStatusses <- genValid
    todoRelatedTos <- genValid
    todoResources <- genValid
    todoRecurrenceDateTimes <- genSetOf $ genRecurrenceDateTimesIn timeZones
    todoColor <- genValid
    todoConferences <- genValid
    todoImages <- genValid
    todoConcepts <- genValid
    todoLinks <- genValid
    todoReferenceIdentifiers <- genValid
    todoOtherProperties <- genOtherPropertiesIn timeZones
    todoOtherComponents <- genOtherComponents OtherComponentsAllowedExtensions
    pure Todo {..}

instance GenValid Journal where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    timeZones <- NE.toList <$> genValid
    genValid >>= genEntryIn timeZones StartRequirementOptional >>= genJournalOf timeZones

-- | A journal in one of these time zones
genJournalOf :: [TimeZoneIdentifier] -> CalendarEntry -> Gen Journal
genJournalOf timeZones CalendarEntry {..} = do
  let journalUID = calendarEntryUID
  let journalDateTimeStart = calendarEntryDateTimeStart
  let journalRecurrenceIdentifier = calendarEntryRecurrenceIdentifier
  journalDateTimeStamp <- genValid
  journalClassification <- genValid
  journalCreated <- genValid
  journalLastModified <- genValid
  journalOrganizer <- genValid
  journalSequenceNumber <- genValid
  journalStatus <- genValid
  journalSummary <- genValid
  journalURL <- genValid
  journalRecurrenceRules <- genRecurrenceRulesBeside journalDateTimeStart
  journalAttachments <- genValid
  journalAttendees <- genValid
  journalCategories <- genValid
  journalComments <- genValid
  journalContacts <- genValid
  journalDescriptions <- genValid
  journalExceptionDateTimes <- genSetOf $ genExceptionDateTimesIn timeZones
  journalRelatedTos <- genValid
  journalRecurrenceDateTimes <- genSetOf $ genRecurrenceDateTimesIn timeZones
  journalRequestStatusses <- genValid
  journalColor <- genValid
  journalImages <- genValid
  journalConcepts <- genValid
  journalLinks <- genValid
  journalReferenceIdentifiers <- genValid
  journalOtherProperties <- genOtherPropertiesIn timeZones
  journalOtherComponents <- genOtherComponents OtherComponentsAllowedExtensions
  pure Journal {..}

instance GenValid FreeBusy where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    timeZones <- NE.toList <$> genValid
    genValid >>= genFreeBusyOf timeZones

-- | A free/busy component in one of these time zones
genFreeBusyOf :: [TimeZoneIdentifier] -> UID -> Gen FreeBusy
genFreeBusyOf timeZones freebusyUID = do
  freebusyDateTimeStamp <- genValid
  freebusyContact <- genValid
  freebusyDateTimeStart <- genValid
  let genEnd = maybe (Just <$> genValid) (suchThatMaybe genValid . (<)) freebusyDateTimeStart
  freebusyDateTimeEnd <- join <$> genMaybe genEnd
  freebusyOrganizer <- genValid
  freebusyURL <- genValid
  freebusyAttendees <- genValid
  freebusyComments <- genValid
  freebusyFreeBusyIntervals <- genValid
  freebusyRequestStatuses <- genValid
  freebusyRelatedTos <- genValid
  freebusyConcepts <- genValid
  freebusyLinks <- genValid
  freebusyReferenceIdentifiers <- genValid
  freebusyOtherProperties <- genOtherPropertiesIn timeZones
  freebusyOtherComponents <- genOtherComponents OtherComponentsAllowedExtensions
  pure FreeBusy {..}

instance GenValid Alarm where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    timeZones <- NE.toList <$> genValid
    genAlarmIn timeZones $ S.fromList [AlarmTriggerRelationshipStart, AlarmTriggerRelationshipEnd]

-- | An alarm in a component that has these for a trigger to be relative to
genAlarmIn :: [TimeZoneIdentifier] -> Set AlarmTriggerRelationship -> Gen Alarm
genAlarmIn timeZones anchors = do
  alarmAction <- genValid
  alarmTrigger <- genTriggerFor anchors
  alarmRepeatDuration <- genMaybe $ (,) <$> genValid <*> genPositiveDuration
  alarmAttachments <- case alarmAction of
    ActionAudio -> maybe S.empty S.singleton <$> genValid
    ActionDisplay -> genValid
    ActionEmail -> genValid
    ActionOther _ -> genValid
  alarmRelatedTos <- genValid
  alarmConcepts <- genValid
  alarmLinks <- genValid
  alarmReferenceIdentifiers <- genValid
  alarmOtherProperties <- genOtherPropertiesIn timeZones
  alarmOtherComponents <- genOtherComponents OtherComponentsAllowedUnknown
  case alarmAction of
    ActionAudio -> do
      alarmDescription <- genValid
      alarmSummary <- genValid
      alarmAttendees <- genValid
      pure Alarm {..}
    ActionDisplay -> do
      alarmDescription <- Just <$> genValid
      alarmSummary <- genValid
      alarmAttendees <- genValid
      pure Alarm {..}
    ActionEmail -> do
      alarmDescription <- Just <$> genValid
      alarmSummary <- Just <$> genValid
      alarmAttendees <- S.insert <$> genValid <*> genValid
      pure Alarm {..}
    ActionOther _ -> do
      alarmDescription <- genValid
      alarmSummary <- genValid
      alarmAttendees <- genValid
      pure Alarm {..}

instance GenValid Observance where
  shrinkValid = shrinkValidFieldByField
  genValid = genValid >>= genObservanceIn . NE.toList

-- | An observance in the definition of one of these time zones
genObservanceIn :: [TimeZoneIdentifier] -> Gen Observance
genObservanceIn timeZones = do
  observanceDateTimeStart <- genValid
  observanceTimeZoneOffsetTo <- genValid
  observanceTimeZoneOffsetFrom <- genValid
  observanceRecurrenceRules <- genSetOf genObservanceRecurrenceRule
  observanceComment <- genValid
  observanceExceptionDateTimes <- genSetOf $ genExceptionDateTimesIn timeZones
  observanceRecurrenceDateTimes <- genSetOf (RecurrenceDateTimes . DateTimes . NES.map DateTimeFloating <$> genValid)
  observanceTimeZoneName <- genValid
  observanceRelatedTos <- genValid
  observanceConcepts <- genValid
  observanceLinks <- genValid
  observanceReferenceIdentifiers <- genValid
  observanceOtherProperties <- genOtherPropertiesIn timeZones
  pure Observance {..}

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- In the
-- case of the "STANDARD" and "DAYLIGHT" sub-components the UNTIL
-- rule part MUST always be specified as a date with UTC time.
-- @
genObservanceRecurrenceRule :: Gen RecurrenceRule
genObservanceRecurrenceRule = genMaybe (oneof [Left . UntilDateTimeUTC <$> genValid, Right <$> genValid]) >>= genRecurrenceRuleWith

genTimeZoneObservanceIn :: [TimeZoneIdentifier] -> Gen TimeZoneObservance
genTimeZoneObservanceIn timeZones =
  elements [TimeZoneObservanceStandard . Standard, TimeZoneObservanceDaylight . Daylight] <*> genObservanceIn timeZones

instance GenValid TimeZoneObservance where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = \case
    TimeZoneObservanceStandard s -> TimeZoneObservanceStandard <$> shrinkValid s
    TimeZoneObservanceDaylight d@(Daylight o) ->
      TimeZoneObservanceStandard (Standard o)
        : (TimeZoneObservanceDaylight <$> shrinkValid d)

instance GenValid Standard where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Daylight where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid TimeZone where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    timeZones <- genValid
    genValid >>= genTimeZoneOf (NE.toList timeZones)

-- | The time zone with this TZID, whose date-times are in one of these
genTimeZoneOf :: [TimeZoneIdentifier] -> TimeZoneIdentifier -> Gen TimeZone
genTimeZoneOf timeZones timeZoneId = do
  (propertiesSize, observancesSize) <- sized genSplit
  timeZoneObservances <- resize observancesSize $ S.fromList . NE.toList <$> genNonEmptyOf (genTimeZoneObservanceIn timeZones)
  resize propertiesSize $ do
    timeZoneLastModified <- genValid
    timeZoneURL <- genValid
    timeZoneRelatedTos <- genValid
    timeZoneConcepts <- genValid
    timeZoneLinks <- genValid
    timeZoneReferenceIdentifiers <- genValid
    timeZoneOtherProperties <- genOtherPropertiesIn timeZones
    pure TimeZone {..}

componentScenarioDir ::
  forall a.
  (Show a, Eq a, Validity a, IsComponent a) =>
  Path Rel Dir ->
  Spec
componentScenarioDir dir = scenarioDir dir $ \componentFile -> do
  it "can parse this file as a component strictly and roundtrip it" $ do
    let parseBS bs = runConformStrict $ do
          textContents <- conformFromEither $ left ICalParseErrorTextDecoding $ TE.decodeUtf8' bs
          unfoldedLines <- conformMapAll ICalParseErrorUnfolding ICalParseFixableErrorUnfolding absurd $ parseUnfoldedLines textContents
          contentLines <- fmap catMaybes $ conformMapAll ICalParseErrorContentLine ICalParseFixableErrorContentLine absurd $ mapM conformContentLineFromUnfoldedLine unfoldedLines
          conformMapAll ICalParseErrorCalendar ICalParseFixableErrorCalendar ICalParseWarningCalendar $ parseComponentFromContentLines contentLines

    let renderBS =
          TE.encodeUtf8
            . renderUnfoldedLines
            . map renderContentLineToUnfoldedLine
            . DList.toList
            . uncurry renderGeneralComponent
            . namedComponentB

    contents <- SB.readFile (fromRelFile (dir </> componentFile))
    case parseBS contents of
      Left err -> expectationFailure $ renderError err
      Right result -> do
        shouldBeValid (result :: a)
        let rendered = renderBS result
        case parseBS rendered of
          Left err -> expectationFailure $ renderError err
          Right result' -> result' `shouldBe` result

  it "renders this component the same way as before" $ do
    contents <- SB.readFile (fromRelFile (dir </> componentFile))
    component <- shouldConformStrict $ parseComponentFromText (TE.decodeUtf8 contents)
    pure $
      pureGoldenTextFile
        (fromRelFile ([reldir|test_resources/rendered|] </> dirname dir </> componentFile))
        (renderComponentText (component :: a))

renderError :: Either ICalParseError (Notes ICalParseFixableError ICalParseWarning) -> String
renderError = \case
  Left iCalParseError -> displayException iCalParseError
  Right (Notes fes wes) ->
    unlines $
      concat
        [ ["Fixable errors:"],
          map show fes,
          ["Warnings:"],
          map show wes
        ]

componentSpec ::
  forall a.
  (Show a, Eq a, GenValid a, IsComponent a) =>
  Spec
componentSpec = do
  it "renders to a valid Component" $
    forAllValid $ \component ->
      shouldBeValid $ componentB (component :: a)

  it "parses broken components leniently to valid values that parse without fixes after rendering" $
    checkCoverage $
      forAll (genBrokenComponent @a) $ \component -> do
        let result = runConformLenient (componentP component)
        let parses = either (const False) (const True) result
        let needsFixes = either (const False) (not . null . notesFixableErrors . snd) result
        cover 50 parses "parses" $
          cover 2 needsFixes "needs fixes" $
            case result of
              Left _ -> pure () :: IO ()
              Right (a, _) -> do
                shouldBeValid (a :: a)
                let renderedText = renderComponentText a
                context (T.unpack renderedText) $ do
                  parsed <- shouldConform $ parseComponentFromText renderedText
                  parsed `shouldBe` a

  it "roundtrips through a General Component" $
    forAllValid $ \a ->
      let (name, component) = namedComponentB (a :: a)
          renderedText :: Text
          renderedText =
            renderUnfoldedLines $
              map renderContentLineToUnfoldedLine $
                DList.toList $
                  renderGeneralComponent name component
          ctx =
            unlines
              [ "Internal representation:",
                ppShow component,
                "",
                "Textual representation:",
                T.unpack renderedText
              ]
       in context ctx $ do
            parsed <- shouldConform $ namedComponentP name component
            parsed `shouldBe` a

  it "roundtrips through Text" $
    forAllValid $ \a -> do
      let renderedText = renderComponentText (a :: a)
      parsed <- shouldConform $ parseComponentFromText renderedText
      parsed `shouldBe` a

-- | A component that breaks a rule or two, but that is close enough to a valid
-- one that it usually still parses leniently.
genBrokenComponent :: forall a. (GenValid a, IsComponent a) => Gen Component
genBrokenComponent = do
  component <- componentB <$> (genValid :: Gen a)
  donor <- componentB <$> (genValid :: Gen a)
  breakages <- choose (1, 3)
  foldM (\broken () -> breakComponent donor broken) component (replicate breakages ())

-- | Break one thing about a component, or about one of its subcomponents.
--
-- Most breakages use a property of the donor, which is well-formed by itself,
-- because the rules about how properties fit together are the interesting ones.
breakComponent :: Component -> Component -> Gen Component
breakComponent donor component = do
  let breakProperties :: Gen Component
      breakProperties = do
        properties <- breakPropertyMap (componentProperties donor) (componentProperties component)
        pure component {componentProperties = properties}
  let breakSubcomponent :: (ComponentName, NonEmpty Component) -> Gen Component
      breakSubcomponent (name, subcomponents) = do
        index <- choose (0, NE.length subcomponents - 1)
        -- A sibling is a donor too, so that two components can get the same UID.
        let donors = NE.toList subcomponents ++ maybe [] NE.toList (M.lookup name (componentSubcomponents donor))
        subcomponentDonor <- elements donors
        broken <-
          forM (NE.zip (NE.fromList [0 ..]) subcomponents) $ \(i, subcomponent) ->
            if i == index
              then breakComponent subcomponentDonor subcomponent
              else pure subcomponent
        pure component {componentSubcomponents = M.insert name broken (componentSubcomponents component)}
  case M.toList (componentSubcomponents component) of
    [] -> breakProperties
    subcomponents ->
      frequency
        [ (1, breakProperties),
          (3, elements subcomponents >>= breakSubcomponent)
        ]

breakPropertyMap ::
  Map ContentLineName (NonEmpty ContentLineValue) ->
  Map ContentLineName (NonEmpty ContentLineValue) ->
  Gen (Map ContentLineName (NonEmpty ContentLineValue))
breakPropertyMap donor properties = do
  let fromDonor :: ((ContentLineName, NonEmpty ContentLineValue) -> Map ContentLineName (NonEmpty ContentLineValue)) -> Gen (Map ContentLineName (NonEmpty ContentLineValue))
      fromDonor use =
        case M.toList donor of
          [] -> pure properties
          donated -> use <$> elements donated
  let removed :: Gen (Map ContentLineName (NonEmpty ContentLineValue))
      removed =
        case M.keys properties of
          [] -> pure properties
          names -> (`M.delete` properties) <$> elements names
  -- The value of one property with the name or the parameters of another
  let malformed :: Gen (Map ContentLineName (NonEmpty ContentLineValue))
      malformed =
        case (M.keys properties, concatMap NE.toList (M.elems donor)) of
          (names@(_ : _), values@(_ : _)) -> do
            name <- elements names
            value <- elements values
            break' <-
              elements
                [ const value,
                  \old -> old {contentLineValueRaw = contentLineValueRaw value},
                  \old -> old {contentLineValueParams = contentLineValueParams value}
                ]
            pure $ M.adjust (NE.map break') name properties
          _ -> pure properties
  frequency
    [ (6, fromDonor (\(name, values) -> M.insert name values properties)),
      (2, fromDonor (\(name, values) -> M.insertWith (<>) name values properties)),
      (2, removed),
      (1, malformed)
    ]

genOtherComponents :: OtherComponentsAllowed -> Gen (Map ComponentName (NonEmpty Component))
genOtherComponents allowed = genOtherComponentSizes >>= genOtherComponentsOf allowed

-- | The sizes of the components that a component has no field for
--
-- These are rare and small, because they can be in almost every component, and
-- ical does not look inside of them.
genOtherComponentSizes :: Gen [Int]
genOtherComponentSizes =
  frequency
    [ (9, pure []),
      (1, sized $ \size -> arbPartition (1 + size `div` 10))
    ]

genOtherComponentsOf :: OtherComponentsAllowed -> [Int] -> Gen (Map ComponentName (NonEmpty Component))
genOtherComponentsOf allowed sizes =
  fmap (M.fromListWith (<>)) $
    forM sizes $ \size ->
      resize size $
        (,)
          <$> genOtherComponentName allowed
          <*> (pure <$> genValid `suchThat` componentHasContentLines)

genOtherComponentName :: OtherComponentsAllowed -> Gen ComponentName
genOtherComponentName = \case
  OtherComponentsAllowedUnknown ->
    oneof
      [ genOtherComponentName OtherComponentsAllowedExtensions,
        genValid `suchThat` (`S.notMember` knownComponentNames)
      ]
  OtherComponentsAllowedExtensions -> elements $ S.toList extensionComponentNames

genOtherPropertiesIn :: [TimeZoneIdentifier] -> Gen (Map ContentLineName (NonEmpty OtherProperty))
genOtherPropertiesIn timeZones =
  oneof
    [ pure M.empty,
      genMapOf
        ( do
            (nameSize, propertiesSize) <- sized genSplit
            name <- resize nameSize $ genValid `suchThat` (`S.notMember` knownPropertyNames)
            properties <- resize propertiesSize $ genNonEmptyOf $ genOtherPropertyIn timeZones
            pure (name, properties)
        )
    ]
