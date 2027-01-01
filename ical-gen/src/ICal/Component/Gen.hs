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
import Data.Containers.ListUtils (nubOrdOn)
import qualified Data.DList as DList
import Data.Functor.Identity (Identity (..))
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
import Data.Time (utc)
import Data.Void
import ICal
import ICal.ContentLine.Gen ()
import ICal.Property.Gen ()
import ICal.PropertyType.Duration.Gen (genPositiveDuration)
import ICal.PropertyType.Gen ()
import ICal.PropertyType.RecurrenceRule.Gen ()
import ICal.Shrink.Gen
import Path
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

instance GenValid ComponentName where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Component where
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
  genValid = sized $ \s -> do
    (a, b, c) <- genSplit3 s
    componentProperties <- resize (a + b) genValid
    componentSubcomponents <- resize c genValid
    pure Component {..}

-- | Generate a component from its subcomponents, with the size divided between
-- those and the properties of the component itself.
--
-- Giving both of them the whole size would make a component much larger than
-- the size asks for, and more so with each level of nesting.
genWithSubcomponents :: Gen subcomponents -> (subcomponents -> Gen component) -> Gen component
genWithSubcomponents genSubcomponents genFromSubcomponents = do
  (propertiesSize, subcomponentsSize) <- sized genSplit
  subcomponents <- resize subcomponentsSize genSubcomponents
  resize propertiesSize $ genFromSubcomponents subcomponents

instance GenValid Calendar where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    (propertiesSize, subcomponentsSize) <- sized genSplit
    withoutComponents <- resize propertiesSize genCalendarWithoutComponents
    resize subcomponentsSize $ genCalendarComponents withoutComponents

-- | Only the properties of a calendar, which is not valid without a component.
genCalendarWithoutComponents :: Gen Calendar
genCalendarWithoutComponents = do
  calendarProductIdentifier <- genValid
  calendarVersion <- genValid
  calendarCalendarScale <- genValid
  calendarMethod <- genValid
  calendarTimeZoneIdentifier <- genValid
  calendarUID <- genValid
  calendarLastModified <- genValid
  calendarURL <- genValid
  calendarRefreshInterval <- genValid
  calendarSource <- genValid
  calendarColor <- genValid
  calendarNames <- genValid
  calendarDescriptions <- genValid
  calendarCategories <- genValid
  calendarImages <- genValid
  calendarOtherProperties <- genOtherProperties
  let calendarEvents = []
  let calendarTodos = []
  let calendarJournals = []
  let calendarFreeBusys = []
  let calendarTimeZones = []
  pure $ withDistinctLanguages Calendar {..}

-- | Give components to a calendar without any, so that it becomes valid.
genCalendarComponents :: Calendar -> Gen Calendar
genCalendarComponents withoutComponents = do
  (a, b, c, d, e) <- sized genSplit5
  events <- resize a $ genListOf $ genEventFor $ calendarMethod withoutComponents
  todos <- resize b genValid
  journals <- resize c genValid
  freeBusys <- resize d genValid
  timeZones <- resize e genValid
  let calendar =
        withoutComponents
          { calendarEvents = events,
            calendarTodos = todos,
            calendarJournals = journals,
            calendarFreeBusys = freeBusys,
            calendarTimeZones = timeZones
          }
  withMatchingRecurrenceIdentifiers . withUniqueUIDs <$> (withComponent calendar >>= withTimeZonesFor)

-- | An event that may occur in a calendar with this METHOD, if any.
genEventFor :: Maybe Method -> Gen Event
genEventFor mMethod = genValid `suchThat` methodAllowsEvent mMethod

-- | Make the UIDs in a calendar unique.
withUniqueUIDs :: Calendar -> Calendar
withUniqueUIDs = runIdentity . replaceDuplicateUIDs (\_ _ -> Identity ())

-- | Make every recurrence identifier in a calendar match its series.
--
-- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
--
-- @
-- This property MUST have the same
-- value type as the "DTSTART" property contained within the
-- recurring component.
-- @
withMatchingRecurrenceIdentifiers :: Calendar -> Calendar
withMatchingRecurrenceIdentifiers =
  runIdentity . traverseCalendarRecurrenceIdentifiers (\seriesStart -> Identity . matchRecurrenceIdentifier seriesStart)

-- | Make a calendar valid with respect to RFC 7986 sections 5.1 and 5.2, by
-- keeping one name and one description per language.
--
-- [RFC 7986 section 5.1](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
--
-- @
-- Conformance:  This property can be specified multiple times in an
--    iCalendar object.  However, each property MUST represent the name
--    of the calendar in a different language.
-- @
--
-- [RFC 7986 section 5.2](https://datatracker.ietf.org/doc/html/rfc7986#section-5.2)
--
-- @
-- Conformance:  This property can be specified multiple times in an
--    iCalendar object.  However, each property MUST represent the
--    description of the calendar in a different language.
-- @
withDistinctLanguages :: Calendar -> Calendar
withDistinctLanguages calendar =
  calendar
    { calendarNames = nubOrdOn (fmap languageTag . nameLanguage) (calendarNames calendar),
      calendarDescriptions = nubOrdOn (fmap languageTag . descriptionLanguage) (calendarDescriptions calendar)
    }

-- | Give a calendar a component if it has none.
--
-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
--     component  = 1*(eventc / todoc / journalc / freebusyc /
--                  timezonec / iana-comp / x-comp)
-- @
withComponent :: Calendar -> Gen Calendar
withComponent calendar =
  if calendarHasComponents calendar
    then pure calendar
    else
      oneof
        [ (\event -> calendar {calendarEvents = [event]}) <$> genEventFor (calendarMethod calendar),
          (\todo -> calendar {calendarTodos = [todo]}) <$> genValid,
          (\journal -> calendar {calendarJournals = [journal]}) <$> genValid,
          (\freeBusy -> calendar {calendarFreeBusys = [freeBusy]}) <$> genValid,
          (\timeZone -> calendar {calendarTimeZones = [timeZone]}) <$> genValid
        ]

-- | Make a calendar valid with respect to RFC 5545 sections 3.6.5 and 3.8.3.1,
-- by keeping one VTIMEZONE per TZID and pointing each TZID at one of them, the
-- way a calendar is written: time zones first, then what refers to them.
-- A calendar that refers to a time zone but has no VTIMEZONE gets some first.
-- A TZID parameter may differ in case or quoting from the TZID it refers to.
--
-- [RFC 5545 section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- An individual "VTIMEZONE" calendar component MUST be specified for
-- each unique "TZID" parameter value specified in the iCalendar
-- object.
-- @
--
-- [RFC 5545 section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
--
-- @
-- Purpose:  This property specifies the text value that uniquely
--    identifies the "VTIMEZONE" calendar component in the scope of an
--    iCalendar object.
-- @
withTimeZonesFor :: Calendar -> Gen Calendar
withTimeZonesFor generated = do
  timeZones <-
    if null (calendarTimeZones generated) && not (S.null (calendarTimeZoneIdentifierParams generated))
      then NE.toList <$> genValid
      else pure (calendarTimeZones generated)
  let calendar = generated {calendarTimeZones = nubOrdOn (tzidParam . timeZoneId) timeZones}
  let referred = S.toList (calendarTimeZoneIdentifierParams calendar)
  let timeZoneIdentifiers = map timeZoneId (calendarTimeZones calendar)
  chosen <- case NE.nonEmpty timeZoneIdentifiers of
    Nothing -> pure M.empty
    Just identifiers -> M.fromList . zip referred <$> vectorOf (length referred) (elements (NE.toList identifiers) >>= genReferringVariant)
  -- Two time zones can become the same one, whose date-times can be compared.
  pure $
    withFittingAlarms . runIdentity $
      traverseCalendarTimeZones (\tzid -> Identity (M.lookup tzid chosen)) calendar
        >>= omitCalendarEndsNotLater (const (pure ()))

-- | Keep only the alarms that fit the start and the end of their component,
-- after a change to those.
withFittingAlarms :: Calendar -> Calendar
withFittingAlarms calendar =
  let fits :: Set AlarmTriggerRelationship -> Alarm -> Bool
      fits anchors alarm = validationIsValid $ validateAlarmAnchors anchors [alarm]
   in calendar
        { calendarEvents = map (\event -> event {eventAlarms = filter (fits (eventAlarmAnchors event)) (eventAlarms event)}) (calendarEvents calendar),
          calendarTodos = map (\todo -> todo {todoAlarms = filter (fits (todoAlarmAnchors todo)) (todoAlarms todo)}) (calendarTodos calendar)
        }

-- | A TZID parameter value that refers to a VTIMEZONE with the given TZID.
-- Unquoted values refer to it whatever their case, and quoted ones may quote
-- it needlessly.
genReferringVariant :: TimeZoneIdentifier -> Gen TimeZoneIdentifierParam
genReferringVariant identifier = do
  changeCase <- elements [id, T.toUpper, T.toLower]
  let candidates =
        [ TimeZoneIdentifierParam (ParamValueUnquoted (CI.mk (changeCase (unTimeZoneIdentifier identifier)))),
          TimeZoneIdentifierParam (ParamValueQuoted (unTimeZoneIdentifier identifier))
        ]
  elements $ tzidParam identifier : filter (\param -> isValid param && timeZoneIdentifierParamRefersTo param identifier) candidates

fixUntilCount :: DateTimeStart -> RecurrenceRule -> Gen RecurrenceRule
fixUntilCount dateTimeStart rrule =
  case recurrenceRuleUntilCount rrule of
    Just (Left u) ->
      let updateUntil u' = rrule {recurrenceRuleUntilCount = Just $ Left u'}
       in case dateTimeStart of
            DateTimeStartDate _ -> case u of
              UntilDate _ -> pure rrule
              UntilDateTimeFloating _ -> updateUntil . UntilDate <$> genValid
              UntilDateTimeUTC _ -> updateUntil . UntilDate <$> genValid
            DateTimeStartDateTime dt -> case (dt, u) of
              (DateTimeFloating _, UntilDate _) ->
                updateUntil . UntilDateTimeFloating <$> genValid
              (DateTimeFloating _, UntilDateTimeUTC _) ->
                updateUntil . UntilDateTimeFloating <$> genValid
              (DateTimeUTC _, UntilDate _) -> do
                ut <- genValid
                pure $ updateUntil $ UntilDateTimeUTC ut
              (DateTimeZoned _ _, UntilDate _) -> do
                ut <- genValid
                pure $ updateUntil $ UntilDateTimeUTC ut
              (DateTimeUTC _, UntilDateTimeFloating _) -> do
                ut <- genValid
                pure $ updateUntil $ UntilDateTimeUTC ut
              (DateTimeZoned _ _, UntilDateTimeFloating _) -> do
                ut <- genValid
                pure $ updateUntil $ UntilDateTimeUTC ut
              _ -> pure rrule
    _ -> pure rrule

fixObservanceUntilCount :: RecurrenceRule -> Gen RecurrenceRule
fixObservanceUntilCount rrule =
  let withUTCUntil :: Gen RecurrenceRule
      withUTCUntil = do
        ut <- genValid
        pure $ rrule {recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC ut}
   in case recurrenceRuleUntilCount rrule of
        Just (Left (UntilDateTimeUTC _)) -> pure rrule
        Just (Left (UntilDateTimeFloating _)) -> withUTCUntil
        Just (Left (UntilDate _)) -> withUTCUntil
        Just (Right _) -> pure rrule
        Nothing -> pure rrule

instance GenValid Event where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    (propertiesSize, alarmsSize) <- sized genSplit
    withoutAlarms <- resize propertiesSize genEventWithoutAlarms
    alarms <- resize alarmsSize $ genListOf $ genAlarmFor $ eventAlarmAnchors withoutAlarms
    pure withoutAlarms {eventAlarms = alarms}

-- | What the alarms of an event can be relative to
eventAlarmAnchors :: Event -> Set AlarmTriggerRelationship
eventAlarmAnchors event = alarmAnchors (eventDateTimeStart event) (eventDateTimeEndDuration event)

genEventWithoutAlarms :: Gen Event
genEventWithoutAlarms = do
  eventDateTimeStamp <- genValid
  eventUID <- genValid
  eventDateTimeStart <- genValid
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
  eventRecurrenceIdentifier <- genValid
  eventRecurrenceRules <- case eventDateTimeStart of
    Nothing -> pure S.empty
    Just dtstart -> genSetOf $ genValid >>= fixUntilCount dtstart

  eventDateTimeEndDuration <- case eventDateTimeStart of
    Nothing -> genEndOrDuration
    Just dtstart ->
      genEndOrDuration `suchThatMap` \case
        Nothing -> Just Nothing
        Just (Left end) -> Just . Left . dateTimeEndFromEither . withEndFormOf dtstart <$> fixEndValueType dtstart (dateTimeEndToEither end)
        Just (Right duration) -> Just (Just (Right duration))
  eventAttachments <- genValid
  eventAttendees <- genValid
  eventCategories <- genValid
  eventComments <- genValid
  eventContacts <- genValid
  eventExceptionDateTimes <- genValid
  eventRequestStatuses <- genValid
  eventRelatedTos <- genValid
  eventResources <- genValid
  eventRecurrenceDateTimes <- genValid
  eventColor <- genValid
  eventConferences <- genValid
  eventImages <- genValid
  eventConcepts <- genValid
  eventLinks <- genValid
  eventReferenceIdentifiers <- genValid
  eventOtherProperties <- genOtherProperties
  let eventAlarms = []
  pure $ runIdentity $ omitEventEndNotLater (const (pure ())) Event {..}

-- | The end or the DURATION of an event or a to-do, if any
genEndOrDuration :: (GenValid end) => Gen (Maybe (Either end Duration))
genEndOrDuration = genMaybe $ oneof [Left <$> genValid, Right <$> genPositiveDuration]

-- | Make an end floating exactly when its start is.
withEndFormOf :: DateTimeStart -> Either Date DateTime -> Either Date DateTime
withEndFormOf start = \case
  Left date -> Left date
  Right end -> Right $ case start of
    DateTimeStartDate _ -> end
    DateTimeStartDateTime (DateTimeFloating _) -> case end of
      DateTimeFloating _ -> end
      DateTimeUTC ut -> DateTimeFloating (wholeUTCToLocalTime utc ut)
      DateTimeZoned _ lt -> DateTimeFloating lt
    DateTimeStartDateTime (DateTimeUTC _) -> case end of
      DateTimeFloating lt -> DateTimeUTC (wholeLocalTimeToUTC utc lt)
      DateTimeUTC _ -> end
      DateTimeZoned _ _ -> end
    DateTimeStartDateTime (DateTimeZoned tzid _) -> case end of
      DateTimeFloating lt -> DateTimeZoned tzid lt
      DateTimeUTC _ -> end
      DateTimeZoned _ _ -> end

instance GenValid Todo where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    (propertiesSize, alarmsSize) <- sized genSplit
    withoutAlarms <- resize propertiesSize genTodoWithoutAlarms
    alarms <- resize alarmsSize $ genListOf $ genAlarmFor $ todoAlarmAnchors withoutAlarms
    pure withoutAlarms {todoAlarms = alarms}

-- | What the alarms of a to-do can be relative to
todoAlarmAnchors :: Todo -> Set AlarmTriggerRelationship
todoAlarmAnchors todo = alarmAnchors (todoDateTimeStart todo) (todoDateTimeDueDuration todo)

genTodoWithoutAlarms :: Gen Todo
genTodoWithoutAlarms = do
  todoDateTimeStamp <- genValid
  todoUID <- genValid

  todoClassification <- genValid
  todoCompleted <- genValid
  todoCreated <- genValid
  todoDescription <- genValid
  todoDateTimeStart <- genValid
  todoGeographicPosition <- genValid
  todoLastModified <- genValid
  todoLocation <- genValid
  todoOrganizer <- genValid
  todoPercentComplete <- genValid
  todoPriority <- genValid
  todoRecurrenceIdentifier <- genValid
  todoSequenceNumber <- genValid
  todoStatus <- genValid
  todoSummary <- genValid
  todoURL <- genValid

  todoRecurrenceRules <- case todoDateTimeStart of
    Nothing -> pure S.empty
    Just dtstart -> genSetOf $ genValid >>= fixUntilCount dtstart

  todoDateTimeDueDuration <- case todoDateTimeStart of
    Nothing -> genEndOrDuration
    Just dtstart ->
      genEndOrDuration `suchThatMap` \case
        Nothing -> Just Nothing
        Just (Left due) -> Just . Left . dateTimeDueFromEither . withEndFormOf dtstart <$> fixEndValueType dtstart (dateTimeDueToEither due)
        Just (Right duration) -> Just (Just (Right duration))

  todoAttachments <- genValid
  todoAttendees <- genValid
  todoCategories <- genValid
  todoComments <- genValid
  todoContacts <- genValid
  todoExceptionDateTimes <- genValid
  todoRequestStatusses <- genValid
  todoRelatedTos <- genValid
  todoResources <- genValid
  todoRecurrenceDateTimes <- genValid
  todoColor <- genValid
  todoConferences <- genValid
  todoImages <- genValid
  todoConcepts <- genValid
  todoLinks <- genValid
  todoReferenceIdentifiers <- genValid
  todoOtherProperties <- genOtherProperties

  let todoAlarms = []
  pure $ runIdentity $ omitTodoDueNotLater (const (pure ())) Todo {..}

instance GenValid Journal where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    journalDateTimeStamp <- genValid
    journalUID <- genValid

    journalClassification <- genValid
    journalCreated <- genValid
    journalDateTimeStart <- genValid
    journalLastModified <- genValid
    journalOrganizer <- genValid
    journalRecurrenceIdentifier <- genValid
    journalSequenceNumber <- genValid
    journalStatus <- genValid
    journalSummary <- genValid
    journalURL <- genValid

    journalRecurrenceRules <- case journalDateTimeStart of
      Nothing -> pure S.empty
      Just dtstart -> genSetOf $ genValid >>= fixUntilCount dtstart

    journalAttachments <- genValid
    journalAttendees <- genValid
    journalCategories <- genValid
    journalComments <- genValid
    journalContacts <- genValid
    journalDescriptions <- genValid
    journalExceptionDateTimes <- genValid
    journalRelatedTos <- genValid
    journalRecurrenceDateTimes <- genValid
    journalRequestStatusses <- genValid
    journalColor <- genValid
    journalImages <- genValid
    journalConcepts <- genValid
    journalLinks <- genValid
    journalReferenceIdentifiers <- genValid
    journalOtherProperties <- genOtherProperties

    pure Journal {..}

instance GenValid FreeBusy where
  shrinkValid = shrinkValidFieldByField
  genValid = runIdentity . omitFreeBusyEndNotLater (const (pure ())) <$> genValidStructurallyWithoutExtraChecking

-- | An alarm whose trigger is absolute, or relative to one of these
genAlarmFor :: Set AlarmTriggerRelationship -> Gen Alarm
genAlarmFor anchors = do
  alarm <- genValid
  trigger <- genTriggerFor anchors
  pure alarm {alarmTrigger = trigger}

genTriggerFor :: Set AlarmTriggerRelationship -> Gen Trigger
genTriggerFor anchors =
  oneof $
    (TriggerDateTime <$> genValid)
      : [TriggerDuration relationship <$> genValid | relationship <- S.toList anchors]

instance GenValid Alarm where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    alarmAction <- genValid
    alarmTrigger <- genValid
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
    alarmOtherProperties <- genOtherProperties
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
  genValid = do
    observanceDateTimeStart <- genValid
    observanceTimeZoneOffsetTo <- genValid
    observanceTimeZoneOffsetFrom <- genValid
    observanceRecurrenceRules <- genSetOf $ genValid >>= fixObservanceUntilCount

    observanceComment <- genValid
    observanceExceptionDateTimes <- genValid
    observanceRecurrenceDateTimes <- genSetOf (RecurrenceDateTimes . DateTimesFloating . NES.fromList <$> genNonEmptyOf genValid)
    observanceTimeZoneName <- genValid
    observanceRelatedTos <- genValid
    observanceConcepts <- genValid
    observanceLinks <- genValid
    observanceReferenceIdentifiers <- genValid
    observanceOtherProperties <- genOtherProperties

    pure Observance {..}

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
  genValid = genWithSubcomponents (S.fromList . NE.toList <$> genValid) $ \timeZoneObservances -> do
    timeZoneId <- genValid
    timeZoneLastModified <- genValid
    timeZoneURL <- genValid
    timeZoneRelatedTos <- genValid
    timeZoneConcepts <- genValid
    timeZoneLinks <- genValid
    timeZoneReferenceIdentifiers <- genValid
    timeZoneOtherProperties <- genOtherProperties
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

genOtherProperties :: Gen (Map ContentLineName (NonEmpty OtherProperty))
genOtherProperties =
  oneof
    [ pure M.empty,
      genValid `suchThat` (validationIsValid . validateOtherProperties)
    ]
