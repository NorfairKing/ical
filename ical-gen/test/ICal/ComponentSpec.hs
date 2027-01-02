{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.ComponentSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Exception (displayException)
import Control.Monad (forM_)
import qualified Data.DList as DList
import Data.List (tails)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing, mapMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Time (fromGregorian)
import ICal.Component
import ICal.Component.Gen
import ICal.ContentLine (ParamValue (..), mkSimpleContentLineValue)
import ICal.ContentLine.Gen
import ICal.Parameter (AlarmTriggerRelationship (..), Language (..), RecurrenceIdentifierRange (..), TimeZoneIdentifierParam (..))
import ICal.Property (DateTimeEnd (..), DateTimeStamp (..), DateTimeStart (..), Description (..), Name (..), ProductIdentifier (..), RecurrenceIdentifier (..), TimeZoneIdentifier (..), TimeZoneOffsetFrom (..), TimeZoneOffsetTo (..), Trigger (..), UID (..), makeDescription, makeName, timeZoneIdentifierParamRefersTo, timeZoneIdentifierParamsReferToSame)
import ICal.Property.Gen
import ICal.PropertyType (Date (..), DateTime (..), Frequency (..), RecurrenceRule (..), UTCOffset (..), Until (..), makeRecurrenceRule, utcOffsetLocalTimeToUTC)
import ICal.WholeTime (WholeLocalTime (..), WholeTimeOfDay (..), WholeUTCTime (..), wholeMidnight)
import Test.QuickCheck (checkCoverage, choose, cover, forAll, resize)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "ComponentName" $ do
    genValidSpec @ComponentName
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    --   iana-token    = 1*(ALPHA / DIGIT / "-")
    -- @
    it "is not valid with a character outside of ASCII" $
      shouldBeInvalid (ComponentName "VFREEBU\383Y")
    it "is not valid with a space" $
      shouldBeInvalid (ComponentName "NOT A TOKEN")
    it "is not valid when empty" $
      shouldBeInvalid (ComponentName "")
  describe "Component" $ do
    genValidSpec @Component
    it "shrinks a property with a name that starts with BEGIN to valid components" $
      forM_
        ( shrinkValid
            Component
              { componentProperties = M.singleton "BEGINX" (mkSimpleContentLineValue "a" :| []),
                componentSubcomponents = M.empty
              }
        )
        shouldBeValid
    it "is not valid with a property that starts or ends a component" $ do
      let withProperty name =
            Component
              { componentProperties = M.singleton name (mkSimpleContentLineValue "VEVENT" :| []),
                componentSubcomponents = M.empty
              }
      shouldBeInvalid (withProperty "BEGIN")
      shouldBeInvalid (withProperty "END")
    it "roundtrips through content lines" $
      forAllValid $ \name ->
        forAllValid $ \component -> do
          let rendered = DList.toList $ renderGeneralComponent name component
          context (T.unpack (renderContentLines rendered)) $ do
            parsed <- shouldConform $ parseGeneralComponent rendered
            parsed `shouldBe` (name, component)

  describe "Calendar" $ do
    genValidSpec @Calendar
    it "is often generated with components that depend on each other" $
      checkCoverage $
        forAll (resize 30 genValid) $ \calendar -> do
          let tzids = S.toList (calendarTimeZoneIdentifierParams calendar)
          let variants = [() | (tzid1 : others) <- tails tzids, tzid2 <- others, timeZoneIdentifierParamsReferToSame tzid1 tzid2]
          let events = calendarEvents calendar
          let overridesOfSeries =
                [ ()
                | override <- events,
                  isJust (eventRecurrenceIdentifier override),
                  series <- events,
                  isNothing (eventRecurrenceIdentifier series),
                  eventUID series == eventUID override
                ]
          let endsBesideZonedStart =
                [ (startZone, end)
                | event <- events,
                  Just (DateTimeStartDateTime (DateTimeZoned startZone _)) <- [eventDateTimeStart event],
                  Just (Left (DateTimeEndDateTime end)) <- [eventDateTimeEndDuration event]
                ]
          let endsInUTC = [() | (_, DateTimeUTC _) <- endsBesideZonedStart]
          let endsInAnotherTimeZone =
                [ ()
                | (startZone, DateTimeZoned endZone _) <- endsBesideZonedStart,
                  not (timeZoneIdentifierParamsReferToSame startZone endZone)
                ]
          let relationships =
                [ relationship
                | event <- events,
                  alarm <- eventAlarms event,
                  TriggerDuration relationship _ <- [alarmTrigger alarm]
                ]
          cover 30 (isJust (calendarMethod calendar)) "a METHOD" $
            cover 5 (not (null variants)) "two ways to refer to one time zone" $
              cover 5 (not (null overridesOfSeries)) "an override of a series" $
                cover 0.2 (not (null endsInUTC)) "an end in UTC beside a start in a time zone" $
                  cover 0.2 (not (null endsInAnotherTimeZone)) "an end in another time zone than the start" $
                    cover 10 (AlarmTriggerRelationshipStart `elem` relationships) "an alarm relative to the start" $
                      cover 5 (AlarmTriggerRelationshipEnd `elem` relationships) "an alarm relative to the end" $
                        shouldBeValid calendar
    it "is sometimes generated with a component that it has no field for" $
      checkCoverage $
        forAll (resize 30 genValid) $ \calendar ->
          cover 5 (not (M.null (calendarOtherComponents calendar))) "in the calendar" $
            cover 5 (not (all (M.null . eventOtherComponents) (calendarEvents calendar))) "in an event" $
              shouldBeValid calendar
    componentSpec @Calendar
    it "makes the RECURRENCE-ID of a event match its series, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \seriesStart ->
            forAllValid $ \start ->
              forAllValid $ \recurrenceIdentifier -> do
                let series = (makeEvent uid stamp) {eventDateTimeStart = Just seriesStart}
                let override =
                      (makeEvent uid stamp)
                        { eventDateTimeStart = Just start,
                          eventRecurrenceIdentifier = Just recurrenceIdentifier
                        }
                let calendar = (makeCalendar (ProductIdentifier "Example")) {calendarEvents = [override, series]}
                parsed <- shouldConformLenient (componentP (componentB calendar) :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Calendar)
                shouldBeValid parsed
                reparsed <- shouldConformStrict (componentP (componentB parsed) :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Calendar)
                reparsed `shouldBe` parsed
    it "makes the RECURRENCE-ID of a todo match its series, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \seriesStart ->
            forAllValid $ \start ->
              forAllValid $ \recurrenceIdentifier -> do
                let series = (makeTodo uid stamp) {todoDateTimeStart = Just seriesStart}
                let override =
                      (makeTodo uid stamp)
                        { todoDateTimeStart = Just start,
                          todoRecurrenceIdentifier = Just recurrenceIdentifier
                        }
                let calendar = (makeCalendar (ProductIdentifier "Example")) {calendarTodos = [override, series]}
                parsed <- shouldConformLenient (componentP (componentB calendar) :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Calendar)
                shouldBeValid parsed
                reparsed <- shouldConformStrict (componentP (componentB parsed) :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Calendar)
                reparsed `shouldBe` parsed
    it "makes the RECURRENCE-ID of a journal match its series, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \seriesStart ->
            forAllValid $ \start ->
              forAllValid $ \recurrenceIdentifier -> do
                let series = (makeJournal uid stamp) {journalDateTimeStart = Just seriesStart}
                let override =
                      (makeJournal uid stamp)
                        { journalDateTimeStart = Just start,
                          journalRecurrenceIdentifier = Just recurrenceIdentifier
                        }
                let calendar = (makeCalendar (ProductIdentifier "Example")) {calendarJournals = [override, series]}
                parsed <- shouldConformLenient (componentP (componentB calendar) :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Calendar)
                shouldBeValid parsed
                reparsed <- shouldConformStrict (componentP (componentB parsed) :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Calendar)
                reparsed `shouldBe` parsed

    it "is not valid with a RECURRENCE-ID in another form than the DTSTART of its series" $ do
      let day = fromGregorian 2020 01 01
      let stamp = DateTimeStamp (WholeUTCTime day 0)
      let start = Just (DateTimeStartDate (Date day))
      let recurrenceIdentifier = Just (RecurrenceIdentifierDateTime Nothing (DateTimeFloating (WholeLocalTime day wholeMidnight)))
      let event = makeEvent (UID "0") stamp
      shouldBeInvalid
        (makeCalendar (ProductIdentifier "Example"))
          { calendarEvents =
              [ event
                  { eventDateTimeStart = start,
                    eventRecurrenceIdentifier = recurrenceIdentifier
                  },
                event {eventDateTimeStart = start}
              ]
          }
      let todo = makeTodo (UID "0") stamp
      shouldBeInvalid
        (makeCalendar (ProductIdentifier "Example"))
          { calendarTodos =
              [ todo
                  { todoDateTimeStart = start,
                    todoRecurrenceIdentifier = recurrenceIdentifier
                  },
                todo {todoDateTimeStart = start}
              ]
          }
      let journal = makeJournal (UID "0") stamp
      shouldBeInvalid
        (makeCalendar (ProductIdentifier "Example"))
          { calendarJournals =
              [ journal
                  { journalDateTimeStart = start,
                    journalRecurrenceIdentifier = recurrenceIdentifier
                  },
                journal {journalDateTimeStart = start}
              ]
          }
    it "keeps an override that equals another one" $ do
      let day = fromGregorian 2020 01 01
      let stamp = DateTimeStamp (WholeUTCTime day 0)
      let recurrenceIdentifier = Just (RecurrenceIdentifierDate Nothing (Date day))
      let event =
            (makeEvent (UID "0") stamp)
              { eventDateTimeStart = Just (DateTimeStartDate (Date day)),
                eventRecurrenceIdentifier = recurrenceIdentifier
              }
      let withEvents = (makeCalendar (ProductIdentifier "Example")) {calendarEvents = [event, event]}
      runConformStrict (componentP (componentB withEvents)) `shouldBe` Right withEvents
      let todo = (makeTodo (UID "0") stamp) {todoRecurrenceIdentifier = recurrenceIdentifier}
      let withTodos = (makeCalendar (ProductIdentifier "Example")) {calendarTodos = [todo, todo]}
      runConformStrict (componentP (componentB withTodos)) `shouldBe` Right withTodos
      let journal = (makeJournal (UID "0") stamp) {journalRecurrenceIdentifier = recurrenceIdentifier}
      let withJournals = (makeCalendar (ProductIdentifier "Example")) {calendarJournals = [journal, journal]}
      runConformStrict (componentP (componentB withJournals)) `shouldBe` Right withJournals
    it "gives the second of two series with the same UID a new one when an override is between them" $ do
      let startOn day = Just (DateTimeStartDate (Date (fromGregorian 2020 01 day)))
      let event = makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
      let first = event {eventDateTimeStart = startOn 1}
      let override =
            event
              { eventDateTimeStart = startOn 2,
                eventRecurrenceIdentifier = Just (RecurrenceIdentifierDate Nothing (Date (fromGregorian 2020 01 01)))
              }
      let second = event {eventDateTimeStart = startOn 3}
      let calendar = (makeCalendar (ProductIdentifier "Example")) {calendarEvents = [first, override, second]}
      runConformLenient (componentP (componentB calendar))
        `shouldBe` Right
          ( calendar {calendarEvents = [first, override, second {eventUID = UID "0-2"}]},
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorDuplicateUIDReplaced (UID "0") (UID "0-2")],
                notesWarnings = []
              }
          )
    describe "RECURRENCE-ID of an event in another form than the DTSTART of its series" $ do
      let day = fromGregorian 2020 01 03
      let seriesDay = fromGregorian 2020 01 01
      let time = WholeTimeOfDay 10 00 00
      let seriesTime = WholeTimeOfDay 18 00 00
      let onDate = RecurrenceIdentifierDate (Just RecurrenceIdentifierRangeThisAndFuture) (Date day)
      let at = RecurrenceIdentifierDateTime (Just RecurrenceIdentifierRangeThisAndFuture)
      let floating = at (DateTimeFloating (WholeLocalTime day time))
      let inUTC = at (DateTimeUTC (WholeUTCTime day 36000))
      let zoned = at (DateTimeZoned "A" (WholeLocalTime day time))
      let identifiers = [onDate, floating, inUTC, zoned]
      let zeroOffset = UTCOffset 0
      let observances =
            S.singleton $
              TimeZoneObservanceStandard $
                Standard $
                  makeObservance (WholeLocalTime seriesDay wholeMidnight) (TimeZoneOffsetFrom zeroOffset) (TimeZoneOffsetTo zeroOffset)
      let event = makeEvent (UID "0") (DateTimeStamp (WholeUTCTime seriesDay 0))
      let parsedIdentifiers seriesStart recurrenceIdentifiers = do
            let series = event {eventDateTimeStart = Just seriesStart}
            let overrides = map (\identifier -> series {eventRecurrenceIdentifier = Just identifier}) recurrenceIdentifiers
            let calendar =
                  (makeCalendar (ProductIdentifier "Example"))
                    { calendarEvents = series : overrides,
                      calendarTimeZones = map (\name -> makeTimeZone (TimeZoneIdentifier name) observances) ["A", "B"]
                    }
            parsed <- shouldConformLenient (componentP (componentB calendar) :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Calendar)
            pure $ mapMaybe eventRecurrenceIdentifier (calendarEvents parsed)
      it "names the instance that a time in UTC names, whichever offset the series had before it lost its time zone" $
        forAll (choose (negate (10 * 3600), 14 * 3600 - 1)) $ \offset ->
          forAllValid $ \timeOfDay -> do
            let inUTCOf = RecurrenceIdentifierDateTime Nothing . DateTimeUTC . utcOffsetLocalTimeToUTC (UTCOffset offset)
            let instanceStart = WholeLocalTime day timeOfDay
            parsedIdentifiers (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime seriesDay timeOfDay))) [inUTCOf instanceStart]
              `shouldReturn` [RecurrenceIdentifierDateTime Nothing (DateTimeFloating instanceStart)]
            parsedIdentifiers (DateTimeStartDate (Date seriesDay)) [inUTCOf (WholeLocalTime day wholeMidnight)]
              `shouldReturn` [RecurrenceIdentifierDate Nothing (Date day)]
      it "keeps the clock time in UTC when the instance would be after the year 9999" $ do
        let lastDay = fromGregorian 9999 12 31
        parsedIdentifiers
          (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime seriesDay time)))
          [at (DateTimeUTC (WholeUTCTime lastDay 82800))]
          `shouldReturn` [at (DateTimeFloating (WholeLocalTime lastDay (WholeTimeOfDay 23 00 00)))]
      it "becomes a date for a series that starts on a date" $
        parsedIdentifiers (DateTimeStartDate (Date seriesDay)) identifiers
          `shouldReturn` [onDate, onDate, onDate, onDate]
      it "becomes a floating time for a series that starts at a floating time" $
        parsedIdentifiers (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime seriesDay seriesTime))) identifiers
          `shouldReturn` [at (DateTimeFloating (WholeLocalTime day seriesTime)), floating, at (DateTimeFloating (WholeLocalTime day seriesTime)), floating]
      it "becomes a time that is not floating for a series that starts at a time in UTC" $
        parsedIdentifiers (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime seriesDay 64800))) identifiers
          `shouldReturn` [at (DateTimeUTC (WholeUTCTime day 64800)), inUTC, inUTC, zoned]
      it "becomes a time that is not floating for a series that starts at a time in a time zone" $
        parsedIdentifiers (DateTimeStartDateTime (DateTimeZoned "B" (WholeLocalTime seriesDay seriesTime))) identifiers
          `shouldReturn` [at (DateTimeZoned "B" (WholeLocalTime day seriesTime)), at (DateTimeZoned "B" (WholeLocalTime day time)), inUTC, zoned]

    it "keeps the last instance when the VTIMEZONE of a DTSTART is missing, whichever offset it had" $
      forAll (choose (negate (12 * 3600), 14 * 3600)) $ \offset -> do
        let timeOfDay = WholeTimeOfDay 10 0 0
        let lastInstance = WholeLocalTime (fromGregorian 2020 01 03) timeOfDay
        let start =
              DateTimeStartDateTime $
                DateTimeZoned
                  (TimeZoneIdentifierParam (ParamValueUnquoted "Missing"))
                  (WholeLocalTime (fromGregorian 2020 01 01) timeOfDay)
        let until_ = UntilDateTimeUTC $ utcOffsetLocalTimeToUTC (UTCOffset offset) lastInstance
        let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
        let event =
              (makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0)))
                { eventDateTimeStart = Just start,
                  eventRecurrenceRules = S.singleton rule
                }
        let calendar = (makeCalendar (ProductIdentifier "Example")) {calendarEvents = [event]}
        parsed <- shouldConformLenient (componentP (componentB calendar) :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Calendar)
        shouldBeValid parsed
        map recurrenceRuleUntilCount (concatMap (S.toList . eventRecurrenceRules) (calendarEvents parsed))
          `shouldSatisfy` \case
            [Just (Left (UntilDateTimeFloating lt))] ->
              lt >= lastInstance && lt < WholeLocalTime (fromGregorian 2020 01 05) timeOfDay
            _ -> False

    -- [RFC 7986 section 5.1](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
    --
    -- @
    -- Conformance:  This property can be specified multiple times in an
    --    iCalendar object.  However, each property MUST represent the name
    --    of the calendar in a different language.
    -- @
    it "is valid with names in different languages" $
      forAllValid $ \event ->
        shouldBeValid $
          (makeCalendar (ProductIdentifier "Example"))
            { calendarEvents =
                [ (makeEvent (eventUID event) (eventDateTimeStamp event))
                    { eventDateTimeStart = Just (DateTimeStartDate (Date (fromGregorian 2020 1 1)))
                    }
                ],
              calendarNames =
                [ makeName "Holidays",
                  (makeName "Days off") {nameLanguage = Just "en"},
                  (makeName "Holidays") {nameLanguage = Just "en-GB"}
                ]
            }
    it "is not valid with two names without a language" $
      forAllValid $ \event ->
        shouldBeInvalid $
          (makeCalendar (ProductIdentifier "Example"))
            { calendarEvents =
                [ (makeEvent (eventUID event) (eventDateTimeStamp event))
                    { eventDateTimeStart = Just (DateTimeStartDate (Date (fromGregorian 2020 1 1)))
                    }
                ],
              calendarNames = [makeName "Holidays", makeName "Days off"]
            }
    it "is not valid with two names in languages that differ in case only" $
      forAllValid $ \event ->
        shouldBeInvalid $
          (makeCalendar (ProductIdentifier "Example"))
            { calendarEvents =
                [ (makeEvent (eventUID event) (eventDateTimeStamp event))
                    { eventDateTimeStart = Just (DateTimeStartDate (Date (fromGregorian 2020 1 1)))
                    }
                ],
              calendarNames =
                [ (makeName "Holidays") {nameLanguage = Just "en-GB"},
                  (makeName "Days off") {nameLanguage = Just "EN-gb"}
                ]
            }

    -- [RFC 7986 section 5.2](https://datatracker.ietf.org/doc/html/rfc7986#section-5.2)
    --
    -- @
    -- Conformance:  This property can be specified multiple times in an
    --    iCalendar object.  However, each property MUST represent the
    --    description of the calendar in a different language.
    -- @
    it "is not valid with two descriptions in the same language" $
      forAllValid $ \event ->
        shouldBeInvalid $
          (makeCalendar (ProductIdentifier "Example"))
            { calendarEvents =
                [ (makeEvent (eventUID event) (eventDateTimeStamp event))
                    { eventDateTimeStart = Just (DateTimeStartDate (Date (fromGregorian 2020 1 1)))
                    }
                ],
              calendarDescriptions =
                [ (makeDescription "Holidays") {descriptionLanguage = Just "en"},
                  (makeDescription "Days off") {descriptionLanguage = Just (Language (ParamValueQuoted "EN"))}
                ]
            }

    describe "components that it has no field for" $ do
      let component =
            Component
              { componentProperties = M.singleton "X-A" (mkSimpleContentLineValue "a" :| []),
                componentSubcomponents = M.empty
              }
      let emptyComponent =
            Component
              { componentProperties = M.empty,
                componentSubcomponents = M.empty
              }
      let withComponent name other = (makeCalendar (ProductIdentifier "Example")) {calendarOtherComponents = M.singleton (ComponentName name) (other :| [])}
      let eventWithComponent name = (makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))) {eventOtherComponents = M.singleton (ComponentName name) (component :| [])}
      it "is valid with only such a component" $
        shouldBeValid (withComponent "X-A" component)
      it "is not valid with one that ical knows" $
        shouldBeInvalid (withComponent "VEVENT" component)
      it "is not valid with one whose name is not a token" $
        shouldBeInvalid (withComponent "NOT A TOKEN" component)
      it "is not valid with one without content lines" $
        shouldBeInvalid (withComponent "X-A" emptyComponent)
      it "is valid in an event only if an extension of iCalendar allows it there" $ do
        shouldBeValid (eventWithComponent "VLOCATION")
        shouldBeInvalid (eventWithComponent "X-A")

  describe "genReferringVariant" $ do
    it "gives a valid TZID parameter value that refers to the VTIMEZONE" $
      forAllValid $ \identifier ->
        forAll (genReferringVariant identifier) $ \param -> do
          shouldBeValid param
          timeZoneIdentifierParamRefersTo param identifier `shouldBe` True
    it "changes the case or adds quotes" $
      checkCoverage $
        forAll (genReferringVariant (TimeZoneIdentifier "Europe/Zurich")) $ \param ->
          cover 10 (show param == show (TimeZoneIdentifierParam (ParamValueUnquoted "EUROPE/ZURICH"))) "another case" $
            cover 10 (show param == show (TimeZoneIdentifierParam (ParamValueQuoted "Europe/Zurich"))) "quoted" $
              timeZoneIdentifierParamRefersTo param (TimeZoneIdentifier "Europe/Zurich") `shouldBe` True

  describe "timeZoneIdentifierParamsReferToSame" $ do
    let unquoted = TimeZoneIdentifierParam . ParamValueUnquoted
    let quoted = TimeZoneIdentifierParam . ParamValueQuoted
    it "ignores the case of unquoted values" $ do
      timeZoneIdentifierParamsReferToSame (unquoted "a") (unquoted "A") `shouldBe` True
      timeZoneIdentifierParamsReferToSame (unquoted "a") (unquoted "b") `shouldBe` False
    it "ignores the case of a quoted value and an unquoted one" $ do
      timeZoneIdentifierParamsReferToSame (quoted "a") (unquoted "A") `shouldBe` True
      timeZoneIdentifierParamsReferToSame (quoted "a") (unquoted "b") `shouldBe` False
      timeZoneIdentifierParamsReferToSame (unquoted "a") (quoted "b") `shouldBe` False
    it "tells quoted values that differ in case apart" $ do
      timeZoneIdentifierParamsReferToSame (quoted "a") (quoted "a") `shouldBe` True
      timeZoneIdentifierParamsReferToSame (quoted "a") (quoted "A") `shouldBe` False
    it "does not depend on the order of its arguments" $
      forAllValid $ \param1 ->
        forAllValid $ \param2 ->
          timeZoneIdentifierParamsReferToSame param1 param2 `shouldBe` timeZoneIdentifierParamsReferToSame param2 param1
    it "holds for two values that refer to the same time zone" $
      forAllValid $ \identifier ->
        forAll (genReferringVariant identifier) $ \param1 ->
          forAll (genReferringVariant identifier) $ \param2 ->
            timeZoneIdentifierParamsReferToSame param1 param2 `shouldBe` True

  describe "timeZoneIdentifierParamRefersTo" $ do
    it "ignores case without quotes" $ do
      timeZoneIdentifierParamRefersTo "a" (TimeZoneIdentifier "A") `shouldBe` True
      timeZoneIdentifierParamRefersTo "a" (TimeZoneIdentifier "B") `shouldBe` False
    it "respects case with quotes" $ do
      timeZoneIdentifierParamRefersTo (TimeZoneIdentifierParam (ParamValueQuoted "A")) (TimeZoneIdentifier "A") `shouldBe` True
      timeZoneIdentifierParamRefersTo (TimeZoneIdentifierParam (ParamValueQuoted "a")) (TimeZoneIdentifier "A") `shouldBe` False

  describe "calendarTimeZoneMap" $
    it "finds the time zone of every date-time in a calendar" $
      forAllValid $ \calendar ->
        forAllValid $ \event ->
          forAllValid $ \observances -> do
            let timeZones = [makeTimeZone (TimeZoneIdentifier "A") observances, makeTimeZone (TimeZoneIdentifier "B") observances]
            let zonedEvent tzid =
                  (makeEvent (eventUID event) (eventDateTimeStamp event))
                    { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeZoned tzid (WholeLocalTime (fromGregorian 2020 1 1) wholeMidnight)))
                    }
            calendarTimeZoneMap
              (makeCalendar (calendarProductIdentifier calendar))
                { calendarEvents = [zonedEvent "a", zonedEvent "B"],
                  calendarTimeZones = timeZones
                }
              `shouldBe` M.fromList (zip ["a", "B"] timeZones)

  describe "namedComponentP" $
    -- [check:tag CalendarParseErrorComponentIncorrectName] Make sure that this still reaches the error.
    it "refuses a component with another name" $
      forAllValid $ \component ->
        runConformLenient (namedComponentP (ComponentName "VEVENT") component :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Alarm)
          `shouldBe` Left (CalendarParseErrorComponentIncorrectName (ComponentName "VEVENT") (ComponentName "VALARM"))

  describe "displayException" $ do
    it "renders a component with the wrong name the same way as before" $
      pureGoldenStringFile "test_resources/error/calendar-parse-error.txt" $
        displayException (CalendarParseErrorComponentIncorrectName (ComponentName "VEVENT") (ComponentName "VALARM"))
    it "renders trailing content lines the same way as before" $
      pureGoldenStringFile "test_resources/error/calendar-parse-fixable-error.txt" $
        displayException (CalendarParseFixableErrorTrailingContentLinesOmitted (pure "SUMMARY:after the end"))
