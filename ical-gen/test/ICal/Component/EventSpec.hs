{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.EventSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad (forM_, when)
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (fromGregorian)
import ICal
import ICal.Component.Gen
import ICal.PropertyType.Duration.Gen (genPositiveDuration)
import Path
import Test.QuickCheck (checkCoverage, cover, forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Event" $ do
    genValidSpec @Event
    it "generates events without unknown properties" $
      checkCoverage $
        forAllValid $ \event ->
          cover 20 (M.null (eventOtherProperties event)) "no unknown properties" True
    componentSpec @Event

    -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
    --
    -- @
    -- Purpose:  This property specifies a positive duration of time.
    -- @
    it "refuses exactly the DURATIONs that are not positive, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \duration -> do
            let event = (makeEvent uid stamp) {eventDateTimeEndDuration = Just (Right duration)}
            case runConformStrict (parseComponentFromText @Event (renderComponentText event)) of
              Left _ -> shouldBeInvalid event
              Right parsed -> do
                shouldBeValid parsed
                parsed `shouldBe` event

    -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
    --
    -- @
    -- Furthermore, this property MUST be specified as a date
    -- with local time if and only if the "DTSTART" property is also
    -- specified as a date with local time.
    -- @
    it "accepts a DTEND only if it is floating exactly when the DTSTART is, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \end -> do
              let isFloating :: DateTime -> Bool
                  isFloating = \case
                    DateTimeFloating _ -> True
                    DateTimeUTC _ -> False
                    DateTimeZoned _ _ -> False
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = Just (DateTimeStartDateTime start),
                        eventDateTimeEndDuration = Just (Left (DateTimeEndDateTime end))
                      }
              case runConformStrict (parseComponentFromText @Event (renderComponentText event)) of
                Left _ -> shouldBeInvalid event
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` event
                  isFloating end `shouldBe` isFloating start
    it "makes any DTEND fit the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \end -> do
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = Just (DateTimeStartDateTime start),
                        eventDateTimeEndDuration = Just (Left (DateTimeEndDateTime end))
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Event $ renderComponentText event
              shouldBeValid parsed
              eventDateTimeStart parsed `shouldBe` eventDateTimeStart event

    -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
    --
    -- @
    -- If the trigger is set relative to START, then the "DTSTART"
    -- property MUST be present in the associated "VEVENT" or "VTODO"
    -- calendar component.
    -- @
    it "refuses exactly the alarms without the start or end that they are relative to, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          -- A valid event has a start and an end that fit together.
          forAllValid $ \other ->
            forAllValid $ \triggers -> do
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = eventDateTimeStart other,
                        eventDateTimeEndDuration = eventDateTimeEndDuration other,
                        eventAlarms = map makeAudioAlarm triggers
                      }
              case runConformStrict (parseComponentFromText @Event (renderComponentText event)) of
                Left _ -> shouldBeInvalid event
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` event

    -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
    --
    -- @
    -- When the "DURATION" property relates to a
    -- "DTSTART" property that is specified as a DATE value, then the
    -- "DURATION" property MUST be specified as a "dur-day" or "dur-week"
    -- value.
    -- @
    it "refuses exactly the DURATIONs that do not match the DTSTART, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAll genPositiveDuration $ \duration -> do
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = Just start,
                        eventDateTimeEndDuration = Just (Right duration)
                      }
              case runConformStrict (parseComponentFromText @Event (renderComponentText event)) of
                Left _ -> shouldBeInvalid event
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` event
    it "makes the DURATION match the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAll genPositiveDuration $ \duration -> do
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = Just start,
                        eventDateTimeEndDuration = Just (Right duration)
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Event $ renderComponentText event
              shouldBeValid parsed
              reparsed <- shouldConformStrict $ parseComponentFromText @Event $ renderComponentText parsed
              reparsed `shouldBe` parsed
    describe "DURATION beside a DTSTART that is a date" $ do
      let render :: Text -> Text
          render duration =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:20200101T000000Z\r\n",
                "DTSTART;VALUE=DATE:20200101\r\n",
                T.concat ["DURATION:", duration, "\r\n"],
                "UID:duration@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      forM_ ["P1D", "P2D", "P1W"] $ \duration ->
        it (unwords ["accepts", T.unpack duration]) $ do
          event <- shouldConformStrict $ parseComponentFromText @Event $ render duration
          renderComponentText event `shouldBe` render duration
      let repairs :: [(Text, Text)]
          repairs =
            [ ("PT1S", "P1D"),
              ("PT1H", "P1D"),
              ("PT24H", "P1D"),
              ("PT25H", "P2D"),
              ("P1DT0H", "P1D"),
              ("p1dt0h", "P1D"),
              ("P1DT1H", "P2D"),
              ("P1DT24H", "P2D"),
              ("PT24H0M1S", "P2D"),
              ("P18446744073709551615DT1H", "P18446744073709551615D")
            ]
      forM_ repairs $ \(old, new) ->
        it (unwords ["refuses", T.unpack old, "and turns it into", T.unpack new, "when parsing leniently"]) $ do
          case runConformStrict (parseComponentFromText @Event (render old)) of
            Left _ -> pure ()
            Right event -> expectationFailure $ show event
          event <- shouldConformLenient $ parseComponentFromText @Event $ render old
          renderComponentText event `shouldBe` render new
      it "never shortens a DURATION that fits, and adds less than a day, when parsing leniently" $
        forAll genPositiveDuration $ \duration -> do
          event <- shouldConformLenient $ parseComponentFromText @Event $ render (renderDuration duration)
          case eventDateTimeEndDuration event of
            Just (Right new) ->
              when (durationSeconds duration <= toInteger (maxBound :: Word) * secondsPerDay || durationIsWholeDays duration) $ do
                durationSeconds new `shouldSatisfy` (>= durationSeconds duration)
                durationSeconds new `shouldSatisfy` (< durationSeconds duration + secondsPerDay)
            _ -> expectationFailure $ show event
      -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
      --
      -- @
      -- ; Either 'dtend' or 'duration' MAY appear in
      -- ; a 'eventprop', but 'dtend' and 'duration'
      -- ; MUST NOT occur in the same 'eventprop'.
      -- @
      it "only reports that it omitted a DURATION with a time beside a DTEND" $ do
        let withEnd :: Text -> Text
            withEnd duration =
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  "DTSTAMP:20200101T000000Z\r\n",
                  "DTSTART;VALUE=DATE:20200101\r\n",
                  "DTEND;VALUE=DATE:20200103\r\n",
                  duration,
                  "UID:duration@example.com\r\n",
                  "END:VEVENT\r\n"
                ]
        expected <- shouldConformStrict $ parseComponentFromText @Event $ withEnd ""
        runConformLenient (parseComponentFromText @Event (withEnd "DURATION:PT1H\r\n"))
          `shouldBe` Right
            ( expected,
              Notes
                { notesFixableErrors =
                    [ICalParseFixableErrorCalendar (CalendarParseFixableErrorDurationOmittedBesideEnd "DTEND" (DurationTime (DurTime SignPositive 1 0 0)))],
                  notesWarnings = []
                }
            )

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The value of the UNTIL rule part MUST have the same
    -- value type as the "DTSTART" property.
    -- @
    it "refuses exactly the UNTILs that do not match the DTSTART, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \until_ -> do
              let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = Just start,
                        eventRecurrenceRules = S.singleton rule
                      }
              case runConformStrict (parseComponentFromText @Event (renderComponentText event)) of
                Left _ -> shouldBeInvalid event
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` event
    it "makes the UNTIL match the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \until_ -> do
              let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = Just start,
                        eventRecurrenceRules = S.singleton rule
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Event $ renderComponentText event
              shouldBeValid parsed
              reparsed <- shouldConformStrict $ parseComponentFromText @Event $ renderComponentText parsed
              reparsed `shouldBe` parsed
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Furthermore, if the "DTSTART" property is specified as a date with local
    -- time, then the UNTIL rule part MUST also be specified as a date with
    -- local time.
    -- @
    it "refuses a UTC UNTIL with a floating DTSTART, when parsing strictly" $ do
      let rendered =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART:19970902T090000\r\n",
                "RRULE:FREQ=DAILY;UNTIL=19971224T000000Z\r\n",
                "UID:until@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      case runConformStrict (parseComponentFromText @Event rendered) of
        Left _ -> pure ()
        Right event -> expectationFailure $ show event
    it "reads a UTC UNTIL with a floating DTSTART as floating, when parsing leniently" $ do
      expected <-
        shouldConformStrict $
          parseComponentFromText @Event $
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART:19970902T090000\r\n",
                "RRULE:FREQ=DAILY;UNTIL=19971224T000000\r\n",
                "UID:until@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      event <-
        shouldConformLenient $
          parseComponentFromText @Event $
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART:19970902T090000\r\n",
                "RRULE:FREQ=DAILY;UNTIL=19971224T000000Z\r\n",
                "UID:until@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      event `shouldBe` expected
    -- [check:tag CalendarParseErrorEndValueTypeUnfixable] Make sure that this still reaches the error.
    -- [check:tag ICalParseErrorCalendar] Make sure that this still reaches the error.
    it "refuses an end that cannot get the value type of its start, when parsing leniently" $ do
      let rendered =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART;VALUE=DATE:99991230\r\n",
                "DTEND:99991231T120000\r\n",
                "UID:end@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      let start = DateTimeStartDate (Date (fromGregorian 9999 12 30))
      let end = Right (DateTimeFloating (WholeLocalTime (fromGregorian 9999 12 31) (WholeTimeOfDay 12 0 0)))
      case runConformLenient (parseComponentFromText @Event rendered) of
        Left err -> err `shouldBe` ICalParseErrorCalendar (CalendarParseErrorEndValueTypeUnfixable (ContentLineName "DTEND") start end)
        Right event -> expectationFailure $ show event

    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- statvalue-event = "TENTATIVE"    ;Indicates event is tentative.
    --                 / "CONFIRMED"    ;Indicates event is definite.
    --                 / "CANCELLED"    ;Indicates event was cancelled.
    -- ;Status values for a "VEVENT"
    -- @
    forM_ ["TENTATIVE", "CONFIRMED", "CANCELLED"] $ \status ->
      it (unwords ["keeps the status", T.unpack status]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["STATUS:", status, "\r\n"],
                  "UID:status@example.com\r\n",
                  "END:VEVENT\r\n"
                ]
        component <- shouldConformStrict (parseComponentFromText @Event rendered)
        renderComponentText component `shouldBe` rendered
    forM_ ["NEEDS-ACTION", "COMPLETED", "IN-PROCESS", "PENDING", "FAILED", "DRAFT", "FINAL"] $ \status ->
      it (unwords ["refuses the status", T.unpack status, "of another component, when parsing strictly"]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["STATUS:", status, "\r\n"],
                  "UID:status@example.com\r\n",
                  "END:VEVENT\r\n"
                ]
        case runConformStrict (parseComponentFromText @Event rendered) of
          Left _ -> pure ()
          Right event -> expectationFailure $ show event

    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- The parameter values differ depending on whether
    -- they are associated with a group-scheduled "VEVENT", "VTODO", or
    -- "VJOURNAL".  The values MUST match one of the values allowed for
    -- the given calendar component.
    -- @
    forM_ ["ACCEPTED", "DECLINED", "TENTATIVE", "DELEGATED", "X-CUSTOM", "FOO"] $ \status ->
      it (unwords ["keeps the participation status", T.unpack status]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  T.concat ["ATTENDEE", ";PARTSTAT=", status, ":mailto:a@example.com\r\n"],
                  "DTSTAMP:19970610T172345Z\r\n",
                  "UID:partstat@example.com\r\n",
                  "END:VEVENT\r\n"
                ]
        component <- shouldConformStrict (parseComponentFromText @Event rendered)
        renderComponentText component `shouldBe` rendered
    forM_ ["COMPLETED", "IN-PROCESS"] $ \status ->
      it (unwords ["refuses the participation status", T.unpack status, "of another component when parsing strictly, and omits it when parsing leniently"]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  T.concat ["ATTENDEE", ";PARTSTAT=", status, ":mailto:a@example.com\r\n"],
                  "DTSTAMP:19970610T172345Z\r\n",
                  "UID:partstat@example.com\r\n",
                  "END:VEVENT\r\n"
                ]
        case runConformStrict (parseComponentFromText @Event rendered) of
          Left _ -> pure ()
          Right event -> expectationFailure $ show event
        event <- shouldConformLenient (parseComponentFromText @Event rendered)
        shouldBeValid event
        let expected =
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  "ATTENDEE:mailto:a@example.com\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  "UID:partstat@example.com\r\n",
                  "END:VEVENT\r\n"
                ]
        renderComponentText event `shouldBe` expected

  describe "examples of section 3.6.1" $ do
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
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
    -- @
    it "parses a meeting" $ do
      contents <- SB.readFile "test_resources/event/spec-3.6.1-1"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeEvent (UID "19970901T130000Z-123401@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 09 01) (13 * 3600))))
          { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 09 03) (16 * 3600 + 30 * 60)))),
            eventDateTimeEndDuration = Just (Left (DateTimeEndDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 09 03) (19 * 3600))))),
            eventSummary = Just "Annual Employee Review",
            eventClassification = ClassificationPrivate,
            eventCategories = S.singleton (makeCategories ("BUSINESS" :| ["HUMAN RESOURCES"]))
          }

    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- The following is an example of the "VEVENT" calendar component
    -- used to represent a reminder that will not be opaque, but rather
    -- transparent, to searches for busy time:
    --  BEGIN:VEVENT
    --  UID:19970901T130000Z-123402@example.com
    --  DTSTAMP:19970901T130000Z
    --  DTSTART:19970401T163000Z
    --  DTEND:19970402T010000Z
    --  SUMMARY:Laurel is in sensitivity awareness class.
    --  CLASS:PUBLIC
    --  CATEGORIES:BUSINESS,HUMAN RESOURCES
    --  TRANSP:TRANSPARENT
    --  END:VEVENT
    -- @
    it "parses a reminder that is transparent" $ do
      contents <- SB.readFile "test_resources/event/spec-3.6.1-2"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeEvent (UID "19970901T130000Z-123402@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 09 01) (13 * 3600))))
          { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 04 01) (16 * 3600 + 30 * 60)))),
            eventDateTimeEndDuration = Just (Left (DateTimeEndDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 04 02) (1 * 3600))))),
            eventSummary = Just "Laurel is in sensitivity awareness class.",
            eventClassification = ClassificationPublic,
            eventCategories = S.singleton (makeCategories ("BUSINESS" :| ["HUMAN RESOURCES"])),
            eventTransparency = TransparencyTransparent
          }

    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- The following is an example of the "VEVENT" calendar component
    -- used to represent an anniversary that will occur annually:
    --
    --  BEGIN:VEVENT
    --  UID:19970901T130000Z-123403@example.com
    --  DTSTAMP:19970901T130000Z
    --  DTSTART;VALUE=DATE:19971102
    --  SUMMARY:Our Blissful Anniversary
    --  TRANSP:TRANSPARENT
    --  CLASS:CONFIDENTIAL
    --  CATEGORIES:ANNIVERSARY,PERSONAL,SPECIAL OCCASION
    --  RRULE:FREQ=YEARLY
    --  END:VEVENT
    -- @
    it "parses an anniversary" $ do
      contents <- SB.readFile "test_resources/event/spec-3.6.1-3"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeEvent (UID "19970901T130000Z-123403@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 09 01) (13 * 3600))))
          { eventDateTimeStart = Just (DateTimeStartDate (Date (fromGregorian 1997 11 02))),
            eventSummary = Just "Our Blissful Anniversary",
            eventTransparency = TransparencyTransparent,
            eventClassification = ClassificationConfidential,
            eventCategories = S.singleton (makeCategories ("ANNIVERSARY" :| ["PERSONAL", "SPECIAL OCCASION"])),
            eventRecurrenceRules = S.singleton (makeRecurrenceRule FrequencyYearly)
          }

    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- The following is an example of the "VEVENT" calendar component
    -- used to represent a multi-day event scheduled from June 28th, 2007
    -- to July 8th, 2007 inclusively.  Note that the "DTEND" property is
    -- set to July 9th, 2007, since the "DTEND" property specifies the
    -- non-inclusive end of the event.
    --
    --  BEGIN:VEVENT
    --  UID:20070423T123432Z-541111@example.com
    --  DTSTAMP:20070423T123432Z
    --  DTSTART;VALUE=DATE:20070628
    --  DTEND;VALUE=DATE:20070709
    --  SUMMARY:Festival International de Jazz de Montreal
    --  TRANSP:TRANSPARENT
    --  END:VEVENT
    -- @
    it "parses a multi-day event" $ do
      contents <- SB.readFile "test_resources/event/spec-3.6.1-4"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeEvent (UID "20070423T123432Z-541111@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 2007 04 23) (12 * 3600 + 34 * 60 + 32))))
          { eventDateTimeStart = Just (DateTimeStartDate (Date (fromGregorian 2007 06 28))),
            eventDateTimeEndDuration = Just (Left (DateTimeEndDate (Date (fromGregorian 2007 07 09)))),
            eventSummary = Just "Festival International de Jazz de Montreal",
            eventTransparency = TransparencyTransparent
          }

    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- For example, it can be an activity; such as a one-hour
    -- long, department meeting from 8:00 AM to 9:00 AM, tomorrow.
    -- @
    it "keeps an activity from 8:00 AM to 9:00 AM" $ do
      let rendered =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970609T172345Z\r\n",
                "DTSTART:19970610T080000\r\n",
                "DTEND:19970610T090000\r\n",
                "SUMMARY:Department meeting\r\n",
                "UID:meeting@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      let expected =
            (makeEvent (UID "meeting@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 09) (17 * 3600 + 23 * 60 + 45))))
              { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime (fromGregorian 1997 06 10) (WholeTimeOfDay 08 00 00)))),
                eventDateTimeEndDuration = Just (Left (DateTimeEndDateTime (DateTimeFloating (WholeLocalTime (fromGregorian 1997 06 10) (WholeTimeOfDay 09 00 00))))),
                eventSummary = Just "Department meeting"
              }
      event <- shouldConformStrict (parseComponentFromText @Event rendered)
      event `shouldBe` expected
      reparsed <- shouldConformStrict (parseComponentFromText @Event (renderComponentText event))
      reparsed `shouldBe` expected

    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- For example in a "VEVENT" calendar component,
    -- the "Organizer" can indicate that a meeting is tentative,
    -- confirmed, or cancelled.
    -- @
    forM_ [("TENTATIVE", EventStatusTentative), ("CONFIRMED", EventStatusConfirmed), ("CANCELLED", EventStatusCancelled)] $ \(rendered, status) ->
      it (unwords ["reads that a meeting is", T.unpack rendered]) $ do
        event <-
          shouldConformStrict $
            parseComponentFromText @Event $
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  "UID:status@example.com\r\n",
                  T.concat ["STATUS:", rendered, "\r\n"],
                  "END:VEVENT\r\n"
                ]
        let expected =
              (makeEvent (UID "status@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
                { eventStatus = Just status
                }
        event `shouldBe` expected
        reparsed <- shouldConformStrict (parseComponentFromText @Event (renderComponentText event))
        reparsed `shouldBe` expected

    -- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
    --
    -- @
    -- Example:  The following are examples of properties that might be
    --    registered to IANA:
    --
    --     DRESSCODE:CASUAL
    --
    --     NON-SMOKING;VALUE=BOOLEAN:TRUE
    -- @
    --
    -- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
    --
    -- @
    -- Example:  The following might be the ABC vendor's extension for an
    --    audio-clip form of subject property:
    --
    --     X-ABC-MMSUBJ;VALUE=URI;FMTTYPE=audio/basic:http://www.example.
    --      org/mysubj.au
    -- @
    --
    -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
    --
    -- @
    -- For example, if a new property
    -- "FOO" were defined with a default value type of URI and a URI value
    -- with a comma was used, an iCalendar generator not aware of this fact
    -- would likely treat the property value as "TEXT" and apply backslash
    -- escaping to the comma in the value, effectively making it an invalid
    -- URI value.
    -- @
    --
    -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
    --
    -- @
    -- That is, in the example
    -- above, the "FOO" property would have a "VALUE=URI" parameter.
    -- @
    it "keeps properties that ical does not know" $ do
      let rendered =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DRESSCODE:CASUAL\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "FOO;VALUE=URI:https://example.com/a,b\r\n",
                "NON-SMOKING;VALUE=BOOLEAN:TRUE\r\n",
                "UID:other@example.com\r\n",
                "X-ABC-MMSUBJ;FMTTYPE=audio/basic;VALUE=URI:http://www.example.org/mysubj.\r\n au\r\n",
                "END:VEVENT\r\n"
              ]
      let withoutParameters value =
            OtherProperty
              { otherPropertyValue = value,
                otherPropertyParameters = M.empty
              }
              :| []
      event <- shouldConformStrict (parseComponentFromText @Event rendered)
      event
        `shouldBe` (makeEvent (UID "other@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
          { eventOtherProperties =
              M.fromList
                [ ("DRESSCODE", withoutParameters (OtherPropertyValueText "CASUAL")),
                  ("FOO", withoutParameters (OtherPropertyValueURI "https://example.com/a,b")),
                  ("NON-SMOKING", withoutParameters (OtherPropertyValueBoolean True)),
                  ( "X-ABC-MMSUBJ",
                    OtherProperty
                      { otherPropertyValue = OtherPropertyValueURI "http://www.example.org/mysubj.au",
                        otherPropertyParameters = M.singleton "FMTTYPE" (("audio/basic" :| []) :| [])
                      }
                      :| []
                  )
                ]
          }
      renderComponentText event `shouldBe` rendered

    -- [section 8.3 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- For example, all of
    -- the events in a travel itinerary would have the same REFID value,
    -- so as to be grouped together.
    -- @
    it "reads the same REFID in every event of a travel itinerary" $
      forM_ ["flight@example.com", "hotel@example.com"] $ \uid -> do
        event <-
          shouldConformStrict $
            parseComponentFromText @Event $
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["UID:", uid, "\r\n"],
                  "REFID:itinerary-2014-11-17\r\n",
                  "END:VEVENT\r\n"
                ]
        let expected =
              (makeEvent (UID uid) (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
                { eventReferenceIdentifiers = S.singleton (ReferenceIdentifier "itinerary-2014-11-17")
                }
        event `shouldBe` expected
        reparsed <- shouldConformStrict (parseComponentFromText @Event (renderComponentText event))
        reparsed `shouldBe` expected

  componentScenarioDir @Event [reldir|test_resources/event|]
