{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.TodoSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad (forM_, when)
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (fromGregorian)
import ICal
import ICal.Component.Gen
import ICal.PropertyType.Duration.Gen (genPositiveDuration)
import Path
import Test.QuickCheck (forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Todo" $ do
    genValidSpec @Todo
    componentSpec @Todo

    -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
    --
    -- @
    -- Purpose:  This property specifies a positive duration of time.
    -- @
    it "refuses exactly the DURATIONs that are not positive, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \duration -> do
            let todo = (makeTodo uid stamp) {todoDateTimeDueDuration = Just (Right duration)}
            case runConformStrict (parseComponentFromText @Todo (renderComponentText todo)) of
              Left _ -> shouldBeInvalid todo
              Right parsed -> do
                shouldBeValid parsed
                parsed `shouldBe` todo

    -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
    --
    -- @
    -- Furthermore, this property MUST be specified as a date with local
    -- time if and only if the "DTSTART" property is also specified as a
    -- date with local time.
    -- @
    it "accepts a DUE only if it is floating exactly when the DTSTART is, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \end -> do
              let isFloating :: DateTime -> Bool
                  isFloating = \case
                    DateTimeFloating _ -> True
                    DateTimeUTC _ -> False
                    DateTimeZoned _ _ -> False
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = Just (DateTimeStartDateTime start),
                        todoDateTimeDueDuration = Just (Left (DateTimeDueDateTime end))
                      }
              case runConformStrict (parseComponentFromText @Todo (renderComponentText todo)) of
                Left _ -> shouldBeInvalid todo
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` todo
                  isFloating end `shouldBe` isFloating start
    it "makes any DUE fit the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \end -> do
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = Just (DateTimeStartDateTime start),
                        todoDateTimeDueDuration = Just (Left (DateTimeDueDateTime end))
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Todo $ renderComponentText todo
              shouldBeValid parsed
              todoDateTimeStart parsed `shouldBe` todoDateTimeStart todo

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
          -- A valid todo has a start and an end that fit together.
          forAllValid $ \other ->
            forAllValid $ \triggers -> do
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = todoDateTimeStart other,
                        todoDateTimeDueDuration = todoDateTimeDueDuration other,
                        todoAlarms = map makeAudioAlarm triggers
                      }
              case runConformStrict (parseComponentFromText @Todo (renderComponentText todo)) of
                Left _ -> shouldBeInvalid todo
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` todo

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
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = Just start,
                        todoDateTimeDueDuration = Just (Right duration)
                      }
              case runConformStrict (parseComponentFromText @Todo (renderComponentText todo)) of
                Left _ -> shouldBeInvalid todo
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` todo
    it "makes the DURATION match the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAll genPositiveDuration $ \duration -> do
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = Just start,
                        todoDateTimeDueDuration = Just (Right duration)
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Todo $ renderComponentText todo
              shouldBeValid parsed
              reparsed <- shouldConformStrict $ parseComponentFromText @Todo $ renderComponentText parsed
              reparsed `shouldBe` parsed
    describe "DURATION beside a DTSTART that is a date" $ do
      let render :: Text -> Text
          render duration =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:20200101T000000Z\r\n",
                "DTSTART;VALUE=DATE:20200101\r\n",
                T.concat ["DURATION:", duration, "\r\n"],
                "UID:duration@example.com\r\n",
                "END:VTODO\r\n"
              ]
      forM_ ["P1D", "P2D", "P1W"] $ \duration ->
        it (unwords ["accepts", T.unpack duration]) $ do
          todo <- shouldConformStrict $ parseComponentFromText @Todo $ render duration
          renderComponentText todo `shouldBe` render duration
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
          case runConformStrict (parseComponentFromText @Todo (render old)) of
            Left _ -> pure ()
            Right todo -> expectationFailure $ show todo
          todo <- shouldConformLenient $ parseComponentFromText @Todo $ render old
          renderComponentText todo `shouldBe` render new
      it "never shortens a DURATION that fits, and adds less than a day, when parsing leniently" $
        forAll genPositiveDuration $ \duration -> do
          todo <- shouldConformLenient $ parseComponentFromText @Todo $ render (renderDuration duration)
          case todoDateTimeDueDuration todo of
            Just (Right new) ->
              when (durationSeconds duration <= toInteger (maxBound :: Word) * secondsPerDay || durationIsWholeDays duration) $ do
                durationSeconds new `shouldSatisfy` (>= durationSeconds duration)
                durationSeconds new `shouldSatisfy` (< durationSeconds duration + secondsPerDay)
            _ -> expectationFailure $ show todo
      -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
      --
      -- @
      -- ; Either 'due' or 'duration' MAY appear in
      -- ; a 'todoprop', but 'due' and 'duration'
      -- ; MUST NOT occur in the same 'todoprop'.
      -- @
      it "only reports that it omitted a DURATION with a time beside a DUE" $ do
        let withEnd :: Text -> Text
            withEnd duration =
              T.concat
                [ "BEGIN:VTODO\r\n",
                  "DTSTAMP:20200101T000000Z\r\n",
                  "DTSTART;VALUE=DATE:20200101\r\n",
                  "DUE;VALUE=DATE:20200103\r\n",
                  duration,
                  "UID:duration@example.com\r\n",
                  "END:VTODO\r\n"
                ]
        expected <- shouldConformStrict $ parseComponentFromText @Todo $ withEnd ""
        runConformLenient (parseComponentFromText @Todo (withEnd "DURATION:PT1H\r\n"))
          `shouldBe` Right
            ( expected,
              Notes
                { notesFixableErrors =
                    [ICalParseFixableErrorCalendar (CalendarParseFixableErrorDurationOmittedBesideEnd "DUE" (DurationTime (DurTime SignPositive 1 0 0)))],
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
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = Just start,
                        todoRecurrenceRules = S.singleton rule
                      }
              case runConformStrict (parseComponentFromText @Todo (renderComponentText todo)) of
                Left _ -> shouldBeInvalid todo
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` todo
    it "makes the UNTIL match the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \until_ -> do
              let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = Just start,
                        todoRecurrenceRules = S.singleton rule
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Todo $ renderComponentText todo
              shouldBeValid parsed
              reparsed <- shouldConformStrict $ parseComponentFromText @Todo $ renderComponentText parsed
              reparsed `shouldBe` parsed

    it "refuses a DUE that cannot get the value type of its DTSTART, when parsing leniently" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART;VALUE=DATE:99991230\r\n",
                "DUE:99991231T120000\r\n",
                "UID:due@example.com\r\n",
                "END:VTODO\r\n"
              ]
      let start = DateTimeStartDate (Date (fromGregorian 9999 12 30))
      let due = Right (DateTimeFloating (WholeLocalTime (fromGregorian 9999 12 31) (WholeTimeOfDay 12 0 0)))
      case runConformLenient (parseComponentFromText @Todo rendered) of
        Left err -> err `shouldBe` ICalParseErrorCalendar (CalendarParseErrorEndValueTypeUnfixable (ContentLineName "DUE") start due)
        Right todo -> expectationFailure $ show todo
    -- [RFC 10051 section 11.1](https://datatracker.ietf.org/doc/html/rfc10051#section-11.1)
    --
    -- @
    -- Note: This allows a "VTODO" calendar component to only have a
    -- "DURATION" property.
    -- @
    it "keeps a DURATION without a DTSTART" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DURATION:PT1H\r\n",
                "UID:duration@example.com\r\n",
                "END:VTODO\r\n"
              ]
      let expected =
            (makeTodo (UID "duration@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
              { todoDateTimeDueDuration = Just (Right (DurationTime (DurTime SignPositive 1 0 0)))
              }
      todo <- shouldConformStrict (parseComponentFromText @Todo rendered)
      shouldBeValid todo
      todo `shouldBe` expected
      renderComponentText todo `shouldBe` rendered

    it "keeps an IMAGE property" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "IMAGE;DISPLAY=THUMBNAIL;FMTTYPE=image/png;VALUE=URI:http://example.com/im\r\n ages/party.png\r\n",
                "UID:image@example.com\r\n",
                "END:VTODO\r\n"
              ]
      component <- shouldConformStrict (parseComponentFromText @Todo rendered)
      renderComponentText component `shouldBe` rendered

    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    -- todoc      = "BEGIN" ":" "VTODO" CRLF
    --              todoprop *alarmc
    --              "END" ":" "VTODO" CRLF
    -- @
    it "keeps a VALARM" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART:19970701T090000Z\r\n",
                "UID:alarm@example.com\r\n",
                "BEGIN:VALARM\r\n",
                "ACTION:DISPLAY\r\n",
                "DESCRIPTION:Breakfast meeting with executive\\nteam.\r\n",
                "TRIGGER:-PT12H\r\n",
                "END:VALARM\r\n",
                "END:VTODO\r\n"
              ]
      component <- shouldConformStrict (parseComponentFromText @Todo rendered)
      renderComponentText component `shouldBe` rendered

    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- statvalue-todo  = "NEEDS-ACTION" ;Indicates to-do needs action.
    --                 / "COMPLETED"    ;Indicates to-do completed.
    --                 / "IN-PROCESS"   ;Indicates to-do in process of.
    --                 / "CANCELLED"    ;Indicates to-do was cancelled.
    -- @
    --
    -- [RFC 10051 section 11.2](https://datatracker.ietf.org/doc/html/rfc10051#section-11.2)
    --
    -- @
    -- The "STATUS" property parameter list for tasks is redefined by the
    -- addition of the values "PENDING" and "FAILED":
    -- @
    forM_ ["NEEDS-ACTION", "COMPLETED", "IN-PROCESS", "CANCELLED", "PENDING", "FAILED"] $ \status ->
      it (unwords ["keeps the status", T.unpack status]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VTODO\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["STATUS:", status, "\r\n"],
                  "UID:status@example.com\r\n",
                  "END:VTODO\r\n"
                ]
        component <- shouldConformStrict (parseComponentFromText @Todo rendered)
        renderComponentText component `shouldBe` rendered
    forM_ ["TENTATIVE", "CONFIRMED", "DRAFT", "FINAL"] $ \status ->
      it (unwords ["refuses the status", T.unpack status, "of another component, when parsing strictly"]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VTODO\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["STATUS:", status, "\r\n"],
                  "UID:status@example.com\r\n",
                  "END:VTODO\r\n"
                ]
        case runConformStrict (parseComponentFromText @Todo rendered) of
          Left _ -> pure ()
          Right todo -> expectationFailure $ show todo

    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- The parameter values differ depending on whether
    -- they are associated with a group-scheduled "VEVENT", "VTODO", or
    -- "VJOURNAL".  The values MUST match one of the values allowed for
    -- the given calendar component.
    -- @
    forM_ ["ACCEPTED", "DECLINED", "TENTATIVE", "DELEGATED", "COMPLETED", "IN-PROCESS", "X-CUSTOM", "FOO"] $ \status ->
      it (unwords ["keeps the participation status", T.unpack status]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VTODO\r\n",
                  T.concat ["ATTENDEE", ";PARTSTAT=", status, ":mailto:a@example.com\r\n"],
                  "DTSTAMP:19970610T172345Z\r\n",
                  "UID:partstat@example.com\r\n",
                  "END:VTODO\r\n"
                ]
        component <- shouldConformStrict (parseComponentFromText @Todo rendered)
        renderComponentText component `shouldBe` rendered

  describe "examples of section 3.6.2" $ do
    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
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
    -- @
    it "parses a to-do that needs to be completed before a date" $ do
      contents <- SB.readFile "test_resources/todo/spec-3.6.2-1"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeTodo (UID "20070313T123432Z-456553@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 2007 03 13) (12 * 3600 + 34 * 60 + 32))))
          { todoDateTimeDueDuration = Just (Left (DateTimeDueDate (Date (fromGregorian 2007 05 01)))),
            todoSummary = Just "Submit Quebec Income Tax Return for 2006",
            todoClassification = ClassificationConfidential,
            todoCategories = S.singleton (makeCategories ("FAMILY" :| ["FINANCE"])),
            todoStatus = Just TodoStatusNeedsAction
          }

    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    -- The following is an example of a "VTODO" calendar component that
    -- was due before 1:00 P.M. UTC on July 9th, 2007 and was completed
    -- on July 7th, 2007 at 10:00 A.M. UTC.
    --
    --  BEGIN:VTODO
    --  UID:20070514T103211Z-123404@example.com
    --  DTSTAMP:20070514T103211Z
    --  DTSTART:20070514T110000Z
    --  DUE:20070709T130000Z
    --  COMPLETED:20070707T100000Z
    --  SUMMARY:Submit Revised Internet-Draft
    --  PRIORITY:1
    --  STATUS:NEEDS-ACTION
    --  END:VTODO
    -- @
    it "parses a to-do that was completed" $ do
      contents <- SB.readFile "test_resources/todo/spec-3.6.2-2"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeTodo (UID "20070514T103211Z-123404@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 2007 05 14) (10 * 3600 + 32 * 60 + 11))))
          { todoDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2007 05 14) (11 * 3600)))),
            todoDateTimeDueDuration = Just (Left (DateTimeDueDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2007 07 09) (13 * 3600))))),
            todoCompleted = Just (DateTimeCompleted (WholeUTCTime (fromGregorian 2007 07 07) (10 * 3600))),
            todoSummary = Just "Submit Revised Internet-Draft",
            todoPriority = Priority 1,
            todoStatus = Just TodoStatusNeedsAction
          }

    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    -- For example, it can be
    -- used to represent an item of work assigned to an individual; such
    -- as "turn in travel expense today".
    -- @
    it "keeps an item of work assigned to an individual" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "ATTENDEE:mailto:jsmith@example.com\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DUE;VALUE=DATE:19970610\r\n",
                "SUMMARY:turn in travel expense today\r\n",
                "UID:expense@example.com\r\n",
                "END:VTODO\r\n"
              ]
      let expected =
            (makeTodo (UID "expense@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
              { todoAttendees = S.singleton (makeTodoAttendee (makeAttendee "mailto:jsmith@example.com")),
                todoDateTimeDueDuration = Just (Left (DateTimeDueDate (Date (fromGregorian 1997 06 10)))),
                todoSummary = Just "turn in travel expense today"
              }
      todo <- shouldConformStrict (parseComponentFromText @Todo rendered)
      todo `shouldBe` expected
      renderComponentText todo `shouldBe` rendered

    -- [section 3.8.1.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.8)
    --
    -- @
    -- For example, if a to-do is
    -- assigned to both individuals "A" and "B".  A reply from "A" with a
    -- percent complete of "70" indicates that "A" has completed 70% of
    -- the to-do assigned to them.  A reply from "B" with a percent
    -- complete of "50" indicates "B" has completed 50% of the to-do
    -- assigned to them.
    -- @
    forM_ [("mailto:a@example.com", "70", 70), ("mailto:b@example.com", "50", 50)] $ \(address, rendered, percentage) ->
      it (unwords ["reads the percentage in the reply from", show address]) $ do
        todo <-
          shouldConformStrict $
            parseComponentFromText @Todo $
              T.concat
                [ "BEGIN:VTODO\r\n",
                  T.concat ["ATTENDEE:", renderCalAddress address, "\r\n"],
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["PERCENT-COMPLETE:", rendered, "\r\n"],
                  "UID:assigned@example.com\r\n",
                  "END:VTODO\r\n"
                ]
        let expected =
              (makeTodo (UID "assigned@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
                { todoAttendees = S.singleton (makeTodoAttendee (makeAttendee address)),
                  todoPercentComplete = Just (PercentComplete percentage)
                }
        todo `shouldBe` expected
        reparsed <- shouldConformStrict (parseComponentFromText @Todo (renderComponentText todo))
        reparsed `shouldBe` expected

  componentScenarioDir @Todo [reldir|test_resources/todo|]
