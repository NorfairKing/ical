{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.AlarmSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad
import qualified Data.ByteString as SB
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (fromGregorian)
import ICal
import ICal.Component.Gen
import ICal.Property.Gen
import Path
import Test.QuickCheck (checkCoverage, cover, forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Alarm" $ do
    genValidSpec @Alarm
    componentSpec @Alarm
    it "is not valid with action AUDIO and more than one attachment" $
      forAllValid $ \alarm ->
        forAllValid $ \attachment1 ->
          forAllValid $ \attachment2 ->
            when (attachment1 /= attachment2) $
              shouldBeInvalid $
                alarm
                  { alarmAction = ActionAudio,
                    alarmAttachments = S.fromList [attachment1, attachment2]
                  }

    -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
    --
    -- @
    -- Purpose:  This property specifies a positive duration of time.
    -- @
    it "refuses exactly the DURATIONs that are not positive, when parsing strictly" $
      forAllValid $ \trigger ->
        forAllValid $ \repeats ->
          forAllValid $ \duration -> do
            let alarm = (makeAudioAlarm trigger) {alarmRepeatDuration = Just (repeats, duration)}
            case runConformStrict (parseComponentFromText @Alarm (renderComponentText alarm)) of
              Left _ -> shouldBeInvalid alarm
              Right parsed -> do
                shouldBeValid parsed
                parsed `shouldBe` alarm

  describe "genTriggerFor" $
    it "generates absolute triggers, and relative ones for each anchor" $
      checkCoverage $
        forAll (genTriggerFor (S.fromList [AlarmTriggerRelationshipStart, AlarmTriggerRelationshipEnd])) $ \trigger ->
          let (absolute, toStart, toEnd) = case trigger of
                TriggerDateTime _ -> (True, False, False)
                TriggerDuration AlarmTriggerRelationshipStart _ -> (False, True, False)
                TriggerDuration AlarmTriggerRelationshipEnd _ -> (False, False, True)
           in cover 20 absolute "absolute" $ cover 20 toStart "relative to the start" $ cover 20 toEnd "relative to the end" True

  describe "makeAudioAlarm" $ do
    it "has only a trigger" $
      forAllValid $ \trigger ->
        makeAudioAlarm trigger
          `shouldBe` Alarm
            { alarmAction = ActionAudio,
              alarmTrigger = trigger,
              alarmDescription = Nothing,
              alarmSummary = Nothing,
              alarmRepeatDuration = Nothing,
              alarmAttendees = S.empty,
              alarmAttachments = S.empty,
              alarmRelatedTos = S.empty,
              alarmConcepts = S.empty,
              alarmLinks = S.empty,
              alarmReferenceIdentifiers = S.empty,
              alarmOtherProperties = M.empty,
              alarmOtherComponents = M.empty
            }
    it "produces valid alarms" $
      producesValid makeAudioAlarm

  describe "makeDisplayAlarm" $ do
    it "has only a description and a trigger" $
      forAllValid $ \description ->
        forAllValid $ \trigger ->
          makeDisplayAlarm description trigger
            `shouldBe` (makeAudioAlarm trigger)
              { alarmAction = ActionDisplay,
                alarmDescription = Just description
              }
    it "produces valid alarms" $
      producesValid2 makeDisplayAlarm

  describe "makeEmailAlarm" $ do
    it "has only what an email needs" $
      forAllValid $ \description ->
        forAllValid $ \trigger ->
          forAllValid $ \summary ->
            forAllValid $ \attendee ->
              makeEmailAlarm description trigger summary attendee
                `shouldBe` (makeAudioAlarm trigger)
                  { alarmAction = ActionEmail,
                    alarmDescription = Just description,
                    alarmSummary = Just summary,
                    alarmAttendees = S.singleton attendee
                  }
    it "produces valid alarms" $
      forAllValid $
        producesValid3 . makeEmailAlarm

  describe "examples of section 3.6.6" $ do
    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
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
    -- @
    it "parses an audio alarm" $ do
      contents <- SB.readFile "test_resources/alarm/spec-3.6.6-1"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeAudioAlarm (TriggerDateTime (WholeUTCTime (fromGregorian 1997 03 17) (13 * 3600 + 30 * 60))))
          { alarmRepeatDuration =
              Just
                ( Repeat 4,
                  DurationTime
                    ( DurTime
                        { durTimeSign = SignPositive,
                          durTimeHour = 0,
                          durTimeMinute = 15,
                          durTimeSecond = 0
                        }
                    )
                ),
            alarmAttachments = S.singleton (AttachmentURI (Just (FormatType (RegName "audio") (RegName "basic"))) "ftp://example.com/pub/sounds/bell-01.aud")
          }

    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
    -- The following example is for a "VALARM" calendar component that
    -- specifies a display alarm that will trigger 30 minutes before the
    -- scheduled start of the event or of the to-do it is associated with
    -- and will repeat 2 more times at 15-minute intervals:
    --  BEGIN:VALARM
    --  TRIGGER:-PT30M
    --  REPEAT:2
    --  DURATION:PT15M
    --  ACTION:DISPLAY
    --  DESCRIPTION:Breakfast meeting with executive\n
    --   team at 8:30 AM EST.
    --  END:VALARM
    -- @
    it "parses a display alarm" $ do
      contents <- SB.readFile "test_resources/alarm/spec-3.6.6-2"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` ( makeDisplayAlarm
                       "Breakfast meeting with executive\nteam at 8:30 AM EST."
                       ( TriggerDuration
                           AlarmTriggerRelationshipStart
                           ( DurationTime
                               ( DurTime
                                   { durTimeSign = SignNegative,
                                     durTimeHour = 0,
                                     durTimeMinute = 30,
                                     durTimeSecond = 0
                                   }
                               )
                           )
                       )
                   )
          { alarmRepeatDuration =
              Just
                ( Repeat 2,
                  DurationTime
                    ( DurTime
                        { durTimeSign = SignPositive,
                          durTimeHour = 0,
                          durTimeMinute = 15,
                          durTimeSecond = 0
                        }
                    )
                )
          }

    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
    -- The following example is for a "VALARM" calendar component that
    -- specifies an email alarm that will trigger 2 days before the
    -- scheduled due DATE-TIME of a to-do with which it is associated.
    -- It does not repeat.  The email has a subject, body, and attachment
    -- link.
    --
    --  BEGIN:VALARM
    --  TRIGGER;RELATED=END:-P2D
    --  ACTION:EMAIL
    --  ATTENDEE:mailto:john_doe@example.com
    --  SUMMARY:*** REMINDER: SEND AGENDA FOR WEEKLY STAFF MEETING ***
    --  DESCRIPTION:A draft agenda needs to be sent out to the attendees
    --    to the weekly managers meeting (MGR-LIST). Attached is a
    --    pointer the document template for the agenda file.
    --  ATTACH;FMTTYPE=application/msword:http://example.com/
    --   templates/agenda.doc
    --  END:VALARM
    -- @
    it "parses an email alarm" $ do
      contents <- SB.readFile "test_resources/alarm/spec-3.6.6-3"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` ( makeEmailAlarm
                       "A draft agenda needs to be sent out to the attendees to the weekly managers meeting (MGR-LIST). Attached is a pointer the document template for the agenda file."
                       ( TriggerDuration
                           AlarmTriggerRelationshipEnd
                           ( DurationDate
                               ( DurDate
                                   { durDateSign = SignNegative,
                                     durDateDay = 2,
                                     durDateHour = 0,
                                     durDateMinute = 0,
                                     durDateSecond = 0
                                   }
                               )
                           )
                       )
                       "*** REMINDER: SEND AGENDA FOR WEEKLY STAFF MEETING ***"
                       (makeBareAttendee "mailto:john_doe@example.com")
                   )
          { alarmAttachments = S.singleton (AttachmentURI (Just (FormatType (RegName "application") (RegName "msword"))) "http://example.com/templates/agenda.doc")
          }

    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
    -- For example, it may be used to define a reminder for a
    -- pending event or an overdue to-do.
    -- @
    it "keeps a reminder for a pending event" $ do
      let rendered =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART:19970611T080000Z\r\n",
                "UID:pending@example.com\r\n",
                "BEGIN:VALARM\r\n",
                "ACTION:DISPLAY\r\n",
                "DESCRIPTION:Department meeting\r\n",
                "TRIGGER:-PT15M\r\n",
                "END:VALARM\r\n",
                "END:VEVENT\r\n"
              ]
      event <- shouldConformStrict (parseComponentFromText @Event rendered)
      event
        `shouldBe` (makeEvent (UID "pending@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
          { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 06 11) (8 * 3600)))),
            eventAlarms =
              [ makeDisplayAlarm
                  "Department meeting"
                  ( TriggerDuration
                      AlarmTriggerRelationshipStart
                      ( DurationTime
                          ( DurTime
                              { durTimeSign = SignNegative,
                                durTimeHour = 0,
                                durTimeMinute = 15,
                                durTimeSecond = 0
                              }
                          )
                      )
                  )
              ]
          }
      renderComponentText event `shouldBe` rendered
    it "keeps a reminder for an overdue to-do" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DUE:19970611T080000Z\r\n",
                "UID:overdue@example.com\r\n",
                "BEGIN:VALARM\r\n",
                "ACTION:DISPLAY\r\n",
                "DESCRIPTION:Submit the report\r\n",
                "TRIGGER;RELATED=END:PT15M\r\n",
                "END:VALARM\r\n",
                "END:VTODO\r\n"
              ]
      todo <- shouldConformStrict (parseComponentFromText @Todo rendered)
      todo
        `shouldBe` (makeTodo (UID "overdue@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
          { todoDateTimeDueDuration = Just (Left (DateTimeDueDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 06 11) (8 * 3600))))),
            todoAlarms =
              [ makeDisplayAlarm
                  "Submit the report"
                  ( TriggerDuration
                      AlarmTriggerRelationshipEnd
                      ( DurationTime
                          ( DurTime
                              { durTimeSign = SignPositive,
                                durTimeHour = 0,
                                durTimeMinute = 15,
                                durTimeSecond = 0
                              }
                          )
                      )
                  )
              ]
          }
      renderComponentText todo `shouldBe` rendered

  componentScenarioDir @Alarm [reldir|test_resources/alarm|]
