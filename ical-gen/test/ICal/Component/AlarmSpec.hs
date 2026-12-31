{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.AlarmSpec (spec) where

import Conformance
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import ICal
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Alarm" $ do
    genValidSpec @Alarm
    componentSpec @Alarm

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
              alarmOtherProperties = M.empty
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

  componentScenarioDir @Alarm [reldir|test_resources/alarm|]
