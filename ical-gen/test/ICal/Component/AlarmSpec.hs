{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.AlarmSpec (spec) where

import ICal.Component
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Alarm" $ do
    genValidSpec @Alarm
    componentSpec @Alarm

  describe "makeAudioAlarm" $ do
    it "produces valid alarms" $
      producesValid makeAudioAlarm

  describe "makeDisplayAlarm" $ do
    it "produces valid alarms" $
      producesValid2 makeDisplayAlarm

  describe "makeEmailAlarm" $ do
    it "produces valid alarms" $
      forAllValid $
        producesValid3 . makeEmailAlarm

  componentScenarioDir @Alarm [reldir|test_resources/alarm|]
