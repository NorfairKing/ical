{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.EventSpec (spec) where

import ICal.Component
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Event" $ do
    genValidSpec @Event
    componentSpec @Event

  componentScenarioDir @Event [reldir|test_resources/event|]
