{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.EventSpec (spec) where

import qualified Data.Map.Strict as M
import ICal.Component
import ICal.Component.Gen
import Path
import Test.QuickCheck (checkCoverage, cover)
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

  componentScenarioDir @Event [reldir|test_resources/event|]
