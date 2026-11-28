{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.JournalSpec (spec) where

import ICal.Component
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Journal" $ do
    genValidSpec @Journal
    componentSpec @Journal

  componentScenarioDir @Journal [reldir|test_resources/journal|]
