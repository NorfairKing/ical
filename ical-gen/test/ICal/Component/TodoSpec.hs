{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.TodoSpec (spec) where

import ICal.Component
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Todo" $ do
    genValidSpec @Todo
    componentSpec @Todo

  componentScenarioDir @Todo [reldir|test_resources/todo|]
