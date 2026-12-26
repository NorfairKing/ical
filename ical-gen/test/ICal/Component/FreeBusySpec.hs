{-# LANGUAGE TypeApplications #-}

module ICal.Component.FreeBusySpec (spec) where

import ICal
import ICal.Component.Gen
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec =
  describe "FreeBusy" $ do
    genValidSpec @FreeBusy
    componentSpec @FreeBusy
