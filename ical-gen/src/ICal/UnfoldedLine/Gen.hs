{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.UnfoldedLine.Gen where

import Data.GenValidity
import Data.GenValidity.Text (genTextBy)
import ICal.UnfoldedLine
import Test.QuickCheck (suchThat)

instance GenValid UnfoldedLine where
  genValid = UnfoldedLine <$> genTextBy (genValid `suchThat` (`notElem` ['\r', '\n']))
