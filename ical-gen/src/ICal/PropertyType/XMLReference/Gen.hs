{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.XMLReference.Gen where

import Data.GenValidity
import ICal.PropertyType.URI.Gen ()
import ICal.PropertyType.XMLReference
import Test.QuickCheck

instance GenValid XMLReference where
  genValid = (XMLReference <$> genValid) `suchThat` isValid
