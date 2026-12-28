{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.URI.Gen where

import Data.GenValidity
import Data.GenValidity.URI (genURI)
import ICal.PropertyType.URI

instance GenValid URI where
  genValid = URI <$> genURI
