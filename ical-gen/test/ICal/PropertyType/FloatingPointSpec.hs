{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.FloatingPointSpec (spec) where

import ICal.ContentLine
import ICal.PropertyType.FloatingPoint
import ICal.PropertyType.Gen
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "FloatingPoint" $ do
    genValidSpec @FloatingPoint
    propertyTypeSpec @FloatingPoint
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "7.8")
      (FloatingPoint 7.8000)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "100000000000000000000000000000000000000000000000000000000000000000.0")
      (FloatingPoint 1E65)
    -- From the spec:
    -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
    --
    -- @
    -- Example:
    --
    --     1000000.0000001
    --     1.333
    --     -3.14
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "1000000.0000001")
      (FloatingPoint 1000000.0000001)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "1.333")
      (FloatingPoint 1.333)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "-3.14")
      (FloatingPoint (-3.14))
