{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.FloatingPointSpec (spec) where

import Conformance
import ICal.ContentLine
import ICal.PropertyType.Class
import ICal.PropertyType.FloatingPoint
import ICal.PropertyType.Gen
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "FloatingPoint" $ do
    genValidSpec @FloatingPoint
    propertyTypeSpec @FloatingPoint
    -- [check:tag PropertyTypeParseErrorUnparseableFloatingPoint] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @FloatingPoint (mkSimpleContentLineValue "pi") (PropertyTypeParseErrorUnparseableFloatingPoint "pi")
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
    -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "0.000001")
      (FloatingPoint 0.000001)
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "+3.14")
      (FloatingPoint 3.14)

  -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
  describe "parseFloat" $ do
    it "parses a leading plus sign, when parsing strictly" $
      runConformStrict (parseFloat "+3.14") `shouldBe` Right 3.14
    -- [check:tag PropertyTypeFixableErrorFloatNotInGrammar] Make sure that this still reaches the error.
    it "refuses an exponent, when parsing strictly" $
      runConformStrict (parseFloat "1e1")
        `shouldBe` Left
          ( Right
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorFloatNotInGrammar "1e1"],
                  notesWarnings = []
                }
          )
    it "reads an exponent, when parsing leniently" $
      runConformLenient (parseFloat "1e1")
        `shouldBe` Right
          ( 10,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorFloatNotInGrammar "1e1"],
                notesWarnings = []
              }
          )
    it "reads a leading space, when parsing leniently" $
      runConformLenient (parseFloat " 1.5")
        `shouldBe` Right
          ( 1.5,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorFloatNotInGrammar " 1.5"],
                notesWarnings = []
              }
          )
    it "reads a missing whole part, when parsing leniently" $
      runConformLenient (parseFloat "-.5")
        `shouldBe` Right
          ( -0.5,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorFloatNotInGrammar "-.5"],
                notesWarnings = []
              }
          )
    it "reads a missing fraction, when parsing leniently" $
      runConformLenient (parseFloat "+5.")
        `shouldBe` Right
          ( 5,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorFloatNotInGrammar "+5."],
                notesWarnings = []
              }
          )
    it "does not parse a lone dot" $
      runConformLenient (parseFloat ".")
        `shouldBe` Left (PropertyTypeParseErrorUnparseableFloatingPoint ".")
    it "does not parse NaN" $
      runConformLenient (parseFloat "NaN")
        `shouldBe` Left (PropertyTypeParseErrorUnparseableFloatingPoint "NaN")
    it "does not parse Infinity" $
      runConformLenient (parseFloat "Infinity")
        `shouldBe` Left (PropertyTypeParseErrorUnparseableFloatingPoint "Infinity")
