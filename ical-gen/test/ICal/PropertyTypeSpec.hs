{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyTypeSpec (spec) where

import Control.Exception (displayException)
import Data.GenValidity.Text
import Data.Int
import Data.Text (Text)
import qualified Data.Text as T
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.PropertyType.Gen
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "splitOnCommas" $ do
    it "can split two empty strings" $
      splitOnCommas "," `shouldBe` ["", ""]
    it "can split three empty strings" $
      splitOnCommas ",," `shouldBe` ["", "", ""]
    it "roundtrips with intercalate" $
      forAll (genTextBy (oneof [pure ',', genValid])) $ \t ->
        T.intercalate "," (splitOnCommas t) `shouldBe` t

  describe "Integer" $ do
    propertyTypeSpec @Int32
    propertyTypeRefusesSpec @Int32 (mkSimpleContentLineValue "many") (PropertyTypeParseErrorUnparseableInteger "many")
    propertyTypeRefusesSpec @Int32 (mkSimpleContentLineValue "2147483648") (PropertyTypeParseErrorUnparseableInteger "2147483648")
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "4")
      (4 :: Int32)
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "+5")
      (5 :: Int32)
    propertyTypeRenderExampleSpec
      (mkSimpleContentLineValue "5")
      (5 :: Int32)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "-6")
      (-6 :: Int32)

  describe "Boolean" $ do
    propertyTypeSpec @Bool
    propertyTypeRefusesSpec @Bool (mkSimpleContentLineValue "MAYBE") (PropertyTypeParseErrorUnparseableBoolean "MAYBE")
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "TRUE")
      True
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "FALSE")
      False

  describe "Text" $ do
    propertyTypeSpec @Text
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "Project XYZ Final Review\\nConference Room - 3B\\nCome Prepared.")
      ("Project XYZ Final Review\nConference Room - 3B\nCome Prepared." :: Text)

  let fancyCharacters = genTextBy $ elements ['\n', 'r', '\t', ' ', ';', ',', '\\']
  describe "escapeText" $ do
    it "escapes this diverse example correctly" $
      escapeText "hello world\n\\,;," `shouldBe` "hello world\\n\\\\\\,\\;\\,"

  describe "unEscapeText" $ do
    it "unEscapes this diverse example correctly" $
      unEscapeText "hello world\\n\\N\\\\\\,\\;\\," `shouldBe` "hello world\n\n\\,;,"

    it "roundtrips with escapeText" $
      forAllValid $ \text ->
        unEscapeText (escapeText text) `shouldBe` text

    it "roundtrips with escapeText for fancy characters" $
      forAll fancyCharacters $ \text ->
        unEscapeText (escapeText text) `shouldBe` text

  describe "displayException" $
    it "renders every PropertyTypeParseError the same way as before" $
      pureGoldenStringFile "test_resources/error/property-type-parse-error.txt" $
        unlines $
          map
            (displayException @PropertyTypeParseError)
            [ PropertyTypeParseErrorParameter (ParameterParseErrorInvalidURI "no uri"),
              PropertyTypeParseErrorTimeStr "%Y%m%d" "yesterday",
              PropertyTypeParseErrorUnexpectedValueType ValueDataTypeText ValueDataTypeURI,
              PropertyTypeParseErrorUnparseableBinary "%%%" "not base64",
              PropertyTypeParseErrorUnparseableBoolean "foo",
              PropertyTypeParseErrorUnparseableInteger "foo",
              PropertyTypeParseErrorUnparseableURI "foo",
              PropertyTypeParseErrorUnparseableUTCOffset "foo",
              PropertyTypeParseErrorUnparseablePeriod "foo",
              PropertyTypeParseErrorUnparseableFloatingPoint "foo",
              PropertyTypeParseErrorRecurrenceRulePartNotFound "FREQ",
              PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYHOUR" "24",
              PropertyTypeParseErrorUnknownFrequency "FORTNIGHTLY",
              PropertyTypeParseErrorUnReadableInterval "foo",
              PropertyTypeParseErrorUnReadableCount "foo",
              PropertyTypeParseErrorUnReadableBySecond "foo",
              PropertyTypeParseErrorUnReadableByMinute "foo",
              PropertyTypeParseErrorUnReadableByHour "foo",
              PropertyTypeParseErrorUnReadableByDay "foo",
              PropertyTypeParseErrorUnReadableByMonthDay "foo",
              PropertyTypeParseErrorUnReadableByYearDay "foo",
              PropertyTypeParseErrorUnReadableByWeekNo "foo",
              PropertyTypeParseErrorUnReadableByMonth "foo",
              PropertyTypeParseErrorUnReadableBySetPos "foo",
              PropertyTypeParseErrorUnReadableDayOfWeek "foo",
              PropertyTypeParseErrorEmptyList
            ]
