{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.UTCOffsetSpec (spec) where

import Conformance
import qualified Data.Text as T
import Data.Time (fromGregorian, minutesToTimeZone)
import ICal.ContentLine
import ICal.PropertyType.Class
import ICal.PropertyType.Gen
import ICal.PropertyType.UTCOffset
import ICal.WholeTime
import Test.QuickCheck (checkCoverage, choose, cover, elements, forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "UTCOffset" $ do
    genValidSpec @UTCOffset
    it "generates offsets of whole hours, whole minutes and seconds, and the bounds" $
      checkCoverage $
        forAllValid $ \(UTCOffset offset) ->
          cover 30 (offset `mod` 3600 == 0) "whole hours" $
            cover 1 (offset `mod` 60 /= 0) "seconds" $
              cover 1 (abs offset == utcOffsetAbsBound - 1) "bound" True
    propertyTypeSpec @UTCOffset
    -- [check:tag PropertyTypeParseErrorUnparseableUTCOffset] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @UTCOffset (mkSimpleContentLineValue "one") (PropertyTypeParseErrorUnparseableUTCOffset "one")

    -- [section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
    --
    -- @
    -- Example:  The following UTC offsets are given for standard time for
    --    New York (five hours behind UTC) and Geneva (one hour ahead of
    --    UTC):
    --
    --     -0500
    --
    --     +0100
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "-0500")
      (UTCOffset (-18000))
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "+0100")
      (UTCOffset 3600)

  describe "renderUTCOffset" $ do
    -- "-0000" and "-000000" are not allowed
    it "renders no offset with a plus" $
      renderUTCOffset (UTCOffset 0) `shouldBe` "+0000"
    it "renders every part of an offset" $
      renderUTCOffset (UTCOffset (-37230)) `shouldBe` "-102030"
    -- time-hour = 2DIGIT ;00-23
    it "renders an hour of at most 23" $
      forAllValid $ \offset ->
        T.take 2 (T.drop 1 (renderUTCOffset offset)) `shouldSatisfy` (<= "23")

  describe "parseUTCOffset" $ do
    it "does not parse a sign inside of the offset" $
      runConformLenient (parseUTCOffset "+-100") `shouldBe` Left (PropertyTypeParseErrorUnparseableUTCOffset "+-100")
    it "does not parse an offset with the wrong number of digits" $
      runConformLenient (parseUTCOffset "+010") `shouldBe` Left (PropertyTypeParseErrorUnparseableUTCOffset "+010")
    it "does not parse an hour of 24" $
      runConformLenient (parseUTCOffset "-245440") `shouldBe` Left (PropertyTypeParseErrorUnparseableUTCOffset "-245440")
    it "does not parse a minute of 60" $
      runConformLenient (parseUTCOffset "+0160") `shouldBe` Left (PropertyTypeParseErrorUnparseableUTCOffset "+0160")
    it "does not parse a second of 60" $
      runConformLenient (parseUTCOffset "+010060") `shouldBe` Left (PropertyTypeParseErrorUnparseableUTCOffset "+010060")
    it "does not parse a space for a digit" $
      runConformLenient (parseUTCOffset "+ 500") `shouldBe` Left (PropertyTypeParseErrorUnparseableUTCOffset "+ 500")
    -- The PLUS SIGN character MUST be specified for positive
    -- UTC offsets (i.e., ahead of UTC).
    -- [check:tag PropertyTypeFixableErrorUTCOffsetWithoutSign] Make sure that this still reaches the error.
    it "refuses an offset without a sign, when parsing strictly" $
      runConformStrict (parseUTCOffset "0500")
        `shouldBe` Left
          ( Right
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorUTCOffsetWithoutSign "0500"],
                  notesWarnings = []
                }
          )
    it "reads an offset without a sign as ahead of UTC, when parsing leniently" $
      runConformLenient (parseUTCOffset "0500")
        `shouldBe` Right
          ( UTCOffset 18000,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorUTCOffsetWithoutSign "0500"],
                notesWarnings = []
              }
          )
    -- The
    -- value of "-0000" and "-000000" are not allowed.
    -- [check:tag PropertyTypeFixableErrorUTCOffsetNegativeZero] Make sure that this still reaches the error.
    it "refuses -0000, when parsing strictly" $
      runConformStrict (parseUTCOffset "-0000")
        `shouldBe` Left
          ( Right
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorUTCOffsetNegativeZero "-0000"],
                  notesWarnings = []
                }
          )
    it "reads -000000 as no offset, when parsing leniently" $
      runConformLenient (parseUTCOffset "-000000")
        `shouldBe` Right
          ( UTCOffset 0,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorUTCOffsetNegativeZero "-000000"],
                notesWarnings = []
              }
          )

  describe "utcOffsetLocalTimeToUTC" $ do
    it "subtracts the offset, including its seconds" $
      utcOffsetLocalTimeToUTC
        (UTCOffset 1172)
        (WholeLocalTime (fromGregorian 1937 07 01) wholeMidnight)
        `shouldBe` WholeUTCTime (fromGregorian 1937 06 30) 85228
    it "computes the same as the time library for an offset of whole minutes" $
      forAll (choose (-1439, 1439)) $ \minutes ->
        forAllValid $ \localTime ->
          utcOffsetLocalTimeToUTC (UTCOffset (60 * minutes)) localTime
            `shouldBe` wholeLocalTimeToUTC (minutesToTimeZone (fromIntegral minutes)) localTime
    it "keeps a leap second" $
      utcOffsetLocalTimeToUTC
        (UTCOffset 3600)
        (WholeLocalTime (fromGregorian 2017 01 01) (WholeTimeOfDay 00 59 60))
        `shouldBe` WholeUTCTime (fromGregorian 2016 12 31) 86400
    it "roundtrips with utcOffsetUTCToLocalTime" $
      forAllValid $ \offset ->
        forAllValid $ \day ->
          forAll (choose (0, 86399)) $ \second -> do
            let utcTime = WholeUTCTime day second
            utcOffsetLocalTimeToUTC offset (utcOffsetUTCToLocalTime offset utcTime) `shouldBe` utcTime

  describe "utcOffsetAllowsLocalTime" $ do
    let allows offset = utcOffsetAllowsLocalTime (UTCOffset offset) . WholeLocalTime (fromGregorian 2017 01 01)
    it "allows every second up to 59" $ do
      allows 3600 (WholeTimeOfDay 12 00 00) `shouldBe` True
      allows 3600 (WholeTimeOfDay 12 00 59) `shouldBe` True
    it "allows the second 60 only at 23:59:60 in UTC" $ do
      allows 3600 (WholeTimeOfDay 00 59 60) `shouldBe` True
      allows 3600 (WholeTimeOfDay 23 59 60) `shouldBe` False
      allows 0 (WholeTimeOfDay 23 59 60) `shouldBe` True
      allows 0 (WholeTimeOfDay 00 59 60) `shouldBe` False
    it "allows no second 60 at an offset with seconds" $
      allows 1172 (WholeTimeOfDay 00 18 60) `shouldBe` False

  describe "utcOffsetUTCToLocalTime" $ do
    it "adds the offset, including its seconds" $
      utcOffsetUTCToLocalTime
        (UTCOffset 1172)
        (WholeUTCTime (fromGregorian 1937 06 30) 85228)
        `shouldBe` WholeLocalTime (fromGregorian 1937 07 01) wholeMidnight
    it "computes the same as the time library for an offset of whole minutes" $
      forAll (choose (-1439, 1439)) $ \minutes ->
        forAllValid $ \day ->
          forAll (elements [0, 43200, 86399, 86400]) $ \second -> do
            let utcTime = WholeUTCTime day second
            utcOffsetUTCToLocalTime (UTCOffset (60 * minutes)) utcTime
              `shouldBe` wholeUTCToLocalTime (minutesToTimeZone (fromIntegral minutes)) utcTime
    it "keeps a leap second" $
      utcOffsetUTCToLocalTime
        (UTCOffset 3600)
        (WholeUTCTime (fromGregorian 2016 12 31) 86400)
        `shouldBe` WholeLocalTime (fromGregorian 2017 01 01) (WholeTimeOfDay 00 59 60)
