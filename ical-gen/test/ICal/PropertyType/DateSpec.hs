{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.DateSpec (spec) where

import Conformance
import Data.Either
import qualified Data.Map.Strict as M
import Data.Set.NonEmpty (NESet)
import Data.Time (fromGregorian)
import Data.Void
import ICal.ContentLine
import ICal.PropertyType
import ICal.PropertyType.Gen
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Date" $ do
    genValidSpec @Date
    propertyTypeSpec @Date
    -- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
    --
    -- @
    --     date-fullyear      = 4DIGIT
    -- @
    it "is valid in the first and the last year with four digits" $ do
      shouldBeValid (Date (fromGregorian 0 1 1))
      shouldBeValid (Date (fromGregorian 9999 12 31))
    it "is not valid in a year that four digits cannot write" $ do
      shouldBeInvalid (Date (fromGregorian 10000 1 1))
      shouldBeInvalid (Date (fromGregorian (-1) 12 31))
    it "renders a year before 1000 with four digits" $
      dateB (Date (fromGregorian 5 1 1))
        `shouldBe` mkSimpleContentLineValue "00050101"
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "00050101")
      (Date (fromGregorian 5 1 1))

  describe "NESet Date" $ do
    genValidSpec @(NESet Date)
    propertyTypeSpec @(NESet Date)

  describe "dateP" $ do
    it "renders this date correctly" $
      dateB (Date (fromGregorian 1997 07 14))
        `shouldBe` mkSimpleContentLineValue "19970714"
    -- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
    --
    -- @
    -- Example:  The following represents July 14, 1997:
    --
    --     19970714
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "19970714")
      (Date (fromGregorian 1997 07 14))
    propertyTypeParseExampleSpec
      ( ContentLineValue
          { contentLineValueRaw = "19970714",
            contentLineValueParams = M.singleton "VALUE" [["DATE"]]
          }
      )
      (Date (fromGregorian 1997 07 14))
    it "fails to parse this date, correctly" $
      runConformStrict
        ( typedPropertyTypeP
            ( ContentLineValue
                { contentLineValueRaw = "19970714",
                  contentLineValueParams = M.singleton "VALUE" [["DATE-TIME"]]
                }
            ) ::
            Conform PropertyTypeParseError PropertyTypeFixableError Void Date
        )
        `shouldSatisfy` isLeft

  describe "endsInUTCDesignator" $
    it "looks at the last value, in any case, without the whitespace after it" $ do
      map endsInUTCDesignator ["20200101T000000Z", "000000z", "000000Z ", "000000,000000Z"] `shouldBe` [True, True, True, True]
      map endsInUTCDesignator ["20200101T000000", "Z000000", "000000Z,000000", ""] `shouldBe` [False, False, False, False]

  describe "diffDates" $
    it "counts the days from the second date to the first" $
      diffDates (Date (fromGregorian 2020 3 1)) (Date (fromGregorian 2020 2 28)) `shouldBe` 2

  describe "dateAddDays" $
    it "adds back the difference between dates" $
      forAllValid $ \a ->
        forAllValid $ \b ->
          dateAddDays (diffDates a b) b `shouldBe` a
