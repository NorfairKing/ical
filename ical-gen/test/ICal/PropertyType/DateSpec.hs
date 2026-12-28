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

  describe "NESet Date" $ do
    genValidSpec @(NESet Date)
    propertyTypeSpec @(NESet Date)

  describe "dateP" $ do
    it "renders this date correctly" $
      dateB (Date (fromGregorian 1997 07 14))
        `shouldBe` mkSimpleContentLineValue "19970714"
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "19970714")
      (Date (fromGregorian 1997 07 14))
    propertyTypeParseExampleSpec
      ( ContentLineValue
          { contentLineValueRaw = "19970714",
            contentLineValueParams = M.singleton "VALUE" ["DATE"]
          }
      )
      (Date (fromGregorian 1997 07 14))
    it "fails to parse this date, correctly" $
      runConformStrict
        ( typedPropertyTypeP
            ( ContentLineValue
                { contentLineValueRaw = "19970714",
                  contentLineValueParams = M.singleton "VALUE" ["DATE-TIME"]
                }
            ) ::
            Conform PropertyTypeParseError PropertyTypeFixableError Void Date
        )
        `shouldSatisfy` isLeft
