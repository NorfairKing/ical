{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.DateTimesSpec (spec) where

import Conformance
import ICal.ContentLine
import ICal.PropertyType.Class
import ICal.PropertyType.DateTime
import ICal.PropertyType.DateTimes
import ICal.PropertyType.Gen
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "DateTimes" $ do
    genValidSpec @DateTimes
    propertyTypeSpec @DateTimes
    -- [check:tag PropertyTypeParseErrorEmptyList] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @DateTimes (mkSimpleContentLineValue "") PropertyTypeParseErrorEmptyList

  describe "dateTimeP" $ do
    it "can parse any single datetime as a datetimes set of one element" $
      forAllValid $ \dateTime ->
        let clv = propertyTypeB (dateTime :: DateTime)
         in case runConformStrict (propertyTypeP clv) of
              Left err -> expectationFailure (show err)
              Right dateTimes -> shouldBeValid (dateTimes :: DateTimes)
