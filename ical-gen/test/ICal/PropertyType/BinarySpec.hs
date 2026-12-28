{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.BinarySpec (spec) where

import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType
import ICal.PropertyType.Gen
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Binary" $ do
    genValidSpec @Binary
    propertyTypeSpec @Binary
    propertyTypeRefusesSpec @Binary (mkSimpleContentLineValue "Zm9v") (PropertyTypeParseErrorUnparseableBinary "Zm9v" "No ENCODING=BASE64 found for BINARY value")
    propertyTypeRefusesSpec @Binary (insertParam Encoding8Bit (mkSimpleContentLineValue "Zm9v")) (PropertyTypeParseErrorUnparseableBinary "Zm9v" "ENCODING=8BIT found for BINARY value instead of ENCODING=BASE64")

  describe "parseBinary" $
    it "roundtrips with renderBinary" $
      forAllValid $ \b -> do
        case parseBinary (renderBinary b) of
          Left err -> expectationFailure $ show err
          Right actual -> actual `shouldBe` b
