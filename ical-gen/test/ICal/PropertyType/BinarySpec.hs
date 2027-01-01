{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.BinarySpec (spec) where

import Conformance
import qualified Data.Map.Strict as M
import Data.Void (Void)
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
    -- [check:tag PropertyTypeParseErrorParameter] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @Binary
      ( ContentLineValue
          { contentLineValueParams = M.singleton "ENCODING" (pure (pure "7BIT")),
            contentLineValueRaw = "Zm9v"
          }
      )
      (PropertyTypeParseErrorParameter (ParameterParseErrorUnknownEncoding "7BIT"))
    -- [check:tag PropertyTypeParseErrorUnparseableBinary] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @Binary (mkSimpleContentLineValue "Zm9v") (PropertyTypeParseErrorUnparseableBinary "Zm9v" "No ENCODING=BASE64 found for BINARY value")
    propertyTypeRefusesSpec @Binary (insertParam Encoding8Bit (mkSimpleContentLineValue "Zm9v")) (PropertyTypeParseErrorUnparseableBinary "Zm9v" "ENCODING=8BIT found for BINARY value instead of ENCODING=BASE64")

  describe "propertyTypeP" $
    -- [check:tag Base64ErrorUndecodable] Make sure that this still reaches the error.
    it "refuses a value that is not BASE64 with the reason" $
      case parseBinary "%%%" of
        Right b -> expectationFailure $ show b
        Left err ->
          runConformLenient (propertyTypeP (insertParam EncodingBase64 (mkSimpleContentLineValue "%%%")) :: Conform PropertyTypeParseError PropertyTypeFixableError Void Binary)
            `shouldBe` Left (PropertyTypeParseErrorUnparseableBinary "%%%" (renderBase64Error err))

  describe "parseBinary" $ do
    -- [Erratum 5602](https://www.rfc-editor.org/errata/eid5602)
    --
    -- @
    -- The base64 text used in the example misses the base64 padding. RFC 5545
    -- appears to be using base64 according to RFC 4648 Section 4 with padding
    -- @
    it "refuses a value without its padding" $
      case parseBinary "VGhlIGxhenkgZG9nLg" of
        Left _ -> pure ()
        Right b -> expectationFailure $ show b
    it "roundtrips with renderBinary" $
      forAllValid $ \b -> do
        case parseBinary (renderBinary b) of
          Left err -> expectationFailure $ show err
          Right actual -> actual `shouldBe` b
