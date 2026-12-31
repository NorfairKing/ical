{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.CalAddressSpec (spec) where

import Control.Exception (evaluate)
import Data.String (fromString)
import ICal.ContentLine
import ICal.PropertyType.CalAddress
import ICal.PropertyType.Gen
import qualified Network.URI as Network
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "CalAddress" $ do
    genValidSpec @CalAddress
    propertyTypeSpec @CalAddress

    uri <- liftIO $ maybe (expectationFailure "could not parse CalAddress") pure $ Network.parseURI "mailto:jane_doe@example.com"

    -- [section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
    --
    -- @
    -- Example:
    --
    --  mailto:jane_doe@example.com
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "mailto:jane_doe@example.com")
      (CalAddress uri)

  describe "fromString" $
    it "refuses a literal that is not a URI" $
      evaluate (fromString "no uri" :: CalAddress) `shouldThrow` errorCall "unparseable calendar address in literal string: no uri"
