{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.CalAddressSpec (spec) where

import Control.Exception (evaluate)
import Control.Monad
import Data.String (fromString)
import ICal.ContentLine
import ICal.PropertyType.CalAddress
import ICal.PropertyType.CalAddress.Gen (genEmailCalAddress)
import ICal.PropertyType.Gen
import qualified Network.URI as Network
import Test.QuickCheck (forAll)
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

  describe "calAddressHasEmailAddress" $ do
    -- [RFC 2368 section 2](https://datatracker.ietf.org/doc/html/rfc2368#section-2)
    --
    -- @
    --   mailto:addr1%2C%20addr2
    --
    --   is equivalent to
    --
    --   mailto:?to=addr1%2C%20addr2
    --
    --   is equivalent to
    --
    --   mailto:addr1?to=addr2
    -- @
    let withEmailAddress :: [CalAddress]
        withEmailAddress =
          [ "mailto:a@example.com",
            "MAILTO:a@example.com",
            "mailto:a%40example.com",
            "mailto:a@example.com%2C%20b@example.com",
            "mailto:a@example.com?subject=b",
            "mailto:?to=a@example.com",
            "mailto:?TO=a%40example.com",
            "mailto:?%74o=a@example.com",
            "mailto:?subject=b&to=a@example.com",
            "mailto:?to=a@example.com&subject=b",
            "mailto:?to=&to=a@example.com"
          ]
    forM_ withEmailAddress $ \address ->
      it (unwords ["finds one in", show (renderCalAddress address)]) $
        calAddressHasEmailAddress address `shouldBe` True
    let withoutEmailAddress :: [CalAddress]
        withoutEmailAddress =
          [ "https://example.com/a",
            "https://example.com/a@example.com",
            "urn:a@example.com",
            "mailto:",
            "mailto:a",
            "mailto:%2C",
            "mailto:@",
            "mailto:a@",
            "mailto:@example.com",
            "mailto:?to=@example.com",
            "mailto:?to=",
            "mailto:?subject=a@example.com",
            "mailto:?cc=a@example.com",
            "mailto:#a@example.com",
            "mailto:a@example.com?"
          ]
    forM_ withoutEmailAddress $ \address ->
      it (unwords ["finds none in", show (renderCalAddress address)]) $
        calAddressHasEmailAddress address `shouldBe` False

  describe "genEmailCalAddress" $ do
    it "generates valid calendar addresses" $
      genGeneratesValid genEmailCalAddress
    it "generates calendar addresses with an email address" $
      forAll genEmailCalAddress $ \address ->
        calAddressHasEmailAddress address `shouldBe` True
