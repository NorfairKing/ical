{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.URISpec (spec) where

import Conformance
import Control.Exception (evaluate)
import Data.String (fromString)
import ICal.ContentLine
import ICal.PropertyType
import ICal.PropertyType.Gen
import qualified Network.URI as Network
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "URI" $ do
    genValidSpec @URI
    propertyTypeSpec @URI
    -- [check:tag PropertyTypeParseErrorUnparseableURI] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @URI (mkSimpleContentLineValue "no uri") (PropertyTypeParseErrorUnparseableURI "no uri")
    it "does not report an encoding mistake in a value that is no URI without it either" $
      runConform (propertyTypeP @URI (mkSimpleContentLineValue "no uri"))
        `shouldBe` Left (HaltedBecauseOfUnfixableError (PropertyTypeParseErrorUnparseableURI "no uri"))

    -- uri = <As defined in Section 3 of [RFC3986]>
    -- which requires a scheme, so a relative reference is not a URI.
    --
    -- [RFC 3986 section 3](https://datatracker.ietf.org/doc/html/rfc3986#section-3)
    --
    -- @
    -- URI         = scheme ":" hier-part [ "?" query ] [ "#" fragment ]
    -- @
    --
    -- [RFC 3986 section 3](https://datatracker.ietf.org/doc/html/rfc3986#section-3)
    --
    -- @
    -- The scheme and path components are required, though the path may be
    -- empty (no characters).
    -- @
    it "is not valid for a relative reference" $ do
      ref <- maybe (expectationFailure "could not parse relative reference") pure $ Network.parseRelativeReference "relative/path"
      shouldBeInvalid (URI ref)
    it "does not parse a relative reference" $
      parseURI "relative/path" `shouldBe` Nothing

    uri1 <- liftIO $ maybe (expectationFailure "could not parse URI") pure $ Network.parseURI "http://example.com/my-report.txt"

    -- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
    --
    -- @
    -- Example:  The following is a URI for a network file:
    --
    --     http://example.com/my-report.txt
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "http://example.com/my-report.txt")
      (URI uri1)

    uri2 <- liftIO $ maybe (expectationFailure "could not parse URI") pure $ Network.parseURI "http://some.url.with.a.comma/foo,bar"
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "http://some.url.with.a.comma/foo,bar")
      (URI uri2)

    -- [check:tag PropertyTypeFixableErrorUrlTextEncoded] Make sure that this still reaches the error.
    it "can parse (with a fixable error) an incorrectly text-encoded uri" $
      let clv = mkSimpleContentLineValue "http://some.url.with.a.comma/foo\\,bar"
          expected = URI uri2
       in context (show clv) $
            case runConformLenient $ propertyTypeP clv of
              Left err -> expectationFailure $ show err
              Right (actual, notes) -> do
                actual `shouldBe` expected
                notes
                  `shouldBe` Notes
                    { notesFixableErrors = [PropertyTypeFixableErrorUrlTextEncoded "http://some.url.with.a.comma/foo\\,bar"],
                      notesWarnings = []
                    }

  describe "fromString" $
    it "refuses a literal that is not a URI" $
      evaluate (fromString "no uri" :: URI) `shouldThrow` errorCall "unparseable URI in literal string: no uri"
