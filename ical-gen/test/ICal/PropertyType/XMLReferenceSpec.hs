{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.XMLReferenceSpec (spec) where

import Conformance
import Data.Void
import ICal.ContentLine
import ICal.PropertyType
import ICal.PropertyType.Gen
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "XMLReference" $ do
    genValidSpec @XMLReference
    propertyTypeSpec @XMLReference

    -- [section 7 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-7)
    --
    -- @
    -- XML-REFERENCE:  VALUE=XML-REFERENCE indicates that the associated
    --    value references an associated XML artifact and is a URI with an
    --    XPointer anchor value.
    -- @
    it "is not valid without an anchor" $
      shouldBeInvalid (XMLReference "https://example.com/a.xml")
    it "is not valid with an empty anchor" $
      shouldBeInvalid (XMLReference "https://example.com/a.xml#")
    -- [check:tag PropertyTypeParseErrorXMLReferenceWithoutAnchor] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @XMLReference
      (mkSimpleContentLineValue "https://example.com/a.xml#")
      (PropertyTypeParseErrorXMLReferenceWithoutAnchor "https://example.com/a.xml#")
    propertyTypeRefusesSpec @XMLReference
      (mkSimpleContentLineValue "https://example.com/a.xml")
      (PropertyTypeParseErrorXMLReferenceWithoutAnchor "https://example.com/a.xml")
    propertyTypeRefusesSpec @XMLReference
      (mkSimpleContentLineValue "no uri")
      (PropertyTypeParseErrorUnparseableURI "no uri")
    it "does not report an encoding mistake in a value that is no URI without it either" $
      runConform (propertyTypeP @XMLReference (mkSimpleContentLineValue "no uri"))
        `shouldBe` Left (HaltedBecauseOfUnfixableError (PropertyTypeParseErrorUnparseableURI "no uri"))
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "https://example.com/a.xml#xpointer(b)")
      (XMLReference "https://example.com/a.xml#xpointer(b)")

    -- [check:tag PropertyTypeFixableErrorXMLReferenceUnencodedBrackets] Make sure that this still reaches the error.
    it "encodes the brackets in the fragment as a fixable error" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "https://example.com/a.xml#b[1]"))
        `shouldBe` Right
          ( XMLReference "https://example.com/a.xml#b%5B1%5D",
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorXMLReferenceUnencodedBrackets "https://example.com/a.xml#b[1]"],
                notesWarnings = []
              }
          )
    it "leaves the brackets around an IPv6 address alone when it encodes those in the fragment" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "https://[::1]/a.xml#b[1]"))
        `shouldBe` Right
          ( XMLReference "https://[::1]/a.xml#b%5B1%5D",
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorXMLReferenceUnencodedBrackets "https://[::1]/a.xml#b[1]"],
                notesWarnings = []
              }
          )
    it "leaves the brackets of a URI without a fragment alone" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "https://[::1]/a.xml"))
        `shouldBe` (Left (PropertyTypeParseErrorXMLReferenceWithoutAnchor "https://[::1]/a.xml") :: Either PropertyTypeParseError (XMLReference, Notes PropertyTypeFixableError Void))
