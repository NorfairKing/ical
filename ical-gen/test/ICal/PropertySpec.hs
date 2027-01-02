{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertySpec (spec) where

import Conformance
import Conformance.TestUtils (shouldConformStrict)
import Control.Exception (displayException)
import Control.Monad (forM_, when)
import Data.GenValidity.Text
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.Void
import ICal.ContentLine (ContentLine, ContentLineValue (..), ParamName, ParamValue (..), parseContentLineFromUnfoldedLine)
import ICal.Parameter
import ICal.Property
import ICal.Property.Gen
import ICal.Property.Other
import ICal.PropertyType
import ICal.PropertyType.Duration.Gen ()
import ICal.UnfoldedLine (UnfoldedLine (..))
import ICal.WholeTime
import Test.QuickCheck (checkCoverage, cover, forAll, oneof)
import Test.Syd
import Test.Syd.Validity hiding (Location)

spec :: Spec
spec = do
  describe "Begin" $ do
    propertyExampleSpec "BEGIN:VEVENT" (Begin "VEVENT")
    -- [check:tag PropertyFixableErrorDelimiterParameterOmitted] Make sure that this still reaches the error.
    propertyFixesSpec
      "BEGIN;X-A=b,c;X-D=e:VEVENT"
      (Begin "VEVENT")
      ( PropertyFixableErrorDelimiterParameterOmitted "BEGIN" "X-A" ("b" :| ["c"])
          :| [PropertyFixableErrorDelimiterParameterOmitted "BEGIN" "X-D" ("e" :| [])]
      )
    propertyFixesSpec
      "BEGIN;VALUE=TEXT:VEVENT"
      (Begin "VEVENT")
      (PropertyFixableErrorDelimiterParameterOmitted "BEGIN" "VALUE" ("TEXT" :| []) :| [])
    propertyFixesSpec
      "BEGIN;X-A=b;X-A=c:VEVENT"
      (Begin "VEVENT")
      ( PropertyFixableErrorDelimiterParameterOmitted "BEGIN" "X-A" ("b" :| [])
          :| [PropertyFixableErrorDelimiterParameterOmitted "BEGIN" "X-A" ("c" :| [])]
      )

  describe "End" $ do
    propertyExampleSpec "END:VEVENT" (End "VEVENT")
    propertyFixesSpec
      "END;X-A=b:VEVENT"
      (End "VEVENT")
      (PropertyFixableErrorDelimiterParameterOmitted "END" "X-A" ("b" :| []) :| [])
    propertyFixesSpec
      "END;VALUE=DATE:VEVENT"
      (End "VEVENT")
      (PropertyFixableErrorDelimiterParameterOmitted "END" "VALUE" ("DATE" :| []) :| [])

  describe "CalendarScale" $ do
    genValidSpec @CalendarScale
    propertySpec @CalendarScale
    -- [check:tag PropertyParseErrorUnknownCalendarScale] Make sure that this still reaches the error.
    propertyRefusesSpec @CalendarScale "CALSCALE:JULIAN" (PropertyParseErrorUnknownCalendarScale "JULIAN")
    -- [check:tag PropertyParseErrorMismatchedPropertyName] Make sure that this still reaches the error.
    propertyRefusesSpec @CalendarScale "METHOD:GREGORIAN" (PropertyParseErrorMismatchedPropertyName "CALSCALE" "METHOD")

    -- [section 3.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.1)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     CALSCALE:GREGORIAN
    -- @
    propertyExampleSpec "CALSCALE:GREGORIAN" CalendarScaleGregorian

    -- [section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values, and property parameter values are case-insensitive.
    -- @
    propertyParseExampleSpec "CALSCALE:gregorian" CalendarScaleGregorian

  describe "Method" $ do
    genValidSpec @Method
    propertySpec @Method
    -- metvalue   = iana-token
    it "is not valid when empty" $
      shouldBeInvalid (Method "")
    it "is not valid with a space" $
      shouldBeInvalid (Method "REQ UEST")
    -- [section 3.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.2)
    --
    -- @
    -- Example:  The following is a hypothetical example of this property to
    --    convey that the iCalendar object is a scheduling request:
    --
    --     METHOD:REQUEST
    -- @
    propertyExampleSpec "METHOD:REQUEST" (Method "REQUEST")
    propertyExampleSpec "METHOD:PUBLISH" (Method "PUBLISH")
    propertyExampleSpec "METHOD:REPLY" (Method "REPLY")
    propertyExampleSpec "METHOD:ADD" (Method "ADD")
    propertyExampleSpec "METHOD:CANCEL" (Method "CANCEL")
    propertyExampleSpec "METHOD:REFRESH" (Method "REFRESH")
    propertyExampleSpec "METHOD:COUNTER" (Method "COUNTER")
    propertyExampleSpec "METHOD:DECLINECOUNTER" (Method "DECLINECOUNTER")

  describe "CalendarTimeZoneIdentifier" $ do
    genValidSpec @CalendarTimeZoneIdentifier
    propertySpec @CalendarTimeZoneIdentifier
    -- The non-standard X-WR-TIMEZONE property, ubiquitous in the wild (Google
    -- Calendar, Apple, ...), declares the calendar's default display time zone.
    propertyExampleSpec "X-WR-TIMEZONE:Europe/Warsaw" (CalendarTimeZoneIdentifier "Europe/Warsaw")

  describe "ProductIdentifier" $ do
    genValidSpec @ProductIdentifier
    propertySpec @ProductIdentifier
    propertyExampleSpec "PRODID:Example" (ProductIdentifier "Example")
    propertyExampleSpec "PRODID:-//Example/ExampleCalendarClient//EN" (ProductIdentifier "-//Example/ExampleCalendarClient//EN")
    -- [section 3.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.3)
    --
    -- @
    -- Example:  The following is an example of this property.  It does not
    --    imply that English is the default language.
    --
    --     PRODID:-//ABC Corporation//NONSGML My Product//EN
    -- @
    propertyExampleSpec
      "PRODID:-//ABC Corporation//NONSGML My Product//EN"
      (ProductIdentifier "-//ABC Corporation//NONSGML My Product//EN")

  describe "Version" $ do
    genValidSpec @Version
    genValidSpec @VersionIdentifier
    propertySpec @Version
    -- [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     VERSION:2.0
    -- @
    propertyExampleSpec "VERSION:2.0" version20
    -- Only the form of the grammar is valid, see https://github.com/NorfairKing/ical/issues/234
    --
    -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
    --
    -- @
    -- ESCAPED-CHAR = ("\\" / "\;" / "\," / "\N" / "\n")
    -- @
    --
    -- [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
    --
    -- @
    -- vervalue   = "2.0"         ;This memo
    --            / maxver
    --            / (minver ";" maxver)
    -- @
    -- [check:tag PropertyFixableErrorVersionEscapedSemicolon] Make sure that this still reaches the error.
    propertyFixesSpec
      "VERSION:1.0\\;2.0"
      ( Version
          { versionMinimum = Just (VersionIdentifier "1.0"),
            versionMaximum = VersionIdentifier "2.0"
          }
      )
      (PropertyFixableErrorVersionEscapedSemicolon "1.0\\;2.0" :| [])
    it "does not report an escaped semicolon that is not between two versions" $ do
      runConform (propertyContentLineP @Version "VERSION:1.0\\;2.0;3.0")
        `shouldBe` Left (HaltedBecauseOfUnfixableError (PropertyParseErrorUnReadableVersion "1.0\\;2.0;3.0"))
      runConform (propertyContentLineP @Version "VERSION:1.0\\;2.0\\;3.0")
        `shouldBe` Left (HaltedBecauseOfUnfixableError (PropertyParseErrorUnReadableVersion "1.0\\;2.0\\;3.0"))
      runConform (propertyContentLineP @Version "VERSION:1.0\\\\;2.0")
        `shouldBe` Left (HaltedBecauseOfUnfixableError (PropertyParseErrorUnReadableVersion "1.0\\\\;2.0"))
      runConform (propertyContentLineP @Version "VERSION:\\;2.0")
        `shouldBe` Left (HaltedBecauseOfUnfixableError (PropertyParseErrorUnReadableVersion "\\;2.0"))
      runConform (propertyContentLineP @Version "VERSION:1.0\\;")
        `shouldBe` Left (HaltedBecauseOfUnfixableError (PropertyParseErrorUnReadableVersion "1.0\\;"))
    -- [check:tag PropertyParseErrorUnReadableVersion] Make sure that this still reaches the error.
    propertyRefusesSpec @Version "VERSION:a\\b" (PropertyParseErrorUnReadableVersion "a\\b")
    propertyParseExampleSpec "VERSION;VALUE=TEXT:2.0" version20
    -- [check:tag PropertyParseErrorPropertyType] Make sure that this still reaches the error.
    -- [check:tag PropertyTypeParseErrorUnexpectedValueType] Make sure that this still reaches the error.
    propertyRefusesSpec @Version
      "VERSION;VALUE=FLOAT:2.0"
      (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeFloat ValueDataTypeText))
    propertyExampleSpec
      "VERSION:1.0;2.0"
      ( Version
          { versionMinimum = Just (VersionIdentifier "1.0"),
            versionMaximum = VersionIdentifier "2.0"
          }
      )
    -- vervalue   = "2.0" / maxver / (minver ";" maxver)
    it "does not parse an empty version" $
      case runConformLenient (propertyContentLineP @Version "VERSION:") of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "does not parse more than two versions" $
      case runConformLenient (propertyContentLineP @Version "VERSION:1.0;2.0;3.0") of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value

  describe "Attachment" $ do
    genValidSpec @Attachment
    propertySpec @Attachment
    propertyParseExampleSpec
      "ATTACH;VALUE=URI;FMTTYPE=text/plain:https://example.com/a.txt"
      (AttachmentURI (Just (FormatType (RegName "text") (RegName "plain"))) "https://example.com/a.txt")
    -- [check:tag PropertyParseErrorValueMismatch] Make sure that this still reaches the error.
    propertyRefusesSpec @Attachment "ATTACH;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "ATTACH" (Just ValueDataTypeText) (Just ValueDataTypeURI) [ValueDataTypeBinary])
    -- Only the grammar of a BINARY value names VALUE and ENCODING, which has each
    -- of them once.
    --
    -- [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
    --
    -- @
    -- attach     = "ATTACH" attachparam ( ":" uri ) /
    --              (
    --                ";" "ENCODING" "=" "BASE64"
    --                ";" "VALUE" "=" "BINARY"
    --                ":" binary
    --              )
    --              CRLF
    -- @
    propertyFixesSpec
      "ATTACH;ENCODING=BASE64;ENCODING=BASE64;VALUE=BINARY:YQ=="
      (AttachmentBinary Nothing (Binary "a"))
      [PropertyFixableErrorDuplicateParameter "ENCODING"]
    propertyFixesSpec
      "ATTACH;FMTTYPE=text/html;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:YQ=="
      (AttachmentBinary (Just (FormatType (RegName "text") (RegName "plain"))) (Binary "a"))
      [PropertyFixableErrorDuplicateParameter "FMTTYPE"]
    propertyFixesSpec
      "ATTACH;ENCODING=BASE64;VALUE=BINARY;VALUE=binary:YQ=="
      (AttachmentBinary Nothing (Binary "a"))
      [PropertyFixableErrorDuplicateParameter "VALUE"]
    propertyFixesSpec
      "ATTACH;VALUE=BINARY;VALUE=URI:https://example.com/a"
      (AttachmentURI Nothing "https://example.com/a")
      [PropertyFixableErrorDuplicateParameter "VALUE"]
    -- From [Erratum 5602](https://www.rfc-editor.org/errata/eid5602):
    --
    -- @
    -- Section 3.1.3 says:
    --
    --      ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIH
    --       F1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4
    --
    -- It should say:
    --
    --      ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIH
    --       F1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4=
    --
    -- Notes:
    --
    -- The base64 text used in the example misses the base64 padding. RFC 5545
    -- appears to be using base64 according to RFC 4648 Section 4 with padding
    -- throughout, except for this example. (The corrected text decodes to "The
    -- quick brown fox jumps over the lazy dog.") Beyond temporary confusion in
    -- implementers, it is possible that this example will turn up in a test suite
    -- and ultimately cause unnecessarily lenient behavior of decoders ("soup"); it
    -- should be either clarified that this lenient behavior is not the intention
    -- or the behavior should be codified.
    -- @
    propertyExampleSpec
      "ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIHF1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4="
      (AttachmentBinary (Just (FormatType (RegName "text") (RegName "plain"))) "VGhlIHF1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4=")

    -- [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
    --
    -- @
    -- Example:  The following are examples of this property:
    --
    --     ATTACH:CID:jsmith.part3.960817T083000.xyzMail@example.com
    --
    --     ATTACH;FMTTYPE=application/postscript:ftp://example.com/pub/
    --      reports/r-960812.ps
    -- @
    propertyExampleSpec
      "ATTACH:CID:jsmith.part3.960817T083000.xyzMail@example.com"
      (AttachmentURI Nothing "CID:jsmith.part3.960817T083000.xyzMail@example.com")
    propertyExampleSpec
      "ATTACH;FMTTYPE=application/postscript:ftp://example.com/pub/reports/r-960812.ps"
      (AttachmentURI (Just (FormatType (RegName "application") (RegName "postscript"))) "ftp://example.com/pub/reports/r-960812.ps")

    -- [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
    --
    -- @
    -- Example:  The following is an example of a "BASE64" encoded binary
    --    value data:
    --
    --   ATTACH;FMTTYPE=image/vnd.microsoft.icon;ENCODING=BASE64;VALUE
    --    =BINARY:AAABAAEAEBAQAAEABAAoAQAAFgAAACgAAAAQAAAAIAAAAAEABAAA
    --    AAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAAAAgIAAAICAgADAwMAA////AAAA
    --    AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
    --    AAAAAAAAAAAAAAAAAAAAAAMwAAAAAAABNEMQAAAAAAAkQgAAAAAAJEREQgAA
    --    ACECQ0QgEgAAQxQzM0E0AABERCRCREQAADRDJEJEQwAAAhA0QwEQAAAAAERE
    --    AAAAAAAAREQAAAAAAAAkQgAAAAAAAAMgAAAAAAAAAAAAAAAAAAAAAAAAAAAA
    --    AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
    --    AAAAAAAAAAAA
    -- @
    propertyExampleSpec
      "ATTACH;FMTTYPE=image/vnd.microsoft.icon;ENCODING=BASE64;VALUE=BINARY:AAABAAEAEBAQAAEABAAoAQAAFgAAACgAAAAQAAAAIAAAAAEABAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAAAAgIAAAICAgADAwMAA////AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAMwAAAAAAABNEMQAAAAAAAkQgAAAAAAJEREQgAAACECQ0QgEgAAQxQzM0E0AABERCRCREQAADRDJEJEQwAAAhA0QwEQAAAAAEREAAAAAAAAREQAAAAAAAAkQgAAAAAAAAMgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
      ( AttachmentBinary
          (Just (FormatType (RegName "image") (RegName "vnd.microsoft.icon")))
          "AAABAAEAEBAQAAEABAAoAQAAFgAAACgAAAAQAAAAIAAAAAEABAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAAAAgIAAAICAgADAwMAA////AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAMwAAAAAAABNEMQAAAAAAAkQgAAAAAAJEREQgAAACECQ0QgEgAAQxQzM0E0AABERCRCREQAADRDJEJEQwAAAhA0QwEQAAAAAEREAAAAAAAAREQAAAAAAAAkQgAAAAAAAAMgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
      )

  describe "Categories" $ do
    genValidSpec @Categories
    propertySpec @Categories

    -- [section 3.8.1.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.2)
    --
    -- @
    --    Example:  The following are examples of this property:
    --
    --        CATEGORIES:APPOINTMENT,EDUCATION
    --
    --        CATEGORIES:MEETING
    -- @
    propertyExampleSpec "CATEGORIES:APPOINTMENT,EDUCATION" (makeCategories ["APPOINTMENT", "EDUCATION"])
    propertyExampleSpec "CATEGORIES:MEETING" (makeCategories ["MEETING"])
    -- categories = "CATEGORIES" catparam ":" text *("," text) CRLF
    -- holds at least one text, which may be empty.
    propertyExampleSpec "CATEGORIES:" (makeCategories [""])

    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- CATEGORIES:BUSINESS,HUMAN RESOURCES
    -- @
    propertyExampleSpec "CATEGORIES:BUSINESS,HUMAN RESOURCES" (makeCategories ["BUSINESS", "HUMAN RESOURCES"])

    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- CATEGORIES:ANNIVERSARY,PERSONAL,SPECIAL OCCASION
    -- @
    propertyExampleSpec "CATEGORIES:ANNIVERSARY,PERSONAL,SPECIAL OCCASION" (makeCategories ["ANNIVERSARY", "PERSONAL", "SPECIAL OCCASION"])

    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    -- CATEGORIES:FAMILY,FINANCE
    -- @
    propertyExampleSpec "CATEGORIES:FAMILY,FINANCE" (makeCategories ["FAMILY", "FINANCE"])

  describe "RecurrenceIdentifier" $ do
    genValidSpec @RecurrenceIdentifier
    propertySpec @RecurrenceIdentifier
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- If the property's value is the default value type, then this
    -- parameter need not be specified.  However, if the property's
    -- default value type is overridden by some other allowable value
    -- type, then this parameter MUST be specified.
    -- @
    propertyFixesSpec
      "RECURRENCE-ID:20081006"
      (RecurrenceIdentifierDate Nothing (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "RECURRENCE-ID" "20081006" :| [])
    propertyFixesSpec
      "RECURRENCE-ID;VALUE=DATE-TIME:20081006"
      (RecurrenceIdentifierDate Nothing (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "RECURRENCE-ID" "20081006" :| [])
    propertyFixesSpec
      "RECURRENCE-ID;RANGE=THISANDFUTURE:20081006"
      (RecurrenceIdentifierDate (Just RecurrenceIdentifierRangeThisAndFuture) (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "RECURRENCE-ID" "20081006" :| [])
    propertyFixesSpec
      "RECURRENCE-ID;VALUE=DATE-TIME;RANGE=THISANDFUTURE:20081006"
      (RecurrenceIdentifierDate (Just RecurrenceIdentifierRangeThisAndFuture) (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "RECURRENCE-ID" "20081006" :| [])
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The "TZID" property parameter MUST NOT be applied to DATE
    -- properties and DATE-TIME or TIME properties whose time values are
    -- specified in UTC.
    -- @
    propertyFixesSpec
      "RECURRENCE-ID;TZID=Europe/Zurich:20081006"
      (RecurrenceIdentifierDate Nothing (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "RECURRENCE-ID" "20081006" :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" (ParamValueUnquoted "Europe/Zurich" :| []))])
    propertyParseExampleSpec
      "RECURRENCE-ID;VALUE=DATE-TIME;RANGE=THISANDFUTURE:19980401T133000Z"
      (RecurrenceIdentifierDateTime (Just RecurrenceIdentifierRangeThisAndFuture) (DateTimeUTC (WholeUTCTime (fromGregorian 1998 04 01) 48600)))
    propertyRefusesSpec @RecurrenceIdentifier "RECURRENCE-ID;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "RECURRENCE-ID" (Just ValueDataTypeText) (Just ValueDataTypeDateTime) [ValueDataTypeDate])
    -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
    --
    -- @
    -- Example:  The following are examples of this property:
    --
    --     RECURRENCE-ID;VALUE=DATE:19960401
    --
    --     RECURRENCE-ID;RANGE=THISANDFUTURE:19960120T120000Z
    -- @
    propertyExampleSpec
      "RECURRENCE-ID;VALUE=DATE:19960401"
      (RecurrenceIdentifierDate Nothing (Date (fromGregorian 1996 04 01)))
    propertyExampleSpec
      "RECURRENCE-ID;RANGE=THISANDFUTURE:19960120T120000Z"
      ( RecurrenceIdentifierDateTime
          (Just RecurrenceIdentifierRangeThisAndFuture)
          ( DateTimeUTC
              ( wholeLocalTimeToUTC
                  utc
                  (WholeLocalTime (fromGregorian 1996 01 20) (WholeTimeOfDay 12 00 00))
              )
          )
      )
    -- [section 3.2.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.13)
    --
    -- @
    -- RECURRENCE-ID;RANGE=THISANDFUTURE:19980401T133000Z
    -- @
    propertyExampleSpec
      "RECURRENCE-ID;RANGE=THISANDFUTURE:19980401T133000Z"
      ( RecurrenceIdentifierDateTime
          (Just RecurrenceIdentifierRangeThisAndFuture)
          ( DateTimeUTC
              ( wholeLocalTimeToUTC
                  utc
                  (WholeLocalTime (fromGregorian 1998 04 01) (WholeTimeOfDay 13 30 00))
              )
          )
      )

  describe "UID" $ do
    genValidSpec @UID
    propertySpec @UID

    -- [section 3.8.4.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.7)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     UID:19960401T080045Z-4000F192713-0052@example.com
    -- @
    propertyExampleSpec
      "UID:19960401T080045Z-4000F192713-0052@example.com"
      (UID "19960401T080045Z-4000F192713-0052@example.com")

    -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
    --
    -- @
    -- UID:19970610T172345Z-AF23B2@example.com
    -- @
    propertyExampleSpec
      "UID:19970610T172345Z-AF23B2@example.com"
      (UID "19970610T172345Z-AF23B2@example.com")

    -- [RFC 7986 section 5.3](https://datatracker.ietf.org/doc/html/rfc7986#section-5.3)
    --
    -- @
    -- The following is an example of such a property value:
    --
    -- UID:5FC53010-1267-4F8E-BC28-1D7AE55A7C99
    -- @
    propertyExampleSpec
      "UID:5FC53010-1267-4F8E-BC28-1D7AE55A7C99"
      (UID "5FC53010-1267-4F8E-BC28-1D7AE55A7C99")

  describe "TimeZoneIdentifier" $ do
    genValidSpec @TimeZoneIdentifier
    propertySpec @TimeZoneIdentifier
    -- [section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
    --
    -- @
    -- Example:  The following are examples of non-globally unique time zone
    --    identifiers:
    --
    --     TZID:America/New_York
    --
    --     TZID:America/Los_Angeles
    -- @
    propertyExampleSpec "TZID:America/New_York" (TimeZoneIdentifier "America/New_York")
    propertyExampleSpec "TZID:America/Los_Angeles" (TimeZoneIdentifier "America/Los_Angeles")
    -- [section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
    --
    -- @
    -- The following is an example of a fictitious globally unique time
    -- zone identifier:
    --
    --  TZID:/example.org/America/New_York
    -- @
    propertyExampleSpec "TZID:/example.org/America/New_York" (TimeZoneIdentifier "/example.org/America/New_York")

  describe "DateTimeCompleted" $ do
    genValidSpec @DateTimeCompleted
    propertySpec @DateTimeCompleted
    propertyFixesSpec
      "COMPLETED;VALUE=TEXT:20200101T000000Z"
      (DateTimeCompleted (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "COMPLETED" (("TEXT" :| []) :| []) ValueDataTypeDateTime :| [])

    -- [section 3.8.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.1)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --  COMPLETED:19960401T150000Z
    -- @
    propertyExampleSpec "COMPLETED:19960401T150000Z" (DateTimeCompleted (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 01) (WholeTimeOfDay 15 00 00))))

  describe "DateTimeStamp" $ do
    genValidSpec @DateTimeStamp
    propertySpec @DateTimeStamp
    propertyFixesSpec
      "DTSTAMP;VALUE=TEXT:20200101T000000Z"
      (DateTimeStamp (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "DTSTAMP" (("TEXT" :| []) :| []) ValueDataTypeDateTime :| [])
    propertyFixesSpec
      "DTSTAMP;VALUE=DATE;TZID=Europe/Zurich:20200101T120000"
      (DateTimeStamp (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 12 00 00))))
      ( PropertyFixableErrorWrongValueDataType "DTSTAMP" (("DATE" :| []) :| []) ValueDataTypeDateTime
          :| [PropertyFixableErrorDateTimeNotUTC (DateTimeZoned "Europe/Zurich" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 12 00 00)))]
      )
    propertyParseExampleSpec
      "DTSTAMP;VALUE=DATE-TIME:19971210T080000Z"
      (DateTimeStamp (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 12 10) (WholeTimeOfDay 08 00 00))))
    -- [section 3.8.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.2)
    --
    -- @
    -- Example:
    --
    --     DTSTAMP:19971210T080000Z
    -- @
    propertyExampleSpec
      "DTSTAMP:19971210T080000Z"
      (DateTimeStamp (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 12 10) (WholeTimeOfDay 08 00 00))))
    propertyParseExampleSpec
      "DTSTAMP;VALUE=DATE-TIME:18581117T000000Z"
      (DateTimeStamp (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1858 11 17) (WholeTimeOfDay 00 00 00))))
    propertyExampleSpec
      "DTSTAMP:18581117T000000Z"
      (DateTimeStamp (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1858 11 17) (WholeTimeOfDay 00 00 00))))

  describe "DateTimeDue" $ do
    genValidSpec @DateTimeDue
    propertySpec @DateTimeDue
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- If the property's value is the default value type, then this
    -- parameter need not be specified.  However, if the property's
    -- default value type is overridden by some other allowable value
    -- type, then this parameter MUST be specified.
    -- @
    propertyFixesSpec
      "DUE:20081006"
      (DateTimeDueDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DUE" "20081006" :| [])
    propertyFixesSpec
      "DUE;VALUE=DATE-TIME:20081006"
      (DateTimeDueDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DUE" "20081006" :| [])
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The "TZID" property parameter MUST NOT be applied to DATE
    -- properties and DATE-TIME or TIME properties whose time values are
    -- specified in UTC.
    -- @
    propertyFixesSpec
      "DUE;TZID=Europe/Zurich:20081006"
      (DateTimeDueDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DUE" "20081006" :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" (ParamValueUnquoted "Europe/Zurich" :| []))])
    propertyRefusesSpec @DateTimeDue "DUE;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "DUE" (Just ValueDataTypeText) (Just ValueDataTypeDateTime) [ValueDataTypeDate])

    -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     DUE:19980430T000000Z
    -- @
    propertyExampleSpec "DUE:19980430T000000Z" (DateTimeDueDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1998 04 30) (WholeTimeOfDay 00 00 00)))))
    propertyParseExampleSpec "DUE;VALUE=DATE-TIME:19980430T000000Z" (DateTimeDueDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1998 04 30) (WholeTimeOfDay 00 00 00)))))

  describe "DateTimeStart" $ do
    genValidSpec @DateTimeStart
    propertySpec @DateTimeStart
    it "gives the reason for refusing a second 60 in UTC that is not a leap second" $
      runConform (propertyContentLineP "DTSTART:20200102T120060Z" :: Conform PropertyParseError PropertyFixableError Void DateTimeStart)
        `shouldBe` Left (HaltedBecauseOfStrictness (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorNotLeapSecond "20200102T120060Z")))
    -- [check:tag PropertyFixableErrorDateWithoutValueDataType] Make sure that this still reaches the error.
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- If the property's value is the default value type, then this
    -- parameter need not be specified.  However, if the property's
    -- default value type is overridden by some other allowable value
    -- type, then this parameter MUST be specified.
    -- @
    propertyFixesSpec
      "DTSTART:20081006"
      (DateTimeStartDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DTSTART" "20081006" :| [])
    propertyFixesSpec
      "DTSTART;VALUE=DATE-TIME:20081006"
      (DateTimeStartDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DTSTART" "20081006" :| [])
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The "TZID" property parameter MUST NOT be applied to DATE
    -- properties and DATE-TIME or TIME properties whose time values are
    -- specified in UTC.
    -- @
    propertyFixesSpec
      "DTSTART;TZID=Europe/Zurich:20081006"
      (DateTimeStartDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DTSTART" "20081006" :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" (ParamValueUnquoted "Europe/Zurich" :| []))])
    let notDates :: [(String, ContentLine)]
        notDates =
          [ ("a day short of a digit", "DTSTART:2008100"),
            ("a digit too many", "DTSTART:200810060"),
            ("a month that does not exist", "DTSTART:20081306"),
            ("a day that does not exist", "DTSTART:20080230"),
            ("the UTC designator", "DTSTART:20081006Z"),
            ("separators", "DTSTART:2008-10-06"),
            ("whitespace", "DTSTART: 20081006"),
            ("two dates", "DTSTART:20081006,20081007")
          ]
    forM_ notDates $ \(description, contentLine) ->
      it (unwords ["does not read a value with", description, "as a date"]) $
        case runConformLenient (propertyContentLineP contentLine) of
          Left _ -> pure ()
          Right (value, _) -> expectationFailure $ show (value :: DateTimeStart)
    propertyRefusesSpec @DateTimeStart "DTSTART;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "DTSTART" (Just ValueDataTypeText) (Just ValueDataTypeDateTime) [ValueDataTypeDate])
    -- [section 3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.5)
    --
    -- @
    -- The following is an example of a property:
    --
    --     DTSTART:19960415T133000Z
    -- @
    propertyExampleSpec
      "DTSTART:19960415T133000Z"
      (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1996 04 15) (13 * 3600 + 30 * 60))))

    -- [section 3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.5)
    --
    -- @
    -- For example, the property name "DUE" is the same
    -- as "due" and "Due", DTSTART;TZID=America/New_York:19980714T120000 is
    -- the same as DtStart;TzID=America/New_York:19980714T120000.
    -- @
    describe "property and parameter names that differ only in case" $ do
      let due = DateTimeDueDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1998 04 30) 0))
      propertyExampleSpec "DUE:19980430T000000Z" due
      propertyParseExampleSpec "due:19980430T000000Z" due
      propertyParseExampleSpec "Due:19980430T000000Z" due
      let start = DateTimeStartDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 1998 07 14) (WholeTimeOfDay 12 00 00)))
      propertyExampleSpec "DTSTART;TZID=America/New_York:19980714T120000" start
      propertyParseExampleSpec "DtStart;TzID=America/New_York:19980714T120000" start

    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- Example:  The following represents July 14, 1997, at 1:30 PM in New
    --    York City in each of the three time formats, using the "DTSTART"
    --    property.
    --
    --     DTSTART:19970714T133000                   ; Local time
    --     DTSTART:19970714T173000Z                  ; UTC time
    --     DTSTART;TZID=America/New_York:19970714T133000
    --                                               ; Local time and time
    --                                               ; zone reference
    -- @
    propertyExampleSpec
      "DTSTART:19970714T133000"
      (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 13 30 00))))
    propertyExampleSpec
      "DTSTART:19970714T173000Z"
      (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 07 14) (17 * 3600 + 30 * 60))))
    propertyExampleSpec
      "DTSTART;TZID=America/New_York:19970714T133000"
      (DateTimeStartDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 13 30 00))))

    -- [section 3.8.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.4)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     DTSTART:19980118T073000Z
    -- @
    propertyExampleSpec
      "DTSTART:19980118T073000Z"
      (DateTimeStartDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1998 01 18) (WholeTimeOfDay 07 30 00)))))
    propertyParseExampleSpec
      "DTSTART;VALUE=DATE-TIME:19980118T073000Z"
      (DateTimeStartDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1998 01 18) (WholeTimeOfDay 07 30 00)))))

  describe "Resources" $ do
    genValidSpec @Resources
    propertySpec @Resources

    -- [section 3.8.1.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.10)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     RESOURCES:EASEL,PROJECTOR,VCR
    --
    --     RESOURCES;LANGUAGE=fr:Nettoyeur haute pression
    -- @
    propertyExampleSpec
      "RESOURCES:EASEL,PROJECTOR,VCR"
      (makeResources ["EASEL", "PROJECTOR", "VCR"])
    -- resources  = "RESOURCES" resrcparam ":" text *("," text) CRLF
    -- holds at least one text, which may be empty.
    propertyExampleSpec "RESOURCES:" (makeResources [""])
    propertyExampleSpec
      "RESOURCES;LANGUAGE=fr:Nettoyeur haute pression"
      ( (makeResources ["Nettoyeur haute pression"])
          { resourcesLanguage = Just "fr"
          }
      )
    propertyExampleSpec
      "RESOURCES;ALTREP=\"http://example.com/r.html\";LANGUAGE=en:EASEL,VCR"
      ( (makeResources ["EASEL", "VCR"])
          { resourcesAlternateTextRepresentation = Just "http://example.com/r.html",
            resourcesLanguage = Just "en"
          }
      )

  describe "Classification" $ do
    genValidSpec @Classification
    propertySpec @Classification
    -- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     CLASS:PUBLIC
    -- @
    propertyExampleSpec
      "CLASS:PUBLIC"
      ClassificationPublic
    -- [section 8.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-8.2.6)
    --
    -- @
    -- CLASS:TOP-SECRET
    -- @
    propertyExampleSpec
      "CLASS:TOP-SECRET"
      (ClassificationOther "TOP-SECRET")

    -- [section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values, and property parameter values are case-insensitive.
    -- @
    propertyParseExampleSpec "CLASS:public" ClassificationPublic
    propertyParseExampleSpec "CLASS:Private" ClassificationPrivate
    propertyParseExampleSpec "CLASS:confidential" ClassificationConfidential
    propertyExampleSpec "CLASS:x-Secret" (ClassificationOther "x-Secret")
    it "is not valid with a known value in any case as another value" $
      forM_ (["PUBLIC", "public", "Private", "confidential"] :: [T.Text]) $ \t ->
        shouldBeInvalid (ClassificationOther t)

  describe "Organizer" $ do
    genValidSpec @Organizer
    propertySpec @Organizer

    -- [section 3.8.4.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.3)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     ORGANIZER;CN=John Smith:mailto:jsmith@example.com
    --
    --    The following is an example of this property with a pointer to the
    --    directory information associated with the organizer:
    --
    --     ORGANIZER;CN=JohnSmith;DIR="ldap://example.com:6666/o=DC%20Ass
    --      ociates,c=US???(cn=John%20Smith)":mailto:jsmith@example.com
    --
    --    The following is an example of this property used by another
    --    calendar user who is acting on behalf of the organizer, with
    --    responses intended to be sent back to the organizer, not the other
    --    calendar user:
    --
    --     ORGANIZER;SENT-BY="mailto:jane_doe@example.com":
    --      mailto:jsmith@example.com
    -- @
    propertyExampleSpec
      "ORGANIZER;CN=John Smith:mailto:jsmith@example.com"
      ((makeOrganizer "mailto:jsmith@example.com") {organizerCommonName = Just "John Smith"})
    propertyExampleSpec
      "ORGANIZER;CN=JohnSmith;DIR=\"ldap://example.com:6666/o=DC%20Associates,c=US???(cn=John%20Smith)\":mailto:jsmith@example.com"
      ( (makeOrganizer "mailto:jsmith@example.com")
          { organizerCommonName = Just "JohnSmith",
            organizerDirectoryEntryReference = Just (DirectoryEntryReference "ldap://example.com:6666/o=DC%20Associates,c=US???(cn=John%20Smith)")
          }
      )
    propertyExampleSpec
      "ORGANIZER;SENT-BY=\"mailto:jane_doe@example.com\":mailto:jsmith@example.com"
      ( (makeOrganizer "mailto:jsmith@example.com")
          { organizerSentBy = Just (SentBy "mailto:jane_doe@example.com")
          }
      )

  describe "Created" $ do
    genValidSpec @Created
    propertySpec @Created
    -- [check:tag PropertyFixableErrorWrongValueDataType] Make sure that this still reaches the error.
    propertyFixesSpec
      "CREATED;VALUE=TEXT:20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "CREATED" (("TEXT" :| []) :| []) ValueDataTypeDateTime :| [])
    propertyFixesSpec
      "CREATED;VALUE=TEXT,URI:20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "CREATED" (("TEXT" :| ["URI"]) :| []) ValueDataTypeDateTime :| [])
    propertyParseExampleSpec
      "CREATED;VALUE=DATE-TIME;VALUE=DATE-TIME:20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
    propertyFixesSpec
      "CREATED;VALUE=TEXT;VALUE=DATE-TIME:20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorConflictingOccurrences "VALUE" [["TEXT"], ["DATE-TIME"]])) :| [])
    propertyFixesSpec
      "CREATED;VALUE=DATE-TIME;VALUE=TEXT:20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "CREATED" [["DATE-TIME"], ["TEXT"]] ValueDataTypeDateTime :| [])
    propertyFixesSpec
      "CREATED;VALUE=TEXT;VALUE=TEXT:20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "CREATED" [["TEXT"], ["TEXT"]] ValueDataTypeDateTime :| [])
    propertyFixesSpec
      "CREATED;VALUE=\"TEXT\":20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "CREATED" ((ParamValueQuoted "TEXT" :| []) :| []) ValueDataTypeDateTime :| [])
    propertyFixesSpec
      "CREATED;VALUE=\"a b\":20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "CREATED" ((ParamValueQuoted "a b" :| []) :| []) ValueDataTypeDateTime :| [])
    propertyFixesSpec
      "CREATED;VALUE=\"DATE-TIME\":20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorQuotedValue "VALUE" "DATE-TIME")) :| [])
    propertyFixesSpec
      "CREATED;VALUE=TEXT;TZID=America/New_York:20200101T000000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      ( PropertyFixableErrorWrongValueDataType "CREATED" (("TEXT" :| []) :| []) ValueDataTypeDateTime
          :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" ("America/New_York" :| []))]
      )
    propertyRefusesSpec @Created "CREATED;VALUE=DATE:20200101" (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeDate ValueDataTypeDateTime))
    -- [section 3.8.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.1)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     CREATED:19960329T133000Z
    -- @
    propertyExampleSpec
      "CREATED:19960329T133000Z"
      (Created (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 03 29) (WholeTimeOfDay 13 30 00))))

  describe "Summary" $ do
    genValidSpec @Summary
    propertySpec @Summary
    -- [section 3.8.1.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.12)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; but MUST NOT occur more than once.
    -- ;
    -- (";" altrepparam) / (";" languageparam) /
    -- ;
    -- ; The following is OPTIONAL,
    -- ; and MAY occur more than once.
    -- ;
    -- (";" other-param)
    -- @
    propertyFixesSpec
      "SUMMARY;LANGUAGE=en;LANGUAGE=en;LANGUAGE=de;ALTREP=\"https://example.com/a\";ALTREP=\"https://example.com/b\":hi"
      ( (makeSummary "hi")
          { summaryAlternateTextRepresentation = Just "https://example.com/b",
            summaryLanguage = Just "de"
          }
      )
      [PropertyFixableErrorDuplicateParameter "ALTREP", PropertyFixableErrorDuplicateParameter "LANGUAGE"]
    propertyParseExampleSpec "SUMMARY;X-A=1;X-A=2;CUTYPE=ROOM;CUTYPE=GROUP;VALUE=TEXT;VALUE=TEXT:hi" (makeSummary "hi")
    propertyRefusesSpec @Summary "SUMMARY;VALUE=URI:foo" (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeURI ValueDataTypeText))
    -- [section 3.8.1.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.12)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     SUMMARY:Department Party
    -- @

    propertyExampleSpec
      "SUMMARY:Department Party"
      Summary
        { summaryContents = "Department Party",
          summaryAlternateTextRepresentation = Nothing,
          summaryLanguage = Nothing
        }

  describe "Description" $ do
    genValidSpec @Description
    propertySpec @Description

    -- [section 3.8.1.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.5)
    --
    -- @
    -- Example:  The following is an example of this property with formatted
    --    line breaks in the property value:
    --
    --     DESCRIPTION:Meeting to provide technical review for "Phoenix"
    --       design.\nHappy Face Conference Room. Phoenix design team
    --       MUST attend this meeting.\nRSVP to team leader.
    -- @
    propertyExampleSpec
      "DESCRIPTION:Meeting to provide technical review for \"Phoenix\" design.\\nHappy Face Conference Room. Phoenix design team MUST attend this meeting.\\nRSVP to team leader."
      Description
        { descriptionContents = "Meeting to provide technical review for \"Phoenix\" design.\nHappy Face Conference Room. Phoenix design team MUST attend this meeting.\nRSVP to team leader.",
          descriptionAlternateTextRepresentation = Nothing,
          descriptionLanguage = Nothing
        }

  describe "GeographicPosition" $ do
    genValidSpec @GeographicPosition
    it "generates positions at the bounds and far longitudes" $
      checkCoverage $
        forAllValid $ \(GeographicPosition lat lon) ->
          cover 1 (lat == 90) "north pole" $
            cover 1 (lat == -90) "south pole" $
              cover 1 (lat /= 0 && abs lat < 1e-3) "latitude near the equator" $
                cover 1 (abs lon > 360) "far longitude" True
    it "is valid at both poles" $ do
      shouldBeValid
        ( GeographicPosition
            { geographicPositionLat = 90,
              geographicPositionLon = 0
            }
        )
      shouldBeValid
        ( GeographicPosition
            { geographicPositionLat = -90,
              geographicPositionLon = 0
            }
        )
    it "is not valid beyond a pole" $ do
      shouldBeInvalid
        ( GeographicPosition
            { geographicPositionLat = 90.5,
              geographicPositionLon = 0
            }
        )
      shouldBeInvalid
        ( GeographicPosition
            { geographicPositionLat = -90.5,
              geographicPositionLon = 0
            }
        )
    propertySpec @GeographicPosition
    -- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
    --
    -- @
    --    Any spatial address with a latitude of +90 (90) or -90 degrees
    --    will specify the position at the North or South Pole,
    --    respectively.
    -- @
    propertyExampleSpec
      "GEO:-90.0;0.0"
      ( GeographicPosition
          { geographicPositionLat = -90,
            geographicPositionLon = 0
          }
      )
    -- [check:tag PropertyParseErrorUnReadableGeographicPosition] Make sure that this still reaches the error.
    propertyRefusesSpec @GeographicPosition "GEO:somewhere" (PropertyParseErrorUnReadableGeographicPosition "somewhere")
    propertyRefusesSpec @GeographicPosition "GEO:12.3\\,45.6" (PropertyParseErrorUnReadableGeographicPosition "12.3\\,45.6")
    -- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
    --
    -- @
    -- Value Type:  FLOAT.  The value MUST be two SEMICOLON-separated FLOAT
    --    values.
    -- @
    propertyParseExampleSpec
      "GEO;VALUE=FLOAT:37.386013;-122.082932"
      ( GeographicPosition
          { geographicPositionLat = 37.386013,
            geographicPositionLon = -122.082932
          }
      )
    propertyRefusesSpec @GeographicPosition
      "GEO;VALUE=TEXT:37.386013;-122.082932"
      (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeText ValueDataTypeFloat))
    it "does not report the encoding of a value that does not have two parts" $
      runConform (propertyContentLineP @GeographicPosition "GEO:12.3\\,45.6")
        `shouldBe` Left (HaltedBecauseOfUnfixableError (PropertyParseErrorUnReadableGeographicPosition "12.3\\,45.6"))
    -- [check:tag PropertyFixableErrorGeographicPositionTextEncoded] Make sure that this still reaches the error.
    it "parses a position with an escaped semicolon, with a fixable error" $
      runConformLenient (propertyContentLineP "GEO:12.3\\;45.6")
        `shouldBe` Right
          ( GeographicPosition
              { geographicPositionLat = 12.3,
                geographicPositionLon = 45.6
              },
            Notes
              { notesFixableErrors = [PropertyFixableErrorGeographicPositionTextEncoded "12.3\\;45.6"],
                notesWarnings = []
              }
          )
    -- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     GEO:37.386013;-122.082932
    -- @
    propertyExampleSpec
      "GEO:37.386013;-122.082932"
      ( GeographicPosition
          { geographicPositionLat = 37.386013,
            geographicPositionLon = -122.082932
          }
      )
    -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
    propertyExampleSpec
      "GEO:0.05;-0.000001"
      ( GeographicPosition
          { geographicPositionLat = 0.05,
            geographicPositionLon = -0.000001
          }
      )
    propertyParseExampleSpec
      "GEO:+37.386013;+122.082932"
      ( GeographicPosition
          { geographicPositionLat = 37.386013,
            geographicPositionLon = 122.082932
          }
      )
    -- [check:tag PropertyFixableErrorPropertyType] Make sure that this still reaches the error.
    it "reads an exponent, when parsing leniently" $
      runConformLenient (propertyContentLineP "GEO:1e1;1")
        `shouldBe` Right
          ( GeographicPosition
              { geographicPositionLat = 10,
                geographicPositionLon = 1
              },
            Notes
              { notesFixableErrors = [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorFloatNotInGrammar "1e1")],
                notesWarnings = []
              }
          )

  describe "LastModified" $ do
    genValidSpec @LastModified
    propertySpec @LastModified
    propertyFixesSpec
      "LAST-MODIFIED;VALUE=TEXT:20200101T000000Z"
      (LastModified (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 00 00 00))))
      (PropertyFixableErrorWrongValueDataType "LAST-MODIFIED" (("TEXT" :| []) :| []) ValueDataTypeDateTime :| [])
    -- From the spec:
    -- [section 3.8.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.3)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     LAST-MODIFIED:19960817T133000Z
    -- @
    propertyExampleSpec
      "LAST-MODIFIED:19960817T133000Z"
      (LastModified (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 08 17) (WholeTimeOfDay 13 30 00))))

  describe "Location" $ do
    genValidSpec @Location
    propertySpec @Location
    -- From the spec:
    -- [section 3.8.1.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.7)
    --
    -- @
    -- Example:  The following are some examples of this property:
    --
    --     LOCATION:Conference Room - F123\, Bldg. 002
    --
    --     LOCATION;ALTREP="http://xyzcorp.com/conf-rooms/f123.vcf":
    --      Conference Room - F123\, Bldg. 002
    -- @
    propertyExampleSpec
      "LOCATION:Conference Room - F123\\, Bldg. 002"
      Location
        { locationContents = "Conference Room - F123, Bldg. 002",
          locationAlternateTextRepresentation = Nothing,
          locationLanguage = Nothing
        }
    propertyExampleSpec
      "LOCATION;ALTREP=\"http://xyzcorp.com/conf-rooms/f123.vcf\":Conference Room - F123\\, Bldg. 002"
      Location
        { locationContents = "Conference Room - F123, Bldg. 002",
          locationAlternateTextRepresentation = Just "http://xyzcorp.com/conf-rooms/f123.vcf",
          locationLanguage = Nothing
        }
    -- [section 3.8.1.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.7)
    --
    -- @
    -- For example, the alternate representation may specify
    -- either an LDAP URL [RFC4516] pointing to an LDAP server entry or a
    -- CID URL [RFC2392] pointing to a MIME body part containing a
    -- Virtual-Information Card (vCard) [RFC2426] for the location.
    -- @
    propertyExampleSpec
      "LOCATION;ALTREP=\"ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=F123)\":Conference Room - F123\\, Bldg. 002"
      Location
        { locationContents = "Conference Room - F123, Bldg. 002",
          locationAlternateTextRepresentation = Just "ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=F123)",
          locationLanguage = Nothing
        }
    propertyExampleSpec
      "LOCATION;ALTREP=\"CID:part3.f123.vcf@example.com\":Conference Room - F123\\, Bldg. 002"
      Location
        { locationContents = "Conference Room - F123, Bldg. 002",
          locationAlternateTextRepresentation = Just "CID:part3.f123.vcf@example.com",
          locationLanguage = Nothing
        }

  describe "EventStatus" $ do
    genValidSpec @EventStatus
    propertySpec @EventStatus
    -- [check:tag PropertyParseErrorUnknownStatus] Make sure that this still reaches the error.
    propertyRefusesSpec @EventStatus "STATUS:WAITING" (PropertyParseErrorUnknownStatus "WAITING")
    propertyRefusesSpec @EventStatus "STATUS:DRAFT" (PropertyParseErrorUnknownStatus "DRAFT")
    -- From the spec:
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- Example:  The following is an example of this property for a "VEVENT"
    --    calendar component:
    --
    --     STATUS:TENTATIVE
    -- @
    propertyExampleSpec "STATUS:TENTATIVE" EventStatusTentative
    propertyExampleSpec "STATUS:CONFIRMED" EventStatusConfirmed
    propertyExampleSpec "STATUS:CANCELLED" EventStatusCancelled
    -- [section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values, and property parameter values are case-insensitive.
    -- @
    propertyParseExampleSpec "STATUS:cancelled" EventStatusCancelled
    -- Unicode case folding would make this ligature the letters "fi".
    propertyRefusesSpec @EventStatus "STATUS:CON\64257RMED" (PropertyParseErrorUnknownStatus "CON\64257RMED")

  describe "TodoStatus" $ do
    genValidSpec @TodoStatus
    propertySpec @TodoStatus
    propertyRefusesSpec @TodoStatus "STATUS:WAITING" (PropertyParseErrorUnknownStatus "WAITING")
    propertyRefusesSpec @TodoStatus "STATUS:IN-PROGRESS" (PropertyParseErrorUnknownStatus "IN-PROGRESS")
    propertyRefusesSpec @TodoStatus "STATUS:CONFIRMED" (PropertyParseErrorUnknownStatus "CONFIRMED")
    -- From the spec:
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    --    The following is an example of this property for a "VTODO"
    --    calendar component:
    --
    --     STATUS:NEEDS-ACTION
    -- @
    propertyExampleSpec "STATUS:NEEDS-ACTION" TodoStatusNeedsAction
    propertyExampleSpec "STATUS:COMPLETED" TodoStatusCompleted
    propertyExampleSpec "STATUS:IN-PROCESS" TodoStatusInProcess
    propertyExampleSpec "STATUS:CANCELLED" TodoStatusCancelled
    -- [section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values, and property parameter values are case-insensitive.
    -- @
    propertyParseExampleSpec "STATUS:Needs-Action" TodoStatusNeedsAction
    -- [RFC 10051 section 11.2](https://datatracker.ietf.org/doc/html/rfc10051#section-11.2)
    --
    -- @
    -- Example:
    --    The following is an example of this property for a "VTODO"
    --    calendar component:
    --
    --    STATUS:FAILED
    -- @
    propertyExampleSpec "STATUS:FAILED" TodoStatusFailed
    propertyExampleSpec "STATUS:PENDING" TodoStatusPending

  describe "JournalStatus" $ do
    genValidSpec @JournalStatus
    propertySpec @JournalStatus
    propertyRefusesSpec @JournalStatus "STATUS:WAITING" (PropertyParseErrorUnknownStatus "WAITING")
    propertyRefusesSpec @JournalStatus "STATUS:TENTATIVE" (PropertyParseErrorUnknownStatus "TENTATIVE")
    -- From the spec:
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    --    The following is an example of this property for a "VJOURNAL"
    --    calendar component:
    --
    --     STATUS:DRAFT
    -- @
    propertyExampleSpec "STATUS:DRAFT" JournalStatusDraft
    propertyExampleSpec "STATUS:FINAL" JournalStatusFinal
    propertyExampleSpec "STATUS:CANCELLED" JournalStatusCancelled
    -- [section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values, and property parameter values are case-insensitive.
    -- @
    propertyParseExampleSpec "STATUS:Draft" JournalStatusDraft

  describe "PercentComplete" $ do
    genValidSpec @PercentComplete
    propertySpec @PercentComplete
    -- [check:tag PropertyParseErrorIntegerOutOfRange] Make sure that this still reaches the error.
    propertyRefusesSpec @PercentComplete "PERCENT-COMPLETE:101" (PropertyParseErrorIntegerOutOfRange "PERCENT-COMPLETE" 101)
    propertyRefusesSpec @PercentComplete "PERCENT-COMPLETE:256" (PropertyParseErrorIntegerOutOfRange "PERCENT-COMPLETE" 256)
    propertyRefusesSpec @PercentComplete "PERCENT-COMPLETE:-1" (PropertyParseErrorIntegerOutOfRange "PERCENT-COMPLETE" (-1))

    -- [section 3.8.1.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.8)
    --
    -- @
    --   Example:  The following is an example of this property to show 39%
    --      completion:
    --
    --       PERCENT-COMPLETE:39
    -- @
    propertyExampleSpec "PERCENT-COMPLETE:39" (PercentComplete 39)

    it "refuses a percentage that does not fit in the representation" $
      runConformStrict (propertyContentLineP "PERCENT-COMPLETE:300")
        `shouldBe` (Left (Left (PropertyParseErrorIntegerOutOfRange "PERCENT-COMPLETE" 300)) :: Either (Either PropertyParseError (Notes PropertyFixableError Void)) PercentComplete)

  describe "Priority" $ do
    genValidSpec @Priority
    propertySpec @Priority
    propertyExampleSpec "PRIORITY:9" (Priority 9)

    -- [section 3.8.1.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.9)
    --
    -- @
    -- Example:  The following is an example of a property with the highest
    --    priority:
    --
    --     PRIORITY:1
    --
    --    The following is an example of a property with a next highest
    --    priority:
    --
    --     PRIORITY:2
    --
    --    The following is an example of a property with no priority.  This
    --    is equivalent to not specifying the "PRIORITY" property:
    --
    --     PRIORITY:0
    -- @
    propertyExampleSpec "PRIORITY:1" (Priority 1)
    propertyExampleSpec "PRIORITY:2" (Priority 2)
    propertyExampleSpec "PRIORITY:0" (Priority 0)

    it "is invalid above 9" $
      shouldBeInvalid (Priority 10)
    -- [check:tag PropertyFixableErrorPriorityClamped] Make sure that this still reaches the error.
    it "refuses a priority above 9 when parsing strictly" $
      runConformStrict (propertyContentLineP "PRIORITY:15")
        `shouldBe` (Left (Right (Notes [PropertyFixableErrorPriorityClamped 15 (Priority 9)] [])) :: Either (Either PropertyParseError (Notes PropertyFixableError Void)) Priority)
    it "clamps a priority above 9 to 9 when parsing leniently" $
      (fst <$> runConformLenient (propertyContentLineP "PRIORITY:300"))
        `shouldBe` (Right (Priority 9) :: Either PropertyParseError Priority)
    it "clamps a negative priority to 0 when parsing leniently" $
      (fst <$> runConformLenient (propertyContentLineP "PRIORITY:-1"))
        `shouldBe` (Right (Priority 0) :: Either PropertyParseError Priority)

  describe "DateTimeEnd" $ do
    genValidSpec @DateTimeEnd
    propertySpec @DateTimeEnd
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- If the property's value is the default value type, then this
    -- parameter need not be specified.  However, if the property's
    -- default value type is overridden by some other allowable value
    -- type, then this parameter MUST be specified.
    -- @
    propertyFixesSpec
      "DTEND:20081006"
      (DateTimeEndDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DTEND" "20081006" :| [])
    propertyFixesSpec
      "DTEND;VALUE=DATE-TIME:20081006"
      (DateTimeEndDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DTEND" "20081006" :| [])
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The "TZID" property parameter MUST NOT be applied to DATE
    -- properties and DATE-TIME or TIME properties whose time values are
    -- specified in UTC.
    -- @
    propertyFixesSpec
      "DTEND;TZID=Europe/Zurich:20081006"
      (DateTimeEndDate (Date (fromGregorian 2008 10 06)))
      (PropertyFixableErrorDateWithoutValueDataType "DTEND" "20081006" :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" (ParamValueUnquoted "Europe/Zurich" :| []))])
    propertyRefusesSpec @DateTimeEnd "DTEND;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "DTEND" (Just ValueDataTypeText) (Just ValueDataTypeDateTime) [ValueDataTypeDate])

    -- From the spec:
    -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     DTEND:19960401T150000Z
    --
    --     DTEND;VALUE=DATE:19980704
    -- @
    propertyParseExampleSpec
      "DTEND;VALUE=DATE-TIME:19960401T150000Z"
      (DateTimeEndDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 01) (WholeTimeOfDay 15 00 00)))))
    propertyExampleSpec
      "DTEND:19960401T150000Z"
      (DateTimeEndDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 01) (WholeTimeOfDay 15 00 00)))))
    propertyExampleSpec
      "DTEND;VALUE=DATE:19980704"
      (DateTimeEndDate (Date (fromGregorian 1998 07 04)))

  describe "Duration" $ do
    genValidSpec @Duration

    -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
    --
    -- @
    -- Purpose:  This property specifies a positive duration of time.
    -- @
    it "roundtrips every positive duration and refuses every other one" $
      forAllValid $ \duration ->
        runConformStrict (propertyContentLineP (propertyContentLineB duration))
          `shouldBe` if durationSeconds duration > 0
            then Right duration
            else Left (Left (PropertyParseErrorDurationNotPositive duration))
    -- [check:tag PropertyParseErrorDurationNotPositive] Make sure that this still reaches the error.
    propertyRefusesSpec @Duration "DURATION:-PT1H" (PropertyParseErrorDurationNotPositive (DurationTime (DurTime SignNegative 1 0 0)))
    propertyRefusesSpec @Duration "DURATION:PT0S" (PropertyParseErrorDurationNotPositive (DurationTime (DurTime SignPositive 0 0 0)))
    propertyExampleSpec "DURATION:PT1S" (DurationTime (DurTime SignPositive 0 0 1))

    -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
    --
    -- @
    -- Example:  The following is an example of this property that specifies
    --    an interval of time of one hour and zero minutes and zero seconds:
    --
    --     DURATION:PT1H0M0S
    --
    --    The following is an example of this property that specifies an
    --    interval of time of 15 minutes.
    --
    --     DURATION:PT15M
    -- @
    propertyParseExampleSpec
      "DURATION:PT1H0M0S"
      ( DurationTime
          ( DurTime
              { durTimeSign = SignPositive,
                durTimeHour = 1,
                durTimeMinute = 0,
                durTimeSecond = 0
              }
          )
      )
    propertyExampleSpec
      "DURATION:PT15M"
      ( DurationTime
          ( DurTime
              { durTimeSign = SignPositive,
                durTimeHour = 0,
                durTimeMinute = 15,
                durTimeSecond = 0
              }
          )
      )
  describe "RelatedTo" $ do
    genValidSpec @RelatedTo
    propertySpec @RelatedTo

    -- [section 3.8.4.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.5)
    --
    -- @
    --    The following is an example of this property:
    --
    --     RELATED-TO:jsmith.part7.19960817T083000.xyzMail@example.com
    --
    --     RELATED-TO:19960401-080045-4000F192713-0052@example.com
    -- @
    propertyExampleSpec
      "RELATED-TO:jsmith.part7.19960817T083000.xyzMail@example.com"
      (makeRelatedTo (UID "jsmith.part7.19960817T083000.xyzMail@example.com"))
    propertyExampleSpec
      "RELATED-TO:19960401-080045-4000F192713-0052@example.com"
      (makeRelatedTo (UID "19960401-080045-4000F192713-0052@example.com"))

    -- [section 9.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- Example:  The following are examples of this property.
    --
    --      RELATED-TO:jsmith.part7.19960817T083000.xyzMail@example.com
    --
    --      RELATED-TO:19960401-080045-4000F192713-0052@example.com
    --
    --      RELATED-TO;VALUE=URI;RELTYPE=STARTTOFINISH:
    --       https://example.com/caldav/user/jb/cal/
    --       19960401-080045-4000F192713.ics
    -- @
    propertyExampleSpec
      "RELATED-TO;VALUE=URI;RELTYPE=STARTTOFINISH:https://example.com/caldav/user/jb/cal/19960401-080045-4000F192713.ics"
      RelatedTo
        { relatedToRelative = RelativeURI "https://example.com/caldav/user/jb/cal/19960401-080045-4000F192713.ics",
          relatedToRelationshipType = RelationshipTypeStartToFinish,
          relatedToGap = Nothing
        }
    propertyExampleSpec
      "RELATED-TO;RELTYPE=FINISHTOSTART;GAP=P1D:a"
      RelatedTo
        { relatedToRelative = RelativeUID (UID "a"),
          relatedToRelationshipType = RelationshipTypeFinishToStart,
          relatedToGap = Just (Gap durationOneDay)
        }
    -- [section 4 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
    --
    -- @
    -- For example, when painting is complete, carpet laying can begin.
    -- @
    propertyExampleSpec
      "RELATED-TO;RELTYPE=FINISHTOSTART:carpet-laying@example.com"
      RelatedTo
        { relatedToRelative = RelativeUID (UID "carpet-laying@example.com"),
          relatedToRelationshipType = RelationshipTypeFinishToStart,
          relatedToGap = Nothing
        }
    -- [section 4 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
    --
    -- @
    -- For example, in the development of two related pieces of software
    -- (e.g., the API and the implementation), the design of the
    -- implementation (Task-B) cannot be completed until the design of
    -- the API (Task-A) has been completed.
    -- @
    propertyExampleSpec
      "RELATED-TO;RELTYPE=FINISHTOFINISH:implementation-design@example.com"
      RelatedTo
        { relatedToRelative = RelativeUID (UID "implementation-design@example.com"),
          relatedToRelationshipType = RelationshipTypeFinishToFinish,
          relatedToGap = Nothing
        }
    -- [section 4 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
    --
    -- @
    -- For example, ticket sales
    -- (Task-B) end after the game starts (Task-A).
    -- @
    propertyExampleSpec
      "RELATED-TO;RELTYPE=STARTTOFINISH:ticket-sales@example.com"
      RelatedTo
        { relatedToRelative = RelativeUID (UID "ticket-sales@example.com"),
          relatedToRelationshipType = RelationshipTypeStartToFinish,
          relatedToGap = Nothing
        }
    -- [section 5 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-5)
    --
    -- @
    -- For example, a task may be blocked waiting on the other,
    -- referenced, task.
    -- @
    --
    -- [section 9.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- For example, a task may be blocked waiting on the other,
    -- referenced, task.
    -- @
    propertyExampleSpec
      "RELATED-TO;RELTYPE=DEPENDS-ON:other-task@example.com"
      RelatedTo
        { relatedToRelative = RelativeUID (UID "other-task@example.com"),
          relatedToRelationshipType = RelationshipTypeDependsOn,
          relatedToGap = Nothing
        }
    -- [section 6.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-6.2)
    --
    -- @
    -- An example of lag time might be if Task-A is "paint the room" and
    -- Task-B is "lay the carpets".
    -- @
    propertyExampleSpec
      "RELATED-TO;RELTYPE=FINISHTOSTART;GAP=P1D:lay-the-carpets@example.com"
      RelatedTo
        { relatedToRelative = RelativeUID (UID "lay-the-carpets@example.com"),
          relatedToRelationshipType = RelationshipTypeFinishToStart,
          relatedToGap = Just (Gap durationOneDay)
        }
    -- [section 6.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-6.2)
    --
    -- @
    -- For an example of lead time, in constructing a two-story building,
    -- the electrical work must be done before painting.
    -- @
    propertyExampleSpec
      "RELATED-TO;RELTYPE=FINISHTOSTART;GAP=-P1D:painting@example.com"
      RelatedTo
        { relatedToRelative = RelativeUID (UID "painting@example.com"),
          relatedToRelationshipType = RelationshipTypeFinishToStart,
          relatedToGap =
            Just
              ( Gap
                  ( DurationDate
                      DurDate
                        { durDateSign = SignNegative,
                          durDateDay = 1,
                          durDateHour = 0,
                          durDateMinute = 0,
                          durDateSecond = 0
                        }
                  )
              )
        }
    propertyExampleSpec
      "RELATED-TO;RELTYPE=REFID;VALUE=TEXT:a"
      RelatedTo
        { relatedToRelative = RelativeText "a",
          relatedToRelationshipType = RelationshipTypeReferenceIdentifier,
          relatedToGap = Nothing
        }
    propertyParseExampleSpec "RELATED-TO;VALUE=UID:a" (makeRelatedTo (UID "a"))
    propertyRefusesSpec @RelatedTo
      "RELATED-TO;VALUE=DATE:20200101"
      (PropertyParseErrorValueMismatch "RELATED-TO" (Just ValueDataTypeDate) (Just ValueDataTypeUID) [ValueDataTypeURI, ValueDataTypeText])

    -- [section 9.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- To preserve backwards compatibility, the value type MUST be UID
    -- when the PARENT, SIBLING, or CHILD relationships are specified.
    -- @
    forM_ ([RelationshipTypeParent, RelationshipTypeSibling, RelationshipTypeChild] :: [RelationshipType]) $ \relationshipType ->
      describe (show relationshipType) $ do
        it "is not valid with a URI" $
          shouldBeInvalid
            RelatedTo
              { relatedToRelative = RelativeURI "https://example.com/a",
                relatedToRelationshipType = relationshipType,
                relatedToGap = Nothing
              }
        it "is not valid with a TEXT" $
          shouldBeInvalid
            RelatedTo
              { relatedToRelative = RelativeText "a",
                relatedToRelationshipType = relationshipType,
                relatedToGap = Nothing
              }
        -- [check:tag PropertyParseErrorHierarchicalRelationshipWithURI] Make sure that this still reaches the error.
        it "refuses a URI, even when parsing leniently" $
          fmap fst (runConformLenient (hierarchicalRelativeP relationshipType (RelativeURI "https://example.com/a")))
            `shouldBe` Left (PropertyParseErrorHierarchicalRelationshipWithURI relationshipType "https://example.com/a")
        -- [check:tag PropertyFixableErrorHierarchicalRelationshipWithText] Make sure that this still reaches the error.
        it "reads a TEXT as a UID, as a fixable error" $
          runConformLenient (hierarchicalRelativeP relationshipType (RelativeText "a"))
            `shouldBe` Right
              ( UID "a",
                Notes
                  { notesFixableErrors = [PropertyFixableErrorHierarchicalRelationshipWithText relationshipType "a"],
                    notesWarnings = []
                  }
              )
    propertyRefusesSpec @RelatedTo
      "RELATED-TO;VALUE=URI:https://example.com/a"
      (PropertyParseErrorHierarchicalRelationshipWithURI RelationshipTypeParent "https://example.com/a")

  describe "Relative" $ do
    genValidSpec @Relative
    it "is not valid with a control character in a TEXT" $
      shouldBeInvalid (RelativeText "a\bb")

  describe "URL" $ do
    genValidSpec @URL
    propertySpec @URL
    propertyRefusesSpec @URL "URL;VALUE=TEXT:https://example.com" (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeText ValueDataTypeURI))

    -- [section 3.8.4.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.6)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     URL:http://example.com/pub/calendars/jsmith/mytime.ics
    -- @
    propertyExampleSpec
      "URL:http://example.com/pub/calendars/jsmith/mytime.ics"
      (URL "http://example.com/pub/calendars/jsmith/mytime.ics")

  describe "TimeZoneName" $ do
    xdescribe "already in DurationSpec" $ genValidSpec @TimeZoneName
    propertySpec @TimeZoneName
    -- [section 3.8.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.2)
    --
    -- @
    -- Example:  The following are examples of this property:
    --
    --     TZNAME:EST
    --
    --     TZNAME;LANGUAGE=fr-CA:HNE
    -- @
    propertyExampleSpec
      "TZNAME:EST"
      TimeZoneName
        { timeZoneNameContents = "EST",
          timeZoneNameLanguage = Nothing
        }
    propertyExampleSpec
      "TZNAME;LANGUAGE=fr-CA:HNE"
      TimeZoneName
        { timeZoneNameContents = "HNE",
          timeZoneNameLanguage = Just (Language "fr-CA")
        }

  describe "TimeZoneOffsetFrom" $ do
    genValidSpec @TimeZoneOffsetFrom
    propertySpec @TimeZoneOffsetFrom

    -- [section 3.8.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.3)
    --
    -- @
    -- Example:  The following are examples of this property:
    --
    --     TZOFFSETFROM:-0500
    --
    --     TZOFFSETFROM:+1345
    -- @
    propertyExampleSpec "TZOFFSETFROM:-0500" (TimeZoneOffsetFrom (UTCOffset (-18000)))
    propertyExampleSpec "TZOFFSETFROM:+1345" (TimeZoneOffsetFrom (UTCOffset 49500))

  describe "TimeZoneOffsetTo" $ do
    genValidSpec @TimeZoneOffsetTo
    propertySpec @TimeZoneOffsetTo

    -- [section 3.8.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.4)
    --
    -- @
    -- Example:  The following are examples of this property:
    --
    --     TZOFFSETTO:-0400
    --
    --     TZOFFSETTO:+1245
    -- @
    propertyExampleSpec "TZOFFSETTO:-0400" (TimeZoneOffsetTo (UTCOffset (-14400)))
    propertyExampleSpec "TZOFFSETTO:+1245" (TimeZoneOffsetTo (UTCOffset 45900))

  describe "TimeZoneURL" $ do
    genValidSpec @TimeZoneURL
    propertySpec @TimeZoneURL

    -- [section 3.8.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.5)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --  TZURL:http://timezones.example.org/tz/America-Los_Angeles.ics
    -- @
    propertyExampleSpec "TZURL:http://timezones.example.org/tz/America-Los_Angeles.ics" (TimeZoneURL "http://timezones.example.org/tz/America-Los_Angeles.ics")

  describe "Comment" $ do
    genValidSpec @Comment
    propertySpec @Comment
    -- [section 3.8.1.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.4)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     COMMENT:The meeting really needs to include both ourselves
    --       and the customer. We can't hold this meeting without them.
    --       As a matter of fact\, the venue for the meeting ought to be at
    --       their site. - - John
    -- @
    propertyExampleSpec
      "COMMENT:The meeting really needs to include both ourselves and the customer. We can't hold this meeting without them. As a matter of fact\\, the venue for the meeting ought to be at their site. - - John"
      Comment
        { commentContents = "The meeting really needs to include both ourselves and the customer. We can't hold this meeting without them. As a matter of fact, the venue for the meeting ought to be at their site. - - John",
          commentAlternateTextRepresentation = Nothing,
          commentLanguage = Nothing
        }

  describe "FreeBusyIntervals" $ do
    genValidSpec @FreeBusyIntervals
    propertySpec @FreeBusyIntervals

    -- [section 3.8.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.6)
    --
    -- @
    -- Example:  The following are some examples of this property:
    --
    --     FREEBUSY;FBTYPE=BUSY-UNAVAILABLE:19970308T160000Z/PT8H30M
    --
    --     FREEBUSY;FBTYPE=FREE:19970308T160000Z/PT3H,19970308T200000Z/PT1H
    --
    --     FREEBUSY;FBTYPE=FREE:19970308T160000Z/PT3H,19970308T200000Z/PT1H
    --      ,19970308T230000Z/19970309T000000Z
    -- @
    propertyExampleSpec
      "FREEBUSY;FBTYPE=BUSY-UNAVAILABLE:19970308T160000Z/PT8H30M"
      ( ( makeFreeBusyIntervals
            [ UTCPeriodStartDuration
                (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 03 08) (WholeTimeOfDay 16 00 00)))
                ( DurationTime
                    DurTime
                      { durTimeSign = SignPositive,
                        durTimeHour = 8,
                        durTimeMinute = 30,
                        durTimeSecond = 0
                      }
                )
            ]
        )
          { freeBusyIntervalsType = FreeBusyTimeTypeBusyUnavailable
          }
      )
    propertyExampleSpec
      "FREEBUSY;FBTYPE=FREE:19970308T160000Z/PT3H,19970308T200000Z/PT1H"
      ( ( makeFreeBusyIntervals
            [ UTCPeriodStartDuration
                (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 03 08) (WholeTimeOfDay 16 00 00)))
                ( DurationTime
                    DurTime
                      { durTimeSign = SignPositive,
                        durTimeHour = 3,
                        durTimeMinute = 0,
                        durTimeSecond = 0
                      }
                ),
              UTCPeriodStartDuration
                (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 03 08) (WholeTimeOfDay 20 00 00)))
                ( DurationTime
                    DurTime
                      { durTimeSign = SignPositive,
                        durTimeHour = 1,
                        durTimeMinute = 0,
                        durTimeSecond = 0
                      }
                )
            ]
        )
          { freeBusyIntervalsType = FreeBusyTimeTypeFree
          }
      )
    propertyExampleSpec
      "FREEBUSY;FBTYPE=FREE:19970308T160000Z/PT3H,19970308T200000Z/PT1H,19970308T230000Z/19970309T000000Z"
      ( ( makeFreeBusyIntervals
            [ UTCPeriodStartDuration
                (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 03 08) (WholeTimeOfDay 16 00 00)))
                ( DurationTime
                    DurTime
                      { durTimeSign = SignPositive,
                        durTimeHour = 3,
                        durTimeMinute = 0,
                        durTimeSecond = 0
                      }
                ),
              UTCPeriodStartDuration
                (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 03 08) (WholeTimeOfDay 20 00 00)))
                ( DurationTime
                    DurTime
                      { durTimeSign = SignPositive,
                        durTimeHour = 1,
                        durTimeMinute = 0,
                        durTimeSecond = 0
                      }
                ),
              UTCPeriodStartEnd
                (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 03 08) (WholeTimeOfDay 23 00 00)))
                (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 03 09) (WholeTimeOfDay 00 00 00)))
            ]
        )
          { freeBusyIntervalsType = FreeBusyTimeTypeFree
          }
      )
    -- [section 3.8.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.6)
    --
    -- @
    -- The date and
    -- time MUST be a UTC time format.
    -- @
    propertyRefusesSpec @FreeBusyIntervals
      "FREEBUSY:19970308T160000/PT1H"
      (PropertyParseErrorPropertyType (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%SZ" "19970308T160000"))
    propertyRefusesSpec @FreeBusyIntervals
      "FREEBUSY;VALUE=DATE:19970308T160000Z/PT1H"
      (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeDate ValueDataTypePeriod))
    it "reports a quoted VALUE once for the whole list" $
      (notesFixableErrors . snd <$> runConformLenient (propertyContentLineP "FREEBUSY;VALUE=\"PERIOD\":19970308T160000Z/PT1H,19970309T160000Z/PT1H" :: Conform PropertyParseError PropertyFixableError Void FreeBusyIntervals))
        `shouldBe` Right [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorQuotedValue "VALUE" "PERIOD"))]
    it "gives the reason for refusing a second 60 at the end of a period in UTC" $
      runConform (propertyContentLineP "FREEBUSY:20200102T100000Z/20200102T120060Z" :: Conform PropertyParseError PropertyFixableError Void FreeBusyIntervals)
        `shouldBe` Left (HaltedBecauseOfStrictness (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorNotLeapSecond "20200102T120060Z")))

  describe "Transparency" $ do
    genValidSpec @Transparency
    propertySpec @Transparency
    -- [check:tag PropertyParseErrorUnknownTransparency] Make sure that this still reaches the error.
    propertyRefusesSpec @Transparency "TRANSP:GLASS" (PropertyParseErrorUnknownTransparency "GLASS")

    -- [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
    --
    -- @
    -- Example:  The following is an example of this property for an event
    --    that is transparent or does not block on free/busy time searches:
    --
    --     TRANSP:TRANSPARENT
    --
    --    The following is an example of this property for an event that is
    --    opaque or blocks on free/busy time searches:
    --
    --     TRANSP:OPAQUE
    -- @
    propertyExampleSpec
      "TRANSP:TRANSPARENT"
      TransparencyTransparent
    propertyExampleSpec
      "TRANSP:OPAQUE"
      TransparencyOpaque

    -- [section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values, and property parameter values are case-insensitive.
    -- @
    propertyParseExampleSpec "TRANSP:transparent" TransparencyTransparent
    propertyParseExampleSpec "TRANSP:Opaque" TransparencyOpaque

  describe "Attendee" $
    genValidSpec @Attendee

  describe "EventAttendee" $ do
    genValidSpec @EventAttendee
    propertySpec @EventAttendee
    propertyRefusesSpec @EventAttendee "ATTENDEE;MEMBER=jane:mailto:a@example.com" (PropertyParseErrorPropertyType (PropertyTypeParseErrorParameter (ParameterParseErrorUnquotedParameterFound "jane")))

    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    --    The following is an example of this property used for specifying
    --    multiple attendees to an event:
    --
    --     ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=TENTATIVE;CN=Henry
    --      Cabot:mailto:hcabot@example.com
    --     ATTENDEE;ROLE=REQ-PARTICIPANT;DELEGATED-FROM="mailto:bob@
    --      example.com";PARTSTAT=ACCEPTED;CN=Jane Doe:mailto:jdoe@
    --      example.com
    --
    -- @
    propertyParseExampleSpec
      "ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=TENTATIVE;CN=HenryCabot:mailto:hcabot@example.com"
      ( ( makeEventAttendee
            ( (makeAttendee "mailto:hcabot@example.com")
                { attendeeParticipationRole = ParticipationRoleRequiredParticipant,
                  attendeeCommonName = Just "HenryCabot"
                }
            )
        )
          { eventAttendeeParticipationStatus = EventParticipationStatusTentative
          }
      )
    propertyRenderExampleSpec
      "ATTENDEE;PARTSTAT=TENTATIVE;CN=HenryCabot:mailto:hcabot@example.com"
      ( ( makeEventAttendee
            ( (makeAttendee "mailto:hcabot@example.com")
                { attendeeParticipationRole = ParticipationRoleRequiredParticipant,
                  attendeeCommonName = Just "HenryCabot"
                }
            )
        )
          { eventAttendeeParticipationStatus = EventParticipationStatusTentative
          }
      )
    propertyParseExampleSpec
      "ATTENDEE;ROLE=REQ-PARTICIPANT;DELEGATED-FROM=\"mailto:bob@example.com\";PARTSTAT=ACCEPTED;CN=Jane Doe:mailto:jdoe@example.com"
      ( ( makeEventAttendee
            ( (makeAttendee "mailto:jdoe@example.com")
                { attendeeParticipationRole = ParticipationRoleRequiredParticipant,
                  attendeeDelegators = [Delegator "mailto:bob@example.com"],
                  attendeeCommonName = Just "Jane Doe"
                }
            )
        )
          { eventAttendeeParticipationStatus = EventParticipationStatusAccepted
          }
      )

    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    --    The following is an example of this property with a URI to the
    --    directory information associated with the attendee:
    --
    --     ATTENDEE;CN=John Smith;DIR="ldap://example.com:6666/o=ABC%
    --      20Industries,c=US???(cn=Jim%20Dolittle)":mailto:jimdo@
    --      example.com
    --
    -- @
    propertyExampleSpec
      "ATTENDEE;CN=John Smith;DIR=\"ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)\":mailto:jimdo@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:jimdo@example.com")
              { attendeeCommonName = Just "John Smith",
                attendeeDirectoryEntryReference = Just (DirectoryEntryReference "ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)")
              }
          )
      )

    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    --    The following is an example of this property with "delegatee" and
    --    "delegator" information for an event:
    --
    --     ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=TENTATIVE;DELEGATED-FROM=
    --      "mailto:iamboss@example.com";CN=Henry Cabot:mailto:hcabot@
    --      example.com
    --     ATTENDEE;ROLE=NON-PARTICIPANT;PARTSTAT=DELEGATED;DELEGATED-TO=
    --      "mailto:hcabot@example.com";CN=The Big Cheese:mailto:iamboss
    --      @example.com
    --     ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=ACCEPTED;CN=Jane Doe
    --      :mailto:jdoe@example.com
    -- @
    propertyParseExampleSpec
      "ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=TENTATIVE;DELEGATED-FROM=\"mailto:iamboss@example.com\";CN=Henry Cabot:mailto:hcabot@example.com"
      ( ( makeEventAttendee
            ( (makeAttendee "mailto:hcabot@example.com")
                { attendeeParticipationRole = ParticipationRoleRequiredParticipant,
                  attendeeDelegators = [Delegator "mailto:iamboss@example.com"],
                  attendeeCommonName = Just "Henry Cabot"
                }
            )
        )
          { eventAttendeeParticipationStatus = EventParticipationStatusTentative
          }
      )
    propertyExampleSpec
      "ATTENDEE;ROLE=NON-PARTICIPANT;PARTSTAT=DELEGATED;DELEGATED-TO=\"mailto:hcabot@example.com\";CN=The Big Cheese:mailto:iamboss@example.com"
      ( ( makeEventAttendee
            ( (makeAttendee "mailto:iamboss@example.com")
                { attendeeParticipationRole = ParticipationRoleNonParticipant,
                  attendeeDelegatees = [Delegatee "mailto:hcabot@example.com"],
                  attendeeCommonName = Just "The Big Cheese"
                }
            )
        )
          { eventAttendeeParticipationStatus = EventParticipationStatusDelegated
          }
      )
    propertyParseExampleSpec
      "ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=ACCEPTED;CN=Jane Doe:mailto:jdoe@example.com"
      ( ( makeEventAttendee
            ( (makeAttendee "mailto:jdoe@example.com")
                { attendeeParticipationRole = ParticipationRoleRequiredParticipant,
                  attendeeCommonName = Just "Jane Doe"
                }
            )
        )
          { eventAttendeeParticipationStatus = EventParticipationStatusAccepted
          }
      )
    propertyExampleSpec
      "ATTENDEE;PARTSTAT=ACCEPTED;CN=Jane Doe:mailto:jdoe@example.com"
      ( ( makeEventAttendee
            ( (makeAttendee "mailto:jdoe@example.com")
                { attendeeParticipationRole = ParticipationRoleRequiredParticipant,
                  attendeeCommonName = Just "Jane Doe"
                }
            )
        )
          { eventAttendeeParticipationStatus = EventParticipationStatusAccepted
          }
      )

    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    -- Example:  The following is an example of this property's use when
    --    another calendar user is acting on behalf of the "Attendee":
    --
    --     ATTENDEE;SENT-BY=mailto:jan_doe@example.com;CN=John Smith:
    --      mailto:jsmith@example.com
    -- @
    --
    -- with the erratum:
    --
    -- [Erratum 2516](https://www.rfc-editor.org/errata/eid2516)
    --
    -- @
    -- Section 3.8.4.1 says:
    --
    -- Example:  The following is an example of this property's use when
    --       another calendar user is acting on behalf of the "Attendee":
    --
    --        ATTENDEE;SENT-BY=mailto:jan_doe@example.com;CN=John Smith:
    --         mailto:jsmith@example.com
    --
    -- It should say:
    --
    -- Example:  The following is an example of this property's use when
    --       another calendar user is acting on behalf of the "Attendee":
    --
    --        ATTENDEE;SENT-BY="mailto:jan_doe@example.com";CN=John Smith:
    --                         ^                          ^
    --         mailto:jsmith@example.com
    --
    -- Notes:
    --
    -- In the specification for SENT-BY (3.2.18), the r-value MUST be explicitly bound by DQUOTEs (ABNF follows)
    --
    -- sentbyparam = "SENT-BY" "=" DQUOTE cal-address DQUOTE
    -- @
    propertyExampleSpec
      "ATTENDEE;SENT-BY=\"mailto:jan_doe@example.com\";CN=John Smith:mailto:jsmith@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:jsmith@example.com")
              { attendeeCommonName = Just "John Smith",
                attendeeSentBy = Just (SentBy "mailto:jan_doe@example.com")
              }
          )
      )

    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- This property can be used in situations
    -- where the calendar user address value of the "ORGANIZER" and
    -- "ATTENDEE" properties is not likely to be an identifier that
    -- recipients of scheduling messages could use to match the calendar
    -- user with, for example, an address book entry.
    -- @
    --
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- Example:
    --
    -- ATTENDEE;CN=Cyrus Daboo;EMAIL=cyrus@example.com:mailto:opaque-toke
    --  n-1234@example.com
    -- @
    propertyExampleSpec
      "ATTENDEE;CN=Cyrus Daboo;EMAIL=cyrus@example.com:mailto:opaque-token-1234@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:opaque-token-1234@example.com")
              { attendeeCommonName = Just "Cyrus Daboo",
                attendeeEmails = ["cyrus@example.com"]
              }
          )
      )

    -- No grammar limits how often EMAIL occurs, but each has one value.
    --
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- emailparam = "EMAIL" "=" param-value
    -- @
    propertyExampleSpec
      "ATTENDEE;EMAIL=b@example.com;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:c@example.com")
              { attendeeEmails = ["b@example.com", "a@example.com", "b@example.com"]
              }
          )
      )

    -- [section 3.2.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.11)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;MEMBER="mailto:ietf-calsch@example.org":mailto:
    --      jsmith@example.com
    --
    --     ATTENDEE;MEMBER="mailto:projectA@example.com","mailto:pr
    --      ojectB@example.com":mailto:janedoe@example.com
    -- @
    propertyExampleSpec
      "ATTENDEE;MEMBER=\"mailto:ietf-calsch@example.org\":mailto:jsmith@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:jsmith@example.com")
              { attendeeMemberships = [Membership "mailto:ietf-calsch@example.org"]
              }
          )
      )
    propertyExampleSpec
      "ATTENDEE;MEMBER=\"mailto:projectA@example.com\",\"mailto:projectB@example.com\":mailto:janedoe@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:janedoe@example.com")
              { attendeeMemberships =
                  [ Membership "mailto:projectA@example.com",
                    Membership "mailto:projectB@example.com"
                  ]
              }
          )
      )

    -- From [RFC 6868 Section 3.1](https://datatracker.ietf.org/doc/html/rfc6868#section-3.1)
    -- @
    -- The following example is an "ATTENDEE" property with a "CN" parameter
    -- whose value includes two double-quote characters.  The parameter
    -- value is not quoted, as there are no characters in the value that
    -- would trigger quoting as required by iCalendar.
    --
    -- ATTENDEE;CN=George Herman ^'Babe^' Ruth:mailto:babe@example.com
    --
    -- The unescaped parameter value is
    --
    -- George Herman "Babe" Ruth
    -- @
    propertyExampleSpec
      "ATTENDEE;CN=George Herman ^'Babe^' Ruth:mailto:babe@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:babe@example.com")
              { attendeeCommonName = Just (CommonName "George Herman \"Babe\" Ruth")
              }
          )
      )

    -- Each of these has a list of values, so repeating one loses none of them.
    --
    -- [section 3.2.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.11)
    --
    -- @
    -- memberparam        = "MEMBER" "=" DQUOTE cal-address DQUOTE
    --                      *("," DQUOTE cal-address DQUOTE)
    -- @
    propertyFixesSpec
      "ATTENDEE;MEMBER=\"mailto:b@example.com\",\"mailto:a@example.com\";MEMBER=\"mailto:c@example.com\";MEMBER=\"mailto:a@example.com\":mailto:d@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:d@example.com")
              { attendeeMemberships = [Membership "mailto:b@example.com", Membership "mailto:a@example.com", Membership "mailto:c@example.com", Membership "mailto:a@example.com"]
              }
          )
      )
      ( PropertyFixableErrorListParameterRepeated
          "MEMBER"
          [ [ParamValueQuoted "mailto:b@example.com", ParamValueQuoted "mailto:a@example.com"],
            [ParamValueQuoted "mailto:c@example.com"],
            [ParamValueQuoted "mailto:a@example.com"]
          ]
          :| []
      )
    propertyFixesSpec
      "ATTENDEE;DELEGATED-TO=\"mailto:a@example.com\";DELEGATED-TO=\"mailto:b@example.com\";DELEGATED-FROM=\"mailto:c@example.com\";DELEGATED-FROM=\"mailto:d@example.com\":mailto:e@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:e@example.com")
              { attendeeDelegators = [Delegator "mailto:c@example.com", Delegator "mailto:d@example.com"],
                attendeeDelegatees = [Delegatee "mailto:a@example.com", Delegatee "mailto:b@example.com"]
              }
          )
      )
      ( PropertyFixableErrorListParameterRepeated "DELEGATED-FROM" [[ParamValueQuoted "mailto:c@example.com"], [ParamValueQuoted "mailto:d@example.com"]]
          :| [PropertyFixableErrorListParameterRepeated "DELEGATED-TO" [[ParamValueQuoted "mailto:a@example.com"], [ParamValueQuoted "mailto:b@example.com"]]]
      )
    -- An occurrence that does not parse does not cost the property the others.
    propertyFixesSpec
      "ATTENDEE;MEMBER=foo;MEMBER=\"mailto:a@example.com\":mailto:c@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:c@example.com")
              { attendeeMemberships = [Membership "mailto:a@example.com"]
              }
          )
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "MEMBER" ["foo"] (ParameterParseErrorUnquotedParameterFound "foo"))) :| [])
    propertyFixesSpec
      "ATTENDEE;MEMBER=\"mailto:a@example.com\";MEMBER=foo:mailto:c@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:c@example.com")
              { attendeeMemberships = [Membership "mailto:a@example.com"]
              }
          )
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "MEMBER" ["foo"] (ParameterParseErrorUnquotedParameterFound "foo"))) :| [])
    propertyFixesSpec
      "ATTENDEE;MEMBER=\"mailto:a@example.com\";MEMBER=foo;MEMBER=\"mailto:b@example.com\":mailto:c@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:c@example.com")
              { attendeeMemberships = [Membership "mailto:a@example.com", Membership "mailto:b@example.com"]
              }
          )
      )
      ( PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "MEMBER" ["foo"] (ParameterParseErrorUnquotedParameterFound "foo")))
          :| [PropertyFixableErrorListParameterRepeated "MEMBER" [[ParamValueQuoted "mailto:a@example.com"], [ParamValueQuoted "mailto:b@example.com"]]]
      )
    propertyFixesSpec
      "ATTENDEE;DELEGATED-TO=;DELEGATED-TO=\"mailto:a@example.com\":mailto:c@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:c@example.com")
              { attendeeDelegatees = [Delegatee "mailto:a@example.com"]
              }
          )
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "DELEGATED-TO" [""] (ParameterParseErrorUnquotedParameterFound ""))) :| [])
    propertyFixesSpec
      "ATTENDEE;DELEGATED-TO=\"mailto:a@example.com\";DELEGATED-TO=:mailto:c@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:c@example.com")
              { attendeeDelegatees = [Delegatee "mailto:a@example.com"]
              }
          )
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "DELEGATED-TO" [""] (ParameterParseErrorUnquotedParameterFound ""))) :| [])
    propertyFixesSpec
      "ATTENDEE;RSVP=maybe;RSVP=TRUE:mailto:c@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:c@example.com")
              { attendeeRSVPExpectation = RSVPExpectationTrue
              }
          )
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "RSVP" ["maybe"] (ParameterParseErrorUnknownRSVPExpectation "maybe"))) :| [])
    propertyFixesSpec
      "ATTENDEE;RSVP=TRUE;RSVP=maybe:mailto:c@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:c@example.com")
              { attendeeRSVPExpectation = RSVPExpectationTrue
              }
          )
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "RSVP" ["maybe"] (ParameterParseErrorUnknownRSVPExpectation "maybe"))) :| [])
    -- An EMAIL has one value, and can be repeated instead.
    --
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- emailparam = "EMAIL" "=" param-value
    -- @
    propertyFixesSpec
      "ATTENDEE;EMAIL=a@example.com,b@example.com;EMAIL=c@example.com:mailto:d@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:d@example.com")
              { attendeeEmails = ["a@example.com", "b@example.com", "c@example.com"]
              }
          )
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorListInsteadOfOccurrences "EMAIL" ["a@example.com", "b@example.com"])) :| [])

  describe "TodoAttendee" $ do
    genValidSpec @TodoAttendee
    propertySpec @TodoAttendee

    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    -- Example:  The following are examples of this property's use for a
    --    to-do:
    --
    --     ATTENDEE;MEMBER="mailto:DEV-GROUP@example.com":
    --      mailto:joecool@example.com
    --     ATTENDEE;DELEGATED-FROM="mailto:immud@example.com":
    --      mailto:ildoit@example.com
    -- @
    propertyExampleSpec
      "ATTENDEE;MEMBER=\"mailto:DEV-GROUP@example.com\":mailto:joecool@example.com"
      ( makeTodoAttendee
          ( (makeAttendee "mailto:joecool@example.com")
              { attendeeMemberships = [Membership "mailto:DEV-GROUP@example.com"]
              }
          )
      )
    propertyExampleSpec
      "ATTENDEE;DELEGATED-FROM=\"mailto:immud@example.com\":mailto:ildoit@example.com"
      ( makeTodoAttendee
          ( (makeAttendee "mailto:ildoit@example.com")
              { attendeeDelegators = [Delegator "mailto:immud@example.com"]
              }
          )
      )

  describe "JournalAttendee" $ do
    genValidSpec @JournalAttendee
    propertySpec @JournalAttendee

  describe "BareAttendee" $ do
    genValidSpec @BareAttendee
    propertySpec @BareAttendee

    propertyExampleSpec
      "ATTENDEE:mailto:a@example.com"
      (makeBareAttendee "mailto:a@example.com")
    propertyExampleSpec
      "ATTENDEE;EMAIL=a@example.com;LANGUAGE=en:mailto:a@example.org"
      ( (makeBareAttendee "mailto:a@example.org")
          { bareAttendeeLanguage = Just "en",
            bareAttendeeEmails = ["a@example.com"]
          }
      )
    propertyExampleSpec
      "ATTENDEE;EMAIL=b@example.com;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"
      ( (makeBareAttendee "mailto:c@example.com")
          { bareAttendeeEmails = ["b@example.com", "a@example.com", "b@example.com"]
          }
      )

    -- An example of a busy time request in iTIP has this parameter.
    propertyFixesSpec
      "ATTENDEE;ROLE=CHAIR:mailto:a@example.com"
      (makeBareAttendee "mailto:a@example.com")
      (PropertyFixableErrorParticipationParameterOmitted "ROLE" ("CHAIR" :| []) :| [])
    propertyFixesSpec
      "ATTENDEE;ROLE=CHAIR;ROLE=NON-PARTICIPANT:mailto:a@example.com"
      (makeBareAttendee "mailto:a@example.com")
      ( PropertyFixableErrorDuplicateParameter "ROLE"
          :| [PropertyFixableErrorParticipationParameterOmitted "ROLE" ("NON-PARTICIPANT" :| [])]
      )

    -- Every one of these parameters is reported on its own, also when it has
    -- its default value or a value that its grammar does not allow.
    -- [check:tag PropertyFixableErrorParticipationParameterOmitted] Make sure that this still reaches the error.
    propertyFixesSpec
      "ATTENDEE;CN=a;CUTYPE=INDIVIDUAL;DELEGATED-FROM=b;DELEGATED-TO=c;DIR=d;EMAIL=e;LANGUAGE=en;MEMBER=f,g;PARTSTAT=NEEDS-ACTION;ROLE=REQ-PARTICIPANT;RSVP=FALSE;SENT-BY=h:mailto:a@example.com"
      ( (makeBareAttendee "mailto:a@example.com")
          { bareAttendeeLanguage = Just "en",
            bareAttendeeEmails = ["e"]
          }
      )
      ( PropertyFixableErrorParticipationParameterOmitted "CN" ("a" :| [])
          :| [ PropertyFixableErrorParticipationParameterOmitted "CUTYPE" ("INDIVIDUAL" :| []),
               PropertyFixableErrorParticipationParameterOmitted "DELEGATED-FROM" ("b" :| []),
               PropertyFixableErrorParticipationParameterOmitted "DELEGATED-TO" ("c" :| []),
               PropertyFixableErrorParticipationParameterOmitted "DIR" ("d" :| []),
               PropertyFixableErrorParticipationParameterOmitted "MEMBER" ("f" :| ["g"]),
               PropertyFixableErrorParticipationParameterOmitted "PARTSTAT" ("NEEDS-ACTION" :| []),
               PropertyFixableErrorParticipationParameterOmitted "ROLE" ("REQ-PARTICIPANT" :| []),
               PropertyFixableErrorParticipationParameterOmitted "RSVP" ("FALSE" :| []),
               PropertyFixableErrorParticipationParameterOmitted "SENT-BY" ("h" :| [])
             ]
      )

  describe "Contact" $ do
    genValidSpec @Contact
    propertySpec @Contact

    -- [section 3.8.4.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.2)
    --
    -- @
    -- Example:  The following is an example of this property referencing
    --    textual contact information:
    --
    --     CONTACT:Jim Dolittle\, ABC Industries\, +1-919-555-1234
    --
    --    The following is an example of this property with an alternate
    --    representation of an LDAP URI to a directory entry containing the
    --    contact information:
    --
    --     CONTACT;ALTREP="ldap://example.com:6666/o=ABC%20Industries\,
    --      c=US???(cn=Jim%20Dolittle)":Jim Dolittle\, ABC Industries\,
    --      +1-919-555-1234
    --
    --    The following is an example of this property with an alternate
    --    representation of a MIME body part containing the contact
    --    information, such as a vCard [RFC2426] embedded in a text/
    --    directory media type [RFC2425]:
    --
    --     CONTACT;ALTREP="CID:part3.msg970930T083000SILVER@example.com":
    --      Jim Dolittle\, ABC Industries\, +1-919-555-1234
    --
    --    The following is an example of this property referencing a network
    --    resource, such as a vCard [RFC2426] object containing the contact
    --    information:
    --
    --     CONTACT;ALTREP="http://example.com/pdi/jdoe.vcf":Jim
    --       Dolittle\, ABC Industries\, +1-919-555-1234
    -- @
    --
    -- With [Erratum 7691](https://www.rfc-editor.org/errata/eid7691)
    --
    -- @
    -- Section 3.8.4.2 says:
    --
    -- The following is an example of this property with an alternate
    -- representation of an LDAP URI to a directory entry containing the
    -- contact information:
    --
    -- CONTACT;ALTREP="ldap://example.com:6666/o=ABC%20Industries\,
    --  c=US???(cn=Jim%20Dolittle)":Jim Dolittle\, ABC Industries\,
    --  +1-919-555-1234
    --
    -- It should say:
    --
    -- The following is an example of this property with an alternate
    -- representation of an LDAP URI to a directory entry containing the
    -- contact information:
    --
    -- CONTACT;ALTREP="ldap://example.com:6666/o=ABC%20Industries,
    --  c=US???(cn=Jim%20Dolittle)":Jim Dolittle\, ABC Industries\,
    --  +1-919-555-1234
    --
    -- Notes:
    --
    -- Note that the original text has an escaped comma in the ALTREP parameter
    -- value at the end of the unfolded line.
    --
    -- The characters '\' and ',' are allowed in quoted parameter values.
    -- This means that the URL must be parsed as
    -- "ldap://example.com:6666/o=ABC%20Industries\,c=US???(cn=Jim%20Dolittle)"
    -- but this is not a valid URI because of the extra backslash.
    --
    -- Because commas do not need to be escaped in quoted parameter values, I
    -- assume that this is an error and the comma should not have been quoted.
    -- @
    propertyExampleSpec
      "CONTACT:Jim Dolittle\\, ABC Industries\\, +1-919-555-1234"
      (makeContact "Jim Dolittle, ABC Industries, +1-919-555-1234")
    propertyExampleSpec
      "CONTACT;ALTREP=\"ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)\":Jim Dolittle\\, ABC Industries\\, +1-919-555-1234"
      ( (makeContact "Jim Dolittle, ABC Industries, +1-919-555-1234")
          { contactAlternateTextRepresentation = Just (AlternateTextRepresentation "ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)")
          }
      )
    propertyExampleSpec
      "CONTACT;ALTREP=\"CID:part3.msg970930T083000SILVER@example.com\":Jim Dolittle\\, ABC Industries\\, +1-919-555-1234"
      ( (makeContact "Jim Dolittle, ABC Industries, +1-919-555-1234")
          { contactAlternateTextRepresentation = Just (AlternateTextRepresentation "CID:part3.msg970930T083000SILVER@example.com")
          }
      )
    propertyExampleSpec
      "CONTACT;ALTREP=\"http://example.com/pdi/jdoe.vcf\":Jim Dolittle\\, ABC Industries\\, +1-919-555-1234"
      ( (makeContact "Jim Dolittle, ABC Industries, +1-919-555-1234")
          { contactAlternateTextRepresentation = Just (AlternateTextRepresentation "http://example.com/pdi/jdoe.vcf")
          }
      )

  describe "ExceptionDateTimes" $ do
    genValidSpec @ExceptionDateTimes
    propertySpec @ExceptionDateTimes
    it "does not read a value as a DATE without a VALUE unless it is one exactly" $
      runConformLenient (propertyContentLineP "EXDATE: 20200102" :: Conform PropertyParseError PropertyFixableError Void ExceptionDateTimes)
        `shouldBe` Left (PropertyParseErrorPropertyType (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%S" " 20200102"))
    it "gives the reason for refusing a second 60 in UTC that is not a leap second" $
      runConform (propertyContentLineP "EXDATE:20200102T120060Z" :: Conform PropertyParseError PropertyFixableError Void ExceptionDateTimes)
        `shouldBe` Left (HaltedBecauseOfStrictness (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorNotLeapSecond "20200102T120060Z")))
    propertyFixesSpec
      "EXDATE;TZID=Europe/Brussels:20200101T120060Z,20200101T120100Z"
      (ExceptionDateTimes (DateTimes (NES.map DateTimeUTC $ NES.fromList (WholeUTCTime (fromGregorian 2020 01 01) 43259 :| [WholeUTCTime (fromGregorian 2020 01 01) 43260]))))
      ( PropertyFixableErrorPropertyType (PropertyTypeFixableErrorNotLeapSecond "20200101T120060Z")
          :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" ("Europe/Brussels" :| []))]
      )
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- If the property's value is the default value type, then this
    -- parameter need not be specified.  However, if the property's
    -- default value type is overridden by some other allowable value
    -- type, then this parameter MUST be specified.
    -- @
    propertyFixesSpec
      "EXDATE:20081006,20081007"
      (ExceptionDateTimesDates (NES.fromList [Date (fromGregorian 2008 10 06), Date (fromGregorian 2008 10 07)]))
      (PropertyFixableErrorDateWithoutValueDataType "EXDATE" "20081006,20081007" :| [])
    propertyFixesSpec
      "EXDATE;VALUE=DATE-TIME:20081006,20081007"
      (ExceptionDateTimesDates (NES.fromList [Date (fromGregorian 2008 10 06), Date (fromGregorian 2008 10 07)]))
      (PropertyFixableErrorDateWithoutValueDataType "EXDATE" "20081006,20081007" :| [])
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The "TZID" property parameter MUST NOT be applied to DATE
    -- properties and DATE-TIME or TIME properties whose time values are
    -- specified in UTC.
    -- @
    propertyFixesSpec
      "EXDATE;TZID=Europe/Zurich:20081006,20081007"
      (ExceptionDateTimesDates (NES.fromList [Date (fromGregorian 2008 10 06), Date (fromGregorian 2008 10 07)]))
      (PropertyFixableErrorDateWithoutValueDataType "EXDATE" "20081006,20081007" :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" (ParamValueUnquoted "Europe/Zurich" :| []))])
    propertyFixesSpec
      "EXDATE:20081006,20081007T100000"
      (ExceptionDateTimes (DateTimes (NES.singleton (DateTimeFloating (WholeLocalTime (fromGregorian 2008 10 07) (WholeTimeOfDay 10 00 00))))))
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorUnparseableValueOmitted "20081006" (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%S" "20081006")) :| [])
    propertyRefusesSpec @ExceptionDateTimes "EXDATE;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "EXDATE" (Just ValueDataTypeText) (Just ValueDataTypeDateTime) [ValueDataTypeDate])

    -- From the spec:
    -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    --     EXDATE:19960402T010000Z,19960403T010000Z,19960404T010000Z
    -- @
    let val =
          ExceptionDateTimes
            ( DateTimes
                ( NES.map DateTimeUTC $
                    NES.fromList
                      [ wholeLocalTimeToUTC
                          utc
                          (WholeLocalTime (fromGregorian 1996 4 2) (WholeTimeOfDay 01 00 00)),
                        wholeLocalTimeToUTC
                          utc
                          (WholeLocalTime (fromGregorian 1996 4 3) (WholeTimeOfDay 01 00 00)),
                        wholeLocalTimeToUTC
                          utc
                          (WholeLocalTime (fromGregorian 1996 4 4) (WholeTimeOfDay 01 00 00))
                      ]
                )
            )
    propertyExampleSpec
      "EXDATE:19960402T010000Z,19960403T010000Z,19960404T010000Z"
      val
    propertyParseExampleSpec
      "EXDATE;VALUE=DATE-TIME:19960402T010000Z,19960403T010000Z,19960404T010000Z"
      val
    propertyExampleSpec
      "EXDATE:19970715T083000,19970714T123000Z"
      (ExceptionDateTimes (DateTimes (NES.fromList [DateTimeFloating (WholeLocalTime (fromGregorian 1997 7 15) (WholeTimeOfDay 08 30 00)), DateTimeUTC (WholeUTCTime (fromGregorian 1997 7 14) 45000)])))

  describe "RecurrenceDateTimes" $ do
    genValidSpec @RecurrenceDateTimes
    propertySpec @RecurrenceDateTimes
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- If the property's value is the default value type, then this
    -- parameter need not be specified.  However, if the property's
    -- default value type is overridden by some other allowable value
    -- type, then this parameter MUST be specified.
    -- @
    propertyFixesSpec
      "RDATE:20081006,20081007"
      (RecurrenceDateTimesDates (NES.fromList [Date (fromGregorian 2008 10 06), Date (fromGregorian 2008 10 07)]))
      (PropertyFixableErrorDateWithoutValueDataType "RDATE" "20081006,20081007" :| [])
    propertyFixesSpec
      "RDATE;VALUE=DATE-TIME:20081006,20081007"
      (RecurrenceDateTimesDates (NES.fromList [Date (fromGregorian 2008 10 06), Date (fromGregorian 2008 10 07)]))
      (PropertyFixableErrorDateWithoutValueDataType "RDATE" "20081006,20081007" :| [])
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The "TZID" property parameter MUST NOT be applied to DATE
    -- properties and DATE-TIME or TIME properties whose time values are
    -- specified in UTC.
    -- @
    propertyFixesSpec
      "RDATE;TZID=Europe/Zurich:20081006,20081007"
      (RecurrenceDateTimesDates (NES.fromList [Date (fromGregorian 2008 10 06), Date (fromGregorian 2008 10 07)]))
      (PropertyFixableErrorDateWithoutValueDataType "RDATE" "20081006,20081007" :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" (ParamValueUnquoted "Europe/Zurich" :| []))])
    propertyFixesSpec
      "RDATE:20081006,20081007T100000"
      (RecurrenceDateTimes (DateTimes (NES.singleton (DateTimeFloating (WholeLocalTime (fromGregorian 2008 10 07) (WholeTimeOfDay 10 00 00))))))
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorUnparseableValueOmitted "20081006" (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%S" "20081006")) :| [])
    propertyRefusesSpec @RecurrenceDateTimes "RDATE;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "RDATE" (Just ValueDataTypeText) (Just ValueDataTypeDateTime) [ValueDataTypePeriod, ValueDataTypeDate])

    -- From the spec:
    -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- Example:  The following are examples of this property:
    --
    --     RDATE:19970714T123000Z
    --     RDATE;TZID=America/New_York:19970714T083000
    --
    --     RDATE;VALUE=PERIOD:19960403T020000Z/19960403T040000Z,
    --      19960404T010000Z/PT3H
    --
    --     RDATE;VALUE=DATE:19970101,19970120,19970217,19970421
    --      19970526,19970704,19970901,19971014,19971128,19971129,19971225
    -- @
    --
    -- Corrected by [Erratum 2527](https://www.rfc-editor.org/errata/eid2527)
    -- to contain a comma at the end of the second-to-last line:
    -- @
    -- Example:  The following are examples of this property:
    --
    --      RDATE:19970714T123000Z
    --      RDATE;TZID=America/New_York:19970714T083000
    --
    --      RDATE;VALUE=PERIOD:19960403T020000Z/19960403T040000Z,
    --       19960404T010000Z/PT3H
    --
    --      RDATE;VALUE=DATE:19970101,19970120,19970217,19970421,
    --                                                          ^
    --       19970526,19970704,19970901,19971014,19971128,19971129,19971225
    -- @

    --     RDATE:19970714T123000Z
    let ex1 =
          RecurrenceDateTimes $
            DateTimes
              ( NES.map DateTimeUTC $
                  NES.fromList
                    [ wholeLocalTimeToUTC
                        utc
                        (WholeLocalTime (fromGregorian 1997 7 14) (WholeTimeOfDay 12 30 00))
                    ]
              )
    propertyExampleSpec
      "RDATE:19970714T123000Z"
      ex1
    propertyParseExampleSpec
      "RDATE;VALUE=DATE-TIME:19970714T123000Z"
      ex1
    --     RDATE;TZID=America/New_York:19970714T083000
    let ex2 =
          RecurrenceDateTimes $
            DateTimes
              ( NES.map (DateTimeZoned "America/New_York") $
                  NES.fromList
                    [WholeLocalTime (fromGregorian 1997 7 14) (WholeTimeOfDay 08 30 00)]
              )

    propertyExampleSpec
      "RDATE;TZID=America/New_York:19970714T083000"
      ex2
    propertyParseExampleSpec
      "RDATE;VALUE=DATE-TIME;TZID=America/New_York:19970714T083000"
      ex2
    propertyExampleSpec
      "RDATE:19970715T083000,19970714T123000Z"
      (RecurrenceDateTimes (DateTimes (NES.fromList [DateTimeFloating (WholeLocalTime (fromGregorian 1997 7 15) (WholeTimeOfDay 08 30 00)), DateTimeUTC (WholeUTCTime (fromGregorian 1997 7 14) 45000)])))

    --     RDATE;VALUE=PERIOD:19960403T020000Z/19960403T040000Z,
    --      19960404T010000Z/PT3H
    let ex3 =
          RecurrenceDateTimesPeriods
            ( NES.fromList
                [ PeriodUTC $ UTCPeriodStartEnd (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 03) (WholeTimeOfDay 02 00 00))) (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 03) (WholeTimeOfDay 04 00 00))),
                  PeriodUTC $
                    UTCPeriodStartDuration
                      (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 04) (WholeTimeOfDay 01 00 00)))
                      ( DurationTime
                          DurTime
                            { durTimeSign = SignPositive,
                              durTimeHour = 3,
                              durTimeMinute = 0,
                              durTimeSecond = 0
                            }
                      )
                ]
            )
    propertyExampleSpec
      "RDATE;VALUE=PERIOD:19960403T020000Z/19960403T040000Z,19960404T010000Z/PT3H"
      ex3

    it "gives the reason for refusing a second 60 at the end of a period in UTC" $
      runConform (propertyContentLineP "RDATE;VALUE=PERIOD:20200102T100000Z/20200102T120060Z" :: Conform PropertyParseError PropertyFixableError Void RecurrenceDateTimes)
        `shouldBe` Left (HaltedBecauseOfStrictness (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorNotLeapSecond "20200102T120060Z")))

    describe "periods in local time" $ do
      let explicit = LocalPeriodStartEnd (WholeLocalTime (fromGregorian 1996 04 03) (WholeTimeOfDay 02 00 00)) (WholeLocalTime (fromGregorian 1996 04 03) (WholeTimeOfDay 04 00 00))
      let withDuration = LocalPeriodStartDuration (WholeLocalTime (fromGregorian 1996 04 04) (WholeTimeOfDay 01 00 00)) (DurationWeek (DurWeek SignPositive 1))
      let utcPeriod = PeriodUTC $ UTCPeriodStartDuration (WholeUTCTime (fromGregorian 1996 04 05) 0) (DurationWeek (DurWeek SignPositive 1))
      propertyExampleSpec
        "RDATE;VALUE=PERIOD:19960403T020000/19960403T040000,19960404T010000/P1W"
        (RecurrenceDateTimesPeriods (NES.fromList [PeriodFloating explicit, PeriodFloating withDuration]))
      propertyExampleSpec
        "RDATE;TZID=America/New_York;VALUE=PERIOD:19960403T020000/19960403T040000,19960404T010000/P1W"
        (RecurrenceDateTimesPeriods (NES.fromList [PeriodZoned "America/New_York" explicit, PeriodZoned "America/New_York" withDuration]))
      -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
      --
      -- @
      -- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
      -- @
      propertyExampleSpec
        "RDATE;VALUE=PERIOD:19960403T020000/19960403T040000,19960405T000000Z/P1W"
        (RecurrenceDateTimesPeriods (NES.fromList [PeriodFloating explicit, utcPeriod]))
      -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
      --
      -- @
      -- The "TZID" property parameter MUST NOT be applied to DATE
      -- properties and DATE-TIME or TIME properties whose time values are
      -- specified in UTC.
      -- @
      propertyFixesSpec
        "RDATE;TZID=America/New_York;VALUE=PERIOD:19960405T000000Z/P1W,19960405T000000Z/P2W"
        (RecurrenceDateTimesPeriods (NES.fromList [utcPeriod, PeriodUTC $ UTCPeriodStartDuration (WholeUTCTime (fromGregorian 1996 04 05) 0) (DurationWeek (DurWeek SignPositive 2))]))
        (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "TZID" (ParamValueUnquoted "America/New_York" :| [])) :| [])
      propertyFixesSpec
        "RDATE;TZID=America/New_York;VALUE=PERIOD:19960405T000000Z/P1W,19960404T010000/P1W"
        (RecurrenceDateTimesPeriods (NES.singleton (PeriodZoned "America/New_York" withDuration)))
        (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorUTCValueOmitted "19960405T000000Z/P1W") :| [])
      propertyFixesSpec
        "RDATE;TZID=A,B;VALUE=PERIOD:19960403T020000/19960403T040000,19960404T010000/P1W"
        (RecurrenceDateTimesPeriods (NES.fromList [PeriodZoned "A" explicit, PeriodZoned "A" withDuration]))
        (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorMultipleParametersFound (ParamValueUnquoted "A" :| [ParamValueUnquoted "B"]))) :| [])
      it "is not valid with periods in two time zones" $
        shouldBeInvalid (RecurrenceDateTimesPeriods (NES.fromList [PeriodZoned "A" explicit, PeriodZoned "B" withDuration]))
      it "is not valid with a TZID for only some of the periods" $
        shouldBeInvalid (RecurrenceDateTimesPeriods (NES.fromList [PeriodZoned "A" explicit, utcPeriod]))

    --     RDATE;VALUE=DATE:19970101,19970120,19970217,19970421,
    --      19970526,19970704,19970901,19971014,19971128,19971129,19971225
    let ex4 =
          RecurrenceDateTimesDates $
            NES.fromList
              [ Date (fromGregorian 1997 1 1),
                Date (fromGregorian 1997 1 20),
                Date (fromGregorian 1997 2 17),
                Date (fromGregorian 1997 4 21),
                Date (fromGregorian 1997 5 26),
                Date (fromGregorian 1997 7 4),
                Date (fromGregorian 1997 9 1),
                Date (fromGregorian 1997 10 14),
                Date (fromGregorian 1997 11 28),
                Date (fromGregorian 1997 11 29),
                Date (fromGregorian 1997 12 25)
              ]

    propertyExampleSpec
      "RDATE;VALUE=DATE:19970101,19970120,19970217,19970421,19970526,19970704,19970901,19971014,19971128,19971129,19971225"
      ex4

  describe "RecurrenceRule" $
    propertySpec @RecurrenceRule

  describe "Action" $ do
    genValidSpec @Action
    propertySpec @Action
    -- [section 3.8.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.1)
    --
    -- @
    -- Example:  The following are examples of this property in a "VALARM"
    --    calendar component:
    --
    --     ACTION:AUDIO
    --
    --     ACTION:DISPLAY
    -- @
    propertyExampleSpec
      "ACTION:AUDIO"
      ActionAudio
    propertyExampleSpec
      "ACTION:DISPLAY"
      ActionDisplay
    propertyExampleSpec
      "ACTION:EMAIL"
      ActionEmail

    -- [section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values, and property parameter values are case-insensitive.
    -- @
    propertyParseExampleSpec "ACTION:audio" ActionAudio
    propertyParseExampleSpec "ACTION:Display" ActionDisplay
    propertyParseExampleSpec "ACTION:email" ActionEmail
    propertyExampleSpec "ACTION:x-Flash" (ActionOther "x-Flash")
    it "is not valid with a known value in any case as another value" $
      forM_ (["AUDIO", "audio", "Display", "email"] :: [T.Text]) $ \t ->
        shouldBeInvalid (ActionOther t)

  describe "Repeat" $ do
    genValidSpec @Repeat
    propertySpec @Repeat
    -- [section 3.8.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.2)
    --
    -- @
    -- Example:  The following is an example of this property for an alarm
    --    that repeats 4 additional times with a 5-minute delay after the
    --    initial triggering of the alarm:
    --
    --     REPEAT:4
    --     DURATION:PT5M
    -- @
    propertyExampleSpec
      "REPEAT:4"
      (Repeat 4)
    propertyExampleSpec
      "DURATION:PT5M"
      ( DurationTime
          DurTime
            { durTimeSign = SignPositive,
              durTimeHour = 0,
              durTimeMinute = 5,
              durTimeSecond = 0
            }
      )

  describe "Trigger" $ do
    genValidSpec @Trigger
    propertySpec @Trigger
    propertyRefusesSpec @Trigger "TRIGGER;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "TRIGGER" (Just ValueDataTypeText) (Just ValueDataTypeDuration) [ValueDataTypeDateTime])
    -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
    --
    -- @
    -- Example:  A trigger set 15 minutes prior to the start of the event or
    --    to-do.
    --
    --     TRIGGER:-PT15M
    --
    --    A trigger set five minutes after the end of an event or the due
    --    date of a to-do.
    --
    --     TRIGGER;RELATED=END:PT5M
    --
    --    A trigger set to an absolute DATE-TIME.
    --
    --     TRIGGER;VALUE=DATE-TIME:19980101T050000Z
    -- @
    propertyExampleSpec
      "TRIGGER:-PT15M"
      ( TriggerDuration
          AlarmTriggerRelationshipStart
          ( DurationTime
              ( DurTime
                  { durTimeSign = SignNegative,
                    durTimeHour = 0,
                    durTimeMinute = 15,
                    durTimeSecond = 0
                  }
              )
          )
      )
    propertyParseExampleSpec
      "TRIGGER;VALUE=DURATION:-PT15M"
      ( TriggerDuration
          AlarmTriggerRelationshipStart
          ( DurationTime
              ( DurTime
                  { durTimeSign = SignNegative,
                    durTimeHour = 0,
                    durTimeMinute = 15,
                    durTimeSecond = 0
                  }
              )
          )
      )
    propertyExampleSpec
      "TRIGGER;RELATED=END:PT5M"
      ( TriggerDuration
          AlarmTriggerRelationshipEnd
          ( DurationTime
              ( DurTime
                  { durTimeSign = SignPositive,
                    durTimeHour = 0,
                    durTimeMinute = 5,
                    durTimeSecond = 0
                  }
              )
          )
      )
    propertyExampleSpec
      "TRIGGER;VALUE=DATE-TIME:19980101T050000Z"
      (TriggerDateTime (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1998 01 01) (WholeTimeOfDay 05 00 00))))

    -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
    --
    -- @
    -- The "RELATED" property parameter is not valid if the value type of
    -- the property is set to DATE-TIME (i.e., for an absolute date and
    -- time alarm trigger).
    -- @
    propertyFixesSpec
      "TRIGGER;VALUE=DATE-TIME;RELATED=END:19980101T050000Z"
      (TriggerDateTime (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1998 01 01) (WholeTimeOfDay 05 00 00))))
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "RELATED" (ParamValueUnquoted "END" :| [])) :| [])
    propertyFixesSpec
      "TRIGGER;VALUE=DATE-TIME;RELATED=START;RELATED=END:19980101T050000Z"
      (TriggerDateTime (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1998 01 01) (WholeTimeOfDay 05 00 00))))
      ( PropertyFixableErrorDuplicateParameter "RELATED"
          :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "RELATED" (ParamValueUnquoted "END" :| []))]
      )
    propertyFixesSpec
      "TRIGGER;VALUE=DATE-TIME;RELATED=MIDDLE:19980101T050000Z"
      (TriggerDateTime (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1998 01 01) (WholeTimeOfDay 05 00 00))))
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameterOmitted "RELATED" (ParamValueUnquoted "MIDDLE" :| [])) :| [])

  describe "SequenceNumber" $ do
    genValidSpec @SequenceNumber
    propertySpec @SequenceNumber

    -- [section 3.8.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.4)
    --
    -- @
    -- Example:  The following is an example of this property for a calendar
    --    component that was just created by the "Organizer":
    --
    --     SEQUENCE:0
    --
    --    The following is an example of this property for a calendar
    --    component that has been revised two different times by the
    --    "Organizer":
    --
    --     SEQUENCE:2
    -- @
    propertyExampleSpec "SEQUENCE:0" (SequenceNumber 0)
    propertyExampleSpec "SEQUENCE:2" (SequenceNumber 2)

    propertyExampleSpec "SEQUENCE:70000" (SequenceNumber 70000)
    propertyExampleSpec "SEQUENCE:2147483647" (SequenceNumber 2147483647)

  describe "RequestStatus" $ do
    genValidSpec @RequestStatus
    genValidSpec @RequestStatusCode
    genValidSpec @RequestStatusLevel
    propertySpec @RequestStatus
    propertyFixesSpec
      "REQUEST-STATUS;VALUE=INTEGER:2.0;Success"
      (makeRequestStatus (RequestStatusCode (RequestStatusLevel "2") (RequestStatusLevel "0") Nothing) "Success")
      (PropertyFixableErrorWrongValueDataType "REQUEST-STATUS" (("INTEGER" :| []) :| []) ValueDataTypeText :| [])
    propertyRefusesSpec @RequestStatus "REQUEST-STATUS;VALUE=INTEGER:2" (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeInteger ValueDataTypeText))
    -- [check:tag PropertyParseErrorUnReadableStatusCode] Make sure that this still reaches the error.
    propertyRefusesSpec @RequestStatus "REQUEST-STATUS:success;Success" (PropertyParseErrorUnReadableStatusCode "success;Success")
    propertyRefusesSpec @RequestStatus "REQUEST-STATUS:2.0" (PropertyParseErrorUnReadableStatusCode "2.0")

    -- statcode   = 1*DIGIT 1*2("." 1*DIGIT)
    it "does not parse a code that is not numeric" $
      case runConformStrict (propertyContentLineP @RequestStatus "REQUEST-STATUS:x.0;Success") of
        Left _ -> pure ()
        Right requestStatus -> expectationFailure (show requestStatus)
    it "does not parse a code without a dot" $
      case runConformStrict (propertyContentLineP @RequestStatus "REQUEST-STATUS:2;Success") of
        Left _ -> pure ()
        Right requestStatus -> expectationFailure (show requestStatus)
    it "does not parse a code with three dots" $
      case runConformStrict (propertyContentLineP @RequestStatus "REQUEST-STATUS:2.0.0.0;Success") of
        Left _ -> pure ()
        Right requestStatus -> expectationFailure (show requestStatus)
    -- [section 3.8.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.3)
    --
    -- @
    -- For example, "3.1" or "3.1.1".
    -- @
    propertyExampleSpec
      "REQUEST-STATUS:3.1;Success"
      (makeRequestStatus (RequestStatusCode (RequestStatusLevel "3") (RequestStatusLevel "1") Nothing) "Success")
    propertyExampleSpec
      "REQUEST-STATUS:3.1.1;Success"
      (makeRequestStatus (RequestStatusCode (RequestStatusLevel "3") (RequestStatusLevel "1") (Just (RequestStatusLevel "1"))) "Success")
    -- Each level of the code is its digits, so it renders as it was written.
    propertyExampleSpec
      "REQUEST-STATUS:2.01;Success"
      (makeRequestStatus (RequestStatusCode (RequestStatusLevel "2") (RequestStatusLevel "01") Nothing) "Success")
    -- statcode ";" statdesc [";" extdata]
    -- extdata    = text
    -- [check:tag PropertyFixableErrorRequestStatusUnescapedSemicolon] Make sure that this still reaches the error.
    it "keeps unescaped semicolons in the exception data, with a fixable error" $
      case runConformLenient $ propertyContentLineP "REQUEST-STATUS:3.1;Invalid property value;RRULE:FREQ=WEEKLY;INTERVAL=2" of
        Left err -> expectationFailure $ show err
        Right (actual, notes) -> do
          actual `shouldBe` (makeRequestStatus (RequestStatusCode (RequestStatusLevel "3") (RequestStatusLevel "1") Nothing) "Invalid property value") {requestStatusExceptionData = Just "RRULE:FREQ=WEEKLY;INTERVAL=2"}
          notes
            `shouldBe` Notes
              { notesFixableErrors = [PropertyFixableErrorRequestStatusUnescapedSemicolon "RRULE:FREQ=WEEKLY;INTERVAL=2"],
                notesWarnings = []
              }

    it "refuses undefined escapes in the description and the exception data" $
      runConformLenient (propertyContentLineP "REQUEST-STATUS:3.1;Invalid \\\"value\\\";a\\:b")
        `shouldBe` Right
          ( (makeRequestStatus (RequestStatusCode (RequestStatusLevel "3") (RequestStatusLevel "1") Nothing) "Invalid \"value\"") {requestStatusExceptionData = Just "a:b"},
            Notes
              { notesFixableErrors =
                  [ PropertyFixableErrorPropertyType (PropertyTypeFixableErrorUndefinedEscape "Invalid \\\"value\\\""),
                    PropertyFixableErrorPropertyType (PropertyTypeFixableErrorUndefinedEscape "a\\:b")
                  ],
                notesWarnings = []
              }
          )

    describe "splitOnSemicolons" $ do
      it "can split two empty strings" $
        splitOnSemicolons ";" `shouldBe` ["", ""]
      it "can split three empty strings" $
        splitOnSemicolons ";;" `shouldBe` ["", "", ""]
      it "does not split on an escaped semicolon" $
        splitOnSemicolons "a\\;b;c" `shouldBe` ["a\\;b", "c"]
      it "splits on a semicolon after an escaped backslash" $
        splitOnSemicolons "a\\\\;b" `shouldBe` ["a\\\\", "b"]
      it "roundtrips with intercalate" $
        forAll (genTextBy (oneof [pure ';', genValid])) $ \t ->
          T.intercalate ";" (splitOnSemicolons t) `shouldBe` t

    -- [section 3.8.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.3)
    --
    -- @
    -- For example, the offending property
    -- ;name and value or complete property line.
    -- @
    --
    -- [section 3.8.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.3)
    --
    -- @
    -- Example:  The following are some possible examples of this property.
    --
    --    The COMMA and SEMICOLON separator characters in the property value
    --    are BACKSLASH character escaped because they appear in a text
    --    value.
    --
    --     REQUEST-STATUS:2.0;Success
    --
    --     REQUEST-STATUS:3.1;Invalid property value;DTSTART:96-Apr-01
    --
    --     REQUEST-STATUS:2.8; Success\, repeating event ignored. Scheduled
    --      as a single event.;RRULE:FREQ=WEEKLY\;INTERVAL=2
    --
    --     REQUEST-STATUS:4.1;Event conflict.  Date-time is busy.
    --
    --     REQUEST-STATUS:3.7;Invalid calendar user;ATTENDEE:
    --      mailto:jsmith@example.com
    -- @
    propertyExampleSpec
      "REQUEST-STATUS:2.0;Success"
      (makeRequestStatus (RequestStatusCode (RequestStatusLevel "2") (RequestStatusLevel "0") Nothing) "Success")
    propertyExampleSpec
      "REQUEST-STATUS:3.1;Invalid property value;DTSTART:96-Apr-01"
      ((makeRequestStatus (RequestStatusCode (RequestStatusLevel "3") (RequestStatusLevel "1") Nothing) "Invalid property value") {requestStatusExceptionData = Just "DTSTART:96-Apr-01"})
    propertyExampleSpec
      "REQUEST-STATUS:3.1;Invalid property value;DTSTART"
      ((makeRequestStatus (RequestStatusCode (RequestStatusLevel "3") (RequestStatusLevel "1") Nothing) "Invalid property value") {requestStatusExceptionData = Just "DTSTART"})
    propertyExampleSpec
      "REQUEST-STATUS:2.8; Success\\, repeating event ignored. Scheduled as a single event.;RRULE:FREQ=WEEKLY\\;INTERVAL=2"
      ((makeRequestStatus (RequestStatusCode (RequestStatusLevel "2") (RequestStatusLevel "8") Nothing) " Success, repeating event ignored. Scheduled as a single event.") {requestStatusExceptionData = Just "RRULE:FREQ=WEEKLY;INTERVAL=2"})
    propertyExampleSpec
      "REQUEST-STATUS:4.1;Event conflict.  Date-time is busy."
      (makeRequestStatus (RequestStatusCode (RequestStatusLevel "4") (RequestStatusLevel "1") Nothing) "Event conflict.  Date-time is busy.")
    propertyExampleSpec
      "REQUEST-STATUS:3.7;Invalid calendar user;ATTENDEE:mailto:jsmith@example.com"
      ((makeRequestStatus (RequestStatusCode (RequestStatusLevel "3") (RequestStatusLevel "7") Nothing) "Invalid calendar user") {requestStatusExceptionData = Just "ATTENDEE:mailto:jsmith@example.com"})

  describe "Image" $ do
    genValidSpec @Image
    propertySpec @Image
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- displayparam = "DISPLAY" "=" displayval *("," displayval)
    -- @
    propertyFixesSpec
      "IMAGE;VALUE=URI;DISPLAY=THUMBNAIL;DISPLAY=GRAPHIC:https://example.com/a.png"
      Image
        { imageContents = Left "https://example.com/a.png",
          imageFormatType = Nothing,
          imageAlternateTextRepresentation = Nothing,
          imageDisplay = DisplayThumbnail :| [DisplayGraphic]
        }
      (PropertyFixableErrorListParameterRepeated "DISPLAY" [["THUMBNAIL"], ["GRAPHIC"]] :| [])
    propertyFixesSpec
      "IMAGE;VALUE=URI;DISPLAY=;DISPLAY=GRAPHIC:https://example.com/a.png"
      Image
        { imageContents = Left "https://example.com/a.png",
          imageFormatType = Nothing,
          imageAlternateTextRepresentation = Nothing,
          imageDisplay = [DisplayGraphic]
        }
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "DISPLAY" [""] (ParameterParseErrorInvalidValue ""))) :| [])
    propertyFixesSpec
      "IMAGE;VALUE=URI;DISPLAY=GRAPHIC;DISPLAY=\"A B\":https://example.com/a.png"
      Image
        { imageContents = Left "https://example.com/a.png",
          imageFormatType = Nothing,
          imageAlternateTextRepresentation = Nothing,
          imageDisplay = [DisplayGraphic]
        }
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "DISPLAY" [ParamValueQuoted "A B"] (ParameterParseErrorInvalidValue "A B"))) :| [])
    propertyRefusesSpec @Image "IMAGE;VALUE=TEXT:foo" (PropertyParseErrorValueMismatch "IMAGE" (Just ValueDataTypeText) Nothing [ValueDataTypeURI, ValueDataTypeBinary])
    propertyRefusesSpec @Image "IMAGE:https://example.com/a.png" (PropertyParseErrorValueMismatch "IMAGE" Nothing Nothing [ValueDataTypeURI, ValueDataTypeBinary])

    -- Both alternatives of the grammar have VALUE once, but only the one for a
    -- BINARY value names ENCODING.
    --
    -- [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
    --
    -- @
    -- (
    --   ";" "VALUE" "=" "URI"
    --   ":" uri
    -- ) /
    -- (
    --   ";" "ENCODING" "=" "BASE64"
    --   ";" "VALUE" "=" "BINARY"
    --   ":" binary
    -- )
    -- @
    propertyFixesSpec
      "IMAGE;VALUE=URI;VALUE=URI:https://example.com/a.png"
      Image
        { imageContents = Left "https://example.com/a.png",
          imageFormatType = Nothing,
          imageAlternateTextRepresentation = Nothing,
          imageDisplay = [DisplayBadge]
        }
      [PropertyFixableErrorDuplicateParameter "VALUE"]
    propertyFixesSpec
      "IMAGE;ENCODING=BASE64;ENCODING=BASE64;VALUE=BINARY:YQ=="
      Image
        { imageContents = Right (Binary "a"),
          imageFormatType = Nothing,
          imageAlternateTextRepresentation = Nothing,
          imageDisplay = [DisplayBadge]
        }
      [PropertyFixableErrorDuplicateParameter "ENCODING"]

    -- [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
    --
    -- @
    -- Value Type:  URI or BINARY -- no default.  The value MUST be data
    --    with a media type of "image" or refer to such data.
    -- @
    -- [check:tag PropertyParseErrorImageFormatTypeNotImage] Make sure that this still reaches the error.
    propertyRefusesSpec @Image
      "IMAGE;VALUE=URI;FMTTYPE=text/html:https://example.com/a.html"
      (PropertyParseErrorImageFormatTypeNotImage (FormatType (RegName "text") (RegName "html")))
    it "is not valid with a format type that is not an image" $
      shouldBeInvalid $
        (makeURIImage "https://example.com/a.html")
          { imageFormatType = Just (FormatType (RegName "text") (RegName "html"))
          }
    it "is valid with a type name in upper case" $
      shouldBeValid $
        (makeURIImage "https://example.com/a.png")
          { imageFormatType = Just (FormatType (RegName "IMAGE") (RegName "png"))
          }

    -- [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    -- IMAGE;VALUE=URI;DISPLAY=BADGE;FMTTYPE=image/png:h
    --  ttp://example.com/images/party.png
    -- @
    propertyParseExampleSpec
      "IMAGE;VALUE=URI;DISPLAY=BADGE;FMTTYPE=image/png:http://example.com/images/party.png"
      ( Image
          { imageContents = Left "http://example.com/images/party.png",
            imageFormatType = Just (FormatType (RegName "image") (RegName "png")),
            imageAlternateTextRepresentation = Nothing,
            imageDisplay = [DisplayBadge]
          }
      )
    propertyRenderExampleSpec
      "IMAGE;VALUE=URI;FMTTYPE=image/png:http://example.com/images/party.png"
      ( Image
          { imageContents = Left "http://example.com/images/party.png",
            imageFormatType = Just (FormatType (RegName "image") (RegName "png")),
            imageAlternateTextRepresentation = Nothing,
            imageDisplay = [DisplayBadge]
          }
      )

    describe "makeURIImage" $
      it "produces valid images" $
        producesValid makeURIImage
    describe "makeBinaryImage" $
      it "produces valid images" $
        producesValid makeBinaryImage

    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- Example:
    --
    -- IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL;FMTTYPE=image/png:https://exa
    --  mple.com/images/weather-cloudy.png
    -- @
    propertyParseExampleSpec
      "IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL;FMTTYPE=image/png:https://example.com/images/weather-cloudy.png"
      ( Image
          { imageContents = Left "https://example.com/images/weather-cloudy.png",
            imageFormatType = Just (FormatType (RegName "image") (RegName "png")),
            imageAlternateTextRepresentation = Nothing,
            imageDisplay = [DisplayBadge, DisplayThumbnail]
          }
      )
    propertyRenderExampleSpec
      "IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL;FMTTYPE=image/png:https://example.com/images/weather-cloudy.png"
      ( Image
          { imageContents = Left "https://example.com/images/weather-cloudy.png",
            imageFormatType = Just (FormatType (RegName "image") (RegName "png")),
            imageAlternateTextRepresentation = Nothing,
            imageDisplay = [DisplayBadge, DisplayThumbnail]
          }
      )

  describe "Name" $ do
    genValidSpec @Name
    propertySpec @Name

    -- [RFC 7986 section 5.1](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    -- NAME:Company Vacation Days
    -- @
    propertyExampleSpec "NAME:Company Vacation Days" (makeName "Company Vacation Days")

  describe "RefreshInterval" $ do
    genValidSpec @RefreshInterval
    propertySpec @RefreshInterval

    -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
    --
    -- @
    -- New properties defined in this specification use the term "no
    -- default" in the "Value Type" definition to indicate that the "VALUE"
    -- parameter has to be included.
    -- @
    -- [check:tag PropertyFixableErrorMissingValueDataType] Make sure that this still reaches the error.
    it "refuses one without a VALUE parameter when parsing strictly" $
      runConformStrict (propertyContentLineP "REFRESH-INTERVAL:P1W")
        `shouldBe` (Left (Right (Notes [PropertyFixableErrorMissingValueDataType "REFRESH-INTERVAL" ValueDataTypeDuration] [])) :: Either (Either PropertyParseError (Notes PropertyFixableError Void)) RefreshInterval)
    it "assumes the only value type without a VALUE parameter when parsing leniently" $
      runConformLenient (propertyContentLineP "REFRESH-INTERVAL:P1W")
        `shouldBe` Right
          ( RefreshInterval
              ( DurationWeek
                  DurWeek
                    { durWeekSign = SignPositive,
                      durWeekWeek = 1
                    }
              ),
            Notes
              { notesFixableErrors = [PropertyFixableErrorMissingValueDataType "REFRESH-INTERVAL" ValueDataTypeDuration],
                notesWarnings = []
              }
          )
    propertyRefusesSpec @RefreshInterval "REFRESH-INTERVAL;VALUE=TEXT:foo" (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeText ValueDataTypeDuration))

    it "is invalid for a duration that is not positive" $
      shouldBeInvalid
        ( RefreshInterval
            ( DurationTime
                DurTime
                  { durTimeSign = SignPositive,
                    durTimeHour = 0,
                    durTimeMinute = 0,
                    durTimeSecond = 0
                  }
            )
        )

    -- [RFC 7986 section 5.7](https://datatracker.ietf.org/doc/html/rfc7986#section-5.7)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    -- REFRESH-INTERVAL;VALUE=DURATION:P1W
    -- @
    propertyExampleSpec
      "REFRESH-INTERVAL;VALUE=DURATION:P1W"
      ( RefreshInterval
          ( DurationWeek
              DurWeek
                { durWeekSign = SignPositive,
                  durWeekWeek = 1
                }
          )
      )

  describe "Source" $ do
    genValidSpec @Source
    propertySpec @Source

    -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
    --
    -- @
    -- New properties defined in this specification use the term "no
    -- default" in the "Value Type" definition to indicate that the "VALUE"
    -- parameter has to be included.
    -- @
    it "refuses one without a VALUE parameter when parsing strictly" $
      runConformStrict (propertyContentLineP "SOURCE:https://example.com/holidays.ics")
        `shouldBe` (Left (Right (Notes [PropertyFixableErrorMissingValueDataType "SOURCE" ValueDataTypeURI] [])) :: Either (Either PropertyParseError (Notes PropertyFixableError Void)) Source)
    it "assumes the only value type without a VALUE parameter when parsing leniently" $
      runConformLenient (propertyContentLineP "SOURCE:https://example.com/holidays.ics")
        `shouldBe` Right
          ( Source "https://example.com/holidays.ics",
            Notes
              { notesFixableErrors = [PropertyFixableErrorMissingValueDataType "SOURCE" ValueDataTypeURI],
                notesWarnings = []
              }
          )
    propertyRefusesSpec @Source "SOURCE;VALUE=TEXT:foo" (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeText ValueDataTypeURI))

    -- [RFC 7986 section 5.8](https://datatracker.ietf.org/doc/html/rfc7986#section-5.8)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    -- SOURCE;VALUE=URI:https://example.com/holidays.ics
    -- @
    propertyExampleSpec
      "SOURCE;VALUE=URI:https://example.com/holidays.ics"
      (Source "https://example.com/holidays.ics")

  describe "Conference" $ do
    genValidSpec @Conference
    propertySpec @Conference
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- featureparam = "FEATURE" "=" featuretext *("," featuretext)
    -- @
    propertyFixesSpec
      "CONFERENCE;VALUE=URI;FEATURE=VIDEO;FEATURE=AUDIO,CHAT:https://example.com/chat"
      ( (makeConference "https://example.com/chat")
          { conferenceFeatures = [FeatureVideo, FeatureAudio, FeatureChat]
          }
      )
      (PropertyFixableErrorListParameterRepeated "FEATURE" [["VIDEO"], ["AUDIO", "CHAT"]] :| [])
    propertyFixesSpec
      "CONFERENCE;VALUE=URI;FEATURE=;FEATURE=VIDEO:https://example.com/chat"
      ( (makeConference "https://example.com/chat")
          { conferenceFeatures = [FeatureVideo]
          }
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "FEATURE" [""] (ParameterParseErrorInvalidValue ""))) :| [])
    propertyFixesSpec
      "CONFERENCE;VALUE=URI;FEATURE=VIDEO;FEATURE=\"A B\":https://example.com/chat"
      ( (makeConference "https://example.com/chat")
          { conferenceFeatures = [FeatureVideo]
          }
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorUnparsableOccurrenceOmitted "FEATURE" [ParamValueQuoted "A B"] (ParameterParseErrorInvalidValue "A B"))) :| [])

    -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
    --
    -- @
    -- New properties defined in this specification use the term "no
    -- default" in the "Value Type" definition to indicate that the "VALUE"
    -- parameter has to be included.
    -- @
    it "refuses one without a VALUE parameter when parsing strictly" $
      runConformStrict (propertyContentLineP "CONFERENCE:https://example.com/chat")
        `shouldBe` (Left (Right (Notes [PropertyFixableErrorMissingValueDataType "CONFERENCE" ValueDataTypeURI] [])) :: Either (Either PropertyParseError (Notes PropertyFixableError Void)) Conference)
    it "assumes the only value type without a VALUE parameter when parsing leniently" $
      runConformLenient (propertyContentLineP "CONFERENCE:https://example.com/chat")
        `shouldBe` Right
          ( makeConference "https://example.com/chat",
            Notes
              { notesFixableErrors = [PropertyFixableErrorMissingValueDataType "CONFERENCE" ValueDataTypeURI],
                notesWarnings = []
              }
          )
    propertyRefusesSpec @Conference "CONFERENCE;VALUE=TEXT:foo" (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeText ValueDataTypeURI))

    -- [RFC 7986 section 5.11](https://datatracker.ietf.org/doc/html/rfc7986#section-5.11)
    --
    -- @
    -- For example, the URIs or access
    -- codes for the moderator and attendee of a teleconference system
    -- could be different, and the "LABEL" property parameter could be
    -- used to "tag" each "CONFERENCE" property to indicate which is
    -- which.
    -- @
    --
    -- [RFC 7986 section 5.11](https://datatracker.ietf.org/doc/html/rfc7986#section-5.11)
    --
    -- @
    -- Example:  The following are examples of this property:
    --
    -- CONFERENCE;VALUE=URI;FEATURE=PHONE,MODERATOR;
    --  LABEL=Moderator dial-in:tel:+1-412-555-0123,,,654321
    -- CONFERENCE;VALUE=URI;FEATURE=PHONE;
    --  LABEL=Attendee dial-in:tel:+1-412-555-0123,,,555123
    -- CONFERENCE;VALUE=URI;FEATURE=PHONE;
    --  LABEL=Attendee dial-in:tel:+1-888-555-0456,,,555123
    -- CONFERENCE;VALUE=URI;FEATURE=CHAT;
    --  LABEL=Chat room:xmpp:chat-123@conference.example.com
    -- CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO;
    --  LABEL=Attendee dial-in:https://chat.example.com/audio?id=123456
    -- @
    propertyExampleSpec
      "CONFERENCE;VALUE=URI;FEATURE=PHONE,MODERATOR;LABEL=Moderator dial-in:tel:+1-412-555-0123,,,654321"
      ( (makeConference "tel:+1-412-555-0123,,,654321")
          { conferenceFeatures = [FeaturePhone, FeatureModerator],
            conferenceLabel = Just "Moderator dial-in"
          }
      )
    propertyExampleSpec
      "CONFERENCE;VALUE=URI;FEATURE=PHONE;LABEL=Attendee dial-in:tel:+1-412-555-0123,,,555123"
      ( (makeConference "tel:+1-412-555-0123,,,555123")
          { conferenceFeatures = [FeaturePhone],
            conferenceLabel = Just "Attendee dial-in"
          }
      )
    propertyExampleSpec
      "CONFERENCE;VALUE=URI;FEATURE=PHONE;LABEL=Attendee dial-in:tel:+1-888-555-0456,,,555123"
      ( (makeConference "tel:+1-888-555-0456,,,555123")
          { conferenceFeatures = [FeaturePhone],
            conferenceLabel = Just "Attendee dial-in"
          }
      )
    propertyExampleSpec
      "CONFERENCE;VALUE=URI;FEATURE=CHAT;LABEL=Chat room:xmpp:chat-123@conference.example.com"
      ( (makeConference "xmpp:chat-123@conference.example.com")
          { conferenceFeatures = [FeatureChat],
            conferenceLabel = Just "Chat room"
          }
      )
    propertyExampleSpec
      "CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO;LABEL=Attendee dial-in:https://chat.example.com/audio?id=123456"
      ( (makeConference "https://chat.example.com/audio?id=123456")
          { conferenceFeatures = [FeatureAudio, FeatureVideo],
            conferenceLabel = Just "Attendee dial-in"
          }
      )

    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- Example:
    --
    -- CONFERENCE;VALUE=URI;FEATURE=AUDIO:rtsp://audio.example.com/
    --  event
    -- CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://video-chat.exam
    --  ple.com/;group-id=1234
    -- @
    propertyExampleSpec
      "CONFERENCE;VALUE=URI;FEATURE=AUDIO:rtsp://audio.example.com/event"
      ( (makeConference "rtsp://audio.example.com/event")
          { conferenceFeatures = [FeatureAudio]
          }
      )
    propertyExampleSpec
      "CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://video-chat.example.com/;group-id=1234"
      ( (makeConference "https://video-chat.example.com/;group-id=1234")
          { conferenceFeatures = [FeatureAudio, FeatureVideo]
          }
      )

    -- [RFC 7986 section 6.4](https://datatracker.ietf.org/doc/html/rfc7986#section-6.4)
    --
    -- @
    -- Example:
    --
    -- CONFERENCE;VALUE=URI;FEATURE=VIDEO;
    --  LABEL="Web video chat, access code=76543";
    --  :https://video-chat.example.com/;group-id=1234
    -- @
    --
    -- Needs an erratum: The example has a SEMICOLON in front of the COLON, but in
    -- the grammar of a content line a parameter follows every SEMICOLON.
    -- We follow the grammar, and refuse the example as it is printed.
    -- Issue: https://github.com/NorfairKing/ical/issues/243
    -- Erratum: not submitted yet
    it "refuses this example as it is printed" $
      case parseContentLineFromUnfoldedLine (UnfoldedLine "CONFERENCE;VALUE=URI;FEATURE=VIDEO;LABEL=\"Web video chat, access code=76543\";:https://video-chat.example.com/;group-id=1234") of
        Left _ -> pure ()
        Right contentLine -> expectationFailure $ show contentLine
    propertyExampleSpec
      "CONFERENCE;VALUE=URI;FEATURE=VIDEO;LABEL=\"Web video chat, access code=76543\":https://video-chat.example.com/;group-id=1234"
      ( (makeConference "https://video-chat.example.com/;group-id=1234")
          { conferenceFeatures = [FeatureVideo],
            conferenceLabel = Just (Label (ParamValueQuoted "Web video chat, access code=76543"))
          }
      )

  describe "Color" $ do
    genValidSpec @Color
    propertySpec @Color
    -- [check:tag PropertyParseErrorUnknownColor] Make sure that this still reaches the error.
    propertyRefusesSpec @Color "COLOR:octarine" (PropertyParseErrorUnknownColor "octarine")

    it "accepts the same color names as before" $
      pureGoldenTextFile "test_resources/css-color-names.txt" (T.unlines (S.toList cssColorNames))

    it "is invalid for a name that is not a CSS3 color name" $
      shouldBeInvalid (Color "#ff0000")

    it "is invalid for a name that is not in lower case" $
      shouldBeInvalid (Color "Turquoise")

    -- [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
    --
    -- @
    -- Example:  The following is an example of this property:
    --
    -- COLOR:turquoise
    -- @
    propertyExampleSpec "COLOR:turquoise" (Color "turquoise")

    -- [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
    --
    -- @
    --    The
    --    value is a case-insensitive color name taken from the CSS3 set of
    --    names, defined in Section 4.3 of [W3C.REC-css3-color-20110607].
    -- @
    propertyParseExampleSpec "COLOR:TurQuoise" (Color "turquoise")

    it "refuses a color that is not a CSS3 color name" $
      runConformStrict (propertyContentLineP "COLOR:#FF0000")
        `shouldBe` (Left (Left (PropertyParseErrorUnknownColor "#FF0000")) :: Either (Either PropertyParseError (Notes PropertyFixableError Void)) Color)

  describe "Concept" $ do
    genValidSpec @Concept
    propertySpec @Concept

    -- [section 8.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Example:  The following is an example of this property.  It points to
    --    a server acting as the source for the calendar object.
    --
    --      CONCEPT:https://example.com/event-types/arts/music
    -- @
    propertyParseExampleSpec
      "CONCEPT:https://example.com/event-types/arts/music"
      (Concept "https://example.com/event-types/arts/music")
    propertyExampleSpec
      "CONCEPT;VALUE=URI:https://example.com/event-types/arts/music"
      (Concept "https://example.com/event-types/arts/music")
    -- [section 8.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Possible category resources are the various proprietary systems,
    -- for example, the Library of Congress, or an open source of
    -- categorization data.
    -- @
    propertyExampleSpec
      "CONCEPT;VALUE=URI:http://id.loc.gov/authorities/subjects/sh85088762"
      (Concept "http://id.loc.gov/authorities/subjects/sh85088762")
    propertyRefusesSpec @Concept "CONCEPT;VALUE=TEXT:foo" (PropertyParseErrorPropertyType (PropertyTypeParseErrorUnexpectedValueType ValueDataTypeText ValueDataTypeURI))

  describe "Link" $ do
    genValidSpec @Link
    propertySpec @Link
    -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- 1*(";" linkrelparam)
    -- @
    propertyFixesSpec
      "LINK;LINKREL=about,related;VALUE=UID:a"
      ( (makeLink (LinkRelationToken "about") (LinkTargetUID (UID "a")))
          { linkRelations = LinkRelationToken "about" :| [LinkRelationToken "related"]
          }
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorListInsteadOfOccurrences "LINKREL" ["about", "related"])) :| [])

    -- [section 8.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Example:  The following is an example of this property, which
    --    provides a reference to an entity from which this one was derived.
    --    The link relation is a vendor-defined value.
    --
    --      LINK;LINKREL="https://example.com/linkrel/derivedFrom";
    --       VALUE=URI:
    --       https://example.com/tasks/01234567-abcd1234.ics
    -- @
    propertyExampleSpec
      "LINK;LINKREL=\"https://example.com/linkrel/derivedFrom\";VALUE=URI:https://example.com/tasks/01234567-abcd1234.ics"
      ( makeLink
          (LinkRelationURI "https://example.com/linkrel/derivedFrom")
          (LinkTargetURI "https://example.com/tasks/01234567-abcd1234.ics")
      )
    -- [section 8.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- For
    -- example, it may reference the originating web server.
    -- @
    --
    -- [section 8.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Example:  The following is an example of this property, which
    --    provides a reference to the source for the calendar object.
    --
    --      LINK;LINKREL=SOURCE;LABEL=Venue;VALUE=URI:
    --       https://example.com/events
    -- @
    --
    -- [Erratum 8157](https://www.rfc-editor.org/errata/eid8157)
    --
    -- @
    -- It should say:
    --
    -- LINK;LINKREL=ABOUT;LABEL=Venue;VALUE=URI:
    --  https://example.com/events
    -- @
    propertyExampleSpec
      "LINK;LINKREL=SOURCE;LABEL=Venue;VALUE=URI:https://example.com/events"
      ( (makeLink (LinkRelationToken "SOURCE") (LinkTargetURI "https://example.com/events"))
          { linkLabel = Just "Venue"
          }
      )
    propertyExampleSpec
      "LINK;LINKREL=ABOUT;LABEL=Venue;VALUE=URI:https://example.com/events"
      ( (makeLink (LinkRelationToken "ABOUT") (LinkTargetURI "https://example.com/events"))
          { linkLabel = Just "Venue"
          }
      )

    -- [section 8.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Example:  The following is an example of this property, which
    --    provides a reference to a fragment of an XML document.  The link
    --    relation is a vendor-defined value.
    --
    --      LINK;LINKREL="https://example.com/linkrel/costStructure";
    --       VALUE=XML-REFERENCE:
    --       https://example.com/xmlDocs/bidFramework.xml
    --       #xpointer(descendant::CostStruc/range-to(
    --       following::CostStrucEND[1]))
    -- @
    propertyFixesSpec
      "LINK;LINKREL=\"https://example.com/linkrel/costStructure\";VALUE=XML-REFERENCE:https://example.com/xmlDocs/bidFramework.xml#xpointer(descendant::CostStruc/range-to(following::CostStrucEND[1]))"
      ( makeLink
          (LinkRelationURI "https://example.com/linkrel/costStructure")
          (LinkTargetXMLReference (XMLReference "https://example.com/xmlDocs/bidFramework.xml#xpointer(descendant::CostStruc/range-to(following::CostStrucEND%5B1%5D))"))
      )
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorXMLReferenceUnencodedBrackets "https://example.com/xmlDocs/bidFramework.xml#xpointer(descendant::CostStruc/range-to(following::CostStrucEND[1]))") :| [])

    propertyExampleSpec
      "LINK;LINKREL=about;FMTTYPE=text/calendar;LANGUAGE=en;VALUE=UID:a"
      ( (makeLink (LinkRelationToken "about") (LinkTargetUID (UID "a")))
          { linkFormatType =
              Just
                FormatType
                  { formatTypeName = RegName "text",
                    formatTypeSubtypeName = RegName "calendar"
                  },
            linkLanguage = Just "en"
          }
      )
    propertyExampleSpec
      "LINK;LINKREL=about;VALUE=XML-REFERENCE:https://example.com/a.xml#xpointer(b)"
      (makeLink (LinkRelationToken "about") (LinkTargetXMLReference (XMLReference "https://example.com/a.xml#xpointer(b)")))

    -- [Erratum 8156](https://www.rfc-editor.org/errata/eid8156)
    --
    -- @
    -- 1*(";" linkrelparam)
    -- @
    propertyExampleSpec
      "LINK;LINKREL=about;LINKREL=\"https://example.com/a,b\";VALUE=UID:a"
      ( (makeLink (LinkRelationToken "about") (LinkTargetUID (UID "a")))
          { linkRelations = LinkRelationToken "about" :| [LinkRelationURI "https://example.com/a,b"]
          }
      )

    -- [section 8.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- Property Parameters:  The VALUE parameter is required.
    -- @
    propertyRefusesSpec @Link
      "LINK;LINKREL=about:https://example.com/events"
      (PropertyParseErrorValueMismatch "LINK" Nothing Nothing [ValueDataTypeURI, ValueDataTypeUID, ValueDataTypeXMLReference])
    propertyRefusesSpec @Link
      "LINK;LINKREL=about;VALUE=TEXT:a"
      (PropertyParseErrorValueMismatch "LINK" (Just ValueDataTypeText) Nothing [ValueDataTypeURI, ValueDataTypeUID, ValueDataTypeXMLReference])

    -- [section 6.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
    --
    -- @
    -- Description:  This parameter MUST be specified on all LINK properties
    --    and define the type of reference.
    -- @
    -- [check:tag PropertyParseErrorMissingParameter] Make sure that this still reaches the error.
    propertyRefusesSpec @Link
      "LINK;VALUE=URI:https://example.com/events"
      (PropertyParseErrorMissingParameter "LINK" "LINKREL")

  describe "LinkTarget" $
    genValidSpec @LinkTarget

  describe "ReferenceIdentifier" $ do
    genValidSpec @ReferenceIdentifier
    propertySpec @ReferenceIdentifier
    it "is not valid with a control character" $
      shouldBeInvalid (ReferenceIdentifier "a\bb")

    -- [section 8.3 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
    --
    -- @
    -- Example:  The following is an example of this property.
    --
    --      REFID:itinerary-2014-11-17
    -- @
    propertyExampleSpec "REFID:itinerary-2014-11-17" (ReferenceIdentifier "itinerary-2014-11-17")

  describe "OtherProperty" $ do
    genValidSpec @OtherPropertyValue
    genValidSpec @OtherProperty
    it "roundtrips through a content line value" $
      forAllValid $ \otherProperty ->
        case runConformStrict (otherPropertyP (otherPropertyB otherProperty)) of
          Left err -> expectationFailure $ show err
          Right parsed -> parsed `shouldBe` otherProperty
    let otherPropertyExampleSpec contentLineValue valueType value =
          describe (unwords ["the value type", show (parameterB valueType)]) $ do
            it "parses an example strictly" $
              runConformStrict (otherPropertyP contentLineValue)
                `shouldBe` Right
                  OtherProperty
                    { otherPropertyValue = value,
                      otherPropertyParameters = M.empty
                    }
            it "is the value type of an example" $
              otherPropertyValueType value `shouldBe` valueType
    let typedContentLineValue valueType raw =
          ContentLineValue
            { contentLineValueParams = M.singleton "VALUE" ((ParamValueUnquoted valueType :| []) :| []),
              contentLineValueRaw = raw
            }
    otherPropertyExampleSpec
      ContentLineValue
        { contentLineValueParams = M.fromList [("VALUE", (ParamValueUnquoted "BINARY" :| []) :| []), ("ENCODING", (ParamValueUnquoted "BASE64" :| []) :| [])],
          contentLineValueRaw = "YQ=="
        }
      ValueDataTypeBinary
      (OtherPropertyValueBinary (Binary "a"))
    otherPropertyExampleSpec
      (typedContentLineValue "BOOLEAN" "TRUE")
      ValueDataTypeBoolean
      (OtherPropertyValueBoolean True)
    otherPropertyExampleSpec
      (typedContentLineValue "CAL-ADDRESS" "mailto:a@example.com")
      ValueDataTypeCalendarAddress
      (OtherPropertyValueCalendarAddress "mailto:a@example.com")
    otherPropertyExampleSpec
      (typedContentLineValue "DATE" "20000101")
      ValueDataTypeDate
      (OtherPropertyValueDate (pure (Date (fromGregorian 2000 1 1))))
    otherPropertyExampleSpec
      (typedContentLineValue "DATE-TIME" "20000101T000000")
      ValueDataTypeDateTime
      (OtherPropertyValueDateTime (pure (DateTimeFloating (WholeLocalTime (fromGregorian 2000 1 1) wholeMidnight))))
    otherPropertyExampleSpec
      (typedContentLineValue "DURATION" "P7W")
      ValueDataTypeDuration
      (OtherPropertyValueDuration (pure (DurationWeek (DurWeek SignPositive 7))))
    otherPropertyExampleSpec
      (typedContentLineValue "FLOAT" "1.5")
      ValueDataTypeFloat
      (OtherPropertyValueFloat (pure (FloatingPoint 1.5)))
    otherPropertyExampleSpec
      (typedContentLineValue "INTEGER" "5")
      ValueDataTypeInteger
      (OtherPropertyValueInteger (pure 5))
    otherPropertyExampleSpec
      (typedContentLineValue "PERIOD" "20000101T000000Z/P7W")
      ValueDataTypePeriod
      (OtherPropertyValuePeriod (pure (PeriodUTC (UTCPeriodStartDuration (WholeUTCTime (fromGregorian 2000 1 1) 0) (DurationWeek (DurWeek SignPositive 7))))))
    otherPropertyExampleSpec
      (typedContentLineValue "RECUR" "FREQ=DAILY")
      ValueDataTypeRecur
      (OtherPropertyValueRecur (makeRecurrenceRule FrequencyDaily))
    otherPropertyExampleSpec
      ContentLineValue
        { contentLineValueParams = M.empty,
          contentLineValueRaw = "a"
        }
      ValueDataTypeText
      (OtherPropertyValueText "a")
    otherPropertyExampleSpec
      (typedContentLineValue "TIME" "000000")
      ValueDataTypeTime
      (OtherPropertyValueTime (pure (TimeFloating wholeMidnight)))
    otherPropertyExampleSpec
      (typedContentLineValue "URI" "https://example.com")
      ValueDataTypeURI
      (OtherPropertyValueURI "https://example.com")
    otherPropertyExampleSpec
      (typedContentLineValue "UTC-OFFSET" "+0100")
      ValueDataTypeUTCOffset
      (OtherPropertyValueUTCOffset (UTCOffset 3600))
    otherPropertyExampleSpec
      (typedContentLineValue "UID" "a")
      ValueDataTypeUID
      (OtherPropertyValueUID (UID "a"))
    otherPropertyExampleSpec
      (typedContentLineValue "XML-REFERENCE" "https://example.com/a.xml#b")
      ValueDataTypeXMLReference
      (OtherPropertyValueXMLReference (XMLReference "https://example.com/a.xml#b"))
    otherPropertyExampleSpec
      (typedContentLineValue "X-A" "a")
      (ValueDataTypeOther "X-A")
      (OtherPropertyValueOther "X-A" "a")
    describe "a list of values" $ do
      let midnightOn day = WholeLocalTime (fromGregorian 2000 1 day) wholeMidnight
      it "keeps the order and the duplicates" $
        runConformStrict (otherPropertyP (typedContentLineValue "INTEGER" "2,1,1"))
          `shouldBe` Right
            OtherProperty
              { otherPropertyValue = OtherPropertyValueInteger (2 :| [1, 1]),
                otherPropertyParameters = M.empty
              }
      it "can have whitespace around a value when parsing leniently" $
        runConformLenient (otherPropertyP (typedContentLineValue "INTEGER" "1, 2"))
          `shouldBe` Right
            ( OtherProperty
                { otherPropertyValue = OtherPropertyValueInteger (1 :| [2]),
                  otherPropertyParameters = M.empty
                },
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorIntegerNotInGrammar " 2"],
                  notesWarnings = []
                }
            )
      -- [check:tag PropertyTypeFixableErrorUnparseableValueOmitted] Make sure that this still reaches the error.
      it "omits each value that does not parse, with its own fixable error, when parsing leniently" $ do
        let value = typedContentLineValue "INTEGER" "a,1,,2"
        let omitted =
              [ PropertyTypeFixableErrorUnparseableValueOmitted "a" (PropertyTypeParseErrorUnparseableInteger "a"),
                PropertyTypeFixableErrorUnparseableValueOmitted "" (PropertyTypeParseErrorUnparseableInteger "")
              ]
        runConformLenient (otherPropertyP value)
          `shouldBe` Right
            ( OtherProperty
                { otherPropertyValue = OtherPropertyValueInteger (1 :| [2]),
                  otherPropertyParameters = M.empty
                },
              Notes
                { notesFixableErrors = omitted,
                  notesWarnings = []
                }
            )
        runConformStrict (otherPropertyP value)
          `shouldBe` Left
            ( Right
                Notes
                  { notesFixableErrors = take 1 omitted,
                    notesWarnings = []
                  }
            )
      it "is refused with the reason of the first value if no value parses" $
        runConformLenient (otherPropertyP (typedContentLineValue "INTEGER" "a,b"))
          `shouldBe` Left (PropertyTypeParseErrorUnparseableInteger "a")
      it "is refused without any times" $
        runConformLenient (otherPropertyP (typedContentLineValue "TIME" ""))
          `shouldBe` Left PropertyTypeParseErrorEmptyList
      it "can mix floating and UTC date-times" $
        runConformStrict (otherPropertyP (typedContentLineValue "DATE-TIME" "20000101T000000,20000102T000000Z"))
          `shouldBe` Right
            OtherProperty
              { otherPropertyValue = OtherPropertyValueDateTime (DateTimeFloating (midnightOn 1) :| [DateTimeUTC (WholeUTCTime (fromGregorian 2000 1 2) 0)]),
                otherPropertyParameters = M.empty
              }
      it "is valid with date-times in one time zone" $
        shouldBeValid $
          OtherPropertyValueDateTime (DateTimeZoned "A" (midnightOn 1) :| [DateTimeZoned "A" (midnightOn 2)])
      it "is not valid with date-times in different time zones" $
        shouldBeInvalid $
          OtherPropertyValueDateTime (DateTimeZoned "A" (midnightOn 1) :| [DateTimeZoned "B" (midnightOn 1)])
      it "is not valid with a date-time in a time zone and a UTC date-time" $
        shouldBeInvalid $
          OtherPropertyValueDateTime (DateTimeZoned "A" (midnightOn 1) :| [DateTimeUTC (WholeUTCTime (fromGregorian 2000 1 1) 0)])
      it "is not valid with a floating time and a time in a time zone" $
        shouldBeInvalid $
          OtherPropertyValueTime (TimeFloating wholeMidnight :| [TimeZoned "A" wholeMidnight])
      it "is not valid with a floating period and a period in a time zone" $ do
        let period = LocalPeriodStartDuration (midnightOn 1) (DurationWeek (DurWeek SignPositive 1))
        shouldBeInvalid $
          OtherPropertyValuePeriod (PeriodFloating period :| [PeriodZoned "A" period])
      -- [Appendix A.3](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.3)
      --
      -- @
      -- 4.  The value type RECUR no longer allows multiple values to be
      --     specified by a COMMA-separated list of values.
      -- @
      it "is refused for a value type that RFC 5545 describes no list for" $
        forM_ ([typedContentLineValue "BOOLEAN" "TRUE,FALSE", typedContentLineValue "UTC-OFFSET" "+0100,+0200", typedContentLineValue "RECUR" "FREQ=DAILY,FREQ=WEEKLY"] :: [ContentLineValue]) $ \contentLineValue ->
          case runConformStrict (otherPropertyP contentLineValue) of
            Left _ -> pure ()
            Right otherProperty -> expectationFailure $ show otherProperty
      it "is one value for a URI, which can have a comma" $
        runConformStrict (otherPropertyP (typedContentLineValue "URI" "geo:48.2,16.3"))
          `shouldBe` Right
            OtherProperty
              { otherPropertyValue = OtherPropertyValueURI "geo:48.2,16.3",
                otherPropertyParameters = M.empty
              }
    it "knows the same parameters as before" $
      pureGoldenStringFile "test_resources/known-parameters.txt" $
        unlines $
          map (show @ParamName) $
            M.keys knownParameterParsers
    it "generates values of value types that ical does not know" $
      checkCoverage $
        forAllValid $ \value ->
          cover 1 (isValueDataTypeOther (otherPropertyValueType value)) "unknown value type" True
    it "generates parameters that ical knows" $
      checkCoverage $
        forAllValid $ \otherProperty ->
          cover 1 (any (`M.member` otherPropertyParameters otherProperty) (["TZID", "ENCODING", "LANGUAGE"] :: [ParamName])) "known parameter" True
    -- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
    --
    -- @
    -- rsvpparam = "RSVP" "=" ("TRUE" / "FALSE")
    -- ; Default is FALSE
    -- @
    it "is not valid with a parameter that RFC 5545 defines, with a value outside of its grammar" $
      shouldBeInvalid
        OtherProperty
          { otherPropertyValue = OtherPropertyValueText "x",
            otherPropertyParameters = M.singleton "RSVP" ((ParamValueUnquoted "a" :| []) :| [])
          }
    -- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
    --
    -- @
    -- x-prop = x-name *(";" icalparameter) ":" value CRLF
    -- @
    it "is valid with a parameter that RFC 5545 defines more than once" $
      shouldBeValid
        OtherProperty
          { otherPropertyValue = OtherPropertyValueText "x",
            otherPropertyParameters = M.singleton "RSVP" ((ParamValueUnquoted "TRUE" :| []) :| [ParamValueUnquoted "FALSE" :| []])
          }
    it "is not valid when only one of the occurrences of a parameter is outside of its grammar" $
      shouldBeInvalid
        OtherProperty
          { otherPropertyValue = OtherPropertyValueText "x",
            otherPropertyParameters = M.singleton "RSVP" ((ParamValueUnquoted "TRUE" :| []) :| [ParamValueUnquoted "a" :| []])
          }
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- emailparam = "EMAIL" "=" param-value
    -- @
    it "reads a list of EMAILs as separate occurrences" $ do
      let value =
            ContentLineValue
              { contentLineValueParams = M.singleton "EMAIL" [["a", "b"], ["c"]],
                contentLineValueRaw = "x"
              }
      runConformLenient (otherPropertyP value)
        `shouldBe` Right
          ( OtherProperty
              { otherPropertyValue = OtherPropertyValueText "x",
                otherPropertyParameters = M.singleton "EMAIL" [["a"], ["b"], ["c"]]
              },
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorParameter (ParameterParseFixableErrorListInsteadOfOccurrences "EMAIL" ["a", "b"])],
                notesWarnings = []
              }
          )
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- Purpose:  To specify the identifier for the time zone definition for
    --    a time component in the property value.
    -- @
    describe "a date-time with more than one TZID" $ do
      let withTimeZones :: NonEmpty (NonEmpty ParamValue) -> ContentLineValue
          withTimeZones timeZones =
            ContentLineValue
              { contentLineValueParams = M.fromList [("VALUE", [["DATE-TIME"]]), ("TZID", timeZones)],
                contentLineValueRaw = "20000101T000000"
              }
      let inTimeZone :: ParamValue -> OtherProperty
          inTimeZone timeZone =
            OtherProperty
              { otherPropertyValue = OtherPropertyValueDateTime (pure (DateTimeZoned (TimeZoneIdentifierParam timeZone) (WholeLocalTime (fromGregorian 2000 1 1) wholeMidnight))),
                otherPropertyParameters = M.empty
              }
      it "parses strictly when they agree" $
        runConformStrict (otherPropertyP (withTimeZones [[ParamValueQuoted "A"], [ParamValueUnquoted "a"]]))
          `shouldBe` Right (inTimeZone (ParamValueUnquoted "a"))
      it "is read with the last one when they do not agree, as a fixable error" $ do
        let timeZones = [[ParamValueUnquoted "A"], [ParamValueUnquoted "B"]]
        runConformLenient (otherPropertyP (withTimeZones timeZones))
          `shouldBe` Right
            ( inTimeZone (ParamValueUnquoted "B"),
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorParameter (ParameterParseFixableErrorConflictingOccurrences "TZID" timeZones)],
                  notesWarnings = []
                }
            )
      it "does not depend on the order in whether they agree" $ do
        let upper = [ParamValueQuoted "A"]
        let either' = [ParamValueUnquoted "a"]
        let lower = [ParamValueQuoted "a"]
        let orders =
              [ [upper, either', lower],
                [upper, lower, either'],
                [either', upper, lower],
                [either', lower, upper],
                [lower, upper, either'],
                [lower, either', upper]
              ]
        forM_ (orders :: [NonEmpty (NonEmpty ParamValue)]) $ \timeZones ->
          fmap (notesFixableErrors . snd) (runConformLenient (otherPropertyP (withTimeZones timeZones)))
            `shouldBe` Right [PropertyTypeFixableErrorParameter (ParameterParseFixableErrorConflictingOccurrences "TZID" timeZones)]
      it "does not take an occurrence with fewer values to agree" $ do
        let timeZones = [[ParamValueUnquoted "A"], [ParamValueUnquoted "A", ParamValueUnquoted "B"]]
        runConformLenient (otherPropertyP (withTimeZones timeZones))
          `shouldBe` Right
            ( inTimeZone (ParamValueUnquoted "A"),
              Notes
                { notesFixableErrors =
                    [ PropertyTypeFixableErrorParameter (ParameterParseFixableErrorConflictingOccurrences "TZID" timeZones),
                      PropertyTypeFixableErrorParameter (ParameterParseFixableErrorMultipleParametersFound [ParamValueUnquoted "A", ParamValueUnquoted "B"])
                    ],
                  notesWarnings = []
                }
            )
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The "TZID" property parameter MUST NOT be applied to DATE
    -- properties and DATE-TIME or TIME properties whose time values are
    -- specified in UTC.
    -- @
    describe "a period with more than one TZID" $ do
      let withTimeZones :: NonEmpty (NonEmpty ParamValue) -> Text -> ContentLineValue
          withTimeZones timeZones raw =
            ContentLineValue
              { contentLineValueParams = M.fromList [("VALUE", [["PERIOD"]]), ("TZID", timeZones)],
                contentLineValueRaw = raw
              }
      let withoutOtherParameters :: Period -> OtherProperty
          withoutOtherParameters period =
            OtherProperty
              { otherPropertyValue = OtherPropertyValuePeriod (pure period),
                otherPropertyParameters = M.empty
              }
      let inLocalTime :: ParamValue -> OtherProperty
          inLocalTime timeZone =
            withoutOtherParameters $
              PeriodZoned (TimeZoneIdentifierParam timeZone) $
                LocalPeriodStartDuration (WholeLocalTime (fromGregorian 2000 1 1) wholeMidnight) (DurationWeek (DurWeek SignPositive 1))
      it "parses strictly in local time when they agree" $
        runConformStrict (otherPropertyP (withTimeZones [[ParamValueQuoted "A"], [ParamValueUnquoted "a"]] "20000101T000000/P1W"))
          `shouldBe` Right (inLocalTime (ParamValueUnquoted "a"))
      it "is read in local time with the last one when they do not agree, as a fixable error" $ do
        let timeZones = [[ParamValueUnquoted "A"], [ParamValueUnquoted "B"]]
        runConformLenient (otherPropertyP (withTimeZones timeZones "20000101T000000/P1W"))
          `shouldBe` Right
            ( inLocalTime (ParamValueUnquoted "B"),
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorParameter (ParameterParseFixableErrorConflictingOccurrences "TZID" timeZones)],
                  notesWarnings = []
                }
            )
      it "omits each of them in UTC, as a fixable error" $
        runConformLenient (otherPropertyP (withTimeZones [[ParamValueUnquoted "A"], [ParamValueUnquoted "B"]] "20000101T000000Z/P1W"))
          `shouldBe` Right
            ( withoutOtherParameters $ PeriodUTC $ UTCPeriodStartDuration (WholeUTCTime (fromGregorian 2000 1 1) 0) (DurationWeek (DurWeek SignPositive 1)),
              Notes
                { notesFixableErrors =
                    [ PropertyTypeFixableErrorParameterOmitted "TZID" [ParamValueUnquoted "A"],
                      PropertyTypeFixableErrorParameterOmitted "TZID" [ParamValueUnquoted "B"]
                    ],
                  notesWarnings = []
                }
            )
    it "is not valid with two values of a parameter that RFC 5545 gives one value" $
      shouldBeInvalid
        OtherProperty
          { otherPropertyValue = OtherPropertyValueText "x",
            otherPropertyParameters = M.singleton "RSVP" ((ParamValueUnquoted "TRUE" :| [ParamValueUnquoted "FALSE"]) :| [])
          }
    -- [section 3.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.4)
    --
    -- @
    -- delfromparam       = "DELEGATED-FROM" "=" DQUOTE cal-address
    --                       DQUOTE *("," DQUOTE cal-address DQUOTE)
    -- @
    it "is valid with two values of a parameter that RFC 5545 gives a list of values" $
      shouldBeValid
        OtherProperty
          { otherPropertyValue = OtherPropertyValueText "x",
            otherPropertyParameters = M.singleton "DELEGATED-FROM" ((ParamValueQuoted "mailto:a@example.com" :| [ParamValueQuoted "mailto:b@example.com"]) :| [])
          }
    it "refuses a parameter that RFC 5545 defines, with a value outside of its grammar, even when parsing leniently" $
      fmap
        fst
        ( runConformLenient $
            otherPropertyP
              ContentLineValue
                { contentLineValueParams = M.singleton "RSVP" ((ParamValueUnquoted "a" :| []) :| []),
                  contentLineValueRaw = "x"
                }
        )
        `shouldBe` Left (PropertyTypeParseErrorParameter (ParameterParseErrorUnknownRSVPExpectation (ParamValueUnquoted "a")))
    it "says which value it cannot parse when none of the occurrences of a parameter parses" $
      runConformStrict
        ( otherPropertyP
            ContentLineValue
              { contentLineValueParams = M.singleton "RSVP" [[ParamValueUnquoted "a"], [ParamValueUnquoted "b"]],
                contentLineValueRaw = "x"
              }
        )
        `shouldBe` Left (Left (PropertyTypeParseErrorParameter (ParameterParseErrorUnknownRSVPExpectation (ParamValueUnquoted "a"))))
    it "unquotes a quoted PARTSTAT when parsing leniently" $
      fmap
        fst
        ( runConformLenient $
            otherPropertyP
              ContentLineValue
                { contentLineValueParams = M.singleton "PARTSTAT" ((ParamValueQuoted "ACCEPTED" :| []) :| []),
                  contentLineValueRaw = "x"
                }
        )
        `shouldBe` Right
          OtherProperty
            { otherPropertyValue = OtherPropertyValueText "x",
              otherPropertyParameters = M.singleton "PARTSTAT" ((ParamValueUnquoted "ACCEPTED" :| []) :| [])
            }
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- value         = *VALUE-CHAR
    -- @
    it "is not valid with a line break in the value of a value type that ical does not know" $
      shouldBeInvalid (OtherPropertyValueOther (ParamValueUnquoted "X-A") "a\r\nb")
    it "is not valid with a control character in a text value" $
      shouldBeInvalid (OtherPropertyValueText "a\bb")
    it "is not valid with a TZID parameter on a floating date-time" $
      shouldBeInvalid
        OtherProperty
          { otherPropertyValue = OtherPropertyValueDateTime (pure (DateTimeFloating (WholeLocalTime (fromGregorian 2000 1 1) wholeMidnight))),
            otherPropertyParameters = M.singleton "TZID" ((ParamValueUnquoted "A" :| []) :| [])
          }
    it "is not valid with a TZID parameter on a UTC time" $
      shouldBeInvalid
        OtherProperty
          { otherPropertyValue = OtherPropertyValueTime (pure (TimeUTC (WholeTimeOfDay 1 2 3))),
            otherPropertyParameters = M.singleton "TZID" ((ParamValueUnquoted "A" :| []) :| [])
          }
    it "is not valid with a TZID parameter on a date" $
      shouldBeInvalid
        OtherProperty
          { otherPropertyValue = OtherPropertyValueDate (pure (Date (fromGregorian 2000 1 1))),
            otherPropertyParameters = M.singleton "TZID" ((ParamValueUnquoted "A" :| []) :| [])
          }
    it "refuses a TZID on a DATE or a UTC time when parsing strictly, and omits it when parsing leniently" $
      forAllValid $ \otherProperty ->
        forAllValid $ \timeZone -> do
          let value = otherPropertyB otherProperty
          let withTimeZone = insertParam (timeZone :: TimeZoneIdentifierParam) value
          let fixableError = PropertyTypeFixableErrorParameterOmitted "TZID" (parameterB timeZone :| [])
          when (hasDateOrUTCTime value) $
            context (show withTimeZone) $ do
              runConform (otherPropertyP withTimeZone) `shouldBe` Left (HaltedBecauseOfStrictness fixableError)
              runConformLenient (otherPropertyP withTimeZone)
                `shouldBe` Right
                  ( otherProperty,
                    Notes
                      { notesFixableErrors = [fixableError],
                        notesWarnings = []
                      }
                  )
    it "omits the TZID of a UTC time and repairs its second 60, when parsing leniently" $ do
      let otherProperty =
            OtherProperty
              { otherPropertyValue = OtherPropertyValueTime (pure (TimeUTC (WholeTimeOfDay 12 00 59))),
                otherPropertyParameters = M.empty
              }
      shouldBeValid otherProperty
      let value =
            ContentLineValue
              { contentLineValueParams = M.fromList [("VALUE", ("TIME" :| []) :| []), ("TZID", ("Europe/Brussels" :| []) :| [])],
                contentLineValueRaw = "120060Z"
              }
      runConformLenient (otherPropertyP value)
        `shouldBe` Right
          ( otherProperty,
            Notes
              { notesFixableErrors =
                  [ PropertyTypeFixableErrorNotLeapSecond "120060Z",
                    PropertyTypeFixableErrorParameterOmitted "TZID" ("Europe/Brussels" :| [])
                  ],
                notesWarnings = []
              }
          )
    describe "a UTC period with a TZID parameter" $ do
      let withTimeZoneIdentifier =
            ContentLineValue
              { contentLineValueParams = M.fromList [("VALUE", (ParamValueUnquoted "PERIOD" :| []) :| []), ("TZID", (ParamValueUnquoted "A" :| []) :| [])],
                contentLineValueRaw = "19970101T180000Z/PT1H"
              }
      let withoutTimeZoneIdentifier =
            ContentLineValue
              { contentLineValueParams = M.fromList [("VALUE", (ParamValueUnquoted "PERIOD" :| []) :| [])],
                contentLineValueRaw = "19970101T180000Z/PT1H"
              }
      it "is refused, when parsing strictly" $
        case runConformStrict (otherPropertyP withTimeZoneIdentifier) of
          Left _ -> pure ()
          Right otherProperty -> expectationFailure $ show otherProperty
      -- [check:tag PropertyTypeFixableErrorParameterOmitted] Make sure that this still reaches the error.
      it "omits the TZID, when parsing leniently" $ do
        expected <- shouldConformStrict (otherPropertyP withoutTimeZoneIdentifier)
        case runConformLenient (otherPropertyP withTimeZoneIdentifier) of
          Left err -> expectationFailure $ show err
          Right (actual, notes) -> do
            actual `shouldBe` expected
            notes
              `shouldBe` Notes
                { notesFixableErrors = [PropertyTypeFixableErrorParameterOmitted "TZID" (ParamValueUnquoted "A" :| [])],
                  notesWarnings = []
                }

  describe "a list with values that it cannot have, when parsing leniently" $ do
    it "keeps the other values of an EXDATE"
      $ forM_
        ( [ ("EXDATE;VALUE=DATE:20200101,a", "EXDATE;VALUE=DATE:20200101"),
            ("EXDATE;VALUE=DATE:20200101,", "EXDATE;VALUE=DATE:20200101"),
            ("EXDATE;VALUE=DATE:a,20200101,b,20200102", "EXDATE;VALUE=DATE:20200101,20200102"),
            ("EXDATE:20200101T000000Z,a", "EXDATE:20200101T000000Z"),
            ("EXDATE:20200101T000000Z,20200102", "EXDATE:20200101T000000Z"),
            ("EXDATE:20200101,a", "EXDATE;VALUE=DATE:20200101"),
            ("EXDATE: 20200101,20200102", "EXDATE;VALUE=DATE:20200101,20200102"),
            ("EXDATE:20200101,20200102,20200103T000000", "EXDATE:20200103T000000"),
            ("EXDATE;TZID=A:20200101T000000,20200102T000000Z", "EXDATE;TZID=A:20200101T000000"),
            ("EXDATE;TZID=A:20200102T000000Z,a", "EXDATE:20200102T000000Z")
          ] ::
            [(ContentLine, ContentLine)]
        )
      $ \(written, kept) ->
        (propertyContentLineB . fst <$> runConformLenient (propertyContentLineP written :: Conform PropertyParseError PropertyFixableError Void ExceptionDateTimes))
          `shouldBe` Right kept
    it "keeps the other values of an RDATE"
      $ forM_
        ( [ ("RDATE;VALUE=PERIOD:20200101T000000Z/PT1H,a", "RDATE;VALUE=PERIOD:20200101T000000Z/PT1H"),
            ("RDATE;TZID=A;VALUE=PERIOD:20200101T000000Z/PT1H,20200102T000000/PT1H", "RDATE;TZID=A;VALUE=PERIOD:20200102T000000/PT1H"),
            ("RDATE;TZID=A:20200101T000000,20200102T000000Z", "RDATE;TZID=A:20200101T000000"),
            ("RDATE:20200101T000000Z,000000Z", "RDATE:20200101T000000Z")
          ] ::
            [(ContentLine, ContentLine)]
        )
      $ \(written, kept) ->
        (propertyContentLineB . fst <$> runConformLenient (propertyContentLineP written :: Conform PropertyParseError PropertyFixableError Void RecurrenceDateTimes))
          `shouldBe` Right kept
    it "keeps the other values of a FREEBUSY"
      $ forM_
        ( [ ("FREEBUSY:20200101T000000Z/PT1H,a", "FREEBUSY;FBTYPE=BUSY:20200101T000000Z/PT1H"),
            ("FREEBUSY:20200101T000000/PT1H,20200102T000000Z/PT1H", "FREEBUSY;FBTYPE=BUSY:20200102T000000Z/PT1H")
          ] ::
            [(ContentLine, ContentLine)]
        )
      $ \(written, kept) ->
        (propertyContentLineB . fst <$> runConformLenient (propertyContentLineP written :: Conform PropertyParseError PropertyFixableError Void FreeBusyIntervals))
          `shouldBe` Right kept
    it "keeps the other values of an unknown property"
      $ forM_
        ( [ ("DATE", "20200101,,20200102", "20200101,20200102"),
            ("DATE-TIME", "20200101T000000Z,a", "20200101T000000Z"),
            ("DURATION", "PT1H,a", "PT1H"),
            ("FLOAT", "1.5,a", "1.5"),
            ("INTEGER", "1,a,2", "1,2"),
            ("PERIOD", "a,20200101T000000Z/PT1H", "20200101T000000Z/PT1H"),
            ("TIME", "000000Z,a", "000000Z")
          ] ::
            [(ParamValue, Text, Text)]
        )
      $ \(valueType, written, kept) -> do
        let typed raw =
              ContentLineValue
                { contentLineValueParams = M.singleton "VALUE" ((valueType :| []) :| []),
                  contentLineValueRaw = raw
                }
        (otherPropertyB . fst <$> runConformLenient (otherPropertyP (typed written))) `shouldBe` Right (typed kept)
    it "reads an escaped comma as a separator" $ do
      let typed raw =
            ContentLineValue
              { contentLineValueParams = M.singleton "VALUE" ((ParamValueUnquoted "DATE" :| []) :| []),
                contentLineValueRaw = raw
              }
      (otherPropertyB . fst <$> runConformLenient (otherPropertyP (typed "20200101\\,20200102"))) `shouldBe` Right (typed "20200101,20200102")
      (propertyContentLineB . fst <$> runConformLenient (propertyContentLineP "EXDATE;VALUE=DATE:20200101\\,20200102" :: Conform PropertyParseError PropertyFixableError Void ExceptionDateTimes))
        `shouldBe` Right "EXDATE;VALUE=DATE:20200101,20200102"
    -- Dates have no escapes, so only the last backslash belongs to the comma.
    propertyFixesSpec
      "EXDATE;VALUE=DATE:20200101\\\\,20200102"
      (ExceptionDateTimesDates (NES.singleton (Date (fromGregorian 2020 1 2))))
      ( PropertyFixableErrorPropertyType (PropertyTypeFixableErrorEscapedListSeparator "20200101\\\\,20200102")
          :| [PropertyFixableErrorPropertyType (PropertyTypeFixableErrorUnparseableValueOmitted "20200101\\" (PropertyTypeParseErrorTimeStr "%0Y%m%d" "20200101\\"))]
      )
    propertyFixesSpec
      "EXDATE:20200101\\,20200102\\,"
      (ExceptionDateTimesDates (NES.fromList [Date (fromGregorian 2020 1 1), Date (fromGregorian 2020 1 2)]))
      ( PropertyFixableErrorDateWithoutValueDataType "EXDATE" "20200101\\,20200102\\,"
          :| [ PropertyFixableErrorPropertyType (PropertyTypeFixableErrorEscapedListSeparator "20200101\\,20200102\\,"),
               PropertyFixableErrorPropertyType (PropertyTypeFixableErrorUnparseableValueOmitted "" (PropertyTypeParseErrorTimeStr "%0Y%m%d" ""))
             ]
      )

  describe "makes" $
    it "leaves out every optional parameter" $ do
      makeCategories (pure "a")
        `shouldBe` Categories
          { categories = pure "a",
            categoriesLanguage = Nothing
          }
      makeComment "a"
        `shouldBe` Comment
          { commentContents = "a",
            commentAlternateTextRepresentation = Nothing,
            commentLanguage = Nothing
          }
      makeDescription "a"
        `shouldBe` Description
          { descriptionContents = "a",
            descriptionAlternateTextRepresentation = Nothing,
            descriptionLanguage = Nothing
          }
      makeLocation "a"
        `shouldBe` Location
          { locationContents = "a",
            locationAlternateTextRepresentation = Nothing,
            locationLanguage = Nothing
          }
      makeResources (pure "a")
        `shouldBe` Resources
          { resources = pure "a",
            resourcesAlternateTextRepresentation = Nothing,
            resourcesLanguage = Nothing
          }
      makeSummary "a"
        `shouldBe` Summary
          { summaryContents = "a",
            summaryAlternateTextRepresentation = Nothing,
            summaryLanguage = Nothing
          }
      makeTimeZoneName "a"
        `shouldBe` TimeZoneName
          { timeZoneNameContents = "a",
            timeZoneNameLanguage = Nothing
          }
      makeContact "a"
        `shouldBe` Contact
          { contactInfo = "a",
            contactAlternateTextRepresentation = Nothing,
            contactLanguage = Nothing
          }
      makeRelatedTo (UID "a")
        `shouldBe` RelatedTo
          { relatedToRelative = RelativeUID (UID "a"),
            relatedToRelationshipType = RelationshipTypeParent,
            relatedToGap = Nothing
          }
      makeName "a"
        `shouldBe` Name
          { nameContents = "a",
            nameAlternateTextRepresentation = Nothing,
            nameLanguage = Nothing
          }

  describe "defaults" $
    it "are the defaults that the spec gives" $ do
      defaultClassification `shouldBe` ClassificationPublic
      defaultTransparency `shouldBe` TransparencyOpaque

  describe "examples of property parameters" $ do
    -- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
    --
    -- @
    -- For example:
    --
    -- DESCRIPTION;ALTREP="cid:part1.0001@example.org":The Fall'98 Wild
    --   Wizards Conference - - Las Vegas\, NV\, USA
    -- @
    propertyExampleSpec
      "DESCRIPTION;ALTREP=\"cid:part1.0001@example.org\":The Fall'98 Wild Wizards Conference - - Las Vegas\\, NV\\, USA"
      Description
        { descriptionContents = "The Fall'98 Wild Wizards Conference - - Las Vegas, NV, USA",
          descriptionAlternateTextRepresentation = Just (AlternateTextRepresentation "cid:part1.0001@example.org"),
          descriptionLanguage = Nothing
        }

    -- [section 3.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.1)
    --
    -- @
    -- Example:
    --
    --     DESCRIPTION;ALTREP="CID:part3.msg.970415T083000@example.com":
    --      Project XYZ Review Meeting will include the following agenda
    --       items: (a) Market Overview\, (b) Finances\, (c) Project Man
    --      agement
    -- @
    propertyExampleSpec
      "DESCRIPTION;ALTREP=\"CID:part3.msg.970415T083000@example.com\":Project XYZ Review Meeting will include the following agenda items: (a) Market Overview\\, (b) Finances\\, (c) Project Management"
      Description
        { descriptionContents = "Project XYZ Review Meeting will include the following agenda items: (a) Market Overview, (b) Finances, (c) Project Management",
          descriptionAlternateTextRepresentation = Just (AlternateTextRepresentation "CID:part3.msg.970415T083000@example.com"),
          descriptionLanguage = Nothing
        }

    -- [section 3.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.2)
    --
    -- @
    -- Example:
    --
    --     ORGANIZER;CN="John Smith":mailto:jsmith@example.com
    -- @
    propertyExampleSpec
      "ORGANIZER;CN=\"John Smith\":mailto:jsmith@example.com"
      (makeOrganizer "mailto:jsmith@example.com") {organizerCommonName = Just (CommonName (ParamValueQuoted "John Smith"))}

    -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;CUTYPE=GROUP:mailto:ietf-calsch@example.org
    -- @
    propertyExampleSpec
      "ATTENDEE;CUTYPE=GROUP:mailto:ietf-calsch@example.org"
      (makeEventAttendee ((makeAttendee "mailto:ietf-calsch@example.org") {attendeeCalendarUserType = CalendarUserTypeGroup}))

    -- [section 3.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.4)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;DELEGATED-FROM="mailto:jsmith@example.com":mailto:
    --      jdoe@example.com
    -- @
    propertyExampleSpec
      "ATTENDEE;DELEGATED-FROM=\"mailto:jsmith@example.com\":mailto:jdoe@example.com"
      (makeEventAttendee ((makeAttendee "mailto:jdoe@example.com") {attendeeDelegators = [Delegator "mailto:jsmith@example.com"]}))

    -- [section 3.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.5)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;DELEGATED-TO="mailto:jdoe@example.com","mailto:jqpublic
    --      @example.com":mailto:jsmith@example.com
    -- @
    propertyExampleSpec
      "ATTENDEE;DELEGATED-TO=\"mailto:jdoe@example.com\",\"mailto:jqpublic@example.com\":mailto:jsmith@example.com"
      ( makeEventAttendee
          ( (makeAttendee "mailto:jsmith@example.com")
              { attendeeDelegatees =
                  [ Delegatee "mailto:jdoe@example.com",
                    Delegatee "mailto:jqpublic@example.com"
                  ]
              }
          )
      )

    -- [section 3.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.6)
    --
    -- @
    -- Example:
    --
    --     ORGANIZER;DIR="ldap://example.com:6666/o=ABC%20Industries,
    --      c=US???(cn=Jim%20Dolittle)":mailto:jimdo@example.com
    -- @
    propertyExampleSpec
      "ORGANIZER;DIR=\"ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)\":mailto:jimdo@example.com"
      (makeOrganizer "mailto:jimdo@example.com")
        { organizerDirectoryEntryReference = Just (DirectoryEntryReference "ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)")
        }

    -- [section 3.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.7)
    --
    -- @
    -- Example:
    --
    --   ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:TG9yZW
    --    0gaXBzdW0gZG9sb3Igc2l0IGFtZXQsIGNvbnNlY3RldHVyIGFkaXBpc2ljaW
    --    5nIGVsaXQsIHNlZCBkbyBlaXVzbW9kIHRlbXBvciBpbmNpZGlkdW50IHV0IG
    --    xhYm9yZSBldCBkb2xvcmUgbWFnbmEgYWxpcXVhLiBVdCBlbmltIGFkIG1pbm
    --    ltIHZlbmlhbSwgcXVpcyBub3N0cnVkIGV4ZXJjaXRhdGlvbiB1bGxhbWNvIG
    --    xhYm9yaXMgbmlzaSB1dCBhbGlxdWlwIGV4IGVhIGNvbW1vZG8gY29uc2VxdW
    --    F0LiBEdWlzIGF1dGUgaXJ1cmUgZG9sb3IgaW4gcmVwcmVoZW5kZXJpdCBpbi
    --    B2b2x1cHRhdGUgdmVsaXQgZXNzZSBjaWxsdW0gZG9sb3JlIGV1IGZ1Z2lhdC
    --    BudWxsYSBwYXJpYXR1ci4gRXhjZXB0ZXVyIHNpbnQgb2NjYWVjYXQgY3VwaW
    --    RhdGF0IG5vbiBwcm9pZGVudCwgc3VudCBpbiBjdWxwYSBxdWkgb2ZmaWNpYS
    --    BkZXNlcnVudCBtb2xsaXQgYW5pbSBpZCBlc3QgbGFib3J1bS4=
    -- @
    --
    -- [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
    --
    -- @
    -- For example, an
    -- inline attachment of a document might be included in an iCalendar
    -- object.
    -- @
    propertyExampleSpec
      "ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:TG9yZW0gaXBzdW0gZG9sb3Igc2l0IGFtZXQsIGNvbnNlY3RldHVyIGFkaXBpc2ljaW5nIGVsaXQsIHNlZCBkbyBlaXVzbW9kIHRlbXBvciBpbmNpZGlkdW50IHV0IGxhYm9yZSBldCBkb2xvcmUgbWFnbmEgYWxpcXVhLiBVdCBlbmltIGFkIG1pbmltIHZlbmlhbSwgcXVpcyBub3N0cnVkIGV4ZXJjaXRhdGlvbiB1bGxhbWNvIGxhYm9yaXMgbmlzaSB1dCBhbGlxdWlwIGV4IGVhIGNvbW1vZG8gY29uc2VxdWF0LiBEdWlzIGF1dGUgaXJ1cmUgZG9sb3IgaW4gcmVwcmVoZW5kZXJpdCBpbiB2b2x1cHRhdGUgdmVsaXQgZXNzZSBjaWxsdW0gZG9sb3JlIGV1IGZ1Z2lhdCBudWxsYSBwYXJpYXR1ci4gRXhjZXB0ZXVyIHNpbnQgb2NjYWVjYXQgY3VwaWRhdGF0IG5vbiBwcm9pZGVudCwgc3VudCBpbiBjdWxwYSBxdWkgb2ZmaWNpYSBkZXNlcnVudCBtb2xsaXQgYW5pbSBpZCBlc3QgbGFib3J1bS4="
      ( AttachmentBinary
          (Just (FormatType (RegName "text") (RegName "plain")))
          (Binary "Lorem ipsum dolor sit amet, consectetur adipisicing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non proident, sunt in culpa qui officia deserunt mollit anim id est laborum.")
      )

    -- [section 3.2.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.8)
    --
    -- @
    -- For example, on the
    -- "ATTACH" property, an FTP type URI value does not, by itself,
    -- necessarily convey the type of content associated with the
    -- resource.
    -- @
    propertyExampleSpec
      "ATTACH:ftp://example.com/pub/docs/agenda.doc"
      (AttachmentURI Nothing "ftp://example.com/pub/docs/agenda.doc")

    -- [section 3.2.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.8)
    --
    -- @
    -- Example:
    --
    --     ATTACH;FMTTYPE=application/msword:ftp://example.com/pub/docs/
    --      agenda.doc
    -- @
    propertyExampleSpec
      "ATTACH;FMTTYPE=application/msword:ftp://example.com/pub/docs/agenda.doc"
      (AttachmentURI (Just (FormatType (RegName "application") (RegName "msword"))) "ftp://example.com/pub/docs/agenda.doc")

    -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
    --
    -- @
    -- Example:  The following is an example of this parameter on a
    --    "FREEBUSY" property.
    --
    --     FREEBUSY;FBTYPE=BUSY:19980415T133000Z/19980415T170000Z
    -- @
    propertyParseExampleSpec
      "FREEBUSY;FBTYPE=BUSY:19980415T133000Z/19980415T170000Z"
      ( makeFreeBusyIntervals
          [ UTCPeriodStartEnd
              (WholeUTCTime (fromGregorian 1998 04 15) (13 * 3600 + 30 * 60))
              (WholeUTCTime (fromGregorian 1998 04 15) (17 * 3600))
          ]
      )

    -- [section 3.2.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.10)
    --
    -- @
    -- Example:  The following are examples of this parameter on the
    --    "SUMMARY" and "LOCATION" properties:
    --
    --     SUMMARY;LANGUAGE=en-US:Company Holiday Party
    --
    --     LOCATION;LANGUAGE=en:Germany
    --
    --     LOCATION;LANGUAGE=no:Tyskland
    -- @
    propertyExampleSpec
      "SUMMARY;LANGUAGE=en-US:Company Holiday Party"
      Summary
        { summaryContents = "Company Holiday Party",
          summaryAlternateTextRepresentation = Nothing,
          summaryLanguage = Just "en-US"
        }
    propertyExampleSpec
      "LOCATION;LANGUAGE=en:Germany"
      Location
        { locationContents = "Germany",
          locationAlternateTextRepresentation = Nothing,
          locationLanguage = Just "en"
        }
    propertyExampleSpec
      "LOCATION;LANGUAGE=no:Tyskland"
      Location
        { locationContents = "Tyskland",
          locationAlternateTextRepresentation = Nothing,
          locationLanguage = Just "no"
        }

    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;PARTSTAT=DECLINED:mailto:jsmith@example.com
    -- @
    propertyExampleSpec
      "ATTENDEE;PARTSTAT=DECLINED:mailto:jsmith@example.com"
      (makeEventAttendee (makeAttendee "mailto:jsmith@example.com")) {eventAttendeeParticipationStatus = EventParticipationStatusDeclined}

    -- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
    --
    -- @
    -- Example:
    --
    --     TRIGGER;RELATED=END:PT5M
    -- @
    propertyExampleSpec
      "TRIGGER;RELATED=END:PT5M"
      ( TriggerDuration
          AlarmTriggerRelationshipEnd
          ( DurationTime
              DurTime
                { durTimeSign = SignPositive,
                  durTimeHour = 0,
                  durTimeMinute = 5,
                  durTimeSecond = 0
                }
          )
      )

    -- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
    --
    -- @
    -- Example:
    --
    --     RELATED-TO;RELTYPE=SIBLING:19960401-080045-4000F192713@
    --      example.com
    -- @
    propertyExampleSpec
      "RELATED-TO;RELTYPE=SIBLING:19960401-080045-4000F192713@example.com"
      (makeRelatedTo (UID "19960401-080045-4000F192713@example.com")) {relatedToRelationshipType = RelationshipTypeSibling}

    -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;ROLE=CHAIR:mailto:mrbig@example.com
    -- @
    propertyExampleSpec
      "ATTENDEE;ROLE=CHAIR:mailto:mrbig@example.com"
      (makeEventAttendee ((makeAttendee "mailto:mrbig@example.com") {attendeeParticipationRole = ParticipationRoleChair}))

    -- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;RSVP=TRUE:mailto:jsmith@example.com
    -- @
    propertyExampleSpec
      "ATTENDEE;RSVP=TRUE:mailto:jsmith@example.com"
      (makeEventAttendee ((makeAttendee "mailto:jsmith@example.com") {attendeeRSVPExpectation = RSVPExpectationTrue}))

    -- [section 3.2.18](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.18)
    --
    -- @
    -- Example:
    --
    --     ORGANIZER;SENT-BY="mailto:sray@example.com":mailto:
    --      jsmith@example.com
    -- @
    propertyExampleSpec
      "ORGANIZER;SENT-BY=\"mailto:sray@example.com\":mailto:jsmith@example.com"
      (makeOrganizer "mailto:jsmith@example.com") {organizerSentBy = Just (SentBy "mailto:sray@example.com")}

    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The following are examples of this property parameter:
    --
    --  DTSTART;TZID=America/New_York:19980119T020000
    --
    --  DTEND;TZID=America/New_York:19980119T030000
    -- @
    propertyExampleSpec
      "DTSTART;TZID=America/New_York:19980119T020000"
      (DateTimeStartDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 02 00 00))))
    propertyExampleSpec
      "DTEND;TZID=America/New_York:19980119T030000"
      (DateTimeEndDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 03 00 00))))

    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- For example, a "RDATE" property cannot have a combination
    -- of DATE-TIME and TIME value types.
    -- @
    propertyFixesSpec
      "RDATE:19970714T123000Z,123000Z"
      (RecurrenceDateTimes (DateTimes (NES.singleton (DateTimeUTC (WholeUTCTime (fromGregorian 1997 7 14) 45000)))))
      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorUnparseableValueOmitted "123000Z" (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%SZ" "123000Z")) :| [])

  describe "displayException" $
    it "renders every PropertyParseError the same way as before" $
      pureGoldenStringFile "test_resources/error/property-parse-error.txt" $
        unlines $
          map
            (displayException @PropertyParseError)
            [ PropertyParseErrorPropertyType PropertyTypeParseErrorEmptyList,
              PropertyParseErrorMismatchedPropertyName "CALSCALE" "METHOD",
              PropertyParseErrorUnknownCalendarScale "JULIAN",
              PropertyParseErrorMissingParameter "LINK" "LINKREL",
              PropertyParseErrorHierarchicalRelationshipWithURI RelationshipTypeParent "https://example.com/a",
              PropertyParseErrorImageFormatTypeNotImage (FormatType (RegName "text") (RegName "html")),
              PropertyParseErrorUnReadableGeographicPosition "somewhere",
              PropertyParseErrorUnknownStatus "WAITING",
              PropertyParseErrorUnknownTransparency "GLASS",
              PropertyParseErrorUnknownColor "octarine",
              PropertyParseErrorValueMismatch "ATTACH" (Just ValueDataTypeText) (Just ValueDataTypeURI) [ValueDataTypeBinary],
              PropertyParseErrorValueMismatch "IMAGE" Nothing Nothing [ValueDataTypeURI, ValueDataTypeBinary],
              PropertyParseErrorUnReadableStatusCode "success",
              PropertyParseErrorUnReadableVersion "two",
              PropertyParseErrorIntegerOutOfRange "PERCENT-COMPLETE" 101,
              PropertyParseErrorDurationNotPositive (DurationTime (DurTime SignNegative 1 0 0))
            ]
