{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.ParameterSpec (spec) where

import Conformance
import Control.Exception (displayException)
import Control.Monad (forM_, unless)
import Data.Proxy (Proxy (..))
import ICal.ContentLine
import ICal.Parameter
import ICal.Parameter.Gen
import ICal.PropertyType.Duration
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "AlternateTextRepresentation" $ do
    genValidSpec @AlternateTextRepresentation
    parameterSpec @AlternateTextRepresentation
    -- [check:tag ParameterParseErrorInvalidURI] Make sure that this still reaches the error.
    parameterRefusesSpec @AlternateTextRepresentation (ParamValueQuoted "no uri") (ParameterParseErrorInvalidURI "no uri")
    -- [check:tag ParameterParseErrorUnquotedParameterFound] Make sure that this still reaches the error.
    parameterRefusesSpec @AlternateTextRepresentation (ParamValueUnquoted "jane") (ParameterParseErrorUnquotedParameterFound "jane")
    -- [section 3.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.1)
    --
    -- @
    --     DESCRIPTION;ALTREP="CID:part3.msg.970415T083000@example.com":
    --      Project XYZ Review Meeting will include the following agenda
    --       items: (a) Market Overview\, (b) Finances\, (c) Project Man
    --      agement
    -- @
    parameterExampleSpec
      "CID:part3.msg.970415T083000@example.com"
      (AlternateTextRepresentation "CID:part3.msg.970415T083000@example.com")
    -- [section 3.8.1.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.7)
    --
    -- @
    -- LOCATION;ALTREP="http://xyzcorp.com/conf-rooms/f123.vcf":
    --   Conference Room - F123\, Bldg. 002
    -- @
    parameterExampleSpec
      "http://xyzcorp.com/conf-rooms/f123.vcf"
      (AlternateTextRepresentation "http://xyzcorp.com/conf-rooms/f123.vcf")

    -- [section 3.8.4.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.2)
    --
    -- @
    -- CONTACT;ALTREP="ldap://example.com:6666/o=ABC%20Industries\,
    --  c=US???(cn=Jim%20Dolittle)":Jim Dolittle\, ABC Industries\,
    --  +1-919-555-1234
    -- @
    --
    -- [Erratum 7691](https://www.rfc-editor.org/errata/eid7691)
    --
    -- @
    -- It should say:
    --
    -- The following is an example of this property with an alternate
    -- representation of an LDAP URI to a directory entry containing the
    -- contact information:
    --
    -- CONTACT;ALTREP="ldap://example.com:6666/o=ABC%20Industries,
    --  c=US???(cn=Jim%20Dolittle)":Jim Dolittle\, ABC Industries\,
    --  +1-919-555-1234
    -- @
    parameterExampleSpec
      "ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)"
      (AlternateTextRepresentation "ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)")

    -- [section 3.8.4.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.2)
    --
    -- @
    -- CONTACT;ALTREP="CID:part3.msg970930T083000SILVER@example.com":
    --  Jim Dolittle\, ABC Industries\, +1-919-555-1234
    -- @
    parameterExampleSpec
      "CID:part3.msg970930T083000SILVER@example.com"
      (AlternateTextRepresentation "CID:part3.msg970930T083000SILVER@example.com")

    -- [section 3.8.4.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.2)
    --
    -- @
    -- CONTACT;ALTREP="http://example.com/pdi/jdoe.vcf":Jim
    --   Dolittle\, ABC Industries\, +1-919-555-1234
    -- @
    parameterExampleSpec
      "http://example.com/pdi/jdoe.vcf"
      (AlternateTextRepresentation "http://example.com/pdi/jdoe.vcf")

    -- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
    --
    -- @
    -- DESCRIPTION;ALTREP="cid:part1.0001@example.org":The Fall'98 Wild
    --   Wizards Conference - - Las Vegas\, NV\, USA
    -- @
    parameterExampleSpec
      "cid:part1.0001@example.org"
      (AlternateTextRepresentation "cid:part1.0001@example.org")

  describe "CommonName" $ do
    genValidSpec @CommonName
    parameterSpec @CommonName
    parameterExampleSpec (ParamValueQuoted "a;b") (CommonName (ParamValueQuoted "a;b"))
    parameterExampleSpec (ParamValueQuoted "a,b") (CommonName (ParamValueQuoted "a,b"))
    parameterExampleSpec (ParamValueQuoted "a:b") (CommonName (ParamValueQuoted "a:b"))
    -- From the spec:
    -- [section 3.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.2)
    --
    -- @
    -- Example:
    --
    --     ORGANIZER;CN="John Smith":mailto:jsmith@example.com
    -- @
    parameterExampleSpec "John Smith" (CommonName "John Smith")

    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    -- ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=TENTATIVE;CN=Henry
    --  Cabot:mailto:hcabot@example.com
    -- ATTENDEE;ROLE=REQ-PARTICIPANT;DELEGATED-FROM="mailto:bob@
    --  example.com";PARTSTAT=ACCEPTED;CN=Jane Doe:mailto:jdoe@
    --  example.com
    -- @
    parameterExampleSpec "HenryCabot" (CommonName "HenryCabot")
    parameterExampleSpec "Jane Doe" (CommonName "Jane Doe")

    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    -- ATTENDEE;CN=John Smith;DIR="ldap://example.com:6666/o=ABC%
    --  20Industries,c=US???(cn=Jim%20Dolittle)":mailto:jimdo@
    --  example.com
    -- @
    parameterExampleSpec "John Smith" (CommonName "John Smith")

    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    -- ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=TENTATIVE;DELEGATED-FROM=
    --  "mailto:iamboss@example.com";CN=Henry Cabot:mailto:hcabot@
    --  example.com
    -- ATTENDEE;ROLE=NON-PARTICIPANT;PARTSTAT=DELEGATED;DELEGATED-TO=
    --  "mailto:hcabot@example.com";CN=The Big Cheese:mailto:iamboss
    --  @example.com
    -- ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=ACCEPTED;CN=Jane Doe
    --  :mailto:jdoe@example.com
    -- @
    parameterExampleSpec "Henry Cabot" (CommonName "Henry Cabot")
    parameterExampleSpec "The Big Cheese" (CommonName "The Big Cheese")
    parameterExampleSpec "Jane Doe" (CommonName "Jane Doe")

    -- [section 3.8.4.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.3)
    --
    -- @
    --     ORGANIZER;CN=John Smith:mailto:jsmith@example.com
    --
    -- [...]
    --
    --     ORGANIZER;CN=JohnSmith;DIR="ldap://example.com:6666/o=DC%20Ass
    --      ociates,c=US???(cn=John%20Smith)":mailto:jsmith@example.com
    -- @
    parameterExampleSpec "JohnSmith" (CommonName "JohnSmith")

  describe "CalendarUserType" $ do
    it "is not valid with an other value that a constructor of its own represents" $
      forAllValid $ \value -> do
        let isOther = case value of
              CalendarUserTypeIndividual -> False
              CalendarUserTypeGroup -> False
              CalendarUserTypeResource -> False
              CalendarUserTypeRoom -> False
              CalendarUserTypeUnknown -> False
              CalendarUserTypeOther _ -> True
        unless isOther $ shouldBeInvalid (CalendarUserTypeOther (parameterB value))
    genValidSpec @CalendarUserType
    parameterSpec @CalendarUserType
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @CalendarUserType (ParamValueQuoted "GROUP")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    -- [check:tag ParameterParseFixableErrorQuotedValue] Make sure that this still reaches the error.
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @CalendarUserType (ParamValueQuoted "GROUP"))
        `shouldBe` Right
          ( CalendarUserTypeGroup,
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy CalendarUserType)) "GROUP"],
                notesWarnings = []
              }
          )
    it "is not valid with a quoted other value" $
      shouldBeInvalid (CalendarUserTypeOther (ParamValueQuoted "X-CUSTOM"))
    it "is not valid with an empty other value" $
      shouldBeInvalid (CalendarUserTypeOther "")
    it "is not valid with an other value that is a known value" $
      shouldBeInvalid (CalendarUserTypeOther "GROUP")
    parameterExampleSpec "X-CUSTOM" (CalendarUserTypeOther "X-CUSTOM")
    parameterExampleSpec "INDIVIDUAL" CalendarUserTypeIndividual
    parameterExampleSpec "GROUP" CalendarUserTypeGroup
    parameterExampleSpec "RESOURCE" CalendarUserTypeResource
    parameterExampleSpec "ROOM" CalendarUserTypeRoom
    parameterExampleSpec "UNKNOWN" CalendarUserTypeUnknown

    -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;CUTYPE=GROUP:mailto:ietf-calsch@example.org
    -- @
    parameterExampleSpec "GROUP" CalendarUserTypeGroup

  describe "Delegator" $ do
    genValidSpec @Delegator
    parameterSpec @Delegator
    -- [check:tag ParameterParseErrorInvalidCalAddress] Make sure that this still reaches the error.
    parameterRefusesSpec @Delegator (ParamValueQuoted "no address") (ParameterParseErrorInvalidCalAddress "no address")
    parameterRefusesSpec @Delegator (ParamValueUnquoted "jane") (ParameterParseErrorUnquotedParameterFound "jane")

    -- [section 3.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.4)
    --
    -- @
    --  ATTENDEE;DELEGATED-FROM="mailto:jsmith@example.com":mailto:
    --   jdoe@example.com
    -- @
    parameterExampleSpec (ParamValueQuoted "mailto:jsmith@example.com") (Delegator "mailto:jsmith@example.com")

  describe "Delegatee" $ do
    genValidSpec @Delegatee
    parameterSpec @Delegatee
    parameterRefusesSpec @Delegatee (ParamValueQuoted "no address") (ParameterParseErrorInvalidCalAddress "no address")
    parameterRefusesSpec @Delegatee (ParamValueUnquoted "jane") (ParameterParseErrorUnquotedParameterFound "jane")

    -- [section 3.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.5)
    --
    -- @
    --     ATTENDEE;DELEGATED-TO="mailto:jdoe@example.com","mailto:jqpublic
    --      @example.com":mailto:jsmith@example.com
    -- @
    parameterExampleSpec (ParamValueQuoted "mailto:jdoe@example.com") (Delegatee "mailto:jdoe@example.com")

  describe "DirectoryEntryReference" $ do
    genValidSpec @DirectoryEntryReference
    parameterSpec @DirectoryEntryReference
    parameterRefusesSpec @DirectoryEntryReference (ParamValueQuoted "no uri") (ParameterParseErrorInvalidURI "no uri")
    parameterRefusesSpec @DirectoryEntryReference (ParamValueUnquoted "jane") (ParameterParseErrorUnquotedParameterFound "jane")

    -- [section 3.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.6)
    --
    -- @
    --     ORGANIZER;DIR="ldap://example.com:6666/o=ABC%20Industries,
    --      c=US???(cn=Jim%20Dolittle)":mailto:jimdo@example.com
    -- @
    parameterExampleSpec (ParamValueQuoted "ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)") (DirectoryEntryReference "ldap://example.com:6666/o=ABC%20Industries,c=US???(cn=Jim%20Dolittle)")

  describe "Encoding" $ do
    genValidSpec @Encoding
    parameterSpec @Encoding
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @Encoding (ParamValueQuoted "BASE64")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @Encoding (ParamValueQuoted "BASE64"))
        `shouldBe` Right
          ( EncodingBase64,
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy Encoding)) "BASE64"],
                notesWarnings = []
              }
          )
    parameterExampleSpec "8BIT" Encoding8Bit
    parameterExampleSpec "BASE64" EncodingBase64
    -- [check:tag ParameterParseErrorUnknownEncoding] Make sure that this still reaches the error.
    parameterRefusesSpec @Encoding "7BIT" (ParameterParseErrorUnknownEncoding "7BIT")
    -- From the spec:
    -- [section 3.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.7)
    --
    -- @
    --   ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:TG9yZW
    -- @
    parameterExampleSpec "BASE64" EncodingBase64
    parameterExampleSpec "8BIT" Encoding8Bit

  describe "FormatType" $ do
    genValidSpec @FormatType
    genValidSpec @RegName
    parameterSpec @FormatType
    -- fmttypeparam = "FMTTYPE" "=" type-name "/" subtype-name
    it "does not parse without a subtype" $
      case runConformStrict (parameterP @FormatType "text") of
        Left _ -> pure ()
        Right formatType -> expectationFailure (show formatType)
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @FormatType (ParamValueQuoted "text/plain")) of
        Left _ -> pure ()
        Right formatType -> expectationFailure $ show formatType
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @FormatType (ParamValueQuoted "text/plain"))
        `shouldBe` Right
          ( FormatType (RegName "text") (RegName "plain"),
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy FormatType)) "text/plain"],
                notesWarnings = []
              }
          )
    it "is not valid with a space" $
      shouldBeInvalid (FormatType (RegName "text") (RegName " plain"))
    -- [check:tag ParameterParseErrorInvalidValue] Make sure that this still reaches the error.
    it "does not parse with a space, even when parsing leniently" $
      runConformLenient (parameterP @FormatType "text/ plain")
        `shouldBe` Left (ParameterParseErrorInvalidValue "text/ plain")
    -- reg-name-chars = ALPHA / DIGIT / "!" /
    --                 "#" / "$" / "&" / "." /
    --                 "+" / "-" / "^" / "_"
    parameterExampleSpec "aZ09/!#$&.+-^_" (FormatType (RegName "aZ09") (RegName "!#$&.+-^_"))
    it "is valid with a type and a subtype" $
      shouldBeValid (FormatType (RegName "application") (RegName "vnd.ms-excel"))
    -- From the spec:
    -- [section 3.2.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.8)
    --
    -- @
    -- Example:
    --
    --     ATTACH;FMTTYPE=application/msword:ftp://example.com/pub/docs/
    --      agenda.doc
    -- @
    parameterExampleSpec "application/msword" (FormatType (RegName "application") (RegName "msword"))

    -- [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
    --
    -- @
    -- ATTACH;FMTTYPE=application/postscript:ftp://example.com/pub/
    --  reports/r-960812.ps
    -- @
    parameterExampleSpec "application/postscript" (FormatType (RegName "application") (RegName "postscript"))

    -- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
    --
    -- @
    -- X-ABC-MMSUBJ;VALUE=URI;FMTTYPE=audio/basic:http://www.example.
    --  org/mysubj.au
    -- @
    parameterExampleSpec "audio/basic" (FormatType (RegName "audio") (RegName "basic"))

    -- [section 3.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.3)
    --
    -- @
    -- ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIH
    --  F1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4
    -- @
    --
    -- [Erratum 5602](https://www.rfc-editor.org/errata/eid5602)
    --
    -- @
    -- It should say:
    --
    -- ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIH
    --  F1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4=
    -- @
    parameterExampleSpec "text/plain" (FormatType (RegName "text") (RegName "plain"))
    -- [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
    --
    -- @
    -- ATTACH;FMTTYPE=image/vnd.microsoft.icon;ENCODING=BASE64;VALUE
    --  =BINARY:AAABAAEAEBAQAAEABAAoAQAAFgAAACgAAAAQAAAAIAAAAAEABAAA
    --  AAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAAAAgIAAAICAgADAwMAA////AAAA
    --  AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
    --  AAAAAAAAAAAAAAAAAAAAAAMwAAAAAAABNEMQAAAAAAAkQgAAAAAAJEREQgAA
    --  ACECQ0QgEgAAQxQzM0E0AABERCRCREQAADRDJEJEQwAAAhA0QwEQAAAAAERE
    --  AAAAAAAAREQAAAAAAAAkQgAAAAAAAAMgAAAAAAAAAAAAAAAAAAAAAAAAAAAA
    --  AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
    --  AAAAAAAAAAAA
    -- @
    parameterExampleSpec "image/vnd.microsoft.icon" (FormatType (RegName "image") (RegName "vnd.microsoft.icon"))

  describe "FreeBusyTimeType" $ do
    it "is not valid with an other value that a constructor of its own represents" $
      forAllValid $ \value -> do
        let isOther = case value of
              FreeBusyTimeTypeFree -> False
              FreeBusyTimeTypeBusy -> False
              FreeBusyTimeTypeBusyUnavailable -> False
              FreeBusyTimeTypeBusyTentative -> False
              FreeBusyTimeTypeOther _ -> True
        unless isOther $ shouldBeInvalid (FreeBusyTimeTypeOther (parameterB value))
    genValidSpec @FreeBusyTimeType
    parameterSpec @FreeBusyTimeType
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @FreeBusyTimeType (ParamValueQuoted "FREE")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @FreeBusyTimeType (ParamValueQuoted "FREE"))
        `shouldBe` Right
          ( FreeBusyTimeTypeFree,
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy FreeBusyTimeType)) "FREE"],
                notesWarnings = []
              }
          )
    it "is not valid with a quoted other value" $
      shouldBeInvalid (FreeBusyTimeTypeOther (ParamValueQuoted "X-CUSTOM"))
    it "is not valid with an empty other value" $
      shouldBeInvalid (FreeBusyTimeTypeOther "")
    it "is not valid with an other value that is a known value" $
      shouldBeInvalid (FreeBusyTimeTypeOther "FREE")
    parameterExampleSpec "X-CUSTOM" (FreeBusyTimeTypeOther "X-CUSTOM")
    parameterExampleSpec "FREE" FreeBusyTimeTypeFree
    parameterExampleSpec "BUSY" FreeBusyTimeTypeBusy
    parameterExampleSpec "BUSY-UNAVAILABLE" FreeBusyTimeTypeBusyUnavailable
    parameterExampleSpec "BUSY-TENTATIVE" FreeBusyTimeTypeBusyTentative

    -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
    --
    -- @
    -- FREEBUSY;FBTYPE=BUSY:19980415T133000Z/19980415T170000Z
    -- @
    parameterExampleSpec "FREE" FreeBusyTimeTypeFree
    parameterExampleSpec "BUSY" FreeBusyTimeTypeBusy

  describe "Language" $ do
    genValidSpec @Language
    parameterSpec @Language

    -- [section 3.2.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.10)
    --
    -- @
    -- SUMMARY;LANGUAGE=en-US:Company Holiday Party
    --
    -- LOCATION;LANGUAGE=en:Germany
    --
    -- LOCATION;LANGUAGE=no:Tyskland
    -- @
    parameterExampleSpec "en-US" (Language "en-US")
    parameterExampleSpec "en" (Language "en")
    parameterExampleSpec "no" (Language "no")

    -- [section 3.8.1.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.10)
    --
    -- @
    -- RESOURCES;LANGUAGE=fr:Nettoyeur haute pression
    -- @
    parameterExampleSpec "fr" (Language "fr")

    -- [section 3.8.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.2)
    --
    -- @
    -- TZNAME;LANGUAGE=fr-CA:HNE
    -- @
    parameterExampleSpec "fr-CA" (Language "fr-CA")

  describe "Membership" $ do
    genValidSpec @Membership
    parameterSpec @Membership
    parameterRefusesSpec @Membership (ParamValueQuoted "no address") (ParameterParseErrorInvalidCalAddress "no address")
    parameterRefusesSpec @Membership (ParamValueUnquoted "jane") (ParameterParseErrorUnquotedParameterFound "jane")

    -- [section 3.2.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.11)
    --
    -- @
    -- ATTENDEE;MEMBER="mailto:ietf-calsch@example.org":mailto:
    --  jsmith@example.com
    --
    -- ATTENDEE;MEMBER="mailto:projectA@example.com","mailto:pr
    --  ojectB@example.com":mailto:janedoe@example.com
    -- @
    parameterExampleSpec (ParamValueQuoted "mailto:ietf-calsch@example.org") (Membership "mailto:ietf-calsch@example.org")
    parameterExampleSpec (ParamValueQuoted "mailto:projectA@example.com") (Membership "mailto:projectA@example.com")

  describe "knownParticipationStatusValues" $
    it "lists the values that the grammar names for any component" $
      knownParticipationStatusValues
        `shouldBe` [ "NEEDS-ACTION",
                     "ACCEPTED",
                     "DECLINED",
                     "TENTATIVE",
                     "DELEGATED",
                     "COMPLETED",
                     "IN-PROCESS"
                   ]

  describe "EventParticipationStatus" $ do
    it "is not valid with an other value that any component has a constructor for" $
      forM_ knownParticipationStatusValues $ \value ->
        shouldBeInvalid (EventParticipationStatusOther value)
    it "is not valid with a quoted other value" $
      shouldBeInvalid (EventParticipationStatusOther (ParamValueQuoted "X-CUSTOM"))
    it "is not valid with an empty other value" $
      shouldBeInvalid (EventParticipationStatusOther "")
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @EventParticipationStatus (ParamValueQuoted "ACCEPTED")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @EventParticipationStatus (ParamValueQuoted "X-CUSTOM"))
        `shouldBe` Right
          ( EventParticipationStatusOther (ParamValueUnquoted "X-CUSTOM"),
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue "PARTSTAT" "X-CUSTOM"],
                notesWarnings = []
              }
          )
    genValidSpec @EventParticipationStatus
    parameterSpec @EventParticipationStatus
    parameterExampleSpec "NEEDS-ACTION" EventParticipationStatusNeedsAction
    parameterExampleSpec "ACCEPTED" EventParticipationStatusAccepted
    parameterExampleSpec "DECLINED" EventParticipationStatusDeclined
    parameterExampleSpec "TENTATIVE" EventParticipationStatusTentative
    parameterExampleSpec "DELEGATED" EventParticipationStatusDelegated
    parameterExampleSpec "FOO" (EventParticipationStatusOther "FOO")
    forM_ ["COMPLETED", "IN-PROCESS"] $ \value -> do
      it (unwords ["refuses", show value, "of another component, when parsing strictly"]) $
        case runConformStrict (parameterP @EventParticipationStatus value) of
          Left _ -> pure ()
          Right parsed -> expectationFailure $ show parsed
      it (unwords ["omits", show value, "of another component, when parsing leniently"]) $
        runConformLenient (parameterP value)
          `shouldBe` Right
            ( EventParticipationStatusNeedsAction,
              Notes
                { notesFixableErrors = [ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted value],
                  notesWarnings = []
                }
            )
    it "fixes a value that is both quoted and of another component" $
      runConformLenient (parameterP (ParamValueQuoted "completed"))
        `shouldBe` Right
          ( EventParticipationStatusNeedsAction,
            Notes
              { notesFixableErrors =
                  [ ParameterParseFixableErrorQuotedValue "PARTSTAT" "completed",
                    ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted "completed"
                  ],
                notesWarnings = []
              }
          )

  describe "TodoParticipationStatus" $ do
    it "is not valid with an other value that any component has a constructor for" $
      forM_ knownParticipationStatusValues $ \value ->
        shouldBeInvalid (TodoParticipationStatusOther value)
    it "is not valid with a quoted other value" $
      shouldBeInvalid (TodoParticipationStatusOther (ParamValueQuoted "X-CUSTOM"))
    it "is not valid with an empty other value" $
      shouldBeInvalid (TodoParticipationStatusOther "")
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @TodoParticipationStatus (ParamValueQuoted "ACCEPTED")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @TodoParticipationStatus (ParamValueQuoted "X-CUSTOM"))
        `shouldBe` Right
          ( TodoParticipationStatusOther (ParamValueUnquoted "X-CUSTOM"),
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue "PARTSTAT" "X-CUSTOM"],
                notesWarnings = []
              }
          )
    genValidSpec @TodoParticipationStatus
    parameterSpec @TodoParticipationStatus
    parameterExampleSpec "NEEDS-ACTION" TodoParticipationStatusNeedsAction
    parameterExampleSpec "ACCEPTED" TodoParticipationStatusAccepted
    parameterExampleSpec "DECLINED" TodoParticipationStatusDeclined
    parameterExampleSpec "TENTATIVE" TodoParticipationStatusTentative
    parameterExampleSpec "DELEGATED" TodoParticipationStatusDelegated
    parameterExampleSpec "COMPLETED" TodoParticipationStatusCompleted
    parameterExampleSpec "IN-PROCESS" TodoParticipationStatusInProcess
    parameterExampleSpec "FOO" (TodoParticipationStatusOther "FOO")

  describe "JournalParticipationStatus" $ do
    it "is not valid with an other value that any component has a constructor for" $
      forM_ knownParticipationStatusValues $ \value ->
        shouldBeInvalid (JournalParticipationStatusOther value)
    it "is not valid with a quoted other value" $
      shouldBeInvalid (JournalParticipationStatusOther (ParamValueQuoted "X-CUSTOM"))
    it "is not valid with an empty other value" $
      shouldBeInvalid (JournalParticipationStatusOther "")
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @JournalParticipationStatus (ParamValueQuoted "ACCEPTED")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @JournalParticipationStatus (ParamValueQuoted "X-CUSTOM"))
        `shouldBe` Right
          ( JournalParticipationStatusOther (ParamValueUnquoted "X-CUSTOM"),
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue "PARTSTAT" "X-CUSTOM"],
                notesWarnings = []
              }
          )
    genValidSpec @JournalParticipationStatus
    parameterSpec @JournalParticipationStatus
    parameterExampleSpec "NEEDS-ACTION" JournalParticipationStatusNeedsAction
    parameterExampleSpec "ACCEPTED" JournalParticipationStatusAccepted
    parameterExampleSpec "DECLINED" JournalParticipationStatusDeclined
    parameterExampleSpec "FOO" (JournalParticipationStatusOther "FOO")
    forM_ ["COMPLETED", "IN-PROCESS", "TENTATIVE", "DELEGATED"] $ \value -> do
      it (unwords ["refuses", show value, "of another component, when parsing strictly"]) $
        case runConformStrict (parameterP @JournalParticipationStatus value) of
          Left _ -> pure ()
          Right parsed -> expectationFailure $ show parsed
      it (unwords ["omits", show value, "of another component, when parsing leniently"]) $
        runConformLenient (parameterP value)
          `shouldBe` Right
            ( JournalParticipationStatusNeedsAction,
              Notes
                { notesFixableErrors = [ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted value],
                  notesWarnings = []
                }
            )
  describe "RecurrenceIdentifierRange" $ do
    genValidSpec @RecurrenceIdentifierRange
    parameterSpec @RecurrenceIdentifierRange
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @RecurrenceIdentifierRange (ParamValueQuoted "THISANDFUTURE")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @RecurrenceIdentifierRange (ParamValueQuoted "THISANDFUTURE"))
        `shouldBe` Right
          ( RecurrenceIdentifierRangeThisAndFuture,
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy RecurrenceIdentifierRange)) "THISANDFUTURE"],
                notesWarnings = []
              }
          )
    -- [check:tag ParameterParseErrorUnknownRecurrenceIdentifierRange] Make sure that this still reaches the error.
    parameterRefusesSpec @RecurrenceIdentifierRange "THISANDPRIOR" (ParameterParseErrorUnknownRecurrenceIdentifierRange "THISANDPRIOR")

    -- [section 3.2.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.13)
    --
    -- @
    -- Example:
    --
    --     RECURRENCE-ID;RANGE=THISANDFUTURE:19980401T133000Z
    -- @
    parameterExampleSpec "THISANDFUTURE" RecurrenceIdentifierRangeThisAndFuture

  describe "AlarmTriggerRelationship" $ do
    genValidSpec @AlarmTriggerRelationship
    parameterSpec @AlarmTriggerRelationship
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @AlarmTriggerRelationship (ParamValueQuoted "END")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @AlarmTriggerRelationship (ParamValueQuoted "END"))
        `shouldBe` Right
          ( AlarmTriggerRelationshipEnd,
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy AlarmTriggerRelationship)) "END"],
                notesWarnings = []
              }
          )
    -- [check:tag ParameterParseErrorUnknownAlarmTriggerRelationship] Make sure that this still reaches the error.
    parameterRefusesSpec @AlarmTriggerRelationship "MIDDLE" (ParameterParseErrorUnknownAlarmTriggerRelationship "MIDDLE")

    parameterExampleSpec "START" AlarmTriggerRelationshipStart
    parameterExampleSpec "END" AlarmTriggerRelationshipEnd

  describe "RelationshipType" $ do
    it "is not valid with an other value that a constructor of its own represents" $
      forAllValid $ \value -> do
        let isOther = case value of
              RelationshipTypeParent -> False
              RelationshipTypeChild -> False
              RelationshipTypeSibling -> False
              RelationshipTypeFinishToStart -> False
              RelationshipTypeFinishToFinish -> False
              RelationshipTypeStartToFinish -> False
              RelationshipTypeStartToStart -> False
              RelationshipTypeFirst -> False
              RelationshipTypeNext -> False
              RelationshipTypeDependsOn -> False
              RelationshipTypeReferenceIdentifier -> False
              RelationshipTypeConcept -> False
              RelationshipTypeOther _ -> True
        unless isOther $ shouldBeInvalid (RelationshipTypeOther (parameterB value))
    genValidSpec @RelationshipType
    parameterSpec @RelationshipType
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @RelationshipType (ParamValueQuoted "CHILD")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @RelationshipType (ParamValueQuoted "CHILD"))
        `shouldBe` Right
          ( RelationshipTypeChild,
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy RelationshipType)) "CHILD"],
                notesWarnings = []
              }
          )
    it "is not valid with a quoted other value" $
      shouldBeInvalid (RelationshipTypeOther (ParamValueQuoted "X-CUSTOM"))
    it "is not valid with an empty other value" $
      shouldBeInvalid (RelationshipTypeOther "")
    it "is not valid with an other value that is a known value" $
      shouldBeInvalid (RelationshipTypeOther "CHILD")
    parameterExampleSpec "X-CUSTOM" (RelationshipTypeOther "X-CUSTOM")
    parameterExampleSpec "PARENT" RelationshipTypeParent
    parameterExampleSpec "CHILD" RelationshipTypeChild
    parameterExampleSpec "SIBLING" RelationshipTypeSibling

    -- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
    --
    -- @
    -- Example:
    --
    --     RELATED-TO;RELTYPE=SIBLING:19960401-080045-4000F192713@
    --      example.com
    -- @
    parameterExampleSpec "PARENT" RelationshipTypeParent
    parameterExampleSpec "CHILD" RelationshipTypeChild
    parameterExampleSpec "SIBLING" RelationshipTypeSibling

    -- [section 4 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
    --
    -- @
    -- This section defines the usual temporal relationships for use with
    -- the RELTYPE parameter defined in Section 3.2.15 of [RFC5545]:
    -- FINISHTOSTART, FINISHTOFINISH, STARTTOFINISH, or STARTTOSTART.
    -- @
    parameterExampleSpec "FINISHTOSTART" RelationshipTypeFinishToStart
    parameterExampleSpec "FINISHTOFINISH" RelationshipTypeFinishToFinish
    parameterExampleSpec "STARTTOFINISH" RelationshipTypeStartToFinish
    parameterExampleSpec "STARTTOSTART" RelationshipTypeStartToStart
    parameterExampleSpec "FIRST" RelationshipTypeFirst
    parameterExampleSpec "NEXT" RelationshipTypeNext
    parameterExampleSpec "DEPENDS-ON" RelationshipTypeDependsOn
    parameterExampleSpec "REFID" RelationshipTypeReferenceIdentifier
    parameterExampleSpec "CONCEPT" RelationshipTypeConcept

  describe "knownRelationshipTypes" $
    it "lists every relationship type that ical knows" $
      map parameterB knownRelationshipTypes
        `shouldBe` [ "PARENT",
                     "CHILD",
                     "SIBLING",
                     "FINISHTOSTART",
                     "FINISHTOFINISH",
                     "STARTTOFINISH",
                     "STARTTOSTART",
                     "FIRST",
                     "NEXT",
                     "DEPENDS-ON",
                     "REFID",
                     "CONCEPT"
                   ]

  describe "isHierarchicalRelationshipType" $ do
    it "is true for exactly the relationship types of RFC 5545" $
      filter isHierarchicalRelationshipType knownRelationshipTypes
        `shouldBe` [RelationshipTypeParent, RelationshipTypeChild, RelationshipTypeSibling]
    it "is false for a relationship type that ical does not know" $
      isHierarchicalRelationshipType (RelationshipTypeOther "X-FOO") `shouldBe` False

  describe "LinkRelation" $ do
    genValidSpec @LinkRelation
    parameterSpec @LinkRelation

    -- [section 6.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
    --
    -- @
    -- LINKREL=latest-version:  This identifies the latest version of the
    --    event information.
    -- @
    parameterExampleSpec "latest-version" (LinkRelationToken "latest-version")

    -- [section 8.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- LINK;LINKREL="https://example.com/linkrel/derivedFrom";
    --  VALUE=URI:
    --  https://example.com/tasks/01234567-abcd1234.ics
    -- @
    parameterExampleSpec
      (ParamValueQuoted "https://example.com/linkrel/derivedFrom")
      (LinkRelationURI "https://example.com/linkrel/derivedFrom")
    it "unquotes a quoted token, when parsing leniently" $
      runConformLenient (parameterP (ParamValueQuoted "about"))
        `shouldBe` Right
          ( LinkRelationToken "about",
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue "LINKREL" "about"],
                notesWarnings = []
              }
          )
    it "refuses a value that is neither a URI nor a token" $
      fmap fst (runConformLenient (parameterP @LinkRelation "a b"))
        `shouldBe` Left (ParameterParseErrorInvalidValue "a b")
    it "is not valid with an empty token" $
      shouldBeInvalid (LinkRelationToken "")

  describe "Gap" $ do
    genValidSpec @Gap
    parameterSpec @Gap
    let dayGap :: Sign -> Gap
        dayGap sign =
          Gap $
            DurationDate
              DurDate
                { durDateSign = sign,
                  durDateDay = 1,
                  durDateHour = 0,
                  durDateMinute = 0,
                  durDateSecond = 0
                }
    parameterExampleSpec "P1D" (dayGap SignPositive)
    parameterExampleSpec "-P1D" (dayGap SignNegative)
    parameterParseExampleSpec "+P1D" (dayGap SignPositive)
    parameterParseExampleSpec "p1d" (dayGap SignPositive)
    it "refuses a value that is not a duration" $
      fmap fst (runConformLenient (parameterP @Gap "tomorrow"))
        `shouldBe` Left (ParameterParseErrorInvalidValue "tomorrow")
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP (ParamValueQuoted "P1D"))
        `shouldBe` Right
          ( dayGap SignPositive,
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue "GAP" "P1D"],
                notesWarnings = []
              }
          )

  describe "ParticipationRole" $ do
    it "is not valid with an other value that a constructor of its own represents" $
      forAllValid $ \value -> do
        let isOther = case value of
              ParticipationRoleChair -> False
              ParticipationRoleRequiredParticipant -> False
              ParticipationRoleOptionalParticipant -> False
              ParticipationRoleNonParticipant -> False
              ParticipationRoleOther _ -> True
        unless isOther $ shouldBeInvalid (ParticipationRoleOther (parameterB value))
    it "is not valid with a quoted other value" $
      shouldBeInvalid (ParticipationRoleOther (ParamValueQuoted "X-CUSTOM"))
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @ParticipationRole (ParamValueQuoted "CHAIR")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @ParticipationRole (ParamValueQuoted "X-CUSTOM"))
        `shouldBe` Right
          ( ParticipationRoleOther (ParamValueUnquoted "X-CUSTOM"),
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy ParticipationRole)) "X-CUSTOM"],
                notesWarnings = []
              }
          )
    genValidSpec @ParticipationRole
    parameterSpec @ParticipationRole
    it "is not valid with an empty other value" $
      shouldBeInvalid (ParticipationRoleOther "")

    -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;ROLE=CHAIR:mailto:mrbig@example.com
    -- @
    parameterExampleSpec "CHAIR" ParticipationRoleChair
    parameterExampleSpec "REQ-PARTICIPANT" ParticipationRoleRequiredParticipant
    parameterExampleSpec "OPT-PARTICIPANT" ParticipationRoleOptionalParticipant
  describe "RSVPExpectation" $ do
    genValidSpec @RSVPExpectation
    parameterSpec @RSVPExpectation
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @RSVPExpectation (ParamValueQuoted "TRUE")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @RSVPExpectation (ParamValueQuoted "TRUE"))
        `shouldBe` Right
          ( RSVPExpectationTrue,
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy RSVPExpectation)) "TRUE"],
                notesWarnings = []
              }
          )
    -- [check:tag ParameterParseErrorUnknownRSVPExpectation] Make sure that this still reaches the error.
    parameterRefusesSpec @RSVPExpectation "MAYBE" (ParameterParseErrorUnknownRSVPExpectation "MAYBE")

    -- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;RSVP=TRUE:mailto:jsmith@example.com
    -- @
    parameterExampleSpec "TRUE" RSVPExpectationTrue
    parameterExampleSpec "FALSE" RSVPExpectationFalse

  describe "SentBy" $ do
    genValidSpec @SentBy
    parameterSpec @SentBy
    parameterRefusesSpec @SentBy (ParamValueQuoted "no address") (ParameterParseErrorNotMailtoURI "SENT-BY" "no address")
    parameterRefusesSpec @SentBy (ParamValueQuoted "a@example.com") (ParameterParseErrorNotMailtoURI "SENT-BY" "a@example.com")
    parameterRefusesSpec @SentBy (ParamValueQuoted "") (ParameterParseErrorNotMailtoURI "SENT-BY" "")
    parameterRefusesSpec @SentBy (ParamValueUnquoted "jane") (ParameterParseErrorUnquotedParameterFound "jane")

    -- [section 3.2.18](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.18)
    --
    -- @
    --     ORGANIZER;SENT-BY="mailto:sray@example.com":mailto:
    --      jsmith@example.com
    -- @
    parameterExampleSpec (ParamValueQuoted "mailto:sray@example.com") (SentBy "mailto:sray@example.com")
    parameterExampleSpec (ParamValueQuoted "MAILTO:sray@example.com") (SentBy "MAILTO:sray@example.com")

    -- [check:tag ParameterParseErrorNotMailtoURI] Make sure that this still reaches the error.
    parameterRefusesSpec @SentBy (ParamValueQuoted "http://example.com/a") (ParameterParseErrorNotMailtoURI "SENT-BY" "http://example.com/a")
    parameterRefusesSpec @SentBy (ParamValueQuoted "tel:+1-412-555-0123") (ParameterParseErrorNotMailtoURI "SENT-BY" "tel:+1-412-555-0123")

    -- [RFC 2368 section 2](https://datatracker.ietf.org/doc/html/rfc2368#section-2)
    --
    -- @
    -- mailtoURL  =  "mailto:" [ to ] [ headers ]
    -- to         =  #mailbox
    -- headers    =  "?" header *( "&" header )
    -- header     =  hname "=" hvalue
    -- hname      =  *urlc
    -- hvalue     =  *urlc
    -- @
    parameterRefusesSpec @SentBy (ParamValueQuoted "mailto://example.com/a") (ParameterParseErrorNotMailtoURI "SENT-BY" "mailto://example.com/a")
    parameterRefusesSpec @SentBy (ParamValueQuoted "mailto:a@example.com?cc=b@example.com?body=c") (ParameterParseErrorNotMailtoURI "SENT-BY" "mailto:a@example.com?cc=b@example.com?body=c")
    parameterRefusesSpec @SentBy (ParamValueQuoted "mailto:a@example.com?cc=b?c") (ParameterParseErrorNotMailtoURI "SENT-BY" "mailto:a@example.com?cc=b?c")
    parameterRefusesSpec @SentBy (ParamValueQuoted "mailto:a@example.com?") (ParameterParseErrorNotMailtoURI "SENT-BY" "mailto:a@example.com?")
    parameterRefusesSpec @SentBy (ParamValueQuoted "mailto:a@example.com?cc") (ParameterParseErrorNotMailtoURI "SENT-BY" "mailto:a@example.com?cc")
    parameterRefusesSpec @SentBy (ParamValueQuoted "mailto:a@example.com?cc=b=c") (ParameterParseErrorNotMailtoURI "SENT-BY" "mailto:a@example.com?cc=b=c")
    parameterRefusesSpec @SentBy (ParamValueQuoted "mailto:a@example.com?cc=b&") (ParameterParseErrorNotMailtoURI "SENT-BY" "mailto:a@example.com?cc=b&")
    parameterExampleSpec (ParamValueQuoted "mailto:") (SentBy "mailto:")
    parameterExampleSpec (ParamValueQuoted "mailto:?to=a@example.com") (SentBy "mailto:?to=a@example.com")
    parameterExampleSpec (ParamValueQuoted "mailto:a@example.com?cc=b@example.com&body=hello") (SentBy "mailto:a@example.com?cc=b@example.com&body=hello")

    it "is not valid with a calendar address that is not a mailto URI" $
      shouldBeInvalid (SentBy "http://example.com/a")

    it "is not valid with an authority" $
      shouldBeInvalid (SentBy "mailto://example.com/a")

    it "is not valid with a second question mark" $
      shouldBeInvalid (SentBy "mailto:a@example.com?cc=b@example.com?body=c")

  describe "TimeZoneIdentifierParam" $ do
    genValidSpec @TimeZoneIdentifierParam
    parameterSpec @TimeZoneIdentifierParam

    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    --    The following are examples of this property parameter:
    --
    --     DTSTART;TZID=America/New_York:19980119T020000
    --
    --     DTEND;TZID=America/New_York:19980119T030000
    -- @
    parameterExampleSpec "America/New_York" (TimeZoneIdentifierParam "America/New_York")
    parameterExampleSpec "/example.org/America/New_York" (TimeZoneIdentifierParam "/example.org/America/New_York")

  describe "ValueDataType" $ do
    genValidSpec @ValueDataType
    parameterSpec @ValueDataType
    it "lists every value type that ical knows" $
      map parameterB knownValueDataTypes
        `shouldBe` [ "BINARY",
                     "BOOLEAN",
                     "CAL-ADDRESS",
                     "DATE",
                     "DATE-TIME",
                     "DURATION",
                     "FLOAT",
                     "INTEGER",
                     "PERIOD",
                     "RECUR",
                     "TEXT",
                     "TIME",
                     "URI",
                     "UTC-OFFSET",
                     "UID",
                     "XML-REFERENCE"
                   ]
    it "does not consider a value type that ical knows another one" $
      filter isValueDataTypeOther knownValueDataTypes `shouldBe` []
    it "considers every value type that it does not list another one" $
      forAllValid $ \valueType ->
        (valueType `elem` knownValueDataTypes) `shouldBe` not (isValueDataTypeOther valueType)
    parameterExampleSpec "BINARY" ValueDataTypeBinary
    parameterExampleSpec "BOOLEAN" ValueDataTypeBoolean
    parameterExampleSpec "CAL-ADDRESS" ValueDataTypeCalendarAddress
    parameterExampleSpec "DATE" ValueDataTypeDate
    parameterExampleSpec "DATE-TIME" ValueDataTypeDateTime
    parameterExampleSpec "DURATION" ValueDataTypeDuration
    parameterExampleSpec "FLOAT" ValueDataTypeFloat
    parameterExampleSpec "INTEGER" ValueDataTypeInteger
    parameterExampleSpec "PERIOD" ValueDataTypePeriod
    parameterExampleSpec "RECUR" ValueDataTypeRecur
    parameterExampleSpec "TEXT" ValueDataTypeText
    parameterExampleSpec "TIME" ValueDataTypeTime
    parameterExampleSpec "URI" ValueDataTypeURI
    parameterExampleSpec "UTC-OFFSET" ValueDataTypeUTCOffset
    parameterExampleSpec "UID" ValueDataTypeUID
    parameterExampleSpec "XML-REFERENCE" ValueDataTypeXMLReference
    parameterExampleSpec "X-OTHER" (ValueDataTypeOther "X-OTHER")

    parameterExampleSpec "DATE" ValueDataTypeDate
    parameterExampleSpec "DATE-TIME" ValueDataTypeDateTime
    -- valuetype  = ("BINARY" / ... / x-name / iana-token)
    it "is not valid with an empty other value" $
      shouldBeInvalid (ValueDataTypeOther "")
    it "is not valid with an other value that is not a token" $
      shouldBeInvalid (ValueDataTypeOther "A B")
    it "is not valid with an other value that is a known value" $
      shouldBeInvalid (ValueDataTypeOther "TEXT")
    it "is valid with an x-name" $
      shouldBeValid (ValueDataTypeOther "X-CUSTOM")
    -- valuetypeparam = "VALUE" "=" valuetype
    it "is not valid with a quoted other value" $
      shouldBeInvalid (ValueDataTypeOther (ParamValueQuoted "X-CUSTOM"))
    it "refuses a quoted value type, when parsing strictly" $
      case runConformStrict (parameterP @ValueDataType (ParamValueQuoted "DATE")) of
        Left _ -> pure ()
        Right valueType -> expectationFailure $ show valueType
    it "unquotes a quoted value type, when parsing leniently" $
      runConformLenient (parameterP @ValueDataType (ParamValueQuoted "X-CUSTOM"))
        `shouldBe` Right
          ( ValueDataTypeOther (ParamValueUnquoted "X-CUSTOM"),
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy ValueDataType)) "X-CUSTOM"],
                notesWarnings = []
              }
          )

  describe "Display" $ do
    it "is not valid with an other value that a constructor of its own represents" $
      forAllValid $ \value -> do
        let isOther = case value of
              DisplayBadge -> False
              DisplayGraphic -> False
              DisplayFullSize -> False
              DisplayThumbnail -> False
              DisplayOther _ -> True
        unless isOther $ shouldBeInvalid (DisplayOther (parameterB value))
    it "is not valid with a quoted other value" $
      shouldBeInvalid (DisplayOther (ParamValueQuoted "X-CUSTOM"))
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @Display (ParamValueQuoted "BADGE")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @Display (ParamValueQuoted "X-CUSTOM"))
        `shouldBe` Right
          ( DisplayOther (ParamValueUnquoted "X-CUSTOM"),
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy Display)) "X-CUSTOM"],
                notesWarnings = []
              }
          )
    genValidSpec @Display
    parameterSpec @Display
    -- displayval =/ ("BADGE" / "GRAPHIC" / "FULLSIZE" / "THUMBNAIL" / x-name / iana-token)
    it "is not valid with an empty other value" $
      shouldBeInvalid (DisplayOther "")
    it "is not valid with an other value that is not a token" $
      shouldBeInvalid (DisplayOther "A B")
    it "is not valid with an other value that is a known value" $
      shouldBeInvalid (DisplayOther "BADGE")
    it "is valid with an x-name" $
      shouldBeValid (DisplayOther "X-CUSTOM")

    -- RFC 7986:
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- Example:
    --
    -- IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL;FMTTYPE=image/png:https://exa
    --  mple.com/images/weather-cloudy.png
    -- @
    parameterExampleSpec "BADGE" DisplayBadge
    parameterExampleSpec "THUMBNAIL" DisplayThumbnail
  describe "Email" $ do
    genValidSpec @Email
    parameterSpec @Email

    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- Example:
    --
    -- ATTENDEE;CN=Cyrus Daboo;EMAIL=cyrus@example.com:mailto:opaque-toke
    --  n-1234@example.com
    -- @
    parameterExampleSpec "cyrus@example.com" (Email "cyrus@example.com")

  describe "Feature" $ do
    it "is not valid with an other value that a constructor of its own represents" $
      forAllValid $ \value -> do
        let isOther = case value of
              FeatureAudio -> False
              FeatureChat -> False
              FeatureFeed -> False
              FeatureModerator -> False
              FeaturePhone -> False
              FeatureScreen -> False
              FeatureVideo -> False
              FeatureOther _ -> True
        unless isOther $ shouldBeInvalid (FeatureOther (parameterB value))
    it "is not valid with a quoted other value" $
      shouldBeInvalid (FeatureOther (ParamValueQuoted "X-CUSTOM"))
    it "refuses a quoted value, when parsing strictly" $
      case runConformStrict (parameterP @Feature (ParamValueQuoted "AUDIO")) of
        Left _ -> pure ()
        Right value -> expectationFailure $ show value
    it "unquotes a quoted value, when parsing leniently" $
      runConformLenient (parameterP @Feature (ParamValueQuoted "X-CUSTOM"))
        `shouldBe` Right
          ( FeatureOther (ParamValueUnquoted "X-CUSTOM"),
            Notes
              { notesFixableErrors = [ParameterParseFixableErrorQuotedValue (parameterName (Proxy :: Proxy Feature)) "X-CUSTOM"],
                notesWarnings = []
              }
          )
    genValidSpec @Feature
    parameterSpec @Feature
    it "is not valid with an empty other value" $
      shouldBeInvalid (FeatureOther "")

    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- CONFERENCE;VALUE=URI;FEATURE=AUDIO:rtsp://audio.example.com/
    --  event
    -- CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://video-chat.exam
    --  ple.com/;group-id=1234
    -- @
    parameterExampleSpec "AUDIO" FeatureAudio
    parameterExampleSpec "VIDEO" FeatureVideo
  describe "Label" $ do
    genValidSpec @Label
    parameterSpec @Label

    -- [RFC 7986 section 6.4](https://datatracker.ietf.org/doc/html/rfc7986#section-6.4)
    --
    -- @
    -- CONFERENCE;VALUE=URI;FEATURE=VIDEO;
    --  LABEL="Web video chat, access code=76543";
    --  :https://video-chat.example.com/;group-id=1234
    -- @
    parameterExampleSpec
      (ParamValueQuoted "Web video chat, access code=76543")
      (Label (ParamValueQuoted "Web video chat, access code=76543"))

  describe "displayException" $
    it "renders every ParameterParseError the same way as before" $
      pureGoldenStringFile "test_resources/error/parameter-parse-error.txt" $
        unlines $
          map
            (displayException @ParameterParseError)
            [ ParameterParseErrorUnquotedParameterFound "jane",
              ParameterParseErrorUnknownEncoding "7BIT",
              ParameterParseErrorUnknownRecurrenceIdentifierRange "THISANDPRIOR",
              ParameterParseErrorUnknownRSVPExpectation "MAYBE",
              ParameterParseErrorUnknownAlarmTriggerRelationship "MIDDLE",
              ParameterParseErrorInvalidCalAddress "no address",
              ParameterParseErrorNotMailtoURI "SENT-BY" "http://example.com/a",
              ParameterParseErrorInvalidURI "no uri",
              ParameterParseErrorInvalidValue "no value"
            ]

  describe "defaults" $
    it "are the defaults that the spec gives" $ do
      defaultCalendarUserType `shouldBe` CalendarUserTypeIndividual
      defaultEncoding `shouldBe` Encoding8Bit
      defaultFreeBusyTimeType `shouldBe` FreeBusyTimeTypeBusy
      defaultEventParticipationStatus `shouldBe` EventParticipationStatusNeedsAction
      defaultTodoParticipationStatus `shouldBe` TodoParticipationStatusNeedsAction
      defaultJournalParticipationStatus `shouldBe` JournalParticipationStatusNeedsAction
      defaultAlarmTriggerRelationship `shouldBe` AlarmTriggerRelationshipStart
      defaultRelationshipType `shouldBe` RelationshipTypeParent
      defaultParticipationRole `shouldBe` ParticipationRoleRequiredParticipant
      defaultRSVPExpectation `shouldBe` RSVPExpectationFalse
