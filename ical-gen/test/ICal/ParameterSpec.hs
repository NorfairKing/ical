{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.ParameterSpec (spec) where

import ICal.ContentLine
import ICal.Parameter
import ICal.Parameter.Gen
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "AlternateTextRepresentation" $ do
    genValidSpec @AlternateTextRepresentation
    parameterSpec @AlternateTextRepresentation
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
    parameterExampleSpec
      "ldap://example.com:6666/o=ABC%20Industriesc=US???(cn=Jim%20Dolittle)"
      (AlternateTextRepresentation "ldap://example.com:6666/o=ABC%20Industriesc=US???(cn=Jim%20Dolittle)")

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
    parameterExampleSpec "Henry Cabot" (CommonName "Henry Cabot")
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
    genValidSpec @CalendarUserType
    parameterSpec @CalendarUserType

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
    parameterSpec @FormatType
    -- From the spec:
    -- [section 3.2.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.8)
    --
    -- @
    -- Example:
    --
    --     ATTACH;FMTTYPE=application/msword:ftp://example.com/pub/docs/
    --      agenda.doc
    -- @
    parameterExampleSpec "application/msword" (FormatType "application/msword")

    -- [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
    --
    -- @
    -- ATTACH;FMTTYPE=application/postscript:ftp://example.com/pub/
    --  reports/r-960812.ps
    -- @
    parameterExampleSpec "application/postscript" (FormatType "application/postscript")

    -- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
    --
    -- @
    -- X-ABC-MMSUBJ;VALUE=URI;FMTTYPE=audio/basic:http://www.example.
    --  org/mysubj.au
    -- @
    parameterExampleSpec "audio/basic" (FormatType "audio/basic")

    -- [section 3.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.3)
    --
    -- @
    -- ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIH
    --  F1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4
    -- @
    parameterExampleSpec "text/plain" (FormatType "text/plain")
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
    parameterExampleSpec "image/vnd.microsoft.icon" (FormatType "image/vnd.microsoft.icon")

  describe "FreeBusyTimeType" $ do
    genValidSpec @FreeBusyTimeType
    parameterSpec @FreeBusyTimeType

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
    parameterExampleSpec (ParamValueQuoted "mailto:projectA@example.org") (Membership "mailto:projectA@example.org")

  describe "ParticipationStatus" $ do
    genValidSpec @ParticipationStatus
    parameterSpec @ParticipationStatus

    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- Example:
    --
    --     ATTENDEE;PARTSTAT=DECLINED:mailto:jsmith@example.com
    -- @
    parameterExampleSpec "ACCEPTED" ParticipationStatusAccepted
    parameterExampleSpec "DECLINED" ParticipationStatusDeclined
    parameterExampleSpec "TENTATIVE" ParticipationStatusTentative
    parameterExampleSpec "DELEGATED" ParticipationStatusDelegated

  describe "RecurrenceIdentifierRange" $ do
    genValidSpec @RecurrenceIdentifierRange
    parameterSpec @RecurrenceIdentifierRange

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

    parameterExampleSpec "START" AlarmTriggerRelationshipStart
    parameterExampleSpec "END" AlarmTriggerRelationshipEnd

  describe "RelationshipType" $ do
    genValidSpec @RelationshipType
    parameterSpec @RelationshipType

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

  describe "ParticipationRole" $ do
    genValidSpec @ParticipationRole
    parameterSpec @ParticipationRole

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

    -- [section 3.2.18](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.18)
    --
    -- @
    --     ORGANIZER;SENT-BY="mailto:sray@example.com":mailto:
    --      jsmith@example.com
    -- @
    parameterExampleSpec (ParamValueQuoted "mailto:sray@example.com") (SentBy "mailto:sray@example.com")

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

    parameterExampleSpec "DATE" ValueDataTypeDate
    parameterExampleSpec "DATE-TIME" ValueDataTypeDateTime

  describe "Display" $ do
    genValidSpec @Display
    parameterSpec @Display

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
    genValidSpec @Feature
    parameterSpec @Feature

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
