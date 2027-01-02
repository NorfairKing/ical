{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.Parameter
  ( module ICal.Parameter,
    module ICal.Parameter.Class,
    module ICal.Parameter.ValueDataType,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad (mfilter)
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import qualified Data.Char as Char
import Data.List.NonEmpty (NonEmpty (..))
import Data.Proxy
import Data.String
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Text (decorateText)
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter.Class
import ICal.Parameter.ValueDataType
import ICal.PropertyType.CalAddress
import ICal.PropertyType.Duration
import ICal.PropertyType.URI
import ICal.Repair

-- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
--
-- @
-- The general property parameters defined by this memo are defined by
-- the following notation:
--
--   icalparameter = altrepparam       ; Alternate text representation
--                 / cnparam           ; Common name
--                 / cutypeparam       ; Calendar user type
--                 / delfromparam      ; Delegator
--                 / deltoparam        ; Delegatee
--                 / dirparam          ; Directory entry
--                 / encodingparam     ; Inline encoding
--                 / fmttypeparam      ; Format type
--                 / fbtypeparam       ; Free/busy time type
--                 / languageparam     ; Language for text
--                 / memberparam       ; Group or list membership
--                 / partstatparam     ; Participation status
--                 / rangeparam        ; Recurrence identifier range
--                 / trigrelparam      ; Alarm trigger relationship
--                 / reltypeparam      ; Relationship type
--                 / roleparam         ; Participation role
--                 / rsvpparam         ; RSVP expectation
--                 / sentbyparam       ; Sent by
--                 / tzidparam         ; Reference to time zone object
--                 / valuetypeparam    ; Property value data type
--                 / other-param
--
--   other-param   = (iana-param / x-param)
--
--   iana-param  = iana-token "=" param-value *("," param-value)
--   ; Some other IANA-registered iCalendar parameter.
--
--   x-param     = x-name "=" param-value *("," param-value)
--   ; A non-standard, experimental parameter.
--
-- Applications MUST ignore x-param and iana-param values they don't
-- recognize.
-- @
--
-- Every parameter is kept in the content line, and properties only read
-- the ones they know, so unknown parameters are ignored and are dropped
-- when a property is parsed.

-- | Alternate Text Representation
--
-- [section 3.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.1)
--
-- @
-- Parameter Name:  ALTREP
--
-- Purpose:  To specify an alternate text representation for the
--    property value.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--   altrepparam = "ALTREP" "=" DQUOTE uri DQUOTE
--
-- Description:  This parameter specifies a URI that points to an
--    alternate representation for a textual property value.  A property
--    specifying this parameter MUST also include a value that reflects
--
--
--    the default representation of the text value.  The URI parameter
--    value MUST be specified in a quoted-string.
--
--       Note: While there is no restriction imposed on the URI schemes
--       allowed for this parameter, Content Identifier (CID) [RFC2392],
--       HTTP [RFC2616], and HTTPS [RFC2818] are the URI schemes most
--       commonly used by current implementations.
--
-- Example:
--
--     DESCRIPTION;ALTREP="CID:part3.msg.970415T083000@example.com":
--      Project XYZ Review Meeting will include the following agenda
--       items: (a) Market Overview\, (b) Finances\, (c) Project Man
--      agement
--
--    The "ALTREP" property parameter value might point to a "text/html"
--    content portion.
--
--     Content-Type:text/html
--     Content-Id:<part3.msg.970415T083000@example.com>
--
--     <html>
--       <head>
--        <title></title>
--       </head>
--       <body>
--         <p>
--           <b>Project XYZ Review Meeting</b> will include
--           the following agenda items:
--           <ol>
--             <li>Market Overview</li>
--             <li>Finances</li>
--             <li>Project Management</li>
--           </ol>
--         </p>
--       </body>
--     </html>
-- @
newtype AlternateTextRepresentation = AlternateTextRepresentation {unAlternateTextRepresentation :: URI}
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString)

instance Validity AlternateTextRepresentation

instance NFData AlternateTextRepresentation

instance IsParameter AlternateTextRepresentation where
  parameterName Proxy = "ALTREP"

  -- [section 3.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.1)
  --
  -- @
  -- altrepparam = "ALTREP" "=" DQUOTE uri DQUOTE
  -- @
  parameterP = quotedParamP $ \t -> case parseURI t of
    Nothing -> unfixableError $ ParameterParseErrorInvalidURI t
    Just uri -> pure $ AlternateTextRepresentation uri

  -- [section 3.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.1)
  --
  -- @
  -- altrepparam = "ALTREP" "=" DQUOTE uri DQUOTE
  -- @
  parameterB = quotedParamB $ renderURI . unAlternateTextRepresentation

-- | Common name
--
-- [section 3.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.2)
--
-- @
-- Parameter Name:  CN
--
-- Purpose:  To specify the common name to be associated with the
--    calendar user specified by the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--   cnparam    = "CN" "=" param-value
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  The parameter specifies the common name
--    to be associated with the calendar user specified by the property.
--    The parameter value is text.  The parameter value can be used for
--    display text to be associated with the calendar address specified
--    by the property.
--
-- Example:
--
--     ORGANIZER;CN="John Smith":mailto:jsmith@example.com
-- @
newtype CommonName = CommonName {unCommonName :: ParamValue}
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString)

instance Validity CommonName

instance NFData CommonName

instance IsParameter CommonName where
  parameterName Proxy = "CN"

  -- [section 3.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.2)
  --
  -- @
  -- cnparam    = "CN" "=" param-value
  -- @
  parameterP = pure . CommonName

  -- [section 3.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.2)
  --
  -- @
  -- cnparam    = "CN" "=" param-value
  -- @
  parameterB = unCommonName

-- | Calendar User Type
--
-- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
--
-- @
-- Parameter Name:  CUTYPE
--
-- Purpose:  To identify the type of calendar user specified by the
--    property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     cutypeparam        = "CUTYPE" "="
--                        ("INDIVIDUAL"   ; An individual
--                       / "GROUP"        ; A group of individuals
--                       / "RESOURCE"     ; A physical resource
--                       / "ROOM"         ; A room resource
--                       / "UNKNOWN"      ; Otherwise not known
--                       / x-name         ; Experimental type
--                       / iana-token)    ; Other IANA-registered
--                                        ; type
--     ; Default is INDIVIDUAL
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  The parameter identifies the type of
--    calendar user specified by the property.  If not specified on a
--    property that allows this parameter, the default is INDIVIDUAL.
--    Applications MUST treat x-name and iana-token values they don't
--    recognize the same way as they would the UNKNOWN value.
--
-- Example:
--
--     ATTENDEE;CUTYPE=GROUP:mailto:ietf-calsch@example.org
-- @
data CalendarUserType
  = -- | One person
    --
    -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
    --
    -- @
    -- ("INDIVIDUAL"   ; An individual
    -- @
    CalendarUserTypeIndividual
  | -- | A group of people
    --
    -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
    --
    -- @
    -- "GROUP"        ; A group of individuals
    -- @
    CalendarUserTypeGroup
  | -- | Something physical
    --
    -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
    --
    -- @
    -- "RESOURCE"     ; A physical resource
    -- @
    CalendarUserTypeResource
  | -- | A room
    --
    -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
    --
    -- @
    -- "ROOM"         ; A room resource
    -- @
    CalendarUserTypeRoom
  | -- | A calendar user of unknown type
    --
    -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
    --
    -- @
    -- "UNKNOWN"      ; Otherwise not known
    -- @
    CalendarUserTypeUnknown
  | -- | An x-name or iana-token that ical does not know, which applications
    -- treat as UNKNOWN.
    --
    -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
    --
    -- @
    -- Applications MUST treat x-name and iana-token values they don't
    -- recognize the same way as they would the UNKNOWN value.
    -- @
    CalendarUserTypeOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity CalendarUserType where
  validate = validateCalendarUserType

{-# ANN validateCalendarUserType ("DisableMutations" :: String) #-}
validateCalendarUserType :: CalendarUserType -> Validation
validateCalendarUserType cut =
  mconcat
    [ genericValidate cut,
      case cut of
        CalendarUserTypeIndividual -> valid
        CalendarUserTypeGroup -> valid
        CalendarUserTypeResource -> valid
        CalendarUserTypeRoom -> valid
        CalendarUserTypeUnknown -> valid
        CalendarUserTypeOther pv ->
          validateOtherToken
            (map parameterB [CalendarUserTypeIndividual, CalendarUserTypeGroup, CalendarUserTypeResource, CalendarUserTypeRoom, CalendarUserTypeUnknown])
            pv
    ]

instance NFData CalendarUserType

instance IsParameter CalendarUserType where
  parameterName Proxy = "CUTYPE"

  -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
  --
  -- @
  -- cutypeparam        = "CUTYPE" "="
  --                    ("INDIVIDUAL"   ; An individual
  --                   / "GROUP"        ; A group of individuals
  --                   / "RESOURCE"     ; A physical resource
  --                   / "ROOM"         ; A room resource
  --                   / "UNKNOWN"      ; Otherwise not known
  --                   / x-name         ; Experimental type
  --                   / iana-token)    ; Other IANA-registered
  --                                    ; type
  -- ; Default is INDIVIDUAL
  -- @
  parameterP =
    validUnquotedParameterP
      ( \pv -> case paramValueCI pv of
          "INDIVIDUAL" -> CalendarUserTypeIndividual
          "GROUP" -> CalendarUserTypeGroup
          "RESOURCE" -> CalendarUserTypeResource
          "ROOM" -> CalendarUserTypeRoom
          "UNKNOWN" -> CalendarUserTypeUnknown
          _ -> CalendarUserTypeOther pv
      )

  -- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
  --
  -- @
  -- cutypeparam        = "CUTYPE" "="
  --                    ("INDIVIDUAL"   ; An individual
  --                   / "GROUP"        ; A group of individuals
  --                   / "RESOURCE"     ; A physical resource
  --                   / "ROOM"         ; A room resource
  --                   / "UNKNOWN"      ; Otherwise not known
  --                   / x-name         ; Experimental type
  --                   / iana-token)    ; Other IANA-registered
  --                                    ; type
  -- ; Default is INDIVIDUAL
  -- @
  parameterB = \case
    CalendarUserTypeIndividual -> "INDIVIDUAL"
    CalendarUserTypeGroup -> "GROUP"
    CalendarUserTypeResource -> "RESOURCE"
    CalendarUserTypeRoom -> "ROOM"
    CalendarUserTypeUnknown -> "UNKNOWN"
    CalendarUserTypeOther pv -> pv

-- [section 3.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.3)
--
-- @
--     ; Default is INDIVIDUAL
-- @
defaultCalendarUserType :: CalendarUserType
defaultCalendarUserType = CalendarUserTypeIndividual

-- | Delegator
--
-- [section 3.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.4)
--
-- @
-- Parameter Name:  DELEGATED-FROM
--
-- Purpose:  To specify the calendar users that have delegated their
--    participation to the calendar user specified by the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     delfromparam       = "DELEGATED-FROM" "=" DQUOTE cal-address
--                           DQUOTE *("," DQUOTE cal-address DQUOTE)
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  This parameter specifies those calendar
--    users that have delegated their participation in a group-scheduled
--    event or to-do to the calendar user specified by the property.
--    The individual calendar address parameter values MUST each be
--    specified in a quoted-string.
--
-- Example:
--
--     ATTENDEE;DELEGATED-FROM="mailto:jsmith@example.com":mailto:
--      jdoe@example.com
-- @
newtype Delegator = Delegator {unDelegator :: CalAddress}
  deriving stock (Show, Eq, Ord, Generic)

instance Validity Delegator

instance NFData Delegator

instance IsParameter Delegator where
  parameterName Proxy = "DELEGATED-FROM"

  -- [section 3.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.4)
  --
  -- @
  -- delfromparam       = "DELEGATED-FROM" "=" DQUOTE cal-address
  --                       DQUOTE *("," DQUOTE cal-address DQUOTE)
  -- @
  parameterP = quotedParamP $ \t -> case parseCalAddress t of
    Nothing -> unfixableError $ ParameterParseErrorInvalidCalAddress t
    Just ca -> pure $ Delegator ca

  -- [section 3.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.4)
  --
  -- @
  -- delfromparam       = "DELEGATED-FROM" "=" DQUOTE cal-address
  --                       DQUOTE *("," DQUOTE cal-address DQUOTE)
  -- @
  parameterB = quotedParamB $ renderCalAddress . unDelegator

-- | Delegatee
--
-- [section 3.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.5)
--
-- @
-- Parameter Name:  DELEGATED-TO
--
-- Purpose:  To specify the calendar users to whom the calendar user
--    specified by the property has delegated participation.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     deltoparam = "DELEGATED-TO" "=" DQUOTE cal-address DQUOTE
--                  *("," DQUOTE cal-address DQUOTE)
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  This parameter specifies those calendar
--    users whom have been delegated participation in a group-scheduled
--    event or to-do by the calendar user specified by the property.
--    The individual calendar address parameter values MUST each be
--    specified in a quoted-string.
--
-- Example:
--
--     ATTENDEE;DELEGATED-TO="mailto:jdoe@example.com","mailto:jqpublic
--      @example.com":mailto:jsmith@example.com
-- @
newtype Delegatee = Delegatee {unDelegatee :: CalAddress}
  deriving stock (Show, Eq, Ord, Generic)

instance Validity Delegatee

instance NFData Delegatee

instance IsParameter Delegatee where
  parameterName Proxy = "DELEGATED-TO"

  -- [section 3.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.5)
  --
  -- @
  -- deltoparam = "DELEGATED-TO" "=" DQUOTE cal-address DQUOTE
  --              *("," DQUOTE cal-address DQUOTE)
  -- @
  parameterP = quotedParamP $ \t -> case parseCalAddress t of
    Nothing -> unfixableError $ ParameterParseErrorInvalidCalAddress t
    Just ca -> pure $ Delegatee ca

  -- [section 3.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.5)
  --
  -- @
  -- deltoparam = "DELEGATED-TO" "=" DQUOTE cal-address DQUOTE
  --              *("," DQUOTE cal-address DQUOTE)
  -- @
  parameterB = quotedParamB $ renderCalAddress . unDelegatee

-- | Directory Entry Reference
--
-- [section 3.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.6)
--
-- @
-- Parameter Name:  DIR
--
-- Purpose:  To specify reference to a directory entry associated with
--    the calendar user specified by the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     dirparam   = "DIR" "=" DQUOTE uri DQUOTE
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  The parameter specifies a reference to
--    the directory entry associated with the calendar user specified by
--    the property.  The parameter value is a URI.  The URI parameter
--    value MUST be specified in a quoted-string.
--
--       Note: While there is no restriction imposed on the URI schemes
--       allowed for this parameter, CID [RFC2392], DATA [RFC2397], FILE
--       [RFC1738], FTP [RFC1738], HTTP [RFC2616], HTTPS [RFC2818], LDAP
--       [RFC4516], and MID [RFC2392] are the URI schemes most commonly
--       used by current implementations.
--
-- Example:
--
--     ORGANIZER;DIR="ldap://example.com:6666/o=ABC%20Industries,
--      c=US???(cn=Jim%20Dolittle)":mailto:jimdo@example.com
-- @
newtype DirectoryEntryReference = DirectoryEntryReference {unDirectoryEntryReference :: URI}
  deriving stock (Show, Eq, Ord, Generic)

instance Validity DirectoryEntryReference

instance NFData DirectoryEntryReference

instance IsParameter DirectoryEntryReference where
  parameterName Proxy = "DIR"

  -- [section 3.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.6)
  --
  -- @
  -- dirparam   = "DIR" "=" DQUOTE uri DQUOTE
  -- @
  parameterP = quotedParamP $ \t -> case parseURI t of
    Nothing -> unfixableError $ ParameterParseErrorInvalidURI t
    Just ca -> pure $ DirectoryEntryReference ca

  -- [section 3.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.6)
  --
  -- @
  -- dirparam   = "DIR" "=" DQUOTE uri DQUOTE
  -- @
  parameterB = quotedParamB $ renderURI . unDirectoryEntryReference

-- | Inline Encoding
--
-- [section 3.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.7)
--
-- @
-- Parameter Name:  ENCODING
--
-- Purpose:  To specify an alternate inline encoding for the property
--    value.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--
--     encodingparam      = "ENCODING" "="
--                        ( "8BIT"
--        ; "8bit" text encoding is defined in [RFC2045]
--                        / "BASE64"
--        ; "BASE64" binary encoding format is defined in [RFC4648]
--                        )
--
-- Description:  This property parameter identifies the inline encoding
--    used in a property value.  The default encoding is "8BIT",
--    corresponding to a property value consisting of text.  The
--    "BASE64" encoding type corresponds to a property value encoded
--    using the "BASE64" encoding defined in [RFC2045].
--
--    If the value type parameter is ";VALUE=BINARY", then the inline
--    encoding parameter MUST be specified with the value
--    ";ENCODING=BASE64".
--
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
-- [Erratum 2495](https://www.rfc-editor.org/errata/eid2495)
--
-- @
-- It should say:
--
-- Description: This property parameter identifies the inline encoding
--     used in a property value.  The default encoding is "8BIT",
--     corresponding to a property value consisting of text.  The
--     "BASE64" encoding type corresponds to a property value encoded
--     using the "BASE64" encoding defined in [RFC4648].
--                                             ^^^^^^^
-- @
data Encoding
  = -- | Text as it is
    --
    -- [section 3.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.7)
    --
    -- @
    -- "8BIT"
    -- ; "8bit" text encoding is defined in [RFC2045]
    -- @
    Encoding8Bit
  | -- | Binary data in base64
    --
    -- [section 3.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.7)
    --
    -- @
    -- "BASE64"
    -- ; "BASE64" binary encoding format is defined in [RFC4648]
    -- @
    EncodingBase64
  deriving stock (Show, Eq, Ord, Generic)

instance Validity Encoding

instance NFData Encoding

instance IsParameter Encoding where
  parameterName Proxy = "ENCODING"

  -- [section 3.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.7)
  --
  -- @
  -- encodingparam      = "ENCODING" "="
  --                    ( "8BIT"
  --    ; "8bit" text encoding is defined in [RFC2045]
  --                    / "BASE64"
  --    ; "BASE64" binary encoding format is defined in [RFC4648]
  --                    )
  -- @
  parameterP quoted =
    infallible (unquotedParameterValueP (parameterName (Proxy :: Proxy Encoding)) quoted) >>= \case
      "8BIT" -> pure Encoding8Bit
      "BASE64" -> pure EncodingBase64
      pv -> unfixableError $ ParameterParseErrorUnknownEncoding pv

  -- [section 3.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.7)
  --
  -- @
  -- encodingparam      = "ENCODING" "="
  --                    ( "8BIT"
  --    ; "8bit" text encoding is defined in [RFC2045]
  --                    / "BASE64"
  --    ; "BASE64" binary encoding format is defined in [RFC4648]
  --                    )
  -- @
  parameterB = \case
    Encoding8Bit -> "8BIT"
    EncodingBase64 -> "BASE64"

defaultEncoding :: Encoding
defaultEncoding = Encoding8Bit

-- | Format Type
--
-- [section 3.2.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.8)
--
-- @
-- Parameter Name:  FMTTYPE
--
-- Purpose:  To specify the content type of a referenced object.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     fmttypeparam = "FMTTYPE" "=" type-name "/" subtype-name
--                    ; Where "type-name" and "subtype-name" are
--                    ; defined in Section 4.2 of [RFC4288].
--
-- Description:  This parameter can be specified on properties that are
--    used to reference an object.  The parameter specifies the media
--    type [RFC4288] of the referenced object.  For example, on the
--    "ATTACH" property, an FTP type URI value does not, by itself,
--    necessarily convey the type of content associated with the
--    resource.  The parameter value MUST be the text for either an
--    IANA-registered media type or a non-standard media type.
--
-- Example:
--
--     ATTACH;FMTTYPE=application/msword:ftp://example.com/pub/docs/
--      agenda.doc
-- @
data FormatType = FormatType
  { formatTypeName :: !RegName,
    formatTypeSubtypeName :: !RegName
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity FormatType

instance NFData FormatType

instance IsParameter FormatType where
  parameterName Proxy = "FMTTYPE"

  -- fmttypeparam = "FMTTYPE" "=" type-name "/" subtype-name
  --
  -- [section 3.2.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.8)
  --
  -- @
  -- fmttypeparam = "FMTTYPE" "=" type-name "/" subtype-name
  --                ; Where "type-name" and "subtype-name" are
  --                ; defined in Section 4.2 of [RFC4288].
  -- @
  parameterP quoted = do
    pv <- infallible $ unquotedParameterValueP (parameterName (Proxy :: Proxy FormatType)) quoted
    case T.splitOn "/" (CI.original (paramValueCI pv)) of
      [typeName, subtypeName] -> do
        let formatType =
              FormatType
                { formatTypeName = RegName (CI.mk typeName),
                  formatTypeSubtypeName = RegName (CI.mk subtypeName)
                }
        if isValid formatType
          then pure formatType
          else unfixableError $ ParameterParseErrorInvalidValue pv
      _ -> unfixableError $ ParameterParseErrorInvalidValue pv

  -- [section 3.2.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.8)
  --
  -- @
  -- fmttypeparam = "FMTTYPE" "=" type-name "/" subtype-name
  --                ; Where "type-name" and "subtype-name" are
  --                ; defined in Section 4.2 of [RFC4288].
  -- @
  parameterB (FormatType typeName subtypeName) =
    ciToParamValue $
      CI.mk $
        T.intercalate "/" [CI.original (unRegName typeName), CI.original (unRegName subtypeName)]

-- | @reg-name = 1*127reg-name-chars@, from section 4.2 of RFC 4288, which
-- compares media types case-insensitively.
--
-- [RFC 4288 section 4.2](https://datatracker.ietf.org/doc/html/rfc4288#section-4.2)
--
-- @
-- tree.  Both type and subtype names are case-insensitive.
-- @
--
-- [RFC 4288 section 4.2](https://datatracker.ietf.org/doc/html/rfc4288#section-4.2)
--
-- @
-- reg-name = 1*127reg-name-chars
-- reg-name-chars = ALPHA / DIGIT / "!" /
--                 "#" / "$" / "&" / "." /
--                 "+" / "-" / "^" / "_"
-- @
newtype RegName = RegName {unRegName :: CI.CI Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity RegName where
  validate = validateRegName

{-# ANN validateRegName ("DisableMutations" :: String) #-}
validateRegName :: RegName -> Validation
validateRegName regName =
  mconcat
    [ genericValidate regName,
      declare "The name has from 1 to 127 characters" $
        T.length (CI.original (unRegName regName)) >= 1 && T.length (CI.original (unRegName regName)) <= 127,
      decorateText (CI.original (unRegName regName)) $ \c ->
        declare "The character is a reg-name-char" $ isRegNameChar c
    ]

instance NFData RegName

isRegNameChar :: Char -> Bool
isRegNameChar c =
  Char.isAsciiUpper c || Char.isAsciiLower c || Char.isDigit c || c `elem` ("!#$&.+-^_" :: String)

-- | Free/Busy Time Type
--
-- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
--
-- @
-- Parameter Name:  FBTYPE
--
-- Purpose:  To specify the free or busy time type.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     fbtypeparam        = "FBTYPE" "=" ("FREE" / "BUSY"
--                        / "BUSY-UNAVAILABLE" / "BUSY-TENTATIVE"
--                        / x-name
--              ; Some experimental iCalendar free/busy type.
--                        / iana-token)
--              ; Some other IANA-registered iCalendar free/busy type.
--
-- Description:  This parameter specifies the free or busy time type.
--    The value FREE indicates that the time interval is free for
--    scheduling.  The value BUSY indicates that the time interval is
--    busy because one or more events have been scheduled for that
--    interval.  The value BUSY-UNAVAILABLE indicates that the time
--    interval is busy and that the interval can not be scheduled.  The
--    value BUSY-TENTATIVE indicates that the time interval is busy
--    because one or more events have been tentatively scheduled for
--    that interval.  If not specified on a property that allows this
--    parameter, the default is BUSY.  Applications MUST treat x-name
--    and iana-token values they don't recognize the same way as they
--    would the BUSY value.
--
-- Example:  The following is an example of this parameter on a
--    "FREEBUSY" property.
--
--     FREEBUSY;FBTYPE=BUSY:19980415T133000Z/19980415T170000Z
-- @
data FreeBusyTimeType
  = -- | Nothing is scheduled
    --
    -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
    --
    -- @
    -- The value FREE indicates that the time interval is free for
    -- scheduling.
    -- @
    FreeBusyTimeTypeFree
  | -- | Something is scheduled
    --
    -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
    --
    -- @
    -- The value BUSY indicates that the time interval is
    -- busy because one or more events have been scheduled for that
    -- interval.
    -- @
    FreeBusyTimeTypeBusy
  | -- | Nothing can be scheduled
    --
    -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
    --
    -- @
    -- The value BUSY-UNAVAILABLE indicates that the time
    -- interval is busy and that the interval can not be scheduled.
    -- @
    FreeBusyTimeTypeBusyUnavailable
  | -- | Something is tentatively scheduled
    --
    -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
    --
    -- @
    -- The
    -- value BUSY-TENTATIVE indicates that the time interval is busy
    -- because one or more events have been tentatively scheduled for
    -- that interval.
    -- @
    FreeBusyTimeTypeBusyTentative
  | -- | An x-name or iana-token that ical does not know, which applications
    -- treat as BUSY.
    --
    -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
    --
    -- @
    -- Applications MUST treat x-name
    -- and iana-token values they don't recognize the same way as they
    -- would the BUSY value.
    -- @
    FreeBusyTimeTypeOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity FreeBusyTimeType where
  validate = validateFreeBusyTimeType

{-# ANN validateFreeBusyTimeType ("DisableMutations" :: String) #-}
validateFreeBusyTimeType :: FreeBusyTimeType -> Validation
validateFreeBusyTimeType fbt =
  mconcat
    [ genericValidate fbt,
      case fbt of
        FreeBusyTimeTypeFree -> valid
        FreeBusyTimeTypeBusy -> valid
        FreeBusyTimeTypeBusyUnavailable -> valid
        FreeBusyTimeTypeBusyTentative -> valid
        FreeBusyTimeTypeOther pv ->
          validateOtherToken
            (map parameterB [FreeBusyTimeTypeFree, FreeBusyTimeTypeBusy, FreeBusyTimeTypeBusyUnavailable, FreeBusyTimeTypeBusyTentative])
            pv
    ]

instance NFData FreeBusyTimeType

instance IsParameter FreeBusyTimeType where
  parameterName Proxy = "FBTYPE"

  -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
  --
  -- @
  -- fbtypeparam        = "FBTYPE" "=" ("FREE" / "BUSY"
  --                    / "BUSY-UNAVAILABLE" / "BUSY-TENTATIVE"
  --                    / x-name
  --          ; Some experimental iCalendar free/busy type.
  --                    / iana-token)
  --          ; Some other IANA-registered iCalendar free/busy type.
  -- @
  parameterP =
    validUnquotedParameterP
      ( \pv -> case paramValueCI pv of
          "FREE" -> FreeBusyTimeTypeFree
          "BUSY" -> FreeBusyTimeTypeBusy
          "BUSY-UNAVAILABLE" -> FreeBusyTimeTypeBusyUnavailable
          "BUSY-TENTATIVE" -> FreeBusyTimeTypeBusyTentative
          _ -> FreeBusyTimeTypeOther pv
      )

  -- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
  --
  -- @
  -- fbtypeparam        = "FBTYPE" "=" ("FREE" / "BUSY"
  --                    / "BUSY-UNAVAILABLE" / "BUSY-TENTATIVE"
  --                    / x-name
  --          ; Some experimental iCalendar free/busy type.
  --                    / iana-token)
  --          ; Some other IANA-registered iCalendar free/busy type.
  -- @
  parameterB = \case
    FreeBusyTimeTypeFree -> "FREE"
    FreeBusyTimeTypeBusy -> "BUSY"
    FreeBusyTimeTypeBusyUnavailable -> "BUSY-UNAVAILABLE"
    FreeBusyTimeTypeBusyTentative -> "BUSY-TENTATIVE"
    FreeBusyTimeTypeOther pv -> pv

-- [section 3.2.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.9)
--
-- @
-- If not specified on a property that allows this parameter, the default is BUSY.
-- @
defaultFreeBusyTimeType :: FreeBusyTimeType
defaultFreeBusyTimeType = FreeBusyTimeTypeBusy

-- | Language
--
-- [section 3.2.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.10)
--
-- @
--
-- Parameter Name:  LANGUAGE
--
-- Purpose:  To specify the language for text values in a property or
--    property parameter.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     languageparam = "LANGUAGE" "=" language
--
--     language = Language-Tag
--                ; As defined in [RFC5646].
--
-- Description:  This parameter identifies the language of the text in
--    the property value and of all property parameter values of the
--    property.  The value of the "LANGUAGE" property parameter is that
--    defined in [RFC5646].
--
--    For transport in a MIME entity, the Content-Language header field
--    can be used to set the default language for the entire body part.
--    Otherwise, no default language is assumed.
--
-- Example:  The following are examples of this parameter on the
--    "SUMMARY" and "LOCATION" properties:
--
--     SUMMARY;LANGUAGE=en-US:Company Holiday Party
--
--     LOCATION;LANGUAGE=en:Germany
--
--     LOCATION;LANGUAGE=no:Tyskland
-- @
newtype Language
  = -- The spec gives this a language tag from RFC 5646, which is kept as it was
  -- written, without parsing it.
  --
  -- [section 3.2.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.10)
  --
  -- @
  -- language = Language-Tag
  --            ; As defined in [RFC5646].
  -- @
  --
  -- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
  --
  -- @
  -- Language-Tag  = langtag             ; normal language tags
  --               / privateuse          ; private use tag
  --               / grandfathered       ; grandfathered tags
  -- @
  Language {unLanguage :: ParamValue}
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString)

instance Validity Language

instance NFData Language

instance IsParameter Language where
  parameterName Proxy = "LANGUAGE"

  -- [section 3.2.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.10)
  --
  -- @
  -- languageparam = "LANGUAGE" "=" language
  --
  -- language = Language-Tag
  --            ; As defined in [RFC5646].
  -- @
  parameterP = pure . Language

  -- [section 3.2.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.10)
  --
  -- @
  -- languageparam = "LANGUAGE" "=" language
  --
  -- language = Language-Tag
  --            ; As defined in [RFC5646].
  -- @
  parameterB = unLanguage

-- | Which language this is, whatever the case or the quotes of its tag.
--
-- RFC 5646 section 2.1.1 makes language tags case-insensitive, so unlike in
-- other parameter values, quotes do not make the case matter.
--
-- [RFC 5646 section 2.1.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1.1)
--
-- @
-- At all times, language tags and their subtags, including private use
-- and extensions, are to be treated as case insensitive: there exist
-- conventions for the capitalization of some of the subtags, but these
-- MUST NOT be taken to carry meaning.
-- @
languageTag :: Language -> CI Text
languageTag = paramValueCI . unLanguage

-- | Group or List Membership
--
-- [section 3.2.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.11)
--
-- @
-- Parameter Name:  MEMBER
--
-- Purpose:  To specify the group or list membership of the calendar
--    user specified by the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     memberparam        = "MEMBER" "=" DQUOTE cal-address DQUOTE
--                          *("," DQUOTE cal-address DQUOTE)
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  The parameter identifies the groups or
--    list membership for the calendar user specified by the property.
--    The parameter value is either a single calendar address in a
--    quoted-string or a COMMA-separated list of calendar addresses,
--    each in a quoted-string.  The individual calendar address
--    parameter values MUST each be specified in a quoted-string.
--
-- Example:
--
--     ATTENDEE;MEMBER="mailto:ietf-calsch@example.org":mailto:
--      jsmith@example.com
--
--     ATTENDEE;MEMBER="mailto:projectA@example.com","mailto:pr
--      ojectB@example.com":mailto:janedoe@example.com
-- @
newtype Membership = Membership {unMembership :: CalAddress}
  deriving stock (Show, Eq, Ord, Generic)

instance Validity Membership

instance NFData Membership

instance IsParameter Membership where
  parameterName Proxy = "MEMBER"

  -- [section 3.2.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.11)
  --
  -- @
  -- memberparam        = "MEMBER" "=" DQUOTE cal-address DQUOTE
  --                      *("," DQUOTE cal-address DQUOTE)
  -- @
  parameterP = quotedParamP $ \t -> case parseCalAddress t of
    Nothing -> unfixableError $ ParameterParseErrorInvalidCalAddress t
    Just ca -> pure $ Membership ca

  -- [section 3.2.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.11)
  --
  -- @
  -- memberparam        = "MEMBER" "=" DQUOTE cal-address DQUOTE
  --                      *("," DQUOTE cal-address DQUOTE)
  -- @
  parameterB = quotedParamB $ renderCalAddress . unMembership

-- | The participation status of an attendee of an event
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- Parameter Name:  PARTSTAT
--
-- Purpose:  To specify the participation status for the calendar user
--    specified by the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     partstatparam    = "PARTSTAT" "="
--                       (partstat-event
--                      / partstat-todo
--                      / partstat-jour)
--
--     partstat-event   = ("NEEDS-ACTION"    ; Event needs action
--                      / "ACCEPTED"         ; Event accepted
--                      / "DECLINED"         ; Event declined
--                      / "TENTATIVE"        ; Event tentatively
--                                           ; accepted
--                      / "DELEGATED"        ; Event delegated
--                      / x-name             ; Experimental status
--                      / iana-token)        ; Other IANA-registered
--                                           ; status
--     ; These are the participation statuses for a "VEVENT".
--     ; Default is NEEDS-ACTION.
--
--     partstat-todo    = ("NEEDS-ACTION"    ; To-do needs action
--                      / "ACCEPTED"         ; To-do accepted
--                      / "DECLINED"         ; To-do declined
--                      / "TENTATIVE"        ; To-do tentatively
--                                           ; accepted
--                      / "DELEGATED"        ; To-do delegated
--                      / "COMPLETED"        ; To-do completed
--                                           ; COMPLETED property has
--                                           ; DATE-TIME completed
--                      / "IN-PROCESS"       ; To-do in process of
--                                           ; being completed
--                      / x-name             ; Experimental status
--                      / iana-token)        ; Other IANA-registered
--                                           ; status
--     ; These are the participation statuses for a "VTODO".
--     ; Default is NEEDS-ACTION.
--
--
--
--     partstat-jour    = ("NEEDS-ACTION"    ; Journal needs action
--                      / "ACCEPTED"         ; Journal accepted
--                      / "DECLINED"         ; Journal declined
--                      / x-name             ; Experimental status
--                      / iana-token)        ; Other IANA-registered
--                                           ; status
--     ; These are the participation statuses for a "VJOURNAL".
--     ; Default is NEEDS-ACTION.
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  The parameter identifies the
--    participation status for the calendar user specified by the
--    property value.  The parameter values differ depending on whether
--    they are associated with a group-scheduled "VEVENT", "VTODO", or
--    "VJOURNAL".  The values MUST match one of the values allowed for
--    the given calendar component.  If not specified on a property that
--    allows this parameter, the default value is NEEDS-ACTION.
--    Applications MUST treat x-name and iana-token values they don't
--    recognize the same way as they would the NEEDS-ACTION value.
--
-- Example:
--
--     ATTENDEE;PARTSTAT=DECLINED:mailto:jsmith@example.com
-- @
data EventParticipationStatus
  = -- | The calendar user still has to respond
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- ("NEEDS-ACTION"    ; Event needs action
    -- @
    EventParticipationStatusNeedsAction
  | -- | The calendar user has accepted
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "ACCEPTED"         ; Event accepted
    -- @
    EventParticipationStatusAccepted
  | -- | The calendar user has declined
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "DECLINED"         ; Event declined
    -- @
    EventParticipationStatusDeclined
  | -- | The calendar user has tentatively accepted
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "TENTATIVE"        ; Event tentatively
    --                    ; accepted
    -- @
    EventParticipationStatusTentative
  | -- | The calendar user has delegated to someone else
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "DELEGATED"        ; Event delegated
    -- @
    EventParticipationStatusDelegated
  | -- | An x-name or iana-token that ical does not know, which applications treat
    -- as NEEDS-ACTION.
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- Applications MUST treat x-name and iana-token values they don't
    -- recognize the same way as they would the NEEDS-ACTION value.
    -- @
    EventParticipationStatusOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity EventParticipationStatus where
  validate = validateEventParticipationStatus

{-# ANN validateEventParticipationStatus ("DisableMutations" :: String) #-}
validateEventParticipationStatus :: EventParticipationStatus -> Validation
validateEventParticipationStatus ps =
  mconcat
    [ genericValidate ps,
      case ps of
        EventParticipationStatusNeedsAction -> valid
        EventParticipationStatusAccepted -> valid
        EventParticipationStatusDeclined -> valid
        EventParticipationStatusTentative -> valid
        EventParticipationStatusDelegated -> valid
        EventParticipationStatusOther pv -> validateOtherToken knownParticipationStatusValues pv
    ]

instance NFData EventParticipationStatus

instance IsParameter EventParticipationStatus where
  parameterName Proxy = "PARTSTAT"

  -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
  --
  -- @
  -- partstatparam    = "PARTSTAT" "="
  --                   (partstat-event
  --                  / partstat-todo
  --                  / partstat-jour)
  --
  -- partstat-event   = ("NEEDS-ACTION"    ; Event needs action
  --                  / "ACCEPTED"         ; Event accepted
  --                  / "DECLINED"         ; Event declined
  --                  / "TENTATIVE"        ; Event tentatively
  --                                       ; accepted
  --                  / "DELEGATED"        ; Event delegated
  --                  / x-name             ; Experimental status
  --                  / iana-token)        ; Other IANA-registered
  --                                       ; status
  -- ; These are the participation statuses for a "VEVENT".
  -- ; Default is NEEDS-ACTION.
  -- @
  parameterP pv = do
    unquoted <- infallible $ unquotedParameterValueP (parameterName (Proxy :: Proxy EventParticipationStatus)) pv
    known <- infallible $ omitParticipationStatusOfAnotherComponentP ["COMPLETED", "IN-PROCESS"] unquoted
    flip validParameterP known $ \value -> case paramValueCI value of
      "NEEDS-ACTION" -> EventParticipationStatusNeedsAction
      "ACCEPTED" -> EventParticipationStatusAccepted
      "DECLINED" -> EventParticipationStatusDeclined
      "TENTATIVE" -> EventParticipationStatusTentative
      "DELEGATED" -> EventParticipationStatusDelegated
      _ -> EventParticipationStatusOther value

  -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
  --
  -- @
  -- partstatparam    = "PARTSTAT" "="
  --                   (partstat-event
  --                  / partstat-todo
  --                  / partstat-jour)
  --
  -- partstat-event   = ("NEEDS-ACTION"    ; Event needs action
  --                  / "ACCEPTED"         ; Event accepted
  --                  / "DECLINED"         ; Event declined
  --                  / "TENTATIVE"        ; Event tentatively
  --                                       ; accepted
  --                  / "DELEGATED"        ; Event delegated
  --                  / x-name             ; Experimental status
  --                  / iana-token)        ; Other IANA-registered
  --                                       ; status
  -- ; These are the participation statuses for a "VEVENT".
  -- ; Default is NEEDS-ACTION.
  -- @
  parameterB = \case
    EventParticipationStatusNeedsAction -> "NEEDS-ACTION"
    EventParticipationStatusAccepted -> "ACCEPTED"
    EventParticipationStatusDeclined -> "DECLINED"
    EventParticipationStatusTentative -> "TENTATIVE"
    EventParticipationStatusDelegated -> "DELEGATED"
    EventParticipationStatusOther pv -> pv

-- | Default participation status of an attendee of an event
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- ; These are the participation statuses for a "VEVENT".
-- ; Default is NEEDS-ACTION.
-- @
defaultEventParticipationStatus :: EventParticipationStatus
defaultEventParticipationStatus = EventParticipationStatusNeedsAction

-- | The participation status of an attendee of a to-do
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- partstat-todo    = ("NEEDS-ACTION"    ; To-do needs action
--                  / "ACCEPTED"         ; To-do accepted
--                  / "DECLINED"         ; To-do declined
--                  / "TENTATIVE"        ; To-do tentatively
--                                       ; accepted
--                  / "DELEGATED"        ; To-do delegated
--                  / "COMPLETED"        ; To-do completed
--                                       ; COMPLETED property has
--                                       ; DATE-TIME completed
--                  / "IN-PROCESS"       ; To-do in process of
--                                       ; being completed
--                  / x-name             ; Experimental status
--                  / iana-token)        ; Other IANA-registered
--                                       ; status
-- ; These are the participation statuses for a "VTODO".
-- ; Default is NEEDS-ACTION.
-- @
data TodoParticipationStatus
  = -- | The calendar user still has to respond
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- ("NEEDS-ACTION"    ; To-do needs action
    -- @
    TodoParticipationStatusNeedsAction
  | -- | The calendar user has accepted
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "ACCEPTED"         ; To-do accepted
    -- @
    TodoParticipationStatusAccepted
  | -- | The calendar user has declined
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "DECLINED"         ; To-do declined
    -- @
    TodoParticipationStatusDeclined
  | -- | The calendar user has tentatively accepted
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "TENTATIVE"        ; To-do tentatively
    --                    ; accepted
    -- @
    TodoParticipationStatusTentative
  | -- | The calendar user has delegated to someone else
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "DELEGATED"        ; To-do delegated
    -- @
    TodoParticipationStatusDelegated
  | -- | The calendar user has completed the to-do
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "COMPLETED"        ; To-do completed
    --                    ; COMPLETED property has
    --                    ; DATE-TIME completed
    -- @
    TodoParticipationStatusCompleted
  | -- | The calendar user is working on the to-do
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "IN-PROCESS"       ; To-do in process of
    --                    ; being completed
    -- @
    TodoParticipationStatusInProcess
  | -- | An x-name or iana-token that ical does not know, which applications treat
    -- as NEEDS-ACTION.
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- Applications MUST treat x-name and iana-token values they don't
    -- recognize the same way as they would the NEEDS-ACTION value.
    -- @
    TodoParticipationStatusOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity TodoParticipationStatus where
  validate = validateTodoParticipationStatus

{-# ANN validateTodoParticipationStatus ("DisableMutations" :: String) #-}
validateTodoParticipationStatus :: TodoParticipationStatus -> Validation
validateTodoParticipationStatus ps =
  mconcat
    [ genericValidate ps,
      case ps of
        TodoParticipationStatusNeedsAction -> valid
        TodoParticipationStatusAccepted -> valid
        TodoParticipationStatusDeclined -> valid
        TodoParticipationStatusTentative -> valid
        TodoParticipationStatusDelegated -> valid
        TodoParticipationStatusCompleted -> valid
        TodoParticipationStatusInProcess -> valid
        TodoParticipationStatusOther pv -> validateOtherToken knownParticipationStatusValues pv
    ]

instance NFData TodoParticipationStatus

instance IsParameter TodoParticipationStatus where
  parameterName Proxy = "PARTSTAT"

  -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
  --
  -- @
  -- partstatparam    = "PARTSTAT" "="
  --                   (partstat-event
  --                  / partstat-todo
  --                  / partstat-jour)
  -- [...]
  -- partstat-todo    = ("NEEDS-ACTION"    ; To-do needs action
  --                  / "ACCEPTED"         ; To-do accepted
  --                  / "DECLINED"         ; To-do declined
  --                  / "TENTATIVE"        ; To-do tentatively
  --                                       ; accepted
  --                  / "DELEGATED"        ; To-do delegated
  --                  / "COMPLETED"        ; To-do completed
  --                                       ; COMPLETED property has
  --                                       ; DATE-TIME completed
  --                  / "IN-PROCESS"       ; To-do in process of
  --                                       ; being completed
  --                  / x-name             ; Experimental status
  --                  / iana-token)        ; Other IANA-registered
  --                                       ; status
  -- ; These are the participation statuses for a "VTODO".
  -- ; Default is NEEDS-ACTION.
  -- @
  parameterP =
    validUnquotedParameterP $ \pv -> case paramValueCI pv of
      "NEEDS-ACTION" -> TodoParticipationStatusNeedsAction
      "ACCEPTED" -> TodoParticipationStatusAccepted
      "DECLINED" -> TodoParticipationStatusDeclined
      "TENTATIVE" -> TodoParticipationStatusTentative
      "DELEGATED" -> TodoParticipationStatusDelegated
      "COMPLETED" -> TodoParticipationStatusCompleted
      "IN-PROCESS" -> TodoParticipationStatusInProcess
      _ -> TodoParticipationStatusOther pv

  -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
  --
  -- @
  -- partstatparam    = "PARTSTAT" "="
  --                   (partstat-event
  --                  / partstat-todo
  --                  / partstat-jour)
  -- [...]
  -- partstat-todo    = ("NEEDS-ACTION"    ; To-do needs action
  --                  / "ACCEPTED"         ; To-do accepted
  --                  / "DECLINED"         ; To-do declined
  --                  / "TENTATIVE"        ; To-do tentatively
  --                                       ; accepted
  --                  / "DELEGATED"        ; To-do delegated
  --                  / "COMPLETED"        ; To-do completed
  --                                       ; COMPLETED property has
  --                                       ; DATE-TIME completed
  --                  / "IN-PROCESS"       ; To-do in process of
  --                                       ; being completed
  --                  / x-name             ; Experimental status
  --                  / iana-token)        ; Other IANA-registered
  --                                       ; status
  -- ; These are the participation statuses for a "VTODO".
  -- ; Default is NEEDS-ACTION.
  -- @
  parameterB = \case
    TodoParticipationStatusNeedsAction -> "NEEDS-ACTION"
    TodoParticipationStatusAccepted -> "ACCEPTED"
    TodoParticipationStatusDeclined -> "DECLINED"
    TodoParticipationStatusTentative -> "TENTATIVE"
    TodoParticipationStatusDelegated -> "DELEGATED"
    TodoParticipationStatusCompleted -> "COMPLETED"
    TodoParticipationStatusInProcess -> "IN-PROCESS"
    TodoParticipationStatusOther pv -> pv

-- | Default participation status of an attendee of a to-do
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- ; These are the participation statuses for a "VTODO".
-- ; Default is NEEDS-ACTION.
-- @
defaultTodoParticipationStatus :: TodoParticipationStatus
defaultTodoParticipationStatus = TodoParticipationStatusNeedsAction

-- | The participation status of an attendee of a journal entry
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- partstat-jour    = ("NEEDS-ACTION"    ; Journal needs action
--                  / "ACCEPTED"         ; Journal accepted
--                  / "DECLINED"         ; Journal declined
--                  / x-name             ; Experimental status
--                  / iana-token)        ; Other IANA-registered
--                                       ; status
-- ; These are the participation statuses for a "VJOURNAL".
-- ; Default is NEEDS-ACTION.
-- @
data JournalParticipationStatus
  = -- | The calendar user still has to respond
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- ("NEEDS-ACTION"    ; Journal needs action
    -- @
    JournalParticipationStatusNeedsAction
  | -- | The calendar user has accepted
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "ACCEPTED"         ; Journal accepted
    -- @
    JournalParticipationStatusAccepted
  | -- | The calendar user has declined
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- "DECLINED"         ; Journal declined
    -- @
    JournalParticipationStatusDeclined
  | -- | An x-name or iana-token that ical does not know, which applications treat
    -- as NEEDS-ACTION.
    --
    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- Applications MUST treat x-name and iana-token values they don't
    -- recognize the same way as they would the NEEDS-ACTION value.
    -- @
    JournalParticipationStatusOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity JournalParticipationStatus where
  validate = validateJournalParticipationStatus

{-# ANN validateJournalParticipationStatus ("DisableMutations" :: String) #-}
validateJournalParticipationStatus :: JournalParticipationStatus -> Validation
validateJournalParticipationStatus ps =
  mconcat
    [ genericValidate ps,
      case ps of
        JournalParticipationStatusNeedsAction -> valid
        JournalParticipationStatusAccepted -> valid
        JournalParticipationStatusDeclined -> valid
        JournalParticipationStatusOther pv -> validateOtherToken knownParticipationStatusValues pv
    ]

instance NFData JournalParticipationStatus

instance IsParameter JournalParticipationStatus where
  parameterName Proxy = "PARTSTAT"

  -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
  --
  -- @
  -- partstatparam    = "PARTSTAT" "="
  --                   (partstat-event
  --                  / partstat-todo
  --                  / partstat-jour)
  -- [...]
  -- partstat-jour    = ("NEEDS-ACTION"    ; Journal needs action
  --                  / "ACCEPTED"         ; Journal accepted
  --                  / "DECLINED"         ; Journal declined
  --                  / x-name             ; Experimental status
  --                  / iana-token)        ; Other IANA-registered
  --                                       ; status
  -- ; These are the participation statuses for a "VJOURNAL".
  -- ; Default is NEEDS-ACTION.
  -- @
  parameterP pv = do
    unquoted <- infallible $ unquotedParameterValueP (parameterName (Proxy :: Proxy JournalParticipationStatus)) pv
    known <- infallible $ omitParticipationStatusOfAnotherComponentP ["TENTATIVE", "DELEGATED", "COMPLETED", "IN-PROCESS"] unquoted
    flip validParameterP known $ \value -> case paramValueCI value of
      "NEEDS-ACTION" -> JournalParticipationStatusNeedsAction
      "ACCEPTED" -> JournalParticipationStatusAccepted
      "DECLINED" -> JournalParticipationStatusDeclined
      _ -> JournalParticipationStatusOther value

  -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
  --
  -- @
  -- partstatparam    = "PARTSTAT" "="
  --                   (partstat-event
  --                  / partstat-todo
  --                  / partstat-jour)
  -- [...]
  -- partstat-jour    = ("NEEDS-ACTION"    ; Journal needs action
  --                  / "ACCEPTED"         ; Journal accepted
  --                  / "DECLINED"         ; Journal declined
  --                  / x-name             ; Experimental status
  --                  / iana-token)        ; Other IANA-registered
  --                                       ; status
  -- ; These are the participation statuses for a "VJOURNAL".
  -- ; Default is NEEDS-ACTION.
  -- @
  parameterB = \case
    JournalParticipationStatusNeedsAction -> "NEEDS-ACTION"
    JournalParticipationStatusAccepted -> "ACCEPTED"
    JournalParticipationStatusDeclined -> "DECLINED"
    JournalParticipationStatusOther pv -> pv

-- | Default participation status of an attendee of a journal entry
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- ; These are the participation statuses for a "VJOURNAL".
-- ; Default is NEEDS-ACTION.
-- @
defaultJournalParticipationStatus :: JournalParticipationStatus
defaultJournalParticipationStatus = JournalParticipationStatusNeedsAction

-- | The participation statuses that the grammar of any component names
--
-- The @iana-token@ of one component is not for the values of another one.
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- The parameter values differ depending on whether
-- they are associated with a group-scheduled "VEVENT", "VTODO", or
-- "VJOURNAL".  The values MUST match one of the values allowed for
-- the given calendar component.
-- @
knownParticipationStatusValues :: [ParamValue]
knownParticipationStatusValues =
  ["NEEDS-ACTION", "ACCEPTED", "DECLINED", "TENTATIVE", "DELEGATED", "COMPLETED", "IN-PROCESS"]

-- | Leave out a status that only other components can have, which means the
-- default
--
-- That does not guess what the attendee would have answered.
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- partstatparam    = "PARTSTAT" "="
--                   (partstat-event
--                  / partstat-todo
--                  / partstat-jour)
-- [...]
-- If not specified on a property that
-- allows this parameter, the default value is NEEDS-ACTION.
-- @
omitParticipationStatusOfAnotherComponentP ::
  -- | The statuses that only other components can have
  [ParamValue] ->
  ParamValue ->
  Conform Void ParameterParseFixableError Void ParamValue
omitParticipationStatusOfAnotherComponentP foreignValues pv =
  if paramValueCI pv `elem` map paramValueCI foreignValues
    then do
      emitFixableError $ ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted pv
      pure "NEEDS-ACTION"
    else pure pv

-- | Recurrence Identifier Range
--
-- [section 3.2.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.13)
--
-- @
-- Parameter Name:  RANGE
--
-- Purpose:  To specify the effective range of recurrence instances from
--    the instance specified by the recurrence identifier specified by
--    the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     rangeparam = "RANGE" "=" "THISANDFUTURE"
--     ; To specify the instance specified by the recurrence identifier
--     ; and all subsequent recurrence instances.
--
-- Description:  This parameter can be specified on a property that
--    specifies a recurrence identifier.  The parameter specifies the
--    effective range of recurrence instances that is specified by the
--    property.  The effective range is from the recurrence identifier
--    specified by the property.  If this parameter is not specified on
--    an allowed property, then the default range is the single instance
--    specified by the recurrence identifier value of the property.  The
--    parameter value can only be "THISANDFUTURE" to indicate a range
--    defined by the recurrence identifier and all subsequent instances.
--    The value "THISANDPRIOR" is deprecated by this revision of
--    iCalendar and MUST NOT be generated by applications.
--
-- Example:
--
--     RECURRENCE-ID;RANGE=THISANDFUTURE:19980401T133000Z
-- @
--
-- [Appendix A.3](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.3)
--
-- @
-- 2.  The "THISANDPRIOR" value can no longer be used with the "RANGE"
--     parameter.
-- @
data RecurrenceIdentifierRange
  = RecurrenceIdentifierRangeThisAndFuture
  deriving stock (Show, Eq, Ord, Generic)

instance Validity RecurrenceIdentifierRange

instance NFData RecurrenceIdentifierRange

instance IsParameter RecurrenceIdentifierRange where
  parameterName Proxy = "RANGE"

  -- [section 3.2.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.13)
  --
  -- @
  -- rangeparam = "RANGE" "=" "THISANDFUTURE"
  -- ; To specify the instance specified by the recurrence identifier
  -- ; and all subsequent recurrence instances.
  -- @
  parameterP quoted =
    infallible (unquotedParameterValueP (parameterName (Proxy :: Proxy RecurrenceIdentifierRange)) quoted) >>= \case
      "THISANDFUTURE" -> pure RecurrenceIdentifierRangeThisAndFuture
      pv -> unfixableError $ ParameterParseErrorUnknownRecurrenceIdentifierRange pv

  -- [section 3.2.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.13)
  --
  -- @
  -- rangeparam = "RANGE" "=" "THISANDFUTURE"
  -- ; To specify the instance specified by the recurrence identifier
  -- ; and all subsequent recurrence instances.
  -- @
  parameterB = \case
    RecurrenceIdentifierRangeThisAndFuture -> "THISANDFUTURE"

-- | Alarm Trigger Relationship
--
-- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
--
-- @
-- Parameter Name:  RELATED
--
-- Purpose:  To specify the relationship of the alarm trigger with
--    respect to the start or end of the calendar component.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     trigrelparam       = "RELATED" "="
--                         ("START"       ; Trigger off of start
--                        / "END")        ; Trigger off of end
--
-- Description:  This parameter can be specified on properties that
--    specify an alarm trigger with a "DURATION" value type.  The
--    parameter specifies whether the alarm will trigger relative to the
--    start or end of the calendar component.  The parameter value START
--    will set the alarm to trigger off the start of the calendar
--    component; the parameter value END will set the alarm to trigger
--    off the end of the calendar component.  If the parameter is not
--    specified on an allowable property, then the default is START.
--
-- Example:
--
--     TRIGGER;RELATED=END:PT5M
--
-- @
data AlarmTriggerRelationship
  = -- | An alarm that triggers relative to the start of its component
    --
    -- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
    --
    -- @
    -- The parameter value START
    -- will set the alarm to trigger off the start of the calendar
    -- component;
    -- @
    AlarmTriggerRelationshipStart
  | -- | An alarm that triggers relative to the end of its component
    --
    -- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
    --
    -- @
    -- the parameter value END will set the alarm to trigger
    -- off the end of the calendar component.
    -- @
    AlarmTriggerRelationshipEnd
  deriving stock (Show, Eq, Ord, Generic)

instance Validity AlarmTriggerRelationship

instance NFData AlarmTriggerRelationship

instance IsParameter AlarmTriggerRelationship where
  parameterName Proxy = "RELATED"

  -- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
  --
  -- @
  -- trigrelparam       = "RELATED" "="
  --                     ("START"       ; Trigger off of start
  --                    / "END")        ; Trigger off of end
  -- @
  parameterP quoted =
    infallible (unquotedParameterValueP (parameterName (Proxy :: Proxy AlarmTriggerRelationship)) quoted) >>= \case
      "START" -> pure AlarmTriggerRelationshipStart
      "END" -> pure AlarmTriggerRelationshipEnd
      pv -> unfixableError $ ParameterParseErrorUnknownAlarmTriggerRelationship pv

  -- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
  --
  -- @
  -- trigrelparam       = "RELATED" "="
  --                     ("START"       ; Trigger off of start
  --                    / "END")        ; Trigger off of end
  -- @
  parameterB = \case
    AlarmTriggerRelationshipStart -> "START"
    AlarmTriggerRelationshipEnd -> "END"

-- [section 3.2.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.14)
--
-- @
-- If the parameter is not
-- specified on an allowable property, then the default is START.
-- @
defaultAlarmTriggerRelationship :: AlarmTriggerRelationship
defaultAlarmTriggerRelationship = AlarmTriggerRelationshipStart

-- | Relationship type
--
-- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
--
-- @
-- Parameter Name:  RELTYPE
--
-- Purpose:  To specify the type of hierarchical relationship associated
--    with the calendar component specified by the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     reltypeparam       = "RELTYPE" "="
--                         ("PARENT"    ; Parent relationship - Default
--                        / "CHILD"     ; Child relationship
--                        / "SIBLING"   ; Sibling relationship
--                        / iana-token  ; Some other IANA-registered
--                                      ; iCalendar relationship type
--                        / x-name)     ; A non-standard, experimental
--                                      ; relationship type
--
-- Description:  This parameter can be specified on a property that
--    references another related calendar.  The parameter specifies the
--    hierarchical relationship type of the calendar component
--    referenced by the property.  The parameter value can be PARENT, to
--    indicate that the referenced calendar component is a superior of
--    calendar component; CHILD to indicate that the referenced calendar
--    component is a subordinate of the calendar component; or SIBLING
--    to indicate that the referenced calendar component is a peer of
--    the calendar component.  If this parameter is not specified on an
--    allowable property, the default relationship type is PARENT.
--    Applications MUST treat x-name and iana-token values they don't
--    recognize the same way as they would the PARENT value.
--
-- Example:
--
--     RELATED-TO;RELTYPE=SIBLING:19960401-080045-4000F192713@
--      example.com
-- @
--
-- [section 4 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
--
-- @
-- This section defines the usual temporal relationships for use with
-- the RELTYPE parameter defined in Section 3.2.15 of [RFC5545]:
-- FINISHTOSTART, FINISHTOFINISH, STARTTOFINISH, or STARTTOSTART.
--
-- The [RFC5545] RELATED-TO property with one or more of these temporal
-- relationships will be present in the predecessor entity and will
-- refer to the successor entity.
--
-- The GAP parameter (see Section 6.2) specifies the lead (a negative
-- value) or lag (a positive value) time between the predecessor and the
-- successor.
--
-- In the description of each temporal relationship below, we refer to
-- Task-A, which contains and controls the relationship, and Task-B,
-- which is the target of the relationship.  This is indicated by the
-- direction of the arrows in the diagrams below.
--
-- Also, each relationship may be modified by the addition of a GAP
-- parameter to the relationship that applies to the targeted component.
--
-- RELTYPE=FINISHTOSTART:  Task-B cannot start until Task-A finishes.
--    For example, when painting is complete, carpet laying can begin.
--
--                ============
--                |  Task-A  |
--                ============
--                           |
--                           V
--                           ============
--                           |  Task-B  |
--                           ============
--
--                  Figure 1: Finish-to-Start Relationship
--
-- RELTYPE=FINISHTOFINISH:  Task-B can only be completed after Task-A is
--    finished.  The related tasks may run in parallel before
--    completion.
--
--    For example, in the development of two related pieces of software
--    (e.g., the API and the implementation), the design of the
--    implementation (Task-B) cannot be completed until the design of
--    the API (Task-A) has been completed.
--
--                        ==================
--                        |     Task-A     |--+
--                        ==================  |
--                                            |
--                              ============  |
--                              |  Task-B  |<-+
--                              ============
--
--                 Figure 2: Finish-to-Finish Relationship
--
-- RELTYPE=STARTTOFINISH:  The start of Task-A (which occurs after Task-
--    B) controls the finish of Task-B.  For example, ticket sales
--    (Task-B) end after the game starts (Task-A).
--
--                               ============
--                            +--|  Task-A  |
--                            |  ============
--                            +---------+
--                        ============  |
--                        |  Task-B  |<-+
--                        ============
--
--                  Figure 3: Start-to-Finish Relationship
--
-- RELTYPE=STARTTOSTART:  The start of Task-A triggers the start of
--    Task-B, that is, Task-B can start anytime after Task-A starts.
--
--                        ============
--                     +--|  Task-A  |
--                     |  ============
--                     |
--                     |  ============
--                     +->|  Task-B  |
--                        ============
--
--                  Figure 4: Start-to-Start Relationship
-- @
--
-- [section 5 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-5)
--
-- @
-- This section defines the additional relationships below:
--
-- RELTYPE=FIRST:  This indicates that the referenced calendar component
--    is the first in a series the referencing calendar component is
--    part of.
--
-- RELTYPE=NEXT:  This indicates that the referenced calendar component
--    is the next in a series the referencing calendar component is part
--    of.
--
-- RELTYPE=DEPENDS-ON:  This indicates that the current calendar
--    component depends on the referenced calendar component in some
--    manner.  For example, a task may be blocked waiting on the other,
--    referenced, task.
--
-- RELTYPE=REFID:  This establishes a reference from the current
--    component to components with a REFID property that matches the
--    value given in the associated RELATED-TO property.
--
-- RELTYPE=CONCEPT:  This establishes a reference from the current
--    component to components with a CONCEPT property that matches the
--    value given in the associated RELATED-TO property.
--
-- Note that the relationship types of PARENT, CHILD, and SIBLING
-- establish a hierarchical relationship.  The new types of FIRST and
-- NEXT are an ordering relationship.
-- @
data RelationshipType
  = -- | The other component is a parent
    --
    -- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
    --
    -- @
    -- The parameter value can be PARENT, to
    -- indicate that the referenced calendar component is a superior of
    -- calendar component;
    -- @
    RelationshipTypeParent
  | -- | The other component is a child
    --
    -- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
    --
    -- @
    -- CHILD to indicate that the referenced calendar
    -- component is a subordinate of the calendar component;
    -- @
    RelationshipTypeChild
  | -- | The other component is a sibling
    --
    -- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
    --
    -- @
    -- SIBLING
    -- to indicate that the referenced calendar component is a peer of
    -- the calendar component.
    -- @
    RelationshipTypeSibling
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 4](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
    --
    -- @
    -- RELTYPE=FINISHTOSTART:  Task-B cannot start until Task-A finishes.
    -- @
    RelationshipTypeFinishToStart
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 4](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
    --
    -- @
    -- RELTYPE=FINISHTOFINISH:  Task-B can only be completed after Task-A is
    --    finished.
    -- @
    RelationshipTypeFinishToFinish
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 4](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
    --
    -- @
    -- RELTYPE=STARTTOFINISH:  The start of Task-A (which occurs after Task-
    --    B) controls the finish of Task-B.
    -- @
    RelationshipTypeStartToFinish
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 4](https://datatracker.ietf.org/doc/html/rfc9253#section-4)
    --
    -- @
    -- RELTYPE=STARTTOSTART:  The start of Task-A triggers the start of
    --    Task-B, that is, Task-B can start anytime after Task-A starts.
    -- @
    RelationshipTypeStartToStart
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 5](https://datatracker.ietf.org/doc/html/rfc9253#section-5)
    --
    -- @
    -- RELTYPE=FIRST:  This indicates that the referenced calendar component
    --    is the first in a series the referencing calendar component is
    --    part of.
    -- @
    RelationshipTypeFirst
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 5](https://datatracker.ietf.org/doc/html/rfc9253#section-5)
    --
    -- @
    -- RELTYPE=NEXT:  This indicates that the referenced calendar component
    --    is the next in a series the referencing calendar component is part
    --    of.
    -- @
    RelationshipTypeNext
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 5](https://datatracker.ietf.org/doc/html/rfc9253#section-5)
    --
    -- @
    -- RELTYPE=DEPENDS-ON:  This indicates that the current calendar
    --    component depends on the referenced calendar component in some
    --    manner.
    -- @
    RelationshipTypeDependsOn
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 5](https://datatracker.ietf.org/doc/html/rfc9253#section-5)
    --
    -- @
    -- RELTYPE=REFID:  This establishes a reference from the current
    --    component to components with a REFID property that matches the
    --    value given in the associated RELATED-TO property.
    -- @
    RelationshipTypeReferenceIdentifier
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 5](https://datatracker.ietf.org/doc/html/rfc9253#section-5)
    --
    -- @
    -- RELTYPE=CONCEPT:  This establishes a reference from the current
    --    component to components with a CONCEPT property that matches the
    --    value given in the associated RELATED-TO property.
    -- @
    RelationshipTypeConcept
  | -- | An x-name or iana-token that ical does not know, which applications
    -- treat as PARENT.
    --
    -- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
    --
    -- @
    -- Applications MUST treat x-name and iana-token values they don't
    -- recognize the same way as they would the PARENT value.
    -- @
    RelationshipTypeOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity RelationshipType where
  validate = validateRelationshipType

{-# ANN validateRelationshipType ("DisableMutations" :: String) #-}
validateRelationshipType :: RelationshipType -> Validation
validateRelationshipType rt =
  mconcat
    [ genericValidate rt,
      case rt of
        RelationshipTypeParent -> valid
        RelationshipTypeChild -> valid
        RelationshipTypeSibling -> valid
        RelationshipTypeFinishToStart -> valid
        RelationshipTypeFinishToFinish -> valid
        RelationshipTypeStartToFinish -> valid
        RelationshipTypeStartToStart -> valid
        RelationshipTypeFirst -> valid
        RelationshipTypeNext -> valid
        RelationshipTypeDependsOn -> valid
        RelationshipTypeReferenceIdentifier -> valid
        RelationshipTypeConcept -> valid
        RelationshipTypeOther pv ->
          validateOtherToken
            (map parameterB knownRelationshipTypes)
            pv
    ]

instance NFData RelationshipType

instance IsParameter RelationshipType where
  parameterName Proxy = "RELTYPE"

  -- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
  --
  -- @
  -- reltypeparam       = "RELTYPE" "="
  --                     ("PARENT"    ; Parent relationship - Default
  --                    / "CHILD"     ; Child relationship
  --                    / "SIBLING"   ; Sibling relationship
  --                    / iana-token  ; Some other IANA-registered
  --                                  ; iCalendar relationship type
  --                    / x-name)     ; A non-standard, experimental
  --                                  ; relationship type
  -- @
  parameterP =
    validUnquotedParameterP
      ( \pv -> case paramValueCI pv of
          "PARENT" -> RelationshipTypeParent
          "CHILD" -> RelationshipTypeChild
          "SIBLING" -> RelationshipTypeSibling
          "FINISHTOSTART" -> RelationshipTypeFinishToStart
          "FINISHTOFINISH" -> RelationshipTypeFinishToFinish
          "STARTTOFINISH" -> RelationshipTypeStartToFinish
          "STARTTOSTART" -> RelationshipTypeStartToStart
          "FIRST" -> RelationshipTypeFirst
          "NEXT" -> RelationshipTypeNext
          "DEPENDS-ON" -> RelationshipTypeDependsOn
          "REFID" -> RelationshipTypeReferenceIdentifier
          "CONCEPT" -> RelationshipTypeConcept
          _ -> RelationshipTypeOther pv
      )

  -- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
  --
  -- @
  -- reltypeparam       = "RELTYPE" "="
  --                     ("PARENT"    ; Parent relationship - Default
  --                    / "CHILD"     ; Child relationship
  --                    / "SIBLING"   ; Sibling relationship
  --                    / iana-token  ; Some other IANA-registered
  --                                  ; iCalendar relationship type
  --                    / x-name)     ; A non-standard, experimental
  --                                  ; relationship type
  -- @
  parameterB = \case
    RelationshipTypeParent -> "PARENT"
    RelationshipTypeChild -> "CHILD"
    RelationshipTypeSibling -> "SIBLING"
    RelationshipTypeFinishToStart -> "FINISHTOSTART"
    RelationshipTypeFinishToFinish -> "FINISHTOFINISH"
    RelationshipTypeStartToFinish -> "STARTTOFINISH"
    RelationshipTypeStartToStart -> "STARTTOSTART"
    RelationshipTypeFirst -> "FIRST"
    RelationshipTypeNext -> "NEXT"
    RelationshipTypeDependsOn -> "DEPENDS-ON"
    RelationshipTypeReferenceIdentifier -> "REFID"
    RelationshipTypeConcept -> "CONCEPT"
    RelationshipTypeOther pv -> pv

-- | Whether a relationship places components in a hierarchy
--
-- [section 5 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-5)
--
-- @
-- Note that the relationship types of PARENT, CHILD, and SIBLING
-- establish a hierarchical relationship.  The new types of FIRST and
-- NEXT are an ordering relationship.
-- @
isHierarchicalRelationshipType :: RelationshipType -> Bool
isHierarchicalRelationshipType = \case
  RelationshipTypeParent -> True
  RelationshipTypeChild -> True
  RelationshipTypeSibling -> True
  RelationshipTypeFinishToStart -> False
  RelationshipTypeFinishToFinish -> False
  RelationshipTypeStartToFinish -> False
  RelationshipTypeStartToStart -> False
  RelationshipTypeFirst -> False
  RelationshipTypeNext -> False
  RelationshipTypeDependsOn -> False
  RelationshipTypeReferenceIdentifier -> False
  RelationshipTypeConcept -> False
  RelationshipTypeOther _ -> False

knownRelationshipTypes :: [RelationshipType]
knownRelationshipTypes =
  [ RelationshipTypeParent,
    RelationshipTypeChild,
    RelationshipTypeSibling,
    RelationshipTypeFinishToStart,
    RelationshipTypeFinishToFinish,
    RelationshipTypeStartToFinish,
    RelationshipTypeStartToStart,
    RelationshipTypeFirst,
    RelationshipTypeNext,
    RelationshipTypeDependsOn,
    RelationshipTypeReferenceIdentifier,
    RelationshipTypeConcept
  ]

-- [section 3.2.15](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.15)
--
-- @
--    If this parameter is not specified on an
--    allowable property, the default relationship type is PARENT.
-- @
defaultRelationshipType :: RelationshipType
defaultRelationshipType = RelationshipTypeParent

-- | Participation role
--
-- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
--
-- @
-- Parameter Name:  ROLE
--
-- Purpose:  To specify the participation role for the calendar user
--    specified by the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     roleparam  = "ROLE" "="
--                 ("CHAIR"             ; Indicates chair of the
--                                      ; calendar entity
--                / "REQ-PARTICIPANT"   ; Indicates a participant whose
--                                      ; participation is required
--                / "OPT-PARTICIPANT"   ; Indicates a participant whose
--                                      ; participation is optional
--                / "NON-PARTICIPANT"   ; Indicates a participant who
--                                      ; is copied for information
--                                      ; purposes only
--                / x-name              ; Experimental role
--                / iana-token)         ; Other IANA role
--     ; Default is REQ-PARTICIPANT
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  The parameter specifies the participation
--    role for the calendar user specified by the property in the group
--    schedule calendar component.  If not specified on a property that
--    allows this parameter, the default value is REQ-PARTICIPANT.
--    Applications MUST treat x-name and iana-token values they don't
--    recognize the same way as they would the REQ-PARTICIPANT value.
--
-- Example:
--
--     ATTENDEE;ROLE=CHAIR:mailto:mrbig@example.com
-- @
data ParticipationRole
  = -- | The chair
    --
    -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
    --
    -- @
    -- ("CHAIR"             ; Indicates chair of the
    --                      ; calendar entity
    -- @
    ParticipationRoleChair
  | -- | Someone who has to take part
    --
    -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
    --
    -- @
    -- "REQ-PARTICIPANT"   ; Indicates a participant whose
    --                     ; participation is required
    -- @
    ParticipationRoleRequiredParticipant
  | -- | Someone who may take part
    --
    -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
    --
    -- @
    -- "OPT-PARTICIPANT"   ; Indicates a participant whose
    --                     ; participation is optional
    -- @
    ParticipationRoleOptionalParticipant
  | -- | Someone who is only kept informed
    --
    -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
    --
    -- @
    -- "NON-PARTICIPANT"   ; Indicates a participant who
    --                     ; is copied for information
    --                     ; purposes only
    -- @
    ParticipationRoleNonParticipant
  | -- | An x-name or iana-token that ical does not know, which applications treat
    -- as REQ-PARTICIPANT.
    --
    -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
    --
    -- @
    -- Applications MUST treat x-name and iana-token values they don't
    -- recognize the same way as they would the REQ-PARTICIPANT value.
    -- @
    ParticipationRoleOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity ParticipationRole where
  validate = validateParticipationRole

{-# ANN validateParticipationRole ("DisableMutations" :: String) #-}
validateParticipationRole :: ParticipationRole -> Validation
validateParticipationRole pr =
  mconcat
    [ genericValidate pr,
      case pr of
        ParticipationRoleChair -> valid
        ParticipationRoleRequiredParticipant -> valid
        ParticipationRoleOptionalParticipant -> valid
        ParticipationRoleNonParticipant -> valid
        ParticipationRoleOther pv ->
          validateOtherToken
            (map parameterB [ParticipationRoleChair, ParticipationRoleRequiredParticipant, ParticipationRoleOptionalParticipant, ParticipationRoleNonParticipant])
            pv
    ]

instance NFData ParticipationRole

instance IsParameter ParticipationRole where
  parameterName Proxy = "ROLE"

  -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
  --
  -- @
  -- roleparam  = "ROLE" "="
  --             ("CHAIR"             ; Indicates chair of the
  --                                  ; calendar entity
  --            / "REQ-PARTICIPANT"   ; Indicates a participant whose
  --                                  ; participation is required
  --            / "OPT-PARTICIPANT"   ; Indicates a participant whose
  --                                  ; participation is optional
  --            / "NON-PARTICIPANT"   ; Indicates a participant who
  --                                  ; is copied for information
  --                                  ; purposes only
  --            / x-name              ; Experimental role
  --            / iana-token)         ; Other IANA role
  -- ; Default is REQ-PARTICIPANT
  -- @
  parameterP =
    validUnquotedParameterP
      ( \pv -> case paramValueCI pv of
          "CHAIR" -> ParticipationRoleChair
          "REQ-PARTICIPANT" -> ParticipationRoleRequiredParticipant
          "OPT-PARTICIPANT" -> ParticipationRoleOptionalParticipant
          "NON-PARTICIPANT" -> ParticipationRoleNonParticipant
          _ -> ParticipationRoleOther pv
      )

  -- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
  --
  -- @
  -- roleparam  = "ROLE" "="
  --             ("CHAIR"             ; Indicates chair of the
  --                                  ; calendar entity
  --            / "REQ-PARTICIPANT"   ; Indicates a participant whose
  --                                  ; participation is required
  --            / "OPT-PARTICIPANT"   ; Indicates a participant whose
  --                                  ; participation is optional
  --            / "NON-PARTICIPANT"   ; Indicates a participant who
  --                                  ; is copied for information
  --                                  ; purposes only
  --            / x-name              ; Experimental role
  --            / iana-token)         ; Other IANA role
  -- ; Default is REQ-PARTICIPANT
  -- @
  parameterB = \case
    ParticipationRoleChair -> "CHAIR"
    ParticipationRoleRequiredParticipant -> "REQ-PARTICIPANT"
    ParticipationRoleOptionalParticipant -> "OPT-PARTICIPANT"
    ParticipationRoleNonParticipant -> "NON-PARTICIPANT"
    ParticipationRoleOther pv -> pv

-- | Default participation role
--
-- [section 3.2.16](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.16)
--
-- @
--     ; Default is REQ-PARTICIPANT
-- @
defaultParticipationRole :: ParticipationRole
defaultParticipationRole = ParticipationRoleRequiredParticipant

-- | RSVP Expectation
--
-- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
--
-- @
-- Parameter Name:  RSVP
--
-- Purpose:  To specify whether there is an expectation of a favor of a
--    reply from the calendar user specified by the property value.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     rsvpparam = "RSVP" "=" ("TRUE" / "FALSE")
--     ; Default is FALSE
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  The parameter identifies the expectation
--    of a reply from the calendar user specified by the property value.
--    This parameter is used by the "Organizer" to request a
--    participation status reply from an "Attendee" of a group-scheduled
--    event or to-do.  If not specified on a property that allows this
--    parameter, the default value is FALSE.
--
-- Example:
--
--     ATTENDEE;RSVP=TRUE:mailto:jsmith@example.com
-- @
data RSVPExpectation
  = -- | A reply is expected
    --
    -- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
    --
    -- @
    -- rsvpparam = "RSVP" "=" ("TRUE" / "FALSE")
    -- @
    RSVPExpectationTrue
  | -- | No reply is expected
    --
    -- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
    --
    -- @
    -- rsvpparam = "RSVP" "=" ("TRUE" / "FALSE")
    -- ; Default is FALSE
    -- @
    RSVPExpectationFalse
  deriving stock (Show, Eq, Ord, Generic)

instance Validity RSVPExpectation

instance NFData RSVPExpectation

instance IsParameter RSVPExpectation where
  parameterName Proxy = "RSVP"

  -- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
  --
  -- @
  -- rsvpparam = "RSVP" "=" ("TRUE" / "FALSE")
  -- ; Default is FALSE
  -- @
  parameterP quoted =
    infallible (unquotedParameterValueP (parameterName (Proxy :: Proxy RSVPExpectation)) quoted) >>= \case
      "TRUE" -> pure RSVPExpectationTrue
      "FALSE" -> pure RSVPExpectationFalse
      pv -> unfixableError $ ParameterParseErrorUnknownRSVPExpectation pv

  -- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
  --
  -- @
  -- rsvpparam = "RSVP" "=" ("TRUE" / "FALSE")
  -- ; Default is FALSE
  -- @
  parameterB = \case
    RSVPExpectationTrue -> "TRUE"
    RSVPExpectationFalse -> "FALSE"

-- | Default RSVP Expectation
--
-- [section 3.2.17](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.17)
--
-- @
--     ; Default is FALSE
-- @
defaultRSVPExpectation :: RSVPExpectation
defaultRSVPExpectation = RSVPExpectationFalse

-- | Sent By
--
-- [section 3.2.18](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.18)
--
-- @
-- Parameter Name:  SENT-BY
--
-- Purpose:  To specify the calendar user that is acting on behalf of
--    the calendar user specified by the property.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     sentbyparam        = "SENT-BY" "=" DQUOTE cal-address DQUOTE
--
-- Description:  This parameter can be specified on properties with a
--    CAL-ADDRESS value type.  The parameter specifies the calendar user
--    that is acting on behalf of the calendar user specified by the
--    property.  The parameter value MUST be a mailto URI as defined in
--    [RFC2368].  The individual calendar address parameter values MUST
--    each be specified in a quoted-string.
--
-- Example:
--
--     ORGANIZER;SENT-BY="mailto:sray@example.com":mailto:
--      jsmith@example.com
-- @
newtype SentBy = SentBy {unSentBy :: CalAddress}
  deriving stock (Show, Eq, Ord, Generic)

instance Validity SentBy where
  validate = validateSentBy

{-# ANN validateSentBy ("DisableMutations" :: String) #-}
validateSentBy :: SentBy -> Validation
validateSentBy sentBy =
  mconcat
    [ genericValidate sentBy,
      -- [section 3.2.18](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.18)
      --
      -- @
      -- The parameter value MUST be a mailto URI as defined in
      -- [RFC2368].
      -- @
      declare "The calendar address is a mailto URI" $
        isMailtoCalAddress (unSentBy sentBy)
    ]

instance NFData SentBy

instance IsParameter SentBy where
  parameterName Proxy = "SENT-BY"

  -- [section 3.2.18](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.18)
  --
  -- @
  -- sentbyparam        = "SENT-BY" "=" DQUOTE cal-address DQUOTE
  -- @
  parameterP = quotedParamP $ \t -> case mfilter isMailtoCalAddress (parseCalAddress t) of
    Nothing -> unfixableError $ ParameterParseErrorNotMailtoURI (parameterName (Proxy :: Proxy SentBy)) t
    Just ca -> pure $ SentBy ca

  -- [section 3.2.18](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.18)
  --
  -- @
  -- sentbyparam        = "SENT-BY" "=" DQUOTE cal-address DQUOTE
  -- @
  parameterB = quotedParamB $ renderCalAddress . unSentBy

-- | Time Zone Identifier
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- Parameter Name:  TZID
--
-- Purpose:  To specify the identifier for the time zone definition for
--    a time component in the property value.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     tzidparam  = "TZID" "=" [tzidprefix] paramtext
--
--     tzidprefix = "/"
--
-- Description:  This parameter MUST be specified on the "DTSTART",
--    "DTEND", "DUE", "EXDATE", and "RDATE" properties when either a
--    DATE-TIME or TIME value type is specified and when the value is
--    neither a UTC or a "floating" time.  Refer to the DATE-TIME or
--    TIME value type definition for a description of UTC and "floating
--    time" formats.  This property parameter specifies a text value
--
--    that uniquely identifies the "VTIMEZONE" calendar component to be
--    used when evaluating the time portion of the property.  The value
--    of the "TZID" property parameter will be equal to the value of the
--    "TZID" property for the matching time zone definition.  An
--    individual "VTIMEZONE" calendar component MUST be specified for
--    each unique "TZID" parameter value specified in the iCalendar
--    object.
--
--    The parameter MUST be specified on properties with a DATE-TIME
--    value if the DATE-TIME is not either a UTC or a "floating" time.
--    Failure to include and follow VTIMEZONE definitions in iCalendar
--    objects may lead to inconsistent understanding of the local time
--    at any given location.
--
--    The presence of the SOLIDUS character as a prefix, indicates that
--    this "TZID" represents a unique ID in a globally defined time zone
--    registry (when such registry is defined).
--
--       Note: This document does not define a naming convention for
--       time zone identifiers.  Implementers may want to use the naming
--       conventions defined in existing time zone specifications such
--       as the public-domain TZ database [TZDB].  The specification of
--       globally unique time zone identifiers is not addressed by this
--       document and is left for future study.
--
--    The following are examples of this property parameter:
--
--     DTSTART;TZID=America/New_York:19980119T020000
--
--     DTEND;TZID=America/New_York:19980119T030000
--
--    The "TZID" property parameter MUST NOT be applied to DATE
--    properties and DATE-TIME or TIME properties whose time values are
--    specified in UTC.
--
--    The use of local time in a DATE-TIME or TIME value without the
--    "TZID" property parameter is to be interpreted as floating time,
--    regardless of the existence of "VTIMEZONE" calendar components in
--    the iCalendar object.
--
--    For more information, see the sections on the value types DATE-
--    TIME and TIME.
-- @
--
-- However, [Erratum 5505](https://www.rfc-editor.org/errata/eid5505) says:
--
-- @
-- Section 3.2.19 says:
--
--        tzidparam  = "TZID" "=" [tzidprefix] paramtext
--
-- It should say:
--
--        tzidparam  = "TZID" "=" [tzidprefix] param-value
--
-- Notes:
--
-- TZID appears to be the only parameter defined 5545 whose value can not be a
-- quoted string. This is problematic in that time zone IDs such as "GMT-03:00"
-- are beginning to appear (note the embedded colon). RFC 6868 has no mechanism
-- to quote a colon character, as it relies on such characters appearing within
-- a quoted string. I see no technical reason why a TZID parameter can not be
-- quoted, and existing implementations already accept quoted TZIDs.
-- @
newtype TimeZoneIdentifierParam = TimeZoneIdentifierParam
  { unTimeZoneIdentifierParam :: ParamValue
  }
  deriving stock (Eq, Ord, Generic)
  deriving newtype (Show, IsString, Read)

instance Validity TimeZoneIdentifierParam

instance NFData TimeZoneIdentifierParam

instance IsParameter TimeZoneIdentifierParam where
  parameterName Proxy = "TZID"

  -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
  --
  -- @
  -- tzidparam  = "TZID" "=" [tzidprefix] paramtext
  --
  -- tzidprefix = "/"
  -- @
  --
  -- [Erratum 5505](https://www.rfc-editor.org/errata/eid5505)
  --
  -- @
  -- Section 3.2.19 says:
  --
  --        tzidparam  = "TZID" "=" [tzidprefix] paramtext
  --
  -- It should say:
  --
  --        tzidparam  = "TZID" "=" [tzidprefix] param-value
  --
  -- Notes:
  --
  -- TZID appears to be the only parameter defined 5545 whose value can not be a
  -- quoted string. This is problematic in that time zone IDs such as "GMT-03:00"
  -- are beginning to appear (note the embedded colon). RFC 6868 has no mechanism
  -- to quote a colon character, as it relies on such characters appearing within
  -- a quoted string. I see no technical reason why a TZID parameter can not be
  -- quoted, and existing implementations already accept quoted TZIDs.
  -- @
  parameterP = pure . TimeZoneIdentifierParam

  -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
  --
  -- @
  -- tzidparam  = "TZID" "=" [tzidprefix] paramtext
  --
  -- tzidprefix = "/"
  -- @
  --
  -- [Erratum 5505](https://www.rfc-editor.org/errata/eid5505)
  --
  -- @
  -- Section 3.2.19 says:
  --
  --        tzidparam  = "TZID" "=" [tzidprefix] paramtext
  --
  -- It should say:
  --
  --        tzidparam  = "TZID" "=" [tzidprefix] param-value
  --
  -- Notes:
  --
  -- TZID appears to be the only parameter defined 5545 whose value can not be a
  -- quoted string. This is problematic in that time zone IDs such as "GMT-03:00"
  -- are beginning to appear (note the embedded colon). RFC 6868 has no mechanism
  -- to quote a colon character, as it relies on such characters appearing within
  -- a quoted string. I see no technical reason why a TZID parameter can not be
  -- quoted, and existing implementations already accept quoted TZIDs.
  -- @
  parameterB = unTimeZoneIdentifierParam

-- | Display
--
-- [section 6.1 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
--
-- @
-- Parameter Name:  DISPLAY
--
-- Purpose:  To specify different ways in which an image for a calendar
--    or component can be displayed.
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
-- displayparam = "DISPLAY" "=" displayval *("," displayval)
--
-- displayval =  ("BADGE" /     ; image inline with the title of the
--                              ; event
--                "GRAPHIC" /   ; a full image replacement for the event
--                              ; itself
--                "FULLSIZE" /  ; an image that is used to enhance the
--                              ; event
--                "THUMBNAIL" / ; a smaller variant of "FULLSIZE" to be
--                              ; used when space for the image is
--                              ; constrained
--                x-name /      ; Experimental type
--                iana-token)   ; Other IANA-registered type
--                              ;
--                              ; Default is BADGE
--
-- Description:  This property parameter MAY be specified on "IMAGE"
--    properties.  In the absence of this parameter, the default value
--    "BADGE" MUST be used.  The value determines how a client ought to
--    present an image supplied in iCalendar data to the user.
--
--    Values for this parameter are registered with IANA as per
--    Section 9.3.1.  New values can be added to this registry following
--    the procedure outlined in Section 8.2.1 of [RFC5545].
--
--    Servers and clients MUST handle x-name and iana-token values they
--    don't recognize by not displaying any image at all.
--
-- Example:
--
-- IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL;FMTTYPE=image/png:https://exa
--  mple.com/images/weather-cloudy.png
-- @
data Display
  = -- | Show the image next to the title
    --
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- ("BADGE" /     ; image inline with the title of the
    --                ; event
    -- @
    DisplayBadge
  | -- | Show the image instead of the event
    --
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- "GRAPHIC" /   ; a full image replacement for the event
    --               ; itself
    -- @
    DisplayGraphic
  | -- | Show the image to enhance the event
    --
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- "FULLSIZE" /  ; an image that is used to enhance the
    --               ; event
    -- @
    DisplayFullSize
  | -- | Show the image where there is little space
    --
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- "THUMBNAIL" / ; a smaller variant of "FULLSIZE" to be
    --               ; used when space for the image is
    --               ; constrained
    -- @
    DisplayThumbnail
  | -- | An x-name or iana-token that ical does not know
    --
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- Servers and clients MUST handle x-name and iana-token values they
    -- don't recognize by not displaying any image at all.
    -- @
    DisplayOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity Display where
  validate = validateDisplay

{-# ANN validateDisplay ("DisableMutations" :: String) #-}
validateDisplay :: Display -> Validation
validateDisplay d =
  mconcat
    [ genericValidate d,
      case d of
        DisplayBadge -> valid
        DisplayGraphic -> valid
        DisplayFullSize -> valid
        DisplayThumbnail -> valid
        DisplayOther pv ->
          validateOtherToken
            (map parameterB [DisplayBadge, DisplayGraphic, DisplayFullSize, DisplayThumbnail])
            pv
    ]

instance NFData Display

instance IsParameter Display where
  parameterName Proxy = "DISPLAY"

  -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
  --
  -- @
  -- displayparam = "DISPLAY" "=" displayval *("," displayval)
  --
  -- displayval =  ("BADGE" /     ; image inline with the title of the
  --                              ; event
  --                "GRAPHIC" /   ; a full image replacement for the event
  --                              ; itself
  --                "FULLSIZE" /  ; an image that is used to enhance the
  --                              ; event
  --                "THUMBNAIL" / ; a smaller variant of "FULLSIZE" to be
  --                              ; used when space for the image is
  --                              ; constrained
  --                x-name /      ; Experimental type
  --                iana-token)   ; Other IANA-registered type
  --                              ;
  --                              ; Default is BADGE
  -- @
  parameterP =
    validUnquotedParameterP $ \pv -> case paramValueCI pv of
      "BADGE" -> DisplayBadge
      "GRAPHIC" -> DisplayGraphic
      "FULLSIZE" -> DisplayFullSize
      "THUMBNAIL" -> DisplayThumbnail
      _ -> DisplayOther pv

  -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
  --
  -- @
  -- displayparam = "DISPLAY" "=" displayval *("," displayval)
  --
  -- displayval =  ("BADGE" /     ; image inline with the title of the
  --                              ; event
  --                "GRAPHIC" /   ; a full image replacement for the event
  --                              ; itself
  --                "FULLSIZE" /  ; an image that is used to enhance the
  --                              ; event
  --                "THUMBNAIL" / ; a smaller variant of "FULLSIZE" to be
  --                              ; used when space for the image is
  --                              ; constrained
  --                x-name /      ; Experimental type
  --                iana-token)   ; Other IANA-registered type
  --                              ;
  --                              ; Default is BADGE
  -- @
  parameterB = \case
    DisplayBadge -> "BADGE"
    DisplayGraphic -> "GRAPHIC"
    DisplayFullSize -> "FULLSIZE"
    DisplayThumbnail -> "THUMBNAIL"
    DisplayOther pv -> pv

-- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
--
-- @
-- In the absence of this parameter, the default value
-- "BADGE" MUST be used.
-- @
defaultDisplay :: NonEmpty Display
defaultDisplay = DisplayBadge :| []

-- | Email
--
-- [section 6.2 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
--
-- @
-- Parameter Name:  EMAIL
--
-- Purpose:  To specify an email address that is used to identify or
--    contact an organizer or attendee.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
-- emailparam = "EMAIL" "=" param-value
--
-- Description:  This property parameter MAY be specified on "ORGANIZER"
--    or "ATTENDEE" properties.  This property can be used in situations
--    where the calendar user address value of the "ORGANIZER" and
--    "ATTENDEE" properties is not likely to be an identifier that
--    recipients of scheduling messages could use to match the calendar
--    user with, for example, an address book entry.  The value of this
--    property is an email address that can easily be matched by
--    recipients.  Recipients can also use this value as an alternative
--    means of contacting the calendar user via email.  If a recipient's
--    calendar user agent allows the recipient to save contact
--    information based on the "ORGANIZER" or "ATTENDEE" properties,
--    those calendar user agents SHOULD use any "EMAIL" property
--    parameter value for the email address of the contact over any
--    mailto: calendar user address specified as the value of the
--    property.  Calendar user agents SHOULD NOT include an "EMAIL"
--    property parameter when its value matches the calendar user
--    address specified as the value of the property.
--
-- Example:
--
-- ATTENDEE;CN=Cyrus Daboo;EMAIL=cyrus@example.com:mailto:opaque-toke
--  n-1234@example.com
-- @
newtype Email = Email {unEmail :: ParamValue}
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString)

instance Validity Email

instance NFData Email

instance IsParameter Email where
  parameterName Proxy = "EMAIL"

  -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
  --
  -- @
  -- emailparam = "EMAIL" "=" param-value
  -- @
  parameterP = pure . Email

  -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
  --
  -- @
  -- emailparam = "EMAIL" "=" param-value
  -- @
  parameterB = unEmail

-- | Feature
--
-- [section 6.3 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
--
-- @
-- Parameter Name:  FEATURE
--
-- Purpose:  To specify a feature or features of a conference or
--    broadcast system.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
-- featureparam = "FEATURE" "=" featuretext *("," featuretext)
-- featuretext  =  ("AUDIO" /     ; Audio capability
--                  "CHAT" /      ; Chat or instant messaging
--                  "FEED" /      ; Blog or Atom feed
--                  "MODERATOR" / ; Moderator dial-in code
--                  "PHONE" /     ; Phone conference
--                  "SCREEN" /    ; Screen sharing
--                  "VIDEO" /     ; Video capability
--                  x-name /      ; Experimental type
--                  iana-token)   ; Other IANA-registered type
--
-- Description:  This property parameter MAY be specified on the
--    "CONFERENCE" property.  Multiple values can be specified.  The
--    "MODERATOR" value is used to indicate that the property value is
--    specific to the owner/initiator of the conference and contains a
--    URI that "activates" the system (e.g., a "moderator" access code
--    for a phone conference system that is different from the "regular"
--    access code).
--
-- Example:
--
-- CONFERENCE;VALUE=URI;FEATURE=AUDIO:rtsp://audio.example.com/
--  event
-- CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://video-chat.exam
--  ple.com/;group-id=1234
-- @
data Feature
  = -- | The conference has sound
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- ("AUDIO" /     ; Audio capability
    -- @
    FeatureAudio
  | -- | The conference has a chat
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- "CHAT" /      ; Chat or instant messaging
    -- @
    FeatureChat
  | -- | The conference has a feed
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- "FEED" /      ; Blog or Atom feed
    -- @
    FeatureFeed
  | -- | The way in for whoever leads the conference
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- "MODERATOR" / ; Moderator dial-in code
    -- @
    FeatureModerator
  | -- | The conference can be joined by phone
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- "PHONE" /     ; Phone conference
    -- @
    FeaturePhone
  | -- | The conference has screen sharing
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- "SCREEN" /    ; Screen sharing
    -- @
    FeatureScreen
  | -- | The conference has video
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- "VIDEO" /     ; Video capability
    -- @
    FeatureVideo
  | -- | An x-name or iana-token that ical does not know
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- x-name /      ; Experimental type
    -- iana-token)   ; Other IANA-registered type
    -- @
    FeatureOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity Feature where
  validate = validateFeature

{-# ANN validateFeature ("DisableMutations" :: String) #-}
validateFeature :: Feature -> Validation
validateFeature f =
  mconcat
    [ genericValidate f,
      case f of
        FeatureAudio -> valid
        FeatureChat -> valid
        FeatureFeed -> valid
        FeatureModerator -> valid
        FeaturePhone -> valid
        FeatureScreen -> valid
        FeatureVideo -> valid
        FeatureOther pv ->
          validateOtherToken
            (map parameterB [FeatureAudio, FeatureChat, FeatureFeed, FeatureModerator, FeaturePhone, FeatureScreen, FeatureVideo])
            pv
    ]

instance NFData Feature

instance IsParameter Feature where
  parameterName Proxy = "FEATURE"

  -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
  --
  -- @
  -- featureparam = "FEATURE" "=" featuretext *("," featuretext)
  --
  -- featuretext  =  ("AUDIO" /     ; Audio capability
  --                  "CHAT" /      ; Chat or instant messaging
  --                  "FEED" /      ; Blog or Atom feed
  --                  "MODERATOR" / ; Moderator dial-in code
  --                  "PHONE" /     ; Phone conference
  --                  "SCREEN" /    ; Screen sharing
  --                  "VIDEO" /     ; Video capability
  --                  x-name /      ; Experimental type
  --                  iana-token)   ; Other IANA-registered type
  -- @
  parameterP =
    validUnquotedParameterP $ \pv -> case paramValueCI pv of
      "AUDIO" -> FeatureAudio
      "CHAT" -> FeatureChat
      "FEED" -> FeatureFeed
      "MODERATOR" -> FeatureModerator
      "PHONE" -> FeaturePhone
      "SCREEN" -> FeatureScreen
      "VIDEO" -> FeatureVideo
      _ -> FeatureOther pv

  -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
  --
  -- @
  -- featureparam = "FEATURE" "=" featuretext *("," featuretext)
  --
  -- featuretext  =  ("AUDIO" /     ; Audio capability
  --                  "CHAT" /      ; Chat or instant messaging
  --                  "FEED" /      ; Blog or Atom feed
  --                  "MODERATOR" / ; Moderator dial-in code
  --                  "PHONE" /     ; Phone conference
  --                  "SCREEN" /    ; Screen sharing
  --                  "VIDEO" /     ; Video capability
  --                  x-name /      ; Experimental type
  --                  iana-token)   ; Other IANA-registered type
  -- @
  parameterB = \case
    FeatureAudio -> "AUDIO"
    FeatureChat -> "CHAT"
    FeatureFeed -> "FEED"
    FeatureModerator -> "MODERATOR"
    FeaturePhone -> "PHONE"
    FeatureScreen -> "SCREEN"
    FeatureVideo -> "VIDEO"
    FeatureOther pv -> pv

-- | Label
--
-- [section 6.4 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-6.4)
--
-- @
-- Parameter Name:  LABEL
--
-- Purpose:  To provide a human-readable label.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
-- labelparam = "LABEL" "=" param-value
--
-- Description:  This property parameter MAY be specified on the
--    "CONFERENCE" property.  It is anticipated that other extensions to
--    iCalendar will reuse this property parameter on new properties
--    that they define.  As a result, clients MUST expect to find this
--    property parameter present on many different properties.  It
--    provides a human-readable label that can be presented to calendar
--    users to allow them to discriminate between properties that might
--    be similar or provide additional information for properties that
--    are not self-describing.  The "LANGUAGE" property parameter can be
--    used to specify the language of the text in the parameter value
--    (as per Section 3.2.10 of [RFC5545]).
--
-- Example:
--
-- CONFERENCE;VALUE=URI;FEATURE=VIDEO;
--  LABEL="Web video chat, access code=76543";
--  :https://video-chat.example.com/;group-id=1234
-- @
newtype Label = Label {unLabel :: ParamValue}
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (IsString)

instance Validity Label

instance NFData Label

instance IsParameter Label where
  parameterName Proxy = "LABEL"

  -- [RFC 7986 section 6.4](https://datatracker.ietf.org/doc/html/rfc7986#section-6.4)
  --
  -- @
  -- labelparam = "LABEL" "=" param-value
  -- @
  parameterP = pure . Label

  -- [RFC 7986 section 6.4](https://datatracker.ietf.org/doc/html/rfc7986#section-6.4)
  --
  -- @
  -- labelparam = "LABEL" "=" param-value
  -- @
  parameterB = unLabel

-- | Link Relation
--
-- [section 6.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
--
-- @
-- Parameter name:  LINKREL
--
-- Purpose:  This property specifies the relationship of data referenced
--    by a LINK property.
--
-- Format Definition:  This parameter is defined by the following
--    notation:
--
--    linkrelparam = "LINKREL" "="
--                    (DQUOTE uri DQUOTE
--                   / iana-token)   ; Other IANA registered type
--
-- Description:  This parameter MUST be specified on all LINK properties
--    and define the type of reference.  This allows programs consuming
--    this data to automatically scan for references they support.
--    There is no default relation type.
--
--    Any link relation in the link registry established by [RFC8288],
--    or new link relations, may be used.  It is expected that link
--    relation types seeing significant usage in calendaring will have
--    the calendaring usage described in an RFC.
--
-- LINKREL=latest-version:  This identifies the latest version of the
--    event information.
--
-- Registration:  These relation types are registered in [RFC8288].
-- @
--
-- [section 3 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-3)
--
-- @
-- Two forms of relation types are defined in [RFC8288]: registered and
-- extension.  Registered relation types are added to the "Link
-- Relations" registry, as specified in Section 2.1.1 of [RFC8288].
-- Extension relation types, defined in Section 2.1.2 of [RFC8288], are
-- specified as unique URIs that are not registered in the registry.
--
-- The relation types defined in Section 6.1 will be registered with
-- IANA in accordance with the specifications in [RFC8288].
-- @
data LinkRelation
  = -- | An extension relation type
    --
    -- [RFC 9253 section 3](https://datatracker.ietf.org/doc/html/rfc9253#section-3)
    --
    -- @
    -- Extension relation types, defined in Section 2.1.2 of [RFC8288], are
    -- specified as unique URIs that are not registered in the registry.
    -- @
    LinkRelationURI !URI
  | -- | A registered relation type
    --
    -- [RFC 9253 section 3](https://datatracker.ietf.org/doc/html/rfc9253#section-3)
    --
    -- @
    -- Registered relation types are added to the "Link
    -- Relations" registry, as specified in Section 2.1.1 of [RFC8288].
    -- @
    LinkRelationToken !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity LinkRelation where
  validate = validateLinkRelation

{-# ANN validateLinkRelation ("DisableMutations" :: String) #-}
validateLinkRelation :: LinkRelation -> Validation
validateLinkRelation lr =
  mconcat
    [ genericValidate lr,
      case lr of
        LinkRelationURI _ -> valid
        LinkRelationToken pv -> validateOtherToken [] pv
    ]

instance NFData LinkRelation

instance IsParameter LinkRelation where
  parameterName Proxy = "LINKREL"

  -- A token cannot contain the colon that every URI has, so a quoted value is
  -- never ambiguous.
  --
  -- [RFC 9253 section 6.1](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
  --
  -- @
  -- linkrelparam = "LINKREL" "="
  --                 (DQUOTE uri DQUOTE
  --                / iana-token)   ; Other IANA registered type
  -- @
  parameterP pv = case pv of
    ParamValueQuoted t -> maybe (validUnquotedParameterP LinkRelationToken pv) (pure . LinkRelationURI) (parseURI t)
    ParamValueUnquoted _ -> validUnquotedParameterP LinkRelationToken pv

  -- [RFC 9253 section 6.1](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
  --
  -- @
  -- linkrelparam = "LINKREL" "="
  --                 (DQUOTE uri DQUOTE
  --                / iana-token)   ; Other IANA registered type
  -- @
  parameterB = \case
    LinkRelationURI uri -> quotedParamB renderURI uri
    LinkRelationToken pv -> pv

-- | Gap
--
-- [section 6.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-6.2)
--
-- @
-- Parameter name:  GAP
--
-- Purpose:  This property specifies the length of the gap, positive or
--    negative, between two components with a temporal relationship.
--
-- Format Definition:  This parameter is defined by the following
--    notation, where dur-value is defined in Section 3.3.6 of
--    [RFC5545]. :
--
--      gapparam      = "GAP" "=" dur-value
--
-- Description:  This parameter MAY be specified on the RELATED-TO
--    property and defines the duration of time between the predecessor
--    and successor in an interval.  When positive, it defines the lag
--    time between a task and its logical successor.  When negative, it
--    defines the lead time.
--
--    An example of lag time might be if Task-A is "paint the room" and
--    Task-B is "lay the carpets".  Then, Task-A may be related to
--    Task-B with RELTYPE=FINISHTOSTART with a gap of 1 day -- long
--    enough for the paint to dry.
--
--                ====================
--                |  paint the room  |--+
--                ====================  |
--                                      |(lag of one day)
--                                      |
--                                      |  ===================
--                                      +->| lay the carpet  |
--                                         ===================
--
--             Figure 5: Finish-to-Start Relationship with Lag
--
--    For an example of lead time, in constructing a two-story building,
--    the electrical work must be done before painting.  However, the
--    painter can move in to the first floor as the electricians move
--    upstairs.
--
--                =====================
--                |  electrical work  |--+
--                =====================  |
--                         +-------------+
--                         |(lead of estimated time)
--                         |  ==================
--                         +->|    painting    |
--                            ==================
--
--             Figure 6: Finish-to-Start Relationship with Lead
-- @
newtype Gap = Gap {unGap :: Duration}
  deriving stock (Show, Eq, Ord, Generic)

instance Validity Gap

instance NFData Gap

instance IsParameter Gap where
  parameterName Proxy = "GAP"

  -- [RFC 9253 section 6.2](https://datatracker.ietf.org/doc/html/rfc9253#section-6.2)
  --
  -- @
  -- gapparam      = "GAP" "=" dur-value
  -- @
  parameterP quoted = do
    pv <- infallible $ unquotedParameterValueP (parameterName (Proxy :: Proxy Gap)) quoted
    case runConformStrict (parseDuration (CI.original (paramValueCI pv))) of
      Left _ -> unfixableError $ ParameterParseErrorInvalidValue pv
      Right duration -> pure $ Gap duration

  -- [RFC 9253 section 6.2](https://datatracker.ietf.org/doc/html/rfc9253#section-6.2)
  --
  -- @
  -- gapparam      = "GAP" "=" dur-value
  -- @
  parameterB = ParamValueUnquoted . CI.mk . renderDuration . unGap
