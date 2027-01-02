{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- The property value component of a content line has a format that is
-- property specific.  Refer to the section describing each property for
-- a definition of this format.
-- @
module ICal.Property where

import Conformance
import Control.DeepSeq
import Control.Exception
import Control.Monad (forM_, mfilter, unless, void, when)
import Data.Bits (Bits, toIntegralSized)
import qualified Data.CaseInsensitive as CI
import qualified Data.Char as Char
import Data.Either (isRight)
import Data.Int
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.String
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Validity hiding (Location)
import Data.Validity.Text (decorateText)
import Data.Validity.Time ()
import Data.Void
import Data.Word
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Number
import ICal.Parameter
import ICal.Parameter.Known
import ICal.PropertyType
import ICal.Repair
import ICal.WholeTime

data PropertyParseError
  = PropertyParseErrorPropertyType !PropertyTypeParseError
  | PropertyParseErrorMismatchedPropertyName
      -- Expected
      !ContentLineName
      -- Actual
      !ContentLineName
  | PropertyParseErrorUnknownCalendarScale !Text
  | PropertyParseErrorUnReadableGeographicPosition !Text
  | PropertyParseErrorUnknownStatus !Text
  | PropertyParseErrorUnknownTransparency !Text
  | PropertyParseErrorUnknownColor !Text
  | PropertyParseErrorValueMismatch !ContentLineName !(Maybe ValueDataType) !(Maybe ValueDataType) ![ValueDataType]
  | PropertyParseErrorUnReadableStatusCode !Text
  | PropertyParseErrorUnReadableVersion !Text
  | PropertyParseErrorIntegerOutOfRange !ContentLineName !Int32
  | -- | A DURATION that is zero or negative
    PropertyParseErrorDurationNotPositive !Duration
  | -- | A property without a parameter that it requires, and that has no default
    PropertyParseErrorMissingParameter !ContentLineName !ParamName
  | -- | A hierarchical relationship with a URI, where only a UID is allowed
    PropertyParseErrorHierarchicalRelationshipWithURI !RelationshipType !URI
  | -- | An image with a format type that is not an image
    PropertyParseErrorImageFormatTypeNotImage !FormatType
  deriving (Show, Eq, Ord)

instance Exception PropertyParseError where
  displayException = \case
    -- [check:ref PropertyParseErrorPropertyType]
    PropertyParseErrorPropertyType ptpe -> displayException ptpe
    -- [check:ref PropertyParseErrorMismatchedPropertyName]
    PropertyParseErrorMismatchedPropertyName expected actual ->
      unwords
        [ "Expected content line with name",
          show @ContentLineName expected,
          "but got",
          show @ContentLineName actual,
          "instead."
        ]
    -- [check:ref PropertyParseErrorUnknownCalendarScale]
    PropertyParseErrorUnknownCalendarScale t -> unwords ["Unknown Calendar Scale:", show @Text t]
    -- [check:ref PropertyParseErrorUnReadableGeographicPosition]
    PropertyParseErrorUnReadableGeographicPosition t -> unwords ["Unreadable Geographic position:", show @Text t]
    -- [check:ref PropertyParseErrorUnknownStatus]
    PropertyParseErrorUnknownStatus t -> unwords ["Not a status of this component:", show @Text t]
    -- [check:ref PropertyParseErrorUnknownTransparency]
    PropertyParseErrorUnknownTransparency t -> unwords ["Unknown Transparency:", show @Text t]
    -- [check:ref PropertyParseErrorUnknownColor]
    PropertyParseErrorUnknownColor t -> unwords ["Unknown Color:", show @Text t]
    -- [check:ref PropertyParseErrorUnReadableStatusCode]
    PropertyParseErrorUnReadableStatusCode t -> unwords ["Unreadable status code:", show @Text t]
    -- [check:ref PropertyParseErrorUnReadableVersion]
    PropertyParseErrorUnReadableVersion t -> unwords ["Unreadable version:", show @Text t]
    -- [check:ref PropertyParseErrorIntegerOutOfRange]
    PropertyParseErrorIntegerOutOfRange name i -> unwords ["Integer out of range for", show @ContentLineName name, "property:", show @Int32 i]
    -- [check:ref PropertyParseErrorDurationNotPositive]
    PropertyParseErrorDurationNotPositive duration -> unwords ["The DURATION must be positive, but is not:", show @Duration duration]
    -- [check:ref PropertyParseErrorMissingParameter]
    PropertyParseErrorMissingParameter name param -> unwords ["The property", show @ContentLineName name, "must have a parameter", show @ParamName param, "but does not."]
    -- [check:ref PropertyParseErrorHierarchicalRelationshipWithURI]
    PropertyParseErrorHierarchicalRelationshipWithURI relationshipType uri -> unwords ["A relationship of type", show @RelationshipType relationshipType, "must have a UID as its value, but has a URI:", show @URI uri]
    -- [check:ref PropertyParseErrorImageFormatTypeNotImage]
    PropertyParseErrorImageFormatTypeNotImage formatType -> unwords ["The format type of an image must be an image type, but is:", show @FormatType formatType]
    -- [check:ref PropertyParseErrorValueMismatch]
    PropertyParseErrorValueMismatch name actualType mDefaultType otherTypes ->
      unlines
        [ unwords ["Mismatched value type for:", show @ContentLineName name],
          unwords ["Actual:", show @(Maybe ValueDataType) actualType],
          unwords ["Default:", maybe "none" (show @ValueDataType) mDefaultType],
          unwords ["Other options:", show @[ValueDataType] otherTypes]
        ]

data PropertyFixableError
  = PropertyFixableErrorPropertyType !PropertyTypeFixableError
  | -- | A priority outside of its range, which is clamped to the nearest bound
    PropertyFixableErrorPriorityClamped !Int32 !Priority
  | -- | Exception data of a request status with unescaped semicolons, which are
    -- kept as part of the exception data
    PropertyFixableErrorRequestStatusUnescapedSemicolon !Text
  | -- | A date-time that must be in UTC, but is not, which is read as if it
    -- were in UTC
    PropertyFixableErrorDateTimeNotUTC !DateTime
  | -- | A property without the VALUE parameter that it requires, which is read
    -- as the only value type that it can have
    PropertyFixableErrorMissingValueDataType !ContentLineName !ValueDataType
  | -- | A VALUE parameter that gives another value type than the property can
    -- have, which is ignored because the value parses without it
    PropertyFixableErrorWrongValueDataType !ContentLineName !(NonEmpty (NonEmpty ParamValue)) !ValueDataType
  | -- | A value that is a DATE, or a list of them, without the VALUE parameter
    -- that says so, which is read as a DATE
    PropertyFixableErrorDateWithoutValueDataType !ContentLineName !Text
  | -- | A parameter on the BEGIN or the END of a component, which is omitted
    --
    -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
    --
    -- @
    -- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
    --              icalbody
    --              "END" ":" "VCALENDAR" CRLF
    -- @
    PropertyFixableErrorDelimiterParameterOmitted !ContentLineName !ParamName !(NonEmpty ParamValue)
  | -- | A hierarchical relationship with a TEXT, where only a UID is allowed,
    -- which is read as a UID
    PropertyFixableErrorHierarchicalRelationshipWithText !RelationshipType !Text
  | -- | A geographic position with escapes, which only a TEXT can have
    PropertyFixableErrorGeographicPositionTextEncoded !Text
  | -- | Two versions with an escaped semicolon between them, as in a TEXT
    PropertyFixableErrorVersionEscapedSemicolon !Text
  | -- | A parameter that an ATTENDEE must not have in a VALARM or a VFREEBUSY,
    -- which is omitted
    PropertyFixableErrorParticipationParameterOmitted !ParamName !(NonEmpty ParamValue)
  | -- | A parameter that occurs more than once although the property allows it at
    -- most once, of which only the last occurrence is kept
    --
    -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; but MUST NOT occur more than once.
    -- ;
    -- (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
    -- (";" tzidparam) /
    -- @
    PropertyFixableErrorDuplicateParameter !ParamName
  | -- | A parameter with a list of values that occurs more than once although the
    -- property allows it at most once, of which the lists are combined
    --
    -- The values of each occurrence are as they were written.
    --
    -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; but MUST NOT occur more than once.
    -- ;
    -- (";" cutypeparam) / (";" memberparam) /
    -- @
    PropertyFixableErrorListParameterRepeated !ParamName !(NonEmpty (NonEmpty ParamValue))
  deriving (Show, Eq, Ord)

instance Exception PropertyFixableError where
  displayException = \case
    -- [check:ref PropertyFixableErrorPropertyType]
    PropertyFixableErrorPropertyType ptfe -> displayException ptfe
    -- [check:ref PropertyFixableErrorPriorityClamped]
    PropertyFixableErrorPriorityClamped i p ->
      unwords ["The priority", show @Int32 i, "is outside of the range 0 to 9, so it was clamped to", show @Word8 (unPriority p)]
    -- [check:ref PropertyFixableErrorRequestStatusUnescapedSemicolon]
    PropertyFixableErrorRequestStatusUnescapedSemicolon t ->
      unwords ["The exception data of a request status contains unescaped semicolons:", show @Text t]
    -- [check:ref PropertyFixableErrorDateTimeNotUTC]
    PropertyFixableErrorDateTimeNotUTC dt ->
      unwords ["The date-time must be in UTC, but is not, so it was read as if it were in UTC:", show @DateTime dt]
    -- [check:ref PropertyFixableErrorMissingValueDataType]
    PropertyFixableErrorMissingValueDataType name valueDataType ->
      unwords ["The property", show @ContentLineName name, "must have a VALUE parameter, but does not, so its value type was assumed to be", show @ValueDataType valueDataType]
    -- [check:ref PropertyFixableErrorWrongValueDataType]
    PropertyFixableErrorWrongValueDataType name occurrences expected ->
      unwords ["The VALUE parameter of", show @ContentLineName name, "gives a value type that the property cannot have, so it was ignored and the value was read as", concat [show @ValueDataType expected, ":"], show @(NonEmpty (NonEmpty ParamValue)) occurrences]
    -- [check:ref PropertyFixableErrorDateWithoutValueDataType]
    PropertyFixableErrorDateWithoutValueDataType name t ->
      unwords ["The value of", show @ContentLineName name, "is a DATE, but it has no VALUE parameter that says so, so it was read as a DATE:", show @Text t]
    -- [check:ref PropertyFixableErrorDelimiterParameterOmitted]
    PropertyFixableErrorDelimiterParameterOmitted name paramName values ->
      unwords ["The property", show @ContentLineName name, "must not have parameters, so this one was omitted:", show @ParamName paramName, show @(NonEmpty ParamValue) values]
    -- [check:ref PropertyFixableErrorHierarchicalRelationshipWithText]
    PropertyFixableErrorHierarchicalRelationshipWithText relationshipType t ->
      unwords ["A relationship of type", show @RelationshipType relationshipType, "must have a UID as its value, but has a TEXT, so it was read as a UID:", show @Text t]
    -- [check:ref PropertyFixableErrorGeographicPositionTextEncoded]
    PropertyFixableErrorGeographicPositionTextEncoded t ->
      unwords ["The geographic position was TEXT-encoded but should not have been:", show @Text t]
    -- [check:ref PropertyFixableErrorVersionEscapedSemicolon]
    PropertyFixableErrorVersionEscapedSemicolon t ->
      unwords ["The semicolon between two versions must not be escaped, but is, so it was read as the separator:", show @Text t]
    -- [check:ref PropertyFixableErrorParticipationParameterOmitted]
    PropertyFixableErrorParticipationParameterOmitted name values ->
      unwords ["A parameter that an ATTENDEE must not have in a VALARM or a VFREEBUSY was omitted:", show @ParamName name, show @(NonEmpty ParamValue) values]
    -- [check:ref PropertyFixableErrorDuplicateParameter]
    PropertyFixableErrorDuplicateParameter n ->
      unwords ["The parameter occurs more than once, so only its last occurrence was kept:", show @Text (CI.original (unParamName n))]
    -- [check:ref PropertyFixableErrorListParameterRepeated]
    PropertyFixableErrorListParameterRepeated name occurrences ->
      unwords ["The parameter occurs more than once, so its lists of values were combined:", show @Text (CI.original (unParamName name)), show @[[ParamValue]] (map NE.toList (NE.toList occurrences))]

-- | Calendar Properties
--
-- === [section 3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7)
--
-- @
-- The Calendar Properties are attributes that apply to the iCalendar
-- object, as a whole.  These properties do not appear within a calendar
-- component.  They SHOULD be specified after the "BEGIN:VCALENDAR"
-- delimiter string and prior to any calendar component.
-- @
--
-- === Laws
--
-- * The 'ContentLineValue' that is built is valid:
--
-- >>> forAllValid $ \property -> isValid (propertyB property)
--
-- * Anything parsed is valid:
--
-- >>> forAllValid $ \contentLineValue -> isValid (propertyP contentlineValue)
--
-- * The property roundtrips through 'ContentLineValue'.
--
-- >>> forAllValid $ \property -> propertyP (propertyB property) == Right property
class IsProperty property where
  -- Name of the property
  propertyName :: Proxy property -> ContentLineName

  -- | Parser for the property
  propertyP :: ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property

  -- | Builder for the property
  propertyB :: property -> ContentLineValue

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
propertyContentLineP ::
  forall property.
  (IsProperty property) =>
  ContentLine ->
  Conform PropertyParseError PropertyFixableError Void property
propertyContentLineP ContentLine {..} =
  let name = propertyName (Proxy :: Proxy property)
   in if contentLineName == name
        then infallible (parameterOccurrencesP name contentLineValue) >>= propertyP
        else unfixableError $ PropertyParseErrorMismatchedPropertyName name contentLineName

-- | Read the parameters of a property as its grammar lets them occur.
--
-- The result has one occurrence of each parameter that the property allows at
-- most once, and one value in each occurrence of a parameter that is repeated
-- instead of having a list of values.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param         = param-name "=" param-value *("," param-value)
-- ; Each property defines the specific ABNF for the parameters
-- ; allowed on the property.  Refer to specific properties for
-- ; precise parameter ABNF.
-- @
parameterOccurrencesP ::
  ContentLineName ->
  ContentLineValue ->
  Conform Void PropertyFixableError Void ContentLineValue
parameterOccurrencesP name clv = do
  params <-
    conformMapAll id (PropertyFixableErrorPropertyType . PropertyTypeFixableErrorParameter) id $
      M.traverseWithKey occurrencesInsteadOfListP (contentLineValueParams clv)
  let valueTypes = maybe [] (concatMap NE.toList) $ M.lookup (parameterName (Proxy :: Proxy ValueDataType)) params
  let isBinary = paramValueCI (parameterB ValueDataTypeBinary) `elem` map paramValueCI valueTypes
  let limited =
        S.unions
          [ parametersAtMostOnce name,
            if isBinary then parametersAtMostOnceWithBinary name else S.empty
          ]
  parsable <-
    conformMapAll id (PropertyFixableErrorPropertyType . PropertyTypeFixableErrorParameter) id $
      M.traverseWithKey withoutUnparsableOccurrencesP $
        M.restrictKeys params limited
  single <-
    M.traverseWithKey
      ( \paramName occurrences ->
          pure
            <$> if S.member paramName listParameterNames
              then combinedOccurrencesP paramName occurrences
              else lastOccurrenceP paramName occurrences
      )
      (M.filter ((> 1) . length) parsable)
  pure clv {contentLineValueParams = M.unions [single, parsable, params]}

-- | Keep only the last occurrence of a parameter that can only occur once.
--
-- [section 3.8.1.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.12)
--
-- @
-- summparam  = *(
-- [...]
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
lastOccurrenceP ::
  ParamName ->
  NonEmpty (NonEmpty ParamValue) ->
  Conform Void PropertyFixableError Void (NonEmpty ParamValue)
lastOccurrenceP name occurrences = do
  emitFixableError $ PropertyFixableErrorDuplicateParameter name
  pure $ NE.last occurrences

-- | Combine the lists of values of a parameter that can only occur once, in
-- order.
--
-- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
--
-- @
-- attparam   = *(
-- [...]
-- ; The following are OPTIONAL,
-- ; but MUST NOT occur more than once.
-- ;
-- (";" cutypeparam) / (";" memberparam) /
-- @
combinedOccurrencesP ::
  ParamName ->
  NonEmpty (NonEmpty ParamValue) ->
  Conform Void PropertyFixableError Void (NonEmpty ParamValue)
combinedOccurrencesP name occurrences = do
  emitFixableError $ PropertyFixableErrorListParameterRepeated name occurrences
  pure $ sconcat occurrences

-- | The parameters whose grammar has a list of values
--
-- [section 3.2.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.11)
--
-- @
-- memberparam        = "MEMBER" "=" DQUOTE cal-address DQUOTE
--                      *("," DQUOTE cal-address DQUOTE)
-- @
--
-- [check:ref KnownParameters]
listParameterNames :: Set ParamName
listParameterNames =
  S.fromList
    [ parameterName (Proxy :: Proxy Delegatee),
      parameterName (Proxy :: Proxy Delegator),
      parameterName (Proxy :: Proxy Display),
      parameterName (Proxy :: Proxy Feature),
      parameterName (Proxy :: Proxy Membership)
    ]

-- | The parameters that the grammar of a property names, and allows at most once
--
-- Any other parameter is an @other-param@, which may occur more than once.
-- That includes a parameter that RFC 5545 defines, on a property whose grammar
-- does not name it.
--
-- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
--
-- @
-- other-param   = (iana-param / x-param)
--
-- iana-param  = iana-token "=" param-value *("," param-value)
-- ; Some other IANA-registered iCalendar parameter.
-- @
--
-- What only the grammar of a BINARY value names is in
-- 'parametersAtMostOnceWithBinary' instead.
--
-- LINK can have more than one LINKREL.
-- Its other parameters follow the erratum, as they do in 'Link'.
--
-- [Erratum 8156](https://www.rfc-editor.org/errata/eid8156)
--
-- @
-- 1*(";" linkrelparam)
-- [";" fmttypeparam]
-- [";" labelparam]
-- [";" languageparam]
-- @
--
-- [check:ref KnownPropertyNames]
parametersAtMostOnce :: ContentLineName -> Set ParamName
parametersAtMostOnce =
  let limits :: Map ContentLineName (Set ParamName)
      limits =
        M.map S.fromList . M.fromList $
          [ ("ATTACH", ["FMTTYPE"]),
            ("ATTENDEE", ["CN", "CUTYPE", "DELEGATED-FROM", "DELEGATED-TO", "DIR", "LANGUAGE", "MEMBER", "PARTSTAT", "ROLE", "RSVP", "SENT-BY"]),
            ("CATEGORIES", ["LANGUAGE"]),
            ("COMMENT", ["ALTREP", "LANGUAGE"]),
            ("CONFERENCE", ["FEATURE", "LABEL", "LANGUAGE", "VALUE"]),
            ("CONTACT", ["ALTREP", "LANGUAGE"]),
            ("DESCRIPTION", ["ALTREP", "LANGUAGE"]),
            ("DTEND", ["TZID", "VALUE"]),
            ("DTSTART", ["TZID", "VALUE"]),
            ("DUE", ["TZID", "VALUE"]),
            ("EXDATE", ["TZID", "VALUE"]),
            ("FREEBUSY", ["FBTYPE"]),
            ("IMAGE", ["ALTREP", "DISPLAY", "FMTTYPE", "VALUE"]),
            ("LINK", ["FMTTYPE", "LABEL", "LANGUAGE", "VALUE"]),
            ("LOCATION", ["ALTREP", "LANGUAGE"]),
            ("NAME", ["ALTREP", "LANGUAGE"]),
            ("ORGANIZER", ["CN", "DIR", "LANGUAGE", "SENT-BY"]),
            ("RDATE", ["TZID", "VALUE"]),
            ("RECURRENCE-ID", ["RANGE", "TZID", "VALUE"]),
            ("REFRESH-INTERVAL", ["VALUE"]),
            ("RELATED-TO", ["GAP", "RELTYPE", "VALUE"]),
            ("REQUEST-STATUS", ["LANGUAGE"]),
            ("RESOURCES", ["ALTREP", "LANGUAGE"]),
            ("SUMMARY", ["ALTREP", "LANGUAGE"]),
            ("TRIGGER", ["RELATED", "VALUE"]),
            ("TZNAME", ["LANGUAGE"])
          ]
   in \name -> M.findWithDefault S.empty name limits

-- | The parameters that the grammar of a property has only once with a BINARY
-- value, on top of 'parametersAtMostOnce'
--
-- With a URI, each of them is an @other-param@.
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
parametersAtMostOnceWithBinary :: ContentLineName -> Set ParamName
parametersAtMostOnceWithBinary = \case
  "ATTACH" -> S.fromList ["ENCODING", "VALUE"]
  "IMAGE" -> S.singleton "ENCODING"
  _ -> S.empty

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
propertyContentLineB :: forall property. (IsProperty property) => property -> ContentLine
propertyContentLineB = ContentLine (propertyName (Proxy :: Proxy property)) . propertyB

viaPropertyTypeP ::
  forall propertyType property.
  (IsPropertyType propertyType) =>
  (propertyType -> Conform PropertyParseError PropertyFixableError Void property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
viaPropertyTypeP func clv = do
  propertyType <- conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $ typedPropertyTypeP clv
  func propertyType

-- | Parse an INTEGER property into a representation that holds fewer values
-- than INTEGER does
--
-- A value that does not fit, or that the property does not allow, is refused.
narrowIntegerPropertyP ::
  (Integral narrow, Bits narrow, Validity property) =>
  ContentLineName ->
  (narrow -> property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
narrowIntegerPropertyP name func = viaPropertyTypeP $ \i -> case mfilter isValid (func <$> toIntegralSized (i :: Int32)) of
  Nothing -> unfixableError $ PropertyParseErrorIntegerOutOfRange name i
  Just property -> pure property

wrapPropertyTypeP ::
  (IsPropertyType propertyType) =>
  (propertyType -> property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
wrapPropertyTypeP func = viaPropertyTypeP (pure . func)

-- | A property without a default value type, that can have only one.
--
-- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
--
-- @
-- New properties defined in this specification use the term "no
-- default" in the "Value Type" definition to indicate that the "VALUE"
-- parameter has to be included.
-- @
--
-- Parsing one without a VALUE parameter reads it as the only value type that it
-- can have, as a fixable error.
wrapPropertyTypeWithoutDefaultP ::
  forall propertyType property.
  (IsPropertyType propertyType, IsProperty property) =>
  (propertyType -> property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
wrapPropertyTypeWithoutDefaultP func clv = do
  infallible $
    reportMissingValueDataType
      (propertyName (Proxy :: Proxy property))
      (propertyTypeValueType (Proxy :: Proxy propertyType))
      clv
  wrapPropertyTypeP func clv

-- | Report that there is no VALUE parameter, and that this value type was
-- assumed.
reportMissingValueDataType ::
  ContentLineName ->
  ValueDataType ->
  ContentLineValue ->
  Conform Void PropertyFixableError Void ()
reportMissingValueDataType name assumed clv =
  when (M.notMember (parameterName (Proxy :: Proxy ValueDataType)) (contentLineValueParams clv)) $
    emitFixableError $
      PropertyFixableErrorMissingValueDataType name assumed

-- | A property of which the value is a DATE-TIME, unless its VALUE parameter says
-- that it is a DATE.
--
-- Parsing a DATE without that VALUE parameter reads it as a DATE, as a fixable
-- error.
-- Only a value that is a DATE exactly can be one, because a guess about any
-- other value could give another day.
--
-- [RFC 5545 section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
--
-- @
-- If the property's value is the default value type, then this
-- parameter need not be specified.  However, if the property's
-- default value type is overridden by some other allowable value
-- type, then this parameter MUST be specified.
-- @
--
-- That leaves out the TZID too:
--
-- [RFC 5545 section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
wrapDateTimeOrDateP ::
  forall property.
  (IsProperty property) =>
  (DateTime -> property) ->
  (Date -> property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
wrapDateTimeOrDateP fromDateTime fromDate clv = do
  case runConformStrict (propertyTypeP (mkSimpleContentLineValue (contentLineValueRaw clv))) of
    Left _ -> wrapPropertyTypeP fromDateTime clv
    Right date -> do
      infallible $ reportDateWithoutValueDataType (propertyName (Proxy :: Proxy property)) clv
      pure (fromDate date)

-- | A property of which the value is a list of DATE-TIMEs, unless its VALUE
-- parameter says that it is a list of DATEs.
--
-- As for a single value, parsing DATEs without that VALUE parameter reads them
-- as DATEs, as a fixable error.
-- That needs at least one value that is a DATE exactly, and none that is a
-- DATE-TIME, because that is the default value type.
--
-- [RFC 5545 section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
--
-- @
-- If the property's value is the default value type, then this
-- parameter need not be specified.  However, if the property's
-- default value type is overridden by some other allowable value
-- type, then this parameter MUST be specified.
-- @
wrapDateTimesOrDatesP ::
  forall property.
  (IsProperty property) =>
  (DateTimes -> property) ->
  (NESet Date -> property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
wrapDateTimesOrDatesP fromDateTimes fromDates clv = do
  let withoutParameters = mkSimpleContentLineValue (contentLineValueRaw clv)
  -- An escaped comma can separate two values too.
  let writtenValues = T.split (`elem` [',', '\\']) (contentLineValueRaw clv)
  -- This looks for digits first, so that a list of DATE-TIMEs is not parsed here.
  let isDate :: Text -> Bool
      isDate written = T.all Char.isDigit written && isRight (runConformStrict (dateP (mkSimpleContentLineValue written)))
  let isDateTime :: Text -> Bool
      isDateTime = isRight . runConformLenient . dateTimeP . mkSimpleContentLineValue
  if any isDate writtenValues && not (any isDateTime writtenValues)
    then do
      infallible $ reportDateWithoutValueDataType (propertyName (Proxy :: Proxy property)) clv
      wrapPropertyTypeP fromDates withoutParameters
    else wrapPropertyTypeP fromDateTimes clv

-- | Report that a value without the VALUE parameter for a DATE was read as one,
-- and that this leaves out its TZID.
reportDateWithoutValueDataType ::
  ContentLineName ->
  ContentLineValue ->
  Conform Void PropertyFixableError Void ()
reportDateWithoutValueDataType name clv = do
  emitFixableError $ PropertyFixableErrorDateWithoutValueDataType name (contentLineValueRaw clv)
  void $ conformMapAll id PropertyFixableErrorPropertyType id $ withoutTimeZoneIdentifierP clv

-- | Parse a property that can only have this value type, with a parser that does
-- not look at its VALUE parameter.
--
-- If the VALUE parameter gives another value type, then lenient parsing ignores
-- it, as a fixable error, but only if the value parses without it.
--
-- [RFC 5545 section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
--
-- @
-- valuetypeparam = "VALUE" "=" valuetype
-- [...]
-- If the property's value is the default value type, then this
-- parameter need not be specified.  However, if the property's
-- default value type is overridden by some other allowable value
-- type, then this parameter MUST be specified.
-- @
ignoringWrongValueTypeP ::
  forall property.
  (IsProperty property) =>
  ValueDataType ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
ignoringWrongValueTypeP expected parser clv = do
  let valueTypeP = conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $ propertyTypeValueTypeP expected clv
  let mOccurrences = M.lookup (parameterName (Proxy :: Proxy ValueDataType)) (contentLineValueParams clv)
  case (mOccurrences, runConformLenient valueTypeP, runConformLenient (parser clv)) of
    (Just occurrences, Left _, Right _) ->
      infallible $ reportWrongValueDataType (propertyName (Proxy :: Proxy property)) expected occurrences
    _ -> valueTypeP
  parser clv

-- | Report that the VALUE parameter gives another value type than the one that
-- was read.
reportWrongValueDataType ::
  ContentLineName ->
  ValueDataType ->
  NonEmpty (NonEmpty ParamValue) ->
  Conform Void PropertyFixableError Void ()
reportWrongValueDataType name expected occurrences =
  emitFixableError $ PropertyFixableErrorWrongValueDataType name occurrences expected

-- | A date-time that the spec requires to be in UTC.
--
-- Parsing one that is not reads it as if it were in UTC, as a fixable error.
--
-- [section 3.8.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.1)
--
-- @
-- The value MUST be specified as a date with UTC time.
-- @
--
-- [section 3.8.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.2)
--
-- @
-- The value MUST be specified in the UTC time format.
-- @
--
-- [Erratum 3038](https://www.rfc-editor.org/errata/eid3038)
--
-- @
-- The time value MUST be in the DATE WITH UTC TIME form defined for the
-- DATE-TIME value type.
-- [...]
-- Description:  This property is also useful to protocols such as
-- @
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- date-time  = date "T" time ;As specified in the DATE and TIME
--                            ;value definitions
-- @
utcDateTimeP :: ContentLineValue -> Conform PropertyParseError PropertyFixableError Void WholeUTCTime
utcDateTimeP clv = do
  dateTime <- conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $ propertyTypeP clv
  infallible $ dateTimeReadAsUTC dateTime

-- | Read a date-time that is not in UTC as if it were.
dateTimeReadAsUTC :: DateTime -> Conform Void PropertyFixableError Void WholeUTCTime
dateTimeReadAsUTC dateTime = case dateTime of
  DateTimeUTC u -> pure u
  DateTimeFloating lt -> do
    emitFixableError $ PropertyFixableErrorDateTimeNotUTC dateTime
    pure $ wholeLocalTimeToUTC Time.utc lt
  DateTimeZoned _ lt -> do
    emitFixableError $ PropertyFixableErrorDateTimeNotUTC dateTime
    pure $ wholeLocalTimeToUTC Time.utc lt

viaTextListP ::
  (NonEmpty Text -> Conform PropertyParseError PropertyFixableError Void property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
viaTextListP func clv = do
  texts <- conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $ textListP clv
  func texts

propertyParamP ::
  (IsParameter param) =>
  ContentLineValue ->
  Conform
    PropertyParseError
    PropertyFixableError
    Void
    (Maybe param)
propertyParamP clv =
  conformMapAll (PropertyParseErrorPropertyType . PropertyTypeParseErrorParameter) (PropertyFixableErrorPropertyType . PropertyTypeFixableErrorParameter) id $
    optionalParam $
      contentLineValueParams clv

propertyParamWithDefaultP ::
  (IsParameter param) =>
  param ->
  ContentLineValue ->
  Conform
    PropertyParseError
    PropertyFixableError
    Void
    param
propertyParamWithDefaultP defaultValue clv = fromMaybe defaultValue <$> propertyParamP clv

-- | The values of a parameter that the property requires, and that has no
-- default.
requiredPropertyParamsP ::
  forall param.
  (IsParameter param) =>
  ContentLineName ->
  ContentLineValue ->
  Conform
    PropertyParseError
    PropertyFixableError
    Void
    (NonEmpty param)
requiredPropertyParamsP name clv =
  propertyParamListP clv >>= \case
    param : params -> pure (param :| params)
    [] -> unfixableError $ PropertyParseErrorMissingParameter name (parameterName (Proxy :: Proxy param))

propertyParamListP ::
  (IsParameter param) =>
  ContentLineValue ->
  Conform
    PropertyParseError
    PropertyFixableError
    Void
    [param]
propertyParamListP clv =
  conformMapAll (PropertyParseErrorPropertyType . PropertyTypeParseErrorParameter) (PropertyFixableErrorPropertyType . PropertyTypeFixableErrorParameter) id $
    listParam $
      contentLineValueParams clv

-- | A delimiter of a component, which has no parameters.
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
--              icalbody
--              "END" ":" "VCALENDAR" CRLF
-- @
--
-- Parsing omits each parameter without reading its value, as a fixable error.
-- That includes a VALUE, because the grammar leaves no other value type to
-- choose.
delimiterP ::
  forall property.
  (IsProperty property) =>
  (Text -> property) ->
  (ContentLineValue -> Conform PropertyParseError PropertyFixableError Void property)
delimiterP func clv =
  infallible (omitDelimiterParameters (propertyName (Proxy :: Proxy property)) clv) >>= wrapPropertyTypeP func

-- | Leave out every parameter of a BEGIN or an END.
omitDelimiterParameters ::
  ContentLineName ->
  ContentLineValue ->
  Conform Void PropertyFixableError Void ContentLineValue
omitDelimiterParameters delimiterName clv = do
  forM_ (paramList (contentLineValueParams clv)) $ \(name, values) ->
    emitFixableError $ PropertyFixableErrorDelimiterParameterOmitted delimiterName name values
  pure clv {contentLineValueParams = M.empty}

-- | BEGIN of a calendar property
newtype Begin = Begin {unBegin :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity Begin

instance NFData Begin

instance IsProperty Begin where
  propertyName Proxy = "BEGIN"

  -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
  --
  -- @
  -- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
  --              icalbody
  --              "END" ":" "VCALENDAR" CRLF
  -- @
  propertyP = delimiterP Begin

  -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
  --
  -- @
  -- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
  --              icalbody
  --              "END" ":" "VCALENDAR" CRLF
  -- @
  propertyB = propertyTypeB . unBegin

-- | END of a calendar property
newtype End = End {unEnd :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity End

instance NFData End

instance IsProperty End where
  propertyName Proxy = "END"

  -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
  --
  -- @
  -- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
  --              icalbody
  --              "END" ":" "VCALENDAR" CRLF
  -- @
  propertyP = delimiterP End

  -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
  --
  -- @
  -- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
  --              icalbody
  --              "END" ":" "VCALENDAR" CRLF
  -- @
  propertyB = propertyTypeB . unEnd

-- | Calendar Scale
--
-- === [section 3.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.1)
--
-- @
-- Property Name:  CALSCALE
--
-- Purpose:  This property defines the calendar scale used for the
--    calendar information specified in the iCalendar object.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in an iCalendar
--    object.  The default value is "GREGORIAN".
--
-- Description:  This memo is based on the Gregorian calendar scale.
--    The Gregorian calendar scale is assumed if this property is not
--    specified in the iCalendar object.  It is expected that other
--    calendar scales will be defined in other specifications or by
--    future versions of this memo.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     calscale   = "CALSCALE" calparam ":" calvalue CRLF
--
--     calparam   = *(";" other-param)
--
--     calvalue   = "GREGORIAN"
--
-- Example:  The following is an example of this property:
--
--     CALSCALE:GREGORIAN
-- @
data CalendarScale
  = CalendarScaleGregorian
  deriving (Show, Eq, Ord, Generic)

instance Validity CalendarScale

instance NFData CalendarScale

instance IsProperty CalendarScale where
  propertyName Proxy = "CALSCALE"

  -- [section 3.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.1)
  --
  -- @
  -- calscale   = "CALSCALE" calparam ":" calvalue CRLF
  --
  -- calparam   = *(";" other-param)
  --
  -- calvalue   = "GREGORIAN"
  -- @
  propertyP = viaPropertyTypeP $ \t ->
    case asciiToUpper t of
      "GREGORIAN" -> pure CalendarScaleGregorian
      _ -> unfixableError $ PropertyParseErrorUnknownCalendarScale t

  -- [section 3.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.1)
  --
  -- @
  -- calscale   = "CALSCALE" calparam ":" calvalue CRLF
  --
  -- calparam   = *(";" other-param)
  --
  -- calvalue   = "GREGORIAN"
  -- @
  propertyB =
    propertyTypeB . \case
      CalendarScaleGregorian -> "GREGORIAN" :: Text

-- | Default Calendar Scale
--
-- [section 3.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.1)
--
-- @
-- The default value is "GREGORIAN".
-- @
defaultCalendarScale :: CalendarScale
defaultCalendarScale = CalendarScaleGregorian

-- | Method
--
-- === [section 3.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.2)
--
-- @
-- Property Name:  METHOD
--
-- Purpose:  This property defines the iCalendar object method
--    associated with the calendar object.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in an iCalendar
--    object.
--
-- Description:  When used in a MIME message entity, the value of this
--    property MUST be the same as the Content-Type "method" parameter
--    value.  If either the "METHOD" property or the Content-Type
--    "method" parameter is specified, then the other MUST also be
--    specified.
--
--    No methods are defined by this specification.  This is the subject
--    of other specifications, such as the iCalendar Transport-
--    independent Interoperability Protocol (iTIP) defined by [2446bis].
--
--    If this property is not present in the iCalendar object, then a
--    scheduling transaction MUST NOT be assumed.  In such cases, the
--    iCalendar object is merely being used to transport a snapshot of
--    some calendar information; without the intention of conveying a
--    scheduling semantic.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     method     = "METHOD" metparam ":" metvalue CRLF
--
--     metparam   = *(";" other-param)
--
--     metvalue   = iana-token
--
-- Example:  The following is a hypothetical example of this property to
--    convey that the iCalendar object is a scheduling request:
--
--     METHOD:REQUEST
-- @
newtype Method = Method {unMethod :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity Method where
  validate = validateMethod

{-# ANN validateMethod ("DisableMutations" :: String) #-}
validateMethod :: Method -> Validation
validateMethod x =
  mconcat
    [ genericValidate x,
      -- metvalue = iana-token
      declare "The method is not empty" $ not $ T.null $ unMethod x,
      decorateText (unMethod x) validateNameChar
    ]

instance NFData Method

instance IsProperty Method where
  propertyName Proxy = "METHOD"

  -- [section 3.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.2)
  --
  -- @
  -- method     = "METHOD" metparam ":" metvalue CRLF
  --
  -- metparam   = *(";" other-param)
  --
  -- metvalue   = iana-token
  -- @
  propertyP = wrapPropertyTypeP Method

  -- [section 3.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.2)
  --
  -- @
  -- method     = "METHOD" metparam ":" metvalue CRLF
  --
  -- metparam   = *(";" other-param)
  --
  -- metvalue   = iana-token
  -- @
  propertyB = propertyTypeB . unMethod

-- | X-WR-TIMEZONE
--
-- This property is __not__ part of any specification, but it is emitted by many calendar
-- producers (Google Calendar, Apple Calendar, ...) to declare the calendar's
-- default display time zone. Because it is so common in the wild, we keep it
-- rather than dropping it, so that consumers can render floating and absolute
-- (UTC) times in the calendar's intended zone.
--
-- Its value is a time zone identifier, matching the "TZID" of a "VTIMEZONE"
-- component in the same calendar.
newtype CalendarTimeZoneIdentifier = CalendarTimeZoneIdentifier {unCalendarTimeZoneIdentifier :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity CalendarTimeZoneIdentifier where
  validate = validateCalendarTimeZoneIdentifier

{-# ANN validateCalendarTimeZoneIdentifier ("DisableMutations" :: String) #-}
validateCalendarTimeZoneIdentifier :: CalendarTimeZoneIdentifier -> Validation
validateCalendarTimeZoneIdentifier x =
  mconcat
    [ genericValidate x,
      validateTextValue (unCalendarTimeZoneIdentifier x)
    ]

instance NFData CalendarTimeZoneIdentifier

instance IsProperty CalendarTimeZoneIdentifier where
  propertyName Proxy = "X-WR-TIMEZONE"

  -- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
  --
  -- @
  -- x-prop = x-name *(";" icalparameter) ":" value CRLF
  -- @
  propertyP = wrapPropertyTypeP CalendarTimeZoneIdentifier

  -- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
  --
  -- @
  -- x-prop = x-name *(";" icalparameter) ":" value CRLF
  -- @
  propertyB = propertyTypeB . unCalendarTimeZoneIdentifier

-- | Product Identifier
--
-- === [section 3.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.3)
--
-- @
-- Property Name:  PRODID
--
-- Purpose:  This property specifies the identifier for the product that
--    created the iCalendar object.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  The property MUST be specified once in an iCalendar
--    object.
--
-- Description:  The vendor of the implementation SHOULD assure that
--    this is a globally unique identifier; using some technique such as
--    an FPI value, as defined in [ISO.9070.1991].
--
--    This property SHOULD NOT be used to alter the interpretation of an
--    iCalendar object beyond the semantics specified in this memo.  For
--    example, it is not to be used to further the understanding of non-
--    standard properties.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     prodid     = "PRODID" pidparam ":" pidvalue CRLF
--
--     pidparam   = *(";" other-param)
--
--     pidvalue   = text
--     ;Any text that describes the product and version
--     ;and that is generally assured of being unique.
--
-- Example:  The following is an example of this property.  It does not
--    imply that English is the default language.
--
--     PRODID:-//ABC Corporation//NONSGML My Product//EN
-- @
--
-- TODO fulfil this SHOULD:
-- @
-- Description:  The vendor of the implementation SHOULD assure that
--    this is a globally unique identifier; using some technique such as
--    an FPI value, as defined in [ISO.9070.1991].
-- @
newtype ProductIdentifier = ProductIdentifier {unProductIdentifier :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity ProductIdentifier where
  validate = validateProductIdentifier

{-# ANN validateProductIdentifier ("DisableMutations" :: String) #-}
validateProductIdentifier :: ProductIdentifier -> Validation
validateProductIdentifier x =
  mconcat
    [ genericValidate x,
      validateTextValue (unProductIdentifier x)
    ]

instance NFData ProductIdentifier

instance IsProperty ProductIdentifier where
  propertyName Proxy = "PRODID"

  -- [section 3.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.3)
  --
  -- @
  -- prodid     = "PRODID" pidparam ":" pidvalue CRLF
  --
  -- pidparam   = *(";" other-param)
  --
  -- pidvalue   = text
  -- ;Any text that describes the product and version
  -- ;and that is generally assured of being unique.
  -- @
  propertyP = wrapPropertyTypeP ProductIdentifier

  -- [section 3.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.3)
  --
  -- @
  -- prodid     = "PRODID" pidparam ":" pidvalue CRLF
  --
  -- pidparam   = *(";" other-param)
  --
  -- pidvalue   = text
  -- ;Any text that describes the product and version
  -- ;and that is generally assured of being unique.
  -- @
  propertyB = propertyTypeB . unProductIdentifier

-- |
--
-- === [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
--
-- @
-- Property Name:  VERSION
--
-- Purpose:  This property specifies the identifier corresponding to the
--    highest version number or the minimum and maximum range of the
--    iCalendar specification that is required in order to interpret the
--    iCalendar object.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property MUST be specified once in an iCalendar
--    object.
--
-- Description:  A value of "2.0" corresponds to this memo.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     version    = "VERSION" verparam ":" vervalue CRLF
--
--     verparam   = *(";" other-param)
--
--     vervalue   = "2.0"         ;This memo
--                / maxver
--                / (minver ";" maxver)
--
--     minver     = <A IANA-registered iCalendar version identifier>
--     ;Minimum iCalendar version needed to parse the iCalendar object.
--
--     maxver     = <A IANA-registered iCalendar version identifier>
--     ;Maximum iCalendar version needed to parse the iCalendar object.
--
-- Example:  The following is an example of this property:
--
--     VERSION:2.0
-- @
data Version = Version
  { versionMinimum :: !(Maybe VersionIdentifier),
    versionMaximum :: !VersionIdentifier
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Version

instance NFData Version

instance IsProperty Version where
  propertyName Proxy = "VERSION"

  -- [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
  --
  -- @
  -- version    = "VERSION" verparam ":" vervalue CRLF
  --
  -- verparam   = *(";" other-param)
  --
  -- vervalue   = "2.0"         ;This memo
  --            / maxver
  --            / (minver ";" maxver)
  --
  -- minver     = <A IANA-registered iCalendar version identifier>
  -- ;Minimum iCalendar version needed to parse the iCalendar object.
  --
  -- maxver     = <A IANA-registered iCalendar version identifier>
  -- ;Maximum iCalendar version needed to parse the iCalendar object.
  -- @
  propertyP clv = do
    conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $
      propertyTypeValueTypeP ValueDataTypeText clv
    -- Needs an erratum: The value type is TEXT, in which a semicolon is
    -- escaped, but the grammar separates two versions with one that is not.
    -- We follow the grammar, and an escaped semicolon is a fixable error.
    -- Issue: https://github.com/NorfairKing/ical/issues/234
    -- Erratum: not submitted yet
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
    parseVersion (contentLineValueRaw clv)

  -- [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
  --
  -- @
  -- version    = "VERSION" verparam ":" vervalue CRLF
  --
  -- verparam   = *(";" other-param)
  --
  -- vervalue   = "2.0"         ;This memo
  --            / maxver
  --            / (minver ";" maxver)
  --
  -- minver     = <A IANA-registered iCalendar version identifier>
  -- ;Minimum iCalendar version needed to parse the iCalendar object.
  --
  -- maxver     = <A IANA-registered iCalendar version identifier>
  -- ;Maximum iCalendar version needed to parse the iCalendar object.
  -- @
  propertyB = mkSimpleContentLineValue . renderVersion

-- [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
--
-- @
-- vervalue   = "2.0"         ;This memo
--            / maxver
--            / (minver ";" maxver)
--
-- minver     = <A IANA-registered iCalendar version identifier>
-- ;Minimum iCalendar version needed to parse the iCalendar object.
--
-- maxver     = <A IANA-registered iCalendar version identifier>
-- ;Maximum iCalendar version needed to parse the iCalendar object.
-- @
parseVersion :: Text -> Conform PropertyParseError PropertyFixableError Void Version
parseVersion t = do
  let identifierP :: Text -> Conform PropertyParseError PropertyFixableError Void VersionIdentifier
      identifierP i =
        let identifier = VersionIdentifier i
         in if isValid identifier
              then pure identifier
              else unfixableError $ PropertyParseErrorUnReadableVersion t
  separated <- infallible $ unescapeVersionSeparator t
  case T.splitOn ";" separated of
    [maximumVersion] -> Version Nothing <$> identifierP maximumVersion
    [minimumVersion, maximumVersion] -> Version . Just <$> identifierP minimumVersion <*> identifierP maximumVersion
    _ -> unfixableError $ PropertyParseErrorUnReadableVersion t

-- | Read an escaped semicolon between two versions as the separator.
--
-- Only an escape between two valid versions is a mistake that this can repair.
--
-- [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
--
-- @
-- vervalue   = "2.0"         ;This memo
--            / maxver
--            / (minver ";" maxver)
-- @
unescapeVersionSeparator :: Text -> Conform Void PropertyFixableError Void Text
unescapeVersionSeparator t = case T.splitOn "\\;" t of
  versions@[_, _] | all (isValid . VersionIdentifier) versions -> do
    emitFixableError $ PropertyFixableErrorVersionEscapedSemicolon t
    pure $ T.intercalate ";" versions
  _ -> pure t

-- [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
--
-- @
-- vervalue   = "2.0"         ;This memo
--            / maxver
--            / (minver ";" maxver)
--
-- minver     = <A IANA-registered iCalendar version identifier>
-- ;Minimum iCalendar version needed to parse the iCalendar object.
--
-- maxver     = <A IANA-registered iCalendar version identifier>
-- ;Maximum iCalendar version needed to parse the iCalendar object.
-- @
renderVersion :: Version -> Text
renderVersion Version {..} =
  T.intercalate ";" $
    map unVersionIdentifier $
      case versionMinimum of
        Nothing -> [versionMaximum]
        Just minimumVersion -> [minimumVersion, versionMaximum]

-- | An IANA-registered iCalendar version identifier, such as @2.0@.
--
-- [section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
--
-- @
--        vervalue   = "2.0"         ;This memo
--                   / maxver
--                   / (minver ";" maxver)
--
--        minver     = <A IANA-registered iCalendar version identifier>
--        ;Minimum iCalendar version needed to parse the iCalendar object.
--
--        maxver     = <A IANA-registered iCalendar version identifier>
--        ;Maximum iCalendar version needed to parse the iCalendar object.
-- @
--
-- The grammar does not say what an identifier looks like, so this is any
-- non-empty text that fits in a property value and leaves the semicolon to
-- separate the minimum from the maximum version, and the backslash to escape it.
newtype VersionIdentifier = VersionIdentifier {unVersionIdentifier :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity VersionIdentifier where
  validate = validateVersionIdentifier

{-# ANN validateVersionIdentifier ("DisableMutations" :: String) #-}
validateVersionIdentifier :: VersionIdentifier -> Validation
validateVersionIdentifier identifier@(VersionIdentifier t) =
  mconcat
    [ genericValidate identifier,
      declare "The identifier is not empty" $ not $ T.null t,
      decorateText t $ \c ->
        declare "The character is a VALUE-CHAR other than a semicolon or a backslash" $
          c == ' ' || c == '\t' || (c >= '!' && c /= '\DEL' && c /= ';' && c /= '\\')
    ]

instance NFData VersionIdentifier

-- | The current version
version20 :: Version
version20 =
  Version
    { versionMinimum = Nothing,
      versionMaximum = VersionIdentifier "2.0"
    }

-- [section 3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8)
--
-- @
-- The following properties can appear within calendar components, as
-- specified by each component property definition.
-- @

-- [section 3.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1)
--
-- @
-- The following properties specify descriptive information about
-- calendar components.
-- @

-- | Attachment
--
-- === [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
--
-- @
-- Property Name:  ATTACH
--
-- Purpose:  This property provides the capability to associate a
--    document object with a calendar component.
--
-- Value Type:  The default value type for this property is URI.  The
--    value type can also be set to BINARY to indicate inline binary
--    encoded content information.
--
-- Property Parameters:  IANA, non-standard, inline encoding, and value
--    data type property parameters can be specified on this property.
--    The format type parameter can be specified on this property and is
--    RECOMMENDED for inline binary encoded content information.
--
-- Conformance:  This property can be specified multiple times in a
--    "VEVENT", "VTODO", "VJOURNAL", or "VALARM" calendar component with
--    the exception of AUDIO alarm that only allows this property to
--    occur once.
--
-- Description:  This property is used in "VEVENT", "VTODO", and
--    "VJOURNAL" calendar components to associate a resource (e.g.,
--    document) with the calendar component.  This property is used in
--    "VALARM" calendar components to specify an audio sound resource or
--    an email message attachment.  This property can be specified as a
--    URI pointing to a resource or as inline binary encoded content.
--
--    When this property is specified as inline binary encoded content,
--    calendar applications MAY attempt to guess the media type of the
--    resource via inspection of its content if and only if the media
--    type of the resource is not given by the "FMTTYPE" parameter.  If
--    the media type remains unknown, calendar applications SHOULD treat
--    it as type "application/octet-stream".
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     attach     = "ATTACH" attachparam ( ":" uri ) /
--                  (
--                    ";" "ENCODING" "=" "BASE64"
--                    ";" "VALUE" "=" "BINARY"
--                    ":" binary
--                  )
--                  CRLF
--
--     attachparam = *(
--                 ;
--                 ; The following is OPTIONAL for a URI value,
--                 ; RECOMMENDED for a BINARY value,
--                 ; and MUST NOT occur more than once.
--                 ;
--                 (";" fmttypeparam) /
--                 ;
--                 ; The following is OPTIONAL,
--                 ; and MAY occur more than once.
--                 ;
--                 (";" other-param)
--                 ;
--                 )
--
-- Example:  The following are examples of this property:
--
--     ATTACH:CID:jsmith.part3.960817T083000.xyzMail@example.com
--
--     ATTACH;FMTTYPE=application/postscript:ftp://example.com/pub/
--      reports/r-960812.ps
-- @
data Attachment
  = -- | An attachment that is somewhere else
    --
    -- [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
    --
    -- @
    -- This property can be specified as a
    -- URI pointing to a resource or as inline binary encoded content.
    -- @
    AttachmentURI !(Maybe FormatType) !URI
  | -- | An attachment that is in the calendar itself
    --
    -- [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
    --
    -- @
    -- The
    -- value type can also be set to BINARY to indicate inline binary
    -- encoded content information.
    -- @
    AttachmentBinary !(Maybe FormatType) !Binary
  deriving (Show, Eq, Ord, Generic)

instance Validity Attachment

instance NFData Attachment

instance IsProperty Attachment where
  propertyName Proxy = "ATTACH"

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
  --
  -- attachparam = *(
  -- [...]
  -- @
  --
  -- Needs an erratum: Going by the precedence in ABNF, the grammar gives a URI
  -- no line end, and binary data no property name.
  -- We follow what its layout and the examples mean instead, with the parameters
  -- in any order.
  -- Issue: https://github.com/NorfairKing/ical/issues/236
  -- Erratum: not submitted yet
  propertyP clv = do
    mValue <- propertyParamP clv
    mFormatType <- propertyParamP clv
    case mValue of
      Just ValueDataTypeURI -> wrapPropertyTypeP (AttachmentURI mFormatType) clv
      Just ValueDataTypeBinary -> wrapPropertyTypeP (AttachmentBinary mFormatType) clv
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "ATTACH" mValue (Just ValueDataTypeURI) [ValueDataTypeBinary]
      -- [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
      --
      -- @
      -- Value Type:  The default value type for this property is URI.
      -- @
      Nothing -> wrapPropertyTypeP (AttachmentURI mFormatType) clv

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
  --
  -- attachparam = *(
  -- [...]
  -- @
  propertyB = \case
    -- [section 3.8.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.1)
    --
    -- @
    -- Value Type:  The default value type for this property is URI.
    -- @
    AttachmentURI mFormatType uri -> insertMParam mFormatType $ propertyTypeB uri
    AttachmentBinary mFormatType binary -> insertMParam mFormatType $ typedPropertyTypeB binary

-- | Categories
--
-- === [section 3.8.1.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.2)
--
-- @
-- Property Name:  CATEGORIES
--
-- Purpose:  This property defines the categories for a calendar
--    component.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, and language property
--    parameters can be specified on this property.
--
-- Conformance:  The property can be specified within "VEVENT", "VTODO",
--    or "VJOURNAL" calendar components.
--
-- Description:  This property is used to specify categories or subtypes
--    of the calendar component.  The categories are useful in searching
--    for a calendar component of a particular type and category.
--    Within the "VEVENT", "VTODO", or "VJOURNAL" calendar components,
--    more than one category can be specified as a COMMA-separated list
--    of categories.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     categories = "CATEGORIES" catparam ":" text *("," text)
--                  CRLF
--
--     catparam   = *(
--                ;
--                ; The following is OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" languageparam ) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
-- Example:  The following are examples of this property:
--
--     CATEGORIES:APPOINTMENT,EDUCATION
--
--     CATEGORIES:MEETING
-- @
--
-- [section 5](https://datatracker.ietf.org/doc/html/rfc5545#section-5)
--
-- @
-- 7.  Some possible English values for "CATEGORIES" property include:
--     "ANNIVERSARY", "APPOINTMENT", "BUSINESS", "EDUCATION", "HOLIDAY",
--     "MEETING", "MISCELLANEOUS", "NON-WORKING HOURS", "NOT IN OFFICE",
--     "PERSONAL", "PHONE CALL", "SICK DAY", "SPECIAL OCCASION",
--     "TRAVEL", "VACATION".  Categories can be specified in any
--     registered language.
-- @
--
-- === [section 5.6 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.6)
--
-- @
-- This specification modifies the definition of the "CATEGORIES"
-- property to allow it to be defined in an iCalendar object.  The
-- following additions are made to the definition of this property,
-- originally specified in Section 3.8.1.2 of [RFC5545].
--
-- Purpose:  This property defines the categories for an entire
--    calendar.
--
-- Conformance:  This property can be specified multiple times in an
--    iCalendar object.
--
-- Description:  When multiple properties are present, the set of
--    categories that apply to the iCalendar object are the union of all
--    the categories listed in each property value.
-- @
data Categories = Categories
  { categories :: !(NonEmpty Text),
    categoriesLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Categories where
  validate = validateCategories

{-# ANN validateCategories ("DisableMutations" :: String) #-}
validateCategories :: Categories -> Validation
validateCategories cs@Categories {..} =
  mconcat
    [ genericValidate cs,
      decorateList (NE.toList categories) validateTextValue
    ]

instance NFData Categories

instance IsProperty Categories where
  propertyName Proxy = "CATEGORIES"

  -- [section 3.8.1.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.2)
  --
  -- @
  -- categories = "CATEGORIES" catparam ":" text *("," text)
  --              CRLF
  --
  -- catparam   = *(
  -- [...]
  -- @
  propertyP clv = flip viaTextListP clv $ \categories -> do
    categoriesLanguage <- propertyParamP clv
    pure Categories {..}

  -- [section 3.8.1.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.2)
  --
  -- @
  -- categories = "CATEGORIES" catparam ":" text *("," text)
  --              CRLF
  --
  -- catparam   = *(
  -- [...]
  -- @
  propertyB Categories {..} =
    insertMParam categoriesLanguage $
      propertyTypeNonEmptyB categories

makeCategories :: NonEmpty Text -> Categories
makeCategories categories =
  Categories
    { categories = categories,
      categoriesLanguage = Nothing
    }

-- | Classification
--
-- === [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
--
-- @
-- Property Name:  CLASS
--
-- Purpose:  This property defines the access classification for a
--    calendar component.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  The property can be specified once in a "VEVENT",
--    "VTODO", or "VJOURNAL" calendar components.
--
-- Description:  An access classification is only one component of the
--    general security system within a calendar application.  It
--    provides a method of capturing the scope of the access the
--    calendar owner intends for information within an individual
--    calendar entry.  The access classification of an individual
--    iCalendar component is useful when measured along with the other
--    security components of a calendar system (e.g., calendar user
--    authentication, authorization, access rights, access role, etc.).
--    Hence, the semantics of the individual access classifications
--    cannot be completely defined by this memo alone.  Additionally,
--    due to the "blind" nature of most exchange processes using this
--    memo, these access classifications cannot serve as an enforcement
--    statement for a system receiving an iCalendar object.  Rather,
--    they provide a method for capturing the intention of the calendar
--    owner for the access to the calendar component.  If not specified
--    in a component that allows this property, the default value is
--    PUBLIC.  Applications MUST treat x-name and iana-token values they
--    don't recognize the same way as they would the PRIVATE value.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     class      = "CLASS" classparam ":" classvalue CRLF
--
--     classparam = *(";" other-param)
--
--     classvalue = "PUBLIC" / "PRIVATE" / "CONFIDENTIAL" / iana-token
--                / x-name
--     ;Default is PUBLIC
--
-- Example:  The following is an example of this property:
--
--     CLASS:PUBLIC
-- @
data Classification
  = -- | The default classification
    --
    -- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
    --
    -- @
    -- If not specified
    -- in a component that allows this property, the default value is
    -- PUBLIC.
    -- @
    ClassificationPublic
  | -- | The classification that unknown ones are treated as
    --
    -- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
    --
    -- @
    -- Applications MUST treat x-name and iana-token values they
    -- don't recognize the same way as they would the PRIVATE value.
    -- @
    ClassificationPrivate
  | -- | A classification that the RFC names but does not explain
    --
    -- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
    --
    -- @
    -- classvalue = "PUBLIC" / "PRIVATE" / "CONFIDENTIAL" / iana-token
    --            / x-name
    -- @
    ClassificationConfidential
  | -- | An x-name or iana-token that ical does not know, which applications treat
    -- as PRIVATE.
    --
    -- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
    --
    -- @
    -- Applications MUST treat x-name and iana-token values they
    -- don't recognize the same way as they would the PRIVATE value.
    -- @
    ClassificationOther !Text
  deriving (Show, Eq, Ord, Generic)

instance Validity Classification where
  validate = validateClassification

{-# ANN validateClassification ("DisableMutations" :: String) #-}
validateClassification :: Classification -> Validation
validateClassification x =
  mconcat
    [ genericValidate x,
      case x of
        ClassificationOther other ->
          mconcat
            [ validateTextValue other,
              declare "The classification is not one of the known values" $ parseClassification other == x
            ]
        ClassificationPublic -> valid
        ClassificationPrivate -> valid
        ClassificationConfidential -> valid
    ]

instance NFData Classification

instance IsProperty Classification where
  propertyName Proxy = "CLASS"

  -- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
  --
  -- @
  -- class      = "CLASS" classparam ":" classvalue CRLF
  --
  -- classparam = *(";" other-param)
  --
  -- classvalue = "PUBLIC" / "PRIVATE" / "CONFIDENTIAL" / iana-token
  --            / x-name
  -- ;Default is PUBLIC
  -- @
  propertyP = wrapPropertyTypeP parseClassification

  -- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
  --
  -- @
  -- class      = "CLASS" classparam ":" classvalue CRLF
  --
  -- classparam = *(";" other-param)
  --
  -- classvalue = "PUBLIC" / "PRIVATE" / "CONFIDENTIAL" / iana-token
  --            / x-name
  -- ;Default is PUBLIC
  -- @
  propertyB = propertyTypeB . renderClassification

-- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
--
-- @
-- classvalue = "PUBLIC" / "PRIVATE" / "CONFIDENTIAL" / iana-token
--            / x-name
-- ;Default is PUBLIC
-- @
parseClassification :: Text -> Classification
parseClassification t = case asciiToUpper t of
  "PUBLIC" -> ClassificationPublic
  "PRIVATE" -> ClassificationPrivate
  "CONFIDENTIAL" -> ClassificationConfidential
  _ -> ClassificationOther t

-- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
--
-- @
-- classvalue = "PUBLIC" / "PRIVATE" / "CONFIDENTIAL" / iana-token
--            / x-name
-- ;Default is PUBLIC
-- @
renderClassification :: Classification -> Text
renderClassification = \case
  ClassificationPublic -> "PUBLIC"
  ClassificationPrivate -> "PRIVATE"
  ClassificationConfidential -> "CONFIDENTIAL"
  ClassificationOther t -> t

-- | Default 'Classification'
--
-- [section 3.8.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.3)
--
-- @
-- ;Default is PUBLIC
-- @
defaultClassification :: Classification
defaultClassification = ClassificationPublic

-- | Comment
--
-- === [section 3.8.1.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.4)
--
-- @
-- Property Name:  COMMENT
--
-- Purpose:  This property specifies non-processing information intended
--    to provide a comment to the calendar user.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, alternate text
--    representation, and language property parameters can be specified
--    on this property.
-- Conformance:  This property can be specified multiple times in
--    "VEVENT", "VTODO", "VJOURNAL", and "VFREEBUSY" calendar components
--    as well as in the "STANDARD" and "DAYLIGHT" sub-components.
--
-- Description:  This property is used to specify a comment to the
--    calendar user.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     comment    = "COMMENT" commparam ":" text CRLF
--
--     commparam  = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" altrepparam) / (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
-- Example:  The following is an example of this property:
--
--     COMMENT:The meeting really needs to include both ourselves
--       and the customer. We can't hold this meeting without them.
--       As a matter of fact\, the venue for the meeting ought to be at
--       their site. - - John
-- @
data Comment = Comment
  { commentContents :: !Text,
    commentAlternateTextRepresentation :: !(Maybe AlternateTextRepresentation),
    commentLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Comment where
  validate = validateComment

{-# ANN validateComment ("DisableMutations" :: String) #-}
validateComment :: Comment -> Validation
validateComment x =
  mconcat
    [ genericValidate x,
      validateTextValue (commentContents x)
    ]

instance NFData Comment

instance IsString Comment where
  fromString = makeComment . fromString

instance IsProperty Comment where
  propertyName Proxy = "COMMENT"

  -- [section 3.8.1.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.4)
  --
  -- @
  -- comment    = "COMMENT" commparam ":" text CRLF
  --
  -- commparam  = *(
  -- [...]
  -- @
  propertyP clv = do
    commentAlternateTextRepresentation <- propertyParamP clv
    commentLanguage <- propertyParamP clv
    wrapPropertyTypeP (\commentContents -> Comment {..}) clv

  -- [section 3.8.1.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.4)
  --
  -- @
  -- comment    = "COMMENT" commparam ":" text CRLF
  --
  -- commparam  = *(
  -- [...]
  -- @
  propertyB Comment {..} =
    insertMParam commentAlternateTextRepresentation $
      insertMParam commentLanguage $
        propertyTypeB commentContents

makeComment :: Text -> Comment
makeComment commentContents =
  Comment
    { commentContents = commentContents,
      commentAlternateTextRepresentation = Nothing,
      commentLanguage = Nothing
    }

-- |
--
-- === [section 3.8.1.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.5)
--
-- @
-- Property Name:  DESCRIPTION
--
-- Purpose:  This property provides a more complete description of the
--    calendar component than that provided by the "SUMMARY" property.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, alternate text
--    representation, and language property parameters can be specified
--    on this property.
-- Conformance:  The property can be specified in the "VEVENT", "VTODO",
--    "VJOURNAL", or "VALARM" calendar components.  The property can be
--    specified multiple times only within a "VJOURNAL" calendar
--    component.
--
-- Description:  This property is used in the "VEVENT" and "VTODO" to
--    capture lengthy textual descriptions associated with the activity.
--
--    This property is used in the "VJOURNAL" calendar component to
--    capture one or more textual journal entries.
--
--    This property is used in the "VALARM" calendar component to
--    capture the display text for a DISPLAY category of alarm, and to
--    capture the body text for an EMAIL category of alarm.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     description = "DESCRIPTION" descparam ":" text CRLF
--
--     descparam   = *(
--                 ;
--                 ; The following are OPTIONAL,
--                 ; but MUST NOT occur more than once.
--                 ;
--                 (";" altrepparam) / (";" languageparam) /
--                 ;
--                 ; The following is OPTIONAL,
--                 ; and MAY occur more than once.
--                 ;
--                 (";" other-param)
--                 ;
--                 )
--
-- Example:  The following is an example of this property with formatted
--    line breaks in the property value:
--
--     DESCRIPTION:Meeting to provide technical review for "Phoenix"
--       design.\nHappy Face Conference Room. Phoenix design team
--       MUST attend this meeting.\nRSVP to team leader.
-- @
--
-- === [section 5.2 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.2)
--
-- @
-- This specification modifies the definition of the "DESCRIPTION"
-- property to allow it to be defined in an iCalendar object.  The
-- following additions are made to the definition of this property,
-- originally specified in Section 3.8.1.5 of [RFC5545].
--
-- Purpose:  This property specifies the description of the calendar.
--
-- Conformance:  This property can be specified multiple times in an
--    iCalendar object.  However, each property MUST represent the
--    description of the calendar in a different language.
--
-- Description:  This property is used to specify a lengthy textual
--    description of the iCalendar object that can be used by calendar
--    user agents when describing the nature of the calendar data to a
--    user.  Whilst a calendar only has a single description, multiple
--    language variants can be specified by including this property
--    multiple times with different "LANGUAGE" parameter values on each.
-- @
data Description = Description
  { descriptionContents :: !Text,
    descriptionAlternateTextRepresentation :: !(Maybe AlternateTextRepresentation),
    descriptionLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Description where
  validate = validateDescription

{-# ANN validateDescription ("DisableMutations" :: String) #-}
validateDescription :: Description -> Validation
validateDescription x =
  mconcat
    [ genericValidate x,
      validateTextValue (descriptionContents x)
    ]

instance NFData Description

instance IsString Description where
  fromString = makeDescription . fromString

instance IsProperty Description where
  propertyName Proxy = "DESCRIPTION"

  -- [section 3.8.1.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.5)
  --
  -- @
  -- description = "DESCRIPTION" descparam ":" text CRLF
  --
  -- descparam   = *(
  -- [...]
  -- @
  propertyP clv = do
    descriptionAlternateTextRepresentation <- propertyParamP clv
    descriptionLanguage <- propertyParamP clv
    wrapPropertyTypeP (\descriptionContents -> Description {..}) clv

  -- [section 3.8.1.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.5)
  --
  -- @
  -- description = "DESCRIPTION" descparam ":" text CRLF
  --
  -- descparam   = *(
  -- [...]
  -- @
  propertyB Description {..} =
    insertMParam descriptionAlternateTextRepresentation $
      insertMParam descriptionLanguage $
        propertyTypeB descriptionContents

makeDescription :: Text -> Description
makeDescription descriptionContents =
  Description
    { descriptionContents = descriptionContents,
      descriptionAlternateTextRepresentation = Nothing,
      descriptionLanguage = Nothing
    }

-- | Geographic Position
--
-- === [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
--
-- @
-- Property Name:  GEO
--
-- Purpose:  This property specifies information related to the global
--    position for the activity specified by a calendar component.
--
--
-- Value Type:  FLOAT.  The value MUST be two SEMICOLON-separated FLOAT
--    values.
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified in "VEVENT" or "VTODO"
--    calendar components.
--
-- Description:  This property value specifies latitude and longitude,
--    in that order (i.e., "LAT LON" ordering).  The longitude
--    represents the location east or west of the prime meridian as a
--    positive or negative real number, respectively.  The longitude and
--    latitude values MAY be specified up to six decimal places, which
--    will allow for accuracy to within one meter of geographical
--    position.  Receiving applications MUST accept values of this
--    precision and MAY truncate values of greater precision.
--
--    Values for latitude and longitude shall be expressed as decimal
--    fractions of degrees.  Whole degrees of latitude shall be
--    represented by a two-digit decimal number ranging from 0 through
--    90.  Whole degrees of longitude shall be represented by a decimal
--    number ranging from 0 through 180.  When a decimal fraction of a
--    degree is specified, it shall be separated from the whole number
--    of degrees by a decimal point.
--
--    Latitudes north of the equator shall be specified by a plus sign
--    (+), or by the absence of a minus sign (-), preceding the digits
--    designating degrees.  Latitudes south of the Equator shall be
--    designated by a minus sign (-) preceding the digits designating
--    degrees.  A point on the Equator shall be assigned to the Northern
--    Hemisphere.
--
--    Longitudes east of the prime meridian shall be specified by a plus
--    sign (+), or by the absence of a minus sign (-), preceding the
--    digits designating degrees.  Longitudes west of the meridian shall
--    be designated by minus sign (-) preceding the digits designating
--    degrees.  A point on the prime meridian shall be assigned to the
--    Eastern Hemisphere.  A point on the 180th meridian shall be
--    assigned to the Western Hemisphere.  One exception to this last
--    convention is permitted.  For the special condition of describing
--    a band of latitude around the earth, the East Bounding Coordinate
--    data element shall be assigned the value +180 (180) degrees.
--
--    Any spatial address with a latitude of +90 (90) or -90 degrees
--    will specify the position at the North or South Pole,
--    respectively.  The component for longitude may have any legal
--    value.
--
--
--    With the exception of the special condition described above, this
--    form is specified in [ANSI INCITS 61-1986].
--
--    The simple formula for converting degrees-minutes-seconds into
--    decimal degrees is:
--
--    decimal = degrees + minutes/60 + seconds/3600.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     geo        = "GEO" geoparam ":" geovalue CRLF
--
--     geoparam   = *(";" other-param)
--
--     geovalue   = float ";" float
--     ;Latitude and Longitude components
--
-- Example:  The following is an example of this property:
--
--     GEO:37.386013;-122.082932
-- @
data GeographicPosition = GeographicPosition
  { geographicPositionLat :: !Double,
    geographicPositionLon :: !Double
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity GeographicPosition where
  validate = validateGeographicPosition

{-# ANN validateGeographicPosition ("DisableMutations" :: String) #-}
validateGeographicPosition :: GeographicPosition -> Validation
validateGeographicPosition gp@GeographicPosition {..} =
  mconcat
    [ genericValidate gp,
      declare "The latitude is between -90 and 90" $ -90 <= geographicPositionLat && geographicPositionLat <= 90,
      validateNotNaN geographicPositionLon,
      validateNotInfinite geographicPositionLon
    ]

instance NFData GeographicPosition

instance IsProperty GeographicPosition where
  propertyName Proxy = "GEO"

  -- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
  --
  -- @
  -- geo        = "GEO" geoparam ":" geovalue CRLF
  --
  -- geoparam   = *(";" other-param)
  --
  -- geovalue   = float ";" float
  -- ;Latitude and Longitude components
  -- @
  propertyP clv = do
    conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $
      propertyTypeValueTypeP ValueDataTypeFloat clv
    parseGeographicPosition (contentLineValueRaw clv)

  -- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
  --
  -- @
  -- geo        = "GEO" geoparam ":" geovalue CRLF
  --
  -- geoparam   = *(";" other-param)
  --
  -- geovalue   = float ";" float
  -- ;Latitude and Longitude components
  -- @
  propertyB = mkSimpleContentLineValue . renderGeographicPosition

-- | [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
--
-- @
-- Some property values are defined in terms of multiple parts.  These
-- structured property values MUST have their value parts separated by a
-- SEMICOLON character.
-- @
--
-- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
--
-- @
-- geovalue   = float ";" float
-- ;Latitude and Longitude components
-- @
parseGeographicPosition :: Text -> Conform PropertyParseError PropertyFixableError Void GeographicPosition
parseGeographicPosition t = do
  decoded <- infallible $ decodeGeographicPositionEncodedAsText t
  case T.splitOn ";" decoded of
    [latText, lonText] -> do
      let floatP = conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id . parseFloat
      geographicPositionLat <- floatP latText
      geographicPositionLon <- floatP lonText
      pure GeographicPosition {..}
    _ -> unfixableError $ PropertyParseErrorUnReadableGeographicPosition t

-- | Decode a position that was encoded as if it were a TEXT.
--
-- The encoding as TEXT is one mistake to report, so what is wrong with the
-- details of that encoding does not matter.
--
-- Decoding keeps the number of semicolons, and nothing but two parts can be a
-- position.
decodeGeographicPositionEncodedAsText :: Text -> Conform Void PropertyFixableError Void Text
decodeGeographicPositionEncodedAsText t = do
  let decoded = either absurd fst $ runConformLenient $ parseText t
  when (decoded /= t && T.count ";" t == 1) $
    emitFixableError $
      PropertyFixableErrorGeographicPositionTextEncoded t
  pure decoded

-- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
--
-- @
-- geovalue   = float ";" float
-- ;Latitude and Longitude components
-- @
renderGeographicPosition :: GeographicPosition -> Text
renderGeographicPosition GeographicPosition {..} =
  T.intercalate ";" [renderFloat geographicPositionLat, renderFloat geographicPositionLon]

-- | Location
--
-- === [section 3.8.1.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.7)
--
-- @
-- Property Name:  LOCATION
--
-- Purpose:  This property defines the intended venue for the activity
--    defined by a calendar component.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, alternate text
--    representation, and language property parameters can be specified
--    on this property.
--
-- Conformance:  This property can be specified in "VEVENT" or "VTODO"
--    calendar component.
--
-- Description:  Specific venues such as conference or meeting rooms may
--    be explicitly specified using this property.  An alternate
--    representation may be specified that is a URI that points to
--    directory information with more structured specification of the
--    location.  For example, the alternate representation may specify
--    either an LDAP URL [RFC4516] pointing to an LDAP server entry or a
--    CID URL [RFC2392] pointing to a MIME body part containing a
--    Virtual-Information Card (vCard) [RFC2426] for the location.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     location   = "LOCATION"  locparam ":" text CRLF
--
--     locparam   = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" altrepparam) / (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
-- Example:  The following are some examples of this property:
--
--     LOCATION:Conference Room - F123\, Bldg. 002
--
--     LOCATION;ALTREP="http://xyzcorp.com/conf-rooms/f123.vcf":
--      Conference Room - F123\, Bldg. 002
-- @
data Location = Location
  { locationContents :: !Text,
    locationAlternateTextRepresentation :: !(Maybe AlternateTextRepresentation),
    locationLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Location where
  validate = validateLocation

{-# ANN validateLocation ("DisableMutations" :: String) #-}
validateLocation :: Location -> Validation
validateLocation x =
  mconcat
    [ genericValidate x,
      validateTextValue (locationContents x)
    ]

instance NFData Location

instance IsString Location where
  fromString = makeLocation . fromString

instance IsProperty Location where
  propertyName Proxy = "LOCATION"

  -- [section 3.8.1.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.7)
  --
  -- @
  -- location   = "LOCATION"  locparam ":" text CRLF
  --
  -- locparam   = *(
  -- [...]
  -- @
  propertyP clv = do
    locationAlternateTextRepresentation <- propertyParamP clv
    locationLanguage <- propertyParamP clv
    wrapPropertyTypeP (\locationContents -> Location {..}) clv

  -- [section 3.8.1.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.7)
  --
  -- @
  -- location   = "LOCATION"  locparam ":" text CRLF
  --
  -- locparam   = *(
  -- [...]
  -- @
  propertyB Location {..} =
    insertMParam locationAlternateTextRepresentation $
      insertMParam locationLanguage $
        propertyTypeB locationContents

makeLocation :: Text -> Location
makeLocation locationContents =
  Location
    { locationContents = locationContents,
      locationAlternateTextRepresentation = Nothing,
      locationLanguage = Nothing
    }

-- | Percent Complete
--
-- === [section 3.8.1.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.8)
--
-- @
-- Property Name:  PERCENT-COMPLETE
--
-- Purpose:  This property is used by an assignee or delegatee of a
--    to-do to convey the percent completion of a to-do to the
--    "Organizer".
--
-- Value Type:  INTEGER
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in a "VTODO"
--    calendar component.
--
-- Description:  The property value is a positive integer between 0 and
--    100.  A value of "0" indicates the to-do has not yet been started.
--    A value of "100" indicates that the to-do has been completed.
--    Integer values in between indicate the percent partially complete.
--
--    When a to-do is assigned to multiple individuals, the property
--    value indicates the percent complete for that portion of the to-do
--    assigned to the assignee or delegatee.  For example, if a to-do is
--    assigned to both individuals "A" and "B".  A reply from "A" with a
--    percent complete of "70" indicates that "A" has completed 70% of
--    the to-do assigned to them.  A reply from "B" with a percent
--    complete of "50" indicates "B" has completed 50% of the to-do
--    assigned to them.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     percent = "PERCENT-COMPLETE" pctparam ":" integer CRLF
--
--     pctparam   = *(";" other-param)
--
-- Example:  The following is an example of this property to show 39%
--    completion:
--
--     PERCENT-COMPLETE:39
-- @
newtype PercentComplete = PercentComplete {unPercentComplete :: Word8}
  deriving (Show, Eq, Ord, Generic)

instance Validity PercentComplete where
  validate = validatePercentComplete

{-# ANN validatePercentComplete ("DisableMutations" :: String) #-}
validatePercentComplete :: PercentComplete -> Validation
validatePercentComplete pc@(PercentComplete i) =
  mconcat
    [ genericValidate pc,
      declare "the percentage is between 0 and 100" $ 0 <= i && i <= 100
    ]

instance NFData PercentComplete

instance IsProperty PercentComplete where
  propertyName Proxy = "PERCENT-COMPLETE"

  -- [section 3.8.1.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.8)
  --
  -- @
  -- percent = "PERCENT-COMPLETE" pctparam ":" integer CRLF
  --
  -- pctparam   = *(";" other-param)
  -- @
  propertyP = narrowIntegerPropertyP (propertyName (Proxy :: Proxy PercentComplete)) PercentComplete

  -- [section 3.8.1.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.8)
  --
  -- @
  -- percent = "PERCENT-COMPLETE" pctparam ":" integer CRLF
  --
  -- pctparam   = *(";" other-param)
  -- @
  propertyB = propertyTypeB . (fromIntegral :: Word8 -> Int32) . unPercentComplete

-- | Priority
--
-- === [section 3.8.1.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.9)
--
-- @
-- Property Name:  PRIORITY
--
-- Purpose:  This property defines the relative priority for a calendar
--    component.
--
-- Value Type:  INTEGER
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified in "VEVENT" and "VTODO"
--    calendar components.
--
-- Description:  This priority is specified as an integer in the range 0
--    to 9.  A value of 0 specifies an undefined priority.  A value of 1
--    is the highest priority.  A value of 2 is the second highest
--    priority.  Subsequent numbers specify a decreasing ordinal
--    priority.  A value of 9 is the lowest priority.
--
--    A CUA with a three-level priority scheme of "HIGH", "MEDIUM", and
--    "LOW" is mapped into this property such that a property value in
--    the range of 1 to 4 specifies "HIGH" priority.  A value of 5 is
--    the normal or "MEDIUM" priority.  A value in the range of 6 to 9
--    is "LOW" priority.
--
--    A CUA with a priority schema of "A1", "A2", "A3", "B1", "B2", ...,
--    "C3" is mapped into this property such that a property value of 1
--    specifies "A1", a property value of 2 specifies "A2", a property
--    value of 3 specifies "A3", and so forth up to a property value of
--    9 specifies "C3".
--
--    Other integer values are reserved for future use.
--
--    Within a "VEVENT" calendar component, this property specifies a
--    priority for the event.  This property may be useful when more
--    than one event is scheduled for a given time period.
--
--    Within a "VTODO" calendar component, this property specified a
--    priority for the to-do.  This property is useful in prioritizing
--    multiple action items for a given time period.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     priority   = "PRIORITY" prioparam ":" priovalue CRLF
--     ;Default is zero (i.e., undefined).
--
--     prioparam  = *(";" other-param)
--
--     priovalue   = integer       ;Must be in the range [0..9]
--        ; All other values are reserved for future use.
--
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
newtype Priority = Priority {unPriority :: Word8}
  deriving (Show, Eq, Ord, Generic)

instance Validity Priority where
  validate = validatePriority

{-# ANN validatePriority ("DisableMutations" :: String) #-}
validatePriority :: Priority -> Validation
validatePriority p@(Priority i) =
  mconcat
    [ genericValidate p,
      declare "the priority is between 0 and 9" $ i <= 9
    ]

instance NFData Priority

instance IsProperty Priority where
  propertyName Proxy = "PRIORITY"

  -- [section 3.8.1.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.9)
  --
  -- @
  -- priority   = "PRIORITY" prioparam ":" priovalue CRLF
  -- ;Default is zero (i.e., undefined).
  --
  -- prioparam  = *(";" other-param)
  --
  -- priovalue   = integer       ;Must be in the range [0..9]
  --    ; All other values are reserved for future use.
  -- @
  propertyP = viaPropertyTypeP (infallible . clampedPriority)

  -- [section 3.8.1.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.9)
  --
  -- @
  -- priority   = "PRIORITY" prioparam ":" priovalue CRLF
  -- ;Default is zero (i.e., undefined).
  --
  -- prioparam  = *(";" other-param)
  --
  -- priovalue   = integer       ;Must be in the range [0..9]
  --    ; All other values are reserved for future use.
  -- @
  propertyB = propertyTypeB . (fromIntegral :: Word8 -> Int32) . unPriority

-- | Use the closest priority to a number that is not one.
--
-- [section 3.8.1.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.9)
--
-- @
-- priovalue   = integer       ;Must be in the range [0..9]
-- @
clampedPriority :: Int32 -> Conform Void PropertyFixableError Void Priority
clampedPriority i = do
  let clamped = min 9 (int32ToWord8Clamped i)
  let priority = Priority clamped
  when (toInteger clamped /= toInteger i) $ emitFixableError $ PropertyFixableErrorPriorityClamped i priority
  pure priority

-- [section 3.8.1.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.9)
--
-- @
--     ;Default is zero (i.e., undefined).
-- @
defaultPriority :: Priority
defaultPriority = Priority 0

-- | Resources
--
-- === [section 3.8.1.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.10)
--
-- @
-- Property Name:  RESOURCES
--
-- Purpose:  This property defines the equipment or resources
--    anticipated for an activity specified by a calendar component.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, alternate text
--    representation, and language property parameters can be specified
--    on this property.
--
-- Conformance:  This property can be specified once in "VEVENT" or
--    "VTODO" calendar component.
--
-- Description:  The property value is an arbitrary text.  More than one
--    resource can be specified as a COMMA-separated list of resources.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     resources  = "RESOURCES" resrcparam ":" text *("," text) CRLF
--
--     resrcparam = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" altrepparam) / (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
-- Example:  The following is an example of this property:
--
--     RESOURCES:EASEL,PROJECTOR,VCR
--
--     RESOURCES;LANGUAGE=fr:Nettoyeur haute pression
-- @
--
-- [Erratum 2677](https://www.rfc-editor.org/errata/eid2677)
--
-- @
-- It should say:
--
-- Conformance:
-- This property can be specified in "VEVENT" or "VTODO" calendar component.
-- @
--
-- [section 5](https://datatracker.ietf.org/doc/html/rfc5545#section-5)
--
-- @
-- 8.  Some possible English values for the "RESOURCES" property
--     include: "CATERING", "CHAIRS", "COMPUTER PROJECTOR", "EASEL",
--     "OVERHEAD PROJECTOR", "SPEAKER PHONE", "TABLE", "TV", "VCR",
--     "VIDEO PHONE", "VEHICLE".  Resources can be specified in any
--     registered language.
-- @
data Resources = Resources
  { resources :: !(NonEmpty Text),
    resourcesAlternateTextRepresentation :: !(Maybe AlternateTextRepresentation),
    resourcesLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Resources where
  validate = validateResources

{-# ANN validateResources ("DisableMutations" :: String) #-}
validateResources :: Resources -> Validation
validateResources cs@Resources {..} =
  mconcat
    [ genericValidate cs,
      decorateList (NE.toList resources) validateTextValue
    ]

instance NFData Resources

instance IsProperty Resources where
  propertyName Proxy = "RESOURCES"

  -- [section 3.8.1.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.10)
  --
  -- @
  -- resources  = "RESOURCES" resrcparam ":" text *("," text) CRLF
  --
  -- resrcparam = *(
  -- [...]
  -- @
  propertyP clv = flip viaTextListP clv $ \resources -> do
    resourcesAlternateTextRepresentation <- propertyParamP clv
    resourcesLanguage <- propertyParamP clv
    pure Resources {..}

  -- [section 3.8.1.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.10)
  --
  -- @
  -- resources  = "RESOURCES" resrcparam ":" text *("," text) CRLF
  --
  -- resrcparam = *(
  -- [...]
  -- @
  propertyB Resources {..} =
    insertMParam resourcesAlternateTextRepresentation $
      insertMParam resourcesLanguage $
        propertyTypeNonEmptyB resources

makeResources :: NonEmpty Text -> Resources
makeResources resources =
  Resources
    { resources = resources,
      resourcesAlternateTextRepresentation = Nothing,
      resourcesLanguage = Nothing
    }

-- | The status of an event
--
-- Each kind of component has its own statuses, so each has its own type.
--
-- === [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- Property Name:  STATUS
--
-- Purpose:  This property defines the overall status or confirmation
--    for the calendar component.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in "VEVENT",
--    "VTODO", or "VJOURNAL" calendar components.
--
-- Description:  In a group-scheduled calendar component, the property
--    is used by the "Organizer" to provide a confirmation of the event
--    to the "Attendees".  For example in a "VEVENT" calendar component,
--    the "Organizer" can indicate that a meeting is tentative,
--    confirmed, or cancelled.  In a "VTODO" calendar component, the
--    "Organizer" can indicate that an action item needs action, is
--    completed, is in process or being worked on, or has been
--    cancelled.  In a "VJOURNAL" calendar component, the "Organizer"
--    can indicate that a journal entry is draft, final, or has been
--    cancelled or removed.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     status          = "STATUS" statparam ":" statvalue CRLF
--
--     statparam       = *(";" other-param)
--
--     statvalue       = (statvalue-event
--                     /  statvalue-todo
--                     /  statvalue-jour)
--
--     statvalue-event = "TENTATIVE"    ;Indicates event is tentative.
--                     / "CONFIRMED"    ;Indicates event is definite.
--                     / "CANCELLED"    ;Indicates event was cancelled.
--     ;Status values for a "VEVENT"
--
--     statvalue-todo  = "NEEDS-ACTION" ;Indicates to-do needs action.
--                     / "COMPLETED"    ;Indicates to-do completed.
--                     / "IN-PROCESS"   ;Indicates to-do in process of.
--                     / "CANCELLED"    ;Indicates to-do was cancelled.
--     ;Status values for "VTODO".
--
--     statvalue-jour  = "DRAFT"        ;Indicates journal is draft.
--                     / "FINAL"        ;Indicates journal is final.
--                     / "CANCELLED"    ;Indicates journal is removed.
--     ;Status values for "VJOURNAL".
--
-- Example:  The following is an example of this property for a "VEVENT"
--    calendar component:
--
--     STATUS:TENTATIVE
--
--    The following is an example of this property for a "VTODO"
--    calendar component:
--
--     STATUS:NEEDS-ACTION
--
--    The following is an example of this property for a "VJOURNAL"
--    calendar component:
--
--     STATUS:DRAFT
-- @
data EventStatus
  = -- | An event that is tentative
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "TENTATIVE"    ;Indicates event is tentative.
    -- @
    EventStatusTentative
  | -- | An event that is definite
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "CONFIRMED"    ;Indicates event is definite.
    -- @
    EventStatusConfirmed
  | -- | An event that was cancelled
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "CANCELLED"    ;Indicates event was cancelled.
    -- @
    EventStatusCancelled
  deriving (Show, Eq, Ord, Generic)

instance Validity EventStatus

instance NFData EventStatus

instance IsProperty EventStatus where
  propertyName Proxy = "STATUS"

  -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
  --
  -- @
  -- status          = "STATUS" statparam ":" statvalue CRLF
  --
  -- statparam       = *(";" other-param)
  --
  -- statvalue       = (statvalue-event
  --                 /  statvalue-todo
  --                 /  statvalue-jour)
  -- @
  propertyP = viaPropertyTypeP $ \t -> case parseEventStatus t of
    Nothing -> unfixableError $ PropertyParseErrorUnknownStatus t
    Just s -> pure s

  -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
  --
  -- @
  -- status          = "STATUS" statparam ":" statvalue CRLF
  --
  -- statparam       = *(";" other-param)
  --
  -- statvalue       = (statvalue-event
  --                 /  statvalue-todo
  --                 /  statvalue-jour)
  -- @
  propertyB = propertyTypeB . renderEventStatus

-- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- statvalue-event = "TENTATIVE"    ;Indicates event is tentative.
--                 / "CONFIRMED"    ;Indicates event is definite.
--                 / "CANCELLED"    ;Indicates event was cancelled.
-- ;Status values for a "VEVENT"
-- @
parseEventStatus :: Text -> Maybe EventStatus
parseEventStatus t = case asciiToUpper t of
  "TENTATIVE" -> pure EventStatusTentative
  "CONFIRMED" -> pure EventStatusConfirmed
  "CANCELLED" -> pure EventStatusCancelled
  _ -> Nothing

-- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- statvalue-event = "TENTATIVE"    ;Indicates event is tentative.
--                 / "CONFIRMED"    ;Indicates event is definite.
--                 / "CANCELLED"    ;Indicates event was cancelled.
-- ;Status values for a "VEVENT"
-- @
renderEventStatus :: EventStatus -> Text
renderEventStatus = \case
  EventStatusTentative -> "TENTATIVE"
  EventStatusConfirmed -> "CONFIRMED"
  EventStatusCancelled -> "CANCELLED"

-- | The status of a to-do
--
-- === [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- statvalue-todo  = "NEEDS-ACTION" ;Indicates to-do needs action.
--                 / "COMPLETED"    ;Indicates to-do completed.
--                 / "IN-PROCESS"   ;Indicates to-do in process of.
--                 / "CANCELLED"    ;Indicates to-do was cancelled.
-- ;Status values for "VTODO".
-- @
--
-- === [RFC 10051 section 11.2](https://datatracker.ietf.org/doc/html/rfc10051#section-11.2)
--
-- This replaces the statuses of a to-do above.
--
-- @
-- Format Definition:
--    The "STATUS" property parameter list for tasks is redefined by the
--    addition of the values "PENDING" and "FAILED":
--
--    statvalue-todo  = "NEEDS-ACTION" ; To-do needs action.
--                    / "COMPLETED"    ; To-do completed.
--                    / "IN-PROCESS"   ; To-do in process of.
--                    / "CANCELLED"    ; To-do was cancelled.
--                    / "PENDING"      ; A to-do has been
--                                     ;   created and accepted, but
--                                     ;   has not yet started.
--                    / "FAILED"       ; To-do has failed.
--    ; Extended status values for "VTODO" calendar component.
--
-- Description:
--    PENDING:  A to-do has been created and accepted but has not yet
--       started and is ready to start subject to other dependencies
--       (e.g., a preceding task or DTSTART).  This is the default
--       state.
--
--    FAILED:  A to-do has failed and may need some follow-up from the
--       "Organizer" to reschedule or cancel.
-- @
--
-- Parsing does not fill in the default state, because that would change what
-- the calendar said.
data TodoStatus
  = -- | A to-do that needs action
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "NEEDS-ACTION" ;Indicates to-do needs action.
    -- @
    TodoStatusNeedsAction
  | -- | A to-do that was completed
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "COMPLETED"    ;Indicates to-do completed.
    -- @
    TodoStatusCompleted
  | -- | A to-do that is being worked on
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "IN-PROCESS"   ;Indicates to-do in process of.
    -- @
    TodoStatusInProcess
  | -- | A to-do that was cancelled
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "CANCELLED"    ;Indicates to-do was cancelled.
    -- @
    TodoStatusCancelled
  | -- | A to-do that was accepted but has not started yet
    --
    -- [RFC 10051 section 11.2](https://datatracker.ietf.org/doc/html/rfc10051#section-11.2)
    --
    -- @
    -- PENDING:  A to-do has been created and accepted but has not yet
    --    started and is ready to start subject to other dependencies
    --    (e.g., a preceding task or DTSTART).  This is the default
    --    state.
    -- @
    TodoStatusPending
  | -- | A to-do that has failed
    --
    -- [RFC 10051 section 11.2](https://datatracker.ietf.org/doc/html/rfc10051#section-11.2)
    --
    -- @
    -- FAILED:  A to-do has failed and may need some follow-up from the
    --    "Organizer" to reschedule or cancel.
    -- @
    TodoStatusFailed
  deriving (Show, Eq, Ord, Generic)

instance Validity TodoStatus

instance NFData TodoStatus

instance IsProperty TodoStatus where
  propertyName Proxy = "STATUS"

  -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
  --
  -- @
  -- status          = "STATUS" statparam ":" statvalue CRLF
  --
  -- statparam       = *(";" other-param)
  --
  -- statvalue       = (statvalue-event
  --                 /  statvalue-todo
  --                 /  statvalue-jour)
  -- @
  propertyP = viaPropertyTypeP $ \t -> case parseTodoStatus t of
    Nothing -> unfixableError $ PropertyParseErrorUnknownStatus t
    Just s -> pure s

  -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
  --
  -- @
  -- status          = "STATUS" statparam ":" statvalue CRLF
  --
  -- statparam       = *(";" other-param)
  --
  -- statvalue       = (statvalue-event
  --                 /  statvalue-todo
  --                 /  statvalue-jour)
  -- @
  propertyB = propertyTypeB . renderTodoStatus

-- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- statvalue-todo  = "NEEDS-ACTION" ;Indicates to-do needs action.
--                 / "COMPLETED"    ;Indicates to-do completed.
--                 / "IN-PROCESS"   ;Indicates to-do in process of.
--                 / "CANCELLED"    ;Indicates to-do was cancelled.
-- ;Status values for "VTODO".
-- @
--
-- [RFC 10051 section 11.2](https://datatracker.ietf.org/doc/html/rfc10051#section-11.2)
--
-- @
-- statvalue-todo  = "NEEDS-ACTION" ; To-do needs action.
--                 / "COMPLETED"    ; To-do completed.
--                 / "IN-PROCESS"   ; To-do in process of.
--                 / "CANCELLED"    ; To-do was cancelled.
--                 / "PENDING"      ; A to-do has been
--                                  ;   created and accepted, but
--                                  ;   has not yet started.
--                 / "FAILED"       ; To-do has failed.
-- ; Extended status values for "VTODO" calendar component.
-- @
parseTodoStatus :: Text -> Maybe TodoStatus
parseTodoStatus t = case asciiToUpper t of
  "NEEDS-ACTION" -> pure TodoStatusNeedsAction
  "COMPLETED" -> pure TodoStatusCompleted
  "IN-PROCESS" -> pure TodoStatusInProcess
  "CANCELLED" -> pure TodoStatusCancelled
  "PENDING" -> pure TodoStatusPending
  "FAILED" -> pure TodoStatusFailed
  _ -> Nothing

-- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- statvalue-todo  = "NEEDS-ACTION" ;Indicates to-do needs action.
--                 / "COMPLETED"    ;Indicates to-do completed.
--                 / "IN-PROCESS"   ;Indicates to-do in process of.
--                 / "CANCELLED"    ;Indicates to-do was cancelled.
-- ;Status values for "VTODO".
-- @
--
-- [RFC 10051 section 11.2](https://datatracker.ietf.org/doc/html/rfc10051#section-11.2)
--
-- @
-- statvalue-todo  = "NEEDS-ACTION" ; To-do needs action.
--                 / "COMPLETED"    ; To-do completed.
--                 / "IN-PROCESS"   ; To-do in process of.
--                 / "CANCELLED"    ; To-do was cancelled.
--                 / "PENDING"      ; A to-do has been
--                                  ;   created and accepted, but
--                                  ;   has not yet started.
--                 / "FAILED"       ; To-do has failed.
-- ; Extended status values for "VTODO" calendar component.
-- @
renderTodoStatus :: TodoStatus -> Text
renderTodoStatus = \case
  TodoStatusNeedsAction -> "NEEDS-ACTION"
  TodoStatusCompleted -> "COMPLETED"
  TodoStatusInProcess -> "IN-PROCESS"
  TodoStatusCancelled -> "CANCELLED"
  TodoStatusPending -> "PENDING"
  TodoStatusFailed -> "FAILED"

-- | The status of a journal entry
--
-- === [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- statvalue-jour  = "DRAFT"        ;Indicates journal is draft.
--                 / "FINAL"        ;Indicates journal is final.
--                 / "CANCELLED"    ;Indicates journal is removed.
-- ;Status values for "VJOURNAL".
-- @
data JournalStatus
  = -- | A journal entry that is a draft
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "DRAFT"        ;Indicates journal is draft.
    -- @
    JournalStatusDraft
  | -- | A journal entry that is final
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "FINAL"        ;Indicates journal is final.
    -- @
    JournalStatusFinal
  | -- | A journal entry that was removed
    --
    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- "CANCELLED"    ;Indicates journal is removed.
    -- @
    JournalStatusCancelled
  deriving (Show, Eq, Ord, Generic)

instance Validity JournalStatus

instance NFData JournalStatus

instance IsProperty JournalStatus where
  propertyName Proxy = "STATUS"

  -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
  --
  -- @
  -- status          = "STATUS" statparam ":" statvalue CRLF
  --
  -- statparam       = *(";" other-param)
  --
  -- statvalue       = (statvalue-event
  --                 /  statvalue-todo
  --                 /  statvalue-jour)
  -- @
  propertyP = viaPropertyTypeP $ \t -> case parseJournalStatus t of
    Nothing -> unfixableError $ PropertyParseErrorUnknownStatus t
    Just s -> pure s

  -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
  --
  -- @
  -- status          = "STATUS" statparam ":" statvalue CRLF
  --
  -- statparam       = *(";" other-param)
  --
  -- statvalue       = (statvalue-event
  --                 /  statvalue-todo
  --                 /  statvalue-jour)
  -- @
  propertyB = propertyTypeB . renderJournalStatus

-- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- statvalue-jour  = "DRAFT"        ;Indicates journal is draft.
--                 / "FINAL"        ;Indicates journal is final.
--                 / "CANCELLED"    ;Indicates journal is removed.
-- ;Status values for "VJOURNAL".
-- @
parseJournalStatus :: Text -> Maybe JournalStatus
parseJournalStatus t = case asciiToUpper t of
  "DRAFT" -> pure JournalStatusDraft
  "FINAL" -> pure JournalStatusFinal
  "CANCELLED" -> pure JournalStatusCancelled
  _ -> Nothing

-- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
--
-- @
-- statvalue-jour  = "DRAFT"        ;Indicates journal is draft.
--                 / "FINAL"        ;Indicates journal is final.
--                 / "CANCELLED"    ;Indicates journal is removed.
-- ;Status values for "VJOURNAL".
-- @
renderJournalStatus :: JournalStatus -> Text
renderJournalStatus = \case
  JournalStatusDraft -> "DRAFT"
  JournalStatusFinal -> "FINAL"
  JournalStatusCancelled -> "CANCELLED"

-- |
--
-- === [section 3.8.1.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.12)
--
-- @
-- Property Name:  SUMMARY
--
-- Purpose:  This property defines a short summary or subject for the
--    calendar component.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, alternate text
--    representation, and language property parameters can be specified
--    on this property.
--
-- Conformance:  The property can be specified in "VEVENT", "VTODO",
--    "VJOURNAL", or "VALARM" calendar components.
--
-- Description:  This property is used in the "VEVENT", "VTODO", and
--    "VJOURNAL" calendar components to capture a short, one-line
--    summary about the activity or journal entry.
--
--    This property is used in the "VALARM" calendar component to
--    capture the subject of an EMAIL category of alarm.
--
-- Format Definition:  This property is defined by the following
--    notation:
--     summary    = "SUMMARY" summparam ":" text CRLF
--
--     summparam  = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" altrepparam) / (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
-- Example:  The following is an example of this property:
--
--     SUMMARY:Department Party
-- @
--
-- [section 5](https://datatracker.ietf.org/doc/html/rfc5545#section-5)
--
-- @
-- 4.  An implementation can truncate a "SUMMARY" property value to 255
--     octets, but it MUST NOT truncate the value in the middle of a
--     UTF-8 multi-octet sequence.
-- @
--
-- This library does not truncate summaries.
data Summary = Summary
  { summaryContents :: !Text,
    summaryAlternateTextRepresentation :: !(Maybe AlternateTextRepresentation),
    summaryLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Summary where
  validate = validateSummary

{-# ANN validateSummary ("DisableMutations" :: String) #-}
validateSummary :: Summary -> Validation
validateSummary x =
  mconcat
    [ genericValidate x,
      validateTextValue (summaryContents x)
    ]

instance NFData Summary

instance IsString Summary where
  fromString = makeSummary . fromString

instance IsProperty Summary where
  propertyName Proxy = "SUMMARY"

  -- [section 3.8.1.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.12)
  --
  -- @
  -- summary    = "SUMMARY" summparam ":" text CRLF
  --
  -- summparam  = *(
  -- [...]
  -- @
  propertyP clv = do
    summaryAlternateTextRepresentation <- propertyParamP clv
    summaryLanguage <- propertyParamP clv
    wrapPropertyTypeP (\summaryContents -> Summary {..}) clv

  -- [section 3.8.1.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.12)
  --
  -- @
  -- summary    = "SUMMARY" summparam ":" text CRLF
  --
  -- summparam  = *(
  -- [...]
  -- @
  propertyB Summary {..} =
    insertMParam summaryAlternateTextRepresentation $
      insertMParam summaryLanguage $
        propertyTypeB summaryContents

makeSummary :: Text -> Summary
makeSummary summaryContents =
  Summary
    { summaryContents = summaryContents,
      summaryAlternateTextRepresentation = Nothing,
      summaryLanguage = Nothing
    }

-- [section 3.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2)
--
-- @
-- The following properties specify date and time related information in
-- calendar components.
-- @

-- | Date Time Completed
--
-- === [section 3.8.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.1)
--
-- @
-- Property Name:  COMPLETED
--
-- Purpose:  This property defines the date and time that a to-do was
--    actually completed.
--
-- Value Type:  DATE-TIME
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  The property can be specified in a "VTODO" calendar
--    component.  The value MUST be specified as a date with UTC time.
--
-- Description:  This property defines the date and time that a to-do
--    was actually completed.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     completed  = "COMPLETED" compparam ":" date-time CRLF
--
--     compparam  = *(";" other-param)
--
-- Example:  The following is an example of this property:
--
--  COMPLETED:19960401T150000Z
-- @
newtype DateTimeCompleted = DateTimeCompleted {unDateTimeCompleted :: WholeUTCTime}
  deriving (Show, Eq, Ord, Generic)

instance Validity DateTimeCompleted

instance NFData DateTimeCompleted

instance IsProperty DateTimeCompleted where
  propertyName Proxy = "COMPLETED"

  -- [section 3.8.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.1)
  --
  -- @
  -- completed  = "COMPLETED" compparam ":" date-time CRLF
  --
  -- compparam  = *(";" other-param)
  -- @
  propertyP = ignoringWrongValueTypeP ValueDataTypeDateTime $ fmap DateTimeCompleted . utcDateTimeP

  -- [section 3.8.2.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.1)
  --
  -- @
  -- completed  = "COMPLETED" compparam ":" date-time CRLF
  --
  -- compparam  = *(";" other-param)
  -- @
  propertyB = dateTimeUTCB . unDateTimeCompleted

-- | Date Time End
--
-- === [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
--
-- @
-- Property Name:  DTEND
--
-- Purpose:  This property specifies the date and time that a calendar
--    component ends.
--
-- Value Type:  The default value type is DATE-TIME.  The value type can
--    be set to a DATE value type.
--
-- Property Parameters:  IANA, non-standard, value data type, and time
--    zone identifier property parameters can be specified on this
--    property.
--
-- Conformance:  This property can be specified in "VEVENT" or
--    "VFREEBUSY" calendar components.
--
-- Description:  Within the "VEVENT" calendar component, this property
--    defines the date and time by which the event ends.  The value type
--    of this property MUST be the same as the "DTSTART" property, and
--    its value MUST be later in time than the value of the "DTSTART"
--    property.  Furthermore, this property MUST be specified as a date
--    with local time if and only if the "DTSTART" property is also
--    specified as a date with local time.
--
--    Within the "VFREEBUSY" calendar component, this property defines
--    the end date and time for the free or busy time information.  The
--    time MUST be specified in the UTC time format.  The value MUST be
--    later in time than the value of the "DTSTART" property.
--
-- Format Definition:  This property is defined by the following
--    notation:
--     dtend      = "DTEND" dtendparam ":" dtendval CRLF
--
--     dtendparam = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
--                (";" tzidparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--     dtendval   = date-time / date
--     ;Value MUST match value type
--
-- Example:  The following is an example of this property:
--
--     DTEND:19960401T150000Z
--
--     DTEND;VALUE=DATE:19980704
-- @
data DateTimeEnd
  = -- | A date
    --
    -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
    --
    -- @
    -- The value type can
    -- be set to a DATE value type.
    -- @
    DateTimeEndDate !Date
  | -- | A date with a time
    --
    -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
    --
    -- @
    -- The default value type is DATE-TIME.
    -- @
    DateTimeEndDateTime !DateTime
  deriving (Show, Eq, Ord, Generic)

instance Validity DateTimeEnd

instance NFData DateTimeEnd

instance IsProperty DateTimeEnd where
  propertyName Proxy = "DTEND"

  -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
  --
  -- @
  -- dtend      = "DTEND" dtendparam ":" dtendval CRLF
  --
  -- dtendparam = *(
  -- [...]
  -- dtendval   = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyP clv = do
    mValue <- propertyParamP clv
    case mValue of
      Just ValueDataTypeDateTime -> wrapDateTimeOrDateP DateTimeEndDateTime DateTimeEndDate clv
      Just ValueDataTypeDate -> wrapPropertyTypeP DateTimeEndDate clv
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "DTEND" mValue (Just ValueDataTypeDateTime) [ValueDataTypeDate]
      -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
      --
      -- @
      -- Value Type:  The default value type is DATE-TIME.
      -- @
      Nothing -> wrapDateTimeOrDateP DateTimeEndDateTime DateTimeEndDate clv

  -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
  --
  -- @
  -- dtend      = "DTEND" dtendparam ":" dtendval CRLF
  --
  -- dtendparam = *(
  -- [...]
  -- dtendval   = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyB = \case
    DateTimeEndDateTime dateTime -> propertyTypeB dateTime
    -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
    --
    -- @
    -- Value Type:  The default value type is DATE-TIME.
    -- @
    DateTimeEndDate date -> typedPropertyTypeB date

-- | The time zone that an end is in, if any
dateTimeEndTimeZoneIdentifierParams :: DateTimeEnd -> Set TimeZoneIdentifierParam
dateTimeEndTimeZoneIdentifierParams = \case
  DateTimeEndDate _ -> S.empty
  DateTimeEndDateTime dt -> dateTimeTimeZoneIdentifierParams dt

-- | Date Time Due
--
-- === [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
--
-- @
-- Property Name:  DUE
--
-- Purpose:  This property defines the date and time that a to-do is
--    expected to be completed.
--
-- Value Type:  The default value type is DATE-TIME.  The value type can
--    be set to a DATE value type.
--
-- Property Parameters:  IANA, non-standard, value data type, and time
--    zone identifier property parameters can be specified on this
--    property.
--
-- Conformance:  The property can be specified once in a "VTODO"
--    calendar component.
--
-- Description:  This property defines the date and time before which a
--    to-do is expected to be completed.  For cases where this property
--    is specified in a "VTODO" calendar component that also specifies a
--    "DTSTART" property, the value type of this property MUST be the
--    same as the "DTSTART" property, and the value of this property
--
--    MUST be later in time than the value of the "DTSTART" property.
--    Furthermore, this property MUST be specified as a date with local
--    time if and only if the "DTSTART" property is also specified as a
--    date with local time.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     due        = "DUE" dueparam ":" dueval CRLF
--
--     dueparam   = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
--                (";" tzidparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--     dueval     = date-time / date
--     ;Value MUST match value type
--
-- Example:  The following is an example of this property:
--
--     DUE:19980430T000000Z
-- @
data DateTimeDue
  = -- | A date
    --
    -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
    --
    -- @
    -- The value type can
    -- be set to a DATE value type.
    -- @
    DateTimeDueDate !Date
  | -- | A date with a time
    --
    -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
    --
    -- @
    -- The default value type is DATE-TIME.
    -- @
    DateTimeDueDateTime !DateTime
  deriving (Show, Eq, Ord, Generic)

instance Validity DateTimeDue

instance NFData DateTimeDue

instance IsProperty DateTimeDue where
  propertyName Proxy = "DUE"

  -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
  --
  -- @
  -- due        = "DUE" dueparam ":" dueval CRLF
  --
  -- dueparam   = *(
  -- [...]
  -- dueval     = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyP clv = do
    mValue <- propertyParamP clv
    case mValue of
      Just ValueDataTypeDateTime -> wrapDateTimeOrDateP DateTimeDueDateTime DateTimeDueDate clv
      Just ValueDataTypeDate -> wrapPropertyTypeP DateTimeDueDate clv
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "DUE" mValue (Just ValueDataTypeDateTime) [ValueDataTypeDate]
      -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
      --
      -- @
      -- Value Type:  The default value type is DATE-TIME.
      -- @
      Nothing -> wrapDateTimeOrDateP DateTimeDueDateTime DateTimeDueDate clv

  -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
  --
  -- @
  -- due        = "DUE" dueparam ":" dueval CRLF
  --
  -- dueparam   = *(
  -- [...]
  -- dueval     = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyB = \case
    DateTimeDueDateTime dateTime -> propertyTypeB dateTime
    -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
    --
    -- @
    -- Value Type:  The default value type is DATE-TIME.
    -- @
    DateTimeDueDate date -> typedPropertyTypeB date

-- | The time zone that a due date-time is in, if any
dateTimeDueTimeZoneIdentifierParams :: DateTimeDue -> Set TimeZoneIdentifierParam
dateTimeDueTimeZoneIdentifierParams = \case
  DateTimeDueDate _ -> S.empty
  DateTimeDueDateTime dt -> dateTimeTimeZoneIdentifierParams dt

-- | Date-Time Start
--
-- === [section 3.8.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.4)
--
-- @
-- Property Name:  DTSTART
--
-- Purpose:  This property specifies when the calendar component begins.
--
-- Value Type:  The default value type is DATE-TIME.  The time value
--    MUST be one of the forms defined for the DATE-TIME value type.
--    The value type can be set to a DATE value type.
--
-- Property Parameters:  IANA, non-standard, value data type, and time
--    zone identifier property parameters can be specified on this
--    property.
--
-- Conformance:  This property can be specified once in the "VEVENT",
--    "VTODO", or "VFREEBUSY" calendar components as well as in the
--    "STANDARD" and "DAYLIGHT" sub-components.  This property is
--    REQUIRED in all types of recurring calendar components that
--    specify the "RRULE" property.  This property is also REQUIRED in
--    "VEVENT" calendar components contained in iCalendar objects that
--    don't specify the "METHOD" property.
--
-- Description:  Within the "VEVENT" calendar component, this property
--    defines the start date and time for the event.
--
--    Within the "VFREEBUSY" calendar component, this property defines
--    the start date and time for the free or busy time information.
--    The time MUST be specified in UTC time.
--
--    Within the "STANDARD" and "DAYLIGHT" sub-components, this property
--    defines the effective start date and time for a time zone
--    specification.  This property is REQUIRED within each "STANDARD"
--    and "DAYLIGHT" sub-components included in "VTIMEZONE" calendar
--    components and MUST be specified as a date with local time without
--    the "TZID" property parameter.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     dtstart    = "DTSTART" dtstparam ":" dtstval CRLF
--
--     dtstparam  = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
--                (";" tzidparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--     dtstval    = date-time / date
--     ;Value MUST match value type
--
-- Example:  The following is an example of this property:
--
--     DTSTART:19980118T073000Z
-- @
data DateTimeStart
  = -- | A date
    --
    -- [section 3.8.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.4)
    --
    -- @
    -- The value type can be set to a DATE value type.
    -- @
    DateTimeStartDate !Date
  | -- | A date with a time
    --
    -- [section 3.8.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.4)
    --
    -- @
    -- The default value type is DATE-TIME.  The time value
    -- MUST be one of the forms defined for the DATE-TIME value type.
    -- @
    DateTimeStartDateTime !DateTime
  deriving (Show, Eq, Ord, Generic)

instance Validity DateTimeStart

instance NFData DateTimeStart

instance IsProperty DateTimeStart where
  propertyName Proxy = "DTSTART"

  -- [section 3.8.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.4)
  --
  -- @
  -- dtstart    = "DTSTART" dtstparam ":" dtstval CRLF
  --
  -- dtstparam  = *(
  -- [...]
  -- dtstval    = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyP clv = do
    mValue <- propertyParamP clv
    case mValue of
      Just ValueDataTypeDateTime -> wrapDateTimeOrDateP DateTimeStartDateTime DateTimeStartDate clv
      Just ValueDataTypeDate -> wrapPropertyTypeP DateTimeStartDate clv
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "DTSTART" mValue (Just ValueDataTypeDateTime) [ValueDataTypeDate]
      -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
      --
      -- @
      -- Value Type:  The default value type is DATE-TIME.
      -- @
      Nothing -> wrapDateTimeOrDateP DateTimeStartDateTime DateTimeStartDate clv

  -- [section 3.8.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.4)
  --
  -- @
  -- dtstart    = "DTSTART" dtstparam ":" dtstval CRLF
  --
  -- dtstparam  = *(
  -- [...]
  -- dtstval    = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyB = \case
    DateTimeStartDateTime dateTime -> propertyTypeB dateTime
    -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
    --
    -- @
    -- Value Type:  The default value type is DATE-TIME.
    -- @
    DateTimeStartDate date -> typedPropertyTypeB date

-- | The time zone that a start is in, if any
dateTimeStartTimeZoneIdentifierParams :: DateTimeStart -> Set TimeZoneIdentifierParam
dateTimeStartTimeZoneIdentifierParams = \case
  DateTimeStartDate _ -> S.empty
  DateTimeStartDateTime dt -> dateTimeTimeZoneIdentifierParams dt

-- | Duration
--
-- === [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
--
-- @
-- Property Name:  DURATION
--
-- Purpose:  This property specifies a positive duration of time.
--
-- Value Type:  DURATION
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified in "VEVENT", "VTODO", or
--    "VALARM" calendar components.
--
-- Description:  In a "VEVENT" calendar component the property may be
--    used to specify a duration of the event, instead of an explicit
--    end DATE-TIME.  In a "VTODO" calendar component the property may
--    be used to specify a duration for the to-do, instead of an
--    explicit due DATE-TIME.  In a "VALARM" calendar component the
--    property may be used to specify the delay period prior to
--    repeating an alarm.  When the "DURATION" property relates to a
--    "DTSTART" property that is specified as a DATE value, then the
--    "DURATION" property MUST be specified as a "dur-day" or "dur-week"
--    value.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     duration   = "DURATION" durparam ":" dur-value CRLF
--                  ;consisting of a positive duration of time.
--
--     durparam   = *(";" other-param)
--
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
instance IsProperty Duration where
  propertyName Proxy = "DURATION"

  -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
  --
  -- @
  -- duration   = "DURATION" durparam ":" dur-value CRLF
  --              ;consisting of a positive duration of time.
  --
  -- durparam   = *(";" other-param)
  -- @
  propertyP = viaPropertyTypeP $ \duration ->
    if durationSeconds duration > 0
      then pure duration
      else unfixableError $ PropertyParseErrorDurationNotPositive duration

  -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
  --
  -- @
  -- duration   = "DURATION" durparam ":" dur-value CRLF
  --              ;consisting of a positive duration of time.
  --
  -- durparam   = *(";" other-param)
  -- @
  propertyB = propertyTypeB

-- | That a duration can be the value of a DURATION property
--
-- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
--
-- @
-- Purpose:  This property specifies a positive duration of time.
-- @
--
-- A 'Duration' in another place, such as a TRIGGER, can be zero or negative.
{-# ANN validateDurationProperty ("DisableMutations" :: String) #-}
validateDurationProperty :: Duration -> Validation
validateDurationProperty duration =
  declare "The duration is positive" $ durationSeconds duration > 0

-- | Free/Busy Time
--
-- === [section 3.8.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.6)
--
-- @
-- Property Name:  FREEBUSY
--
-- Purpose:  This property defines one or more free or busy time
--    intervals.
--
-- Value Type:  PERIOD
--
-- Property Parameters:  IANA, non-standard, and free/busy time type
--    property parameters can be specified on this property.
--
-- Conformance:  The property can be specified in a "VFREEBUSY" calendar
--    component.
--
-- Description:  These time periods can be specified as either a start
--    and end DATE-TIME or a start DATE-TIME and DURATION.  The date and
--    time MUST be a UTC time format.
--
--    "FREEBUSY" properties within the "VFREEBUSY" calendar component
--    SHOULD be sorted in ascending order, based on start time and then
--    end time, with the earliest periods first.
--
--    The "FREEBUSY" property can specify more than one value, separated
--    by the COMMA character.  In such cases, the "FREEBUSY" property
--    values MUST all be of the same "FBTYPE" property parameter type
--    (e.g., all values of a particular "FBTYPE" listed together in a
--    single property).
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     freebusy   = "FREEBUSY" fbparam ":" fbvalue CRLF
--
--     fbparam    = *(
--                ;
--                ; The following is OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" fbtypeparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--     fbvalue    = period *("," period)
--     ;Time value MUST be in the UTC time format.
--
-- Example:  The following are some examples of this property:
--
--     FREEBUSY;FBTYPE=BUSY-UNAVAILABLE:19970308T160000Z/PT8H30M
--
--     FREEBUSY;FBTYPE=FREE:19970308T160000Z/PT3H,19970308T200000Z/PT1H
--
--     FREEBUSY;FBTYPE=FREE:19970308T160000Z/PT3H,19970308T200000Z/PT1H
--      ,19970308T230000Z/19970309T000000Z
-- @
data FreeBusyIntervals = FreeBusyIntervals
  { freeBusyIntervals :: !(NonEmpty UTCPeriod),
    freeBusyIntervalsType :: !FreeBusyTimeType
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity FreeBusyIntervals

instance NFData FreeBusyIntervals

instance IsProperty FreeBusyIntervals where
  propertyName Proxy = "FREEBUSY"

  -- [section 3.8.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.6)
  --
  -- @
  -- freebusy   = "FREEBUSY" fbparam ":" fbvalue CRLF
  --
  -- fbparam    = *(
  -- [...]
  -- fbvalue    = period *("," period)
  -- ;Time value MUST be in the UTC time format.
  -- @
  propertyP clv = do
    freeBusyIntervals <- conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $ do
      propertyTypeValueTypeP ValueDataTypePeriod clv
      infallible (withoutTimeZoneIdentifierP clv) >>= valueListP
    freeBusyIntervalsType <- propertyParamWithDefaultP defaultFreeBusyTimeType clv
    pure FreeBusyIntervals {..}

  -- [section 3.8.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.6)
  --
  -- @
  -- freebusy   = "FREEBUSY" fbparam ":" fbvalue CRLF
  --
  -- fbparam    = *(
  -- [...]
  -- fbvalue    = period *("," period)
  -- ;Time value MUST be in the UTC time format.
  -- @
  propertyB FreeBusyIntervals {..} =
    insertParam freeBusyIntervalsType $
      propertyTypeNonEmptyB freeBusyIntervals

makeFreeBusyIntervals :: NonEmpty UTCPeriod -> FreeBusyIntervals
makeFreeBusyIntervals freeBusyIntervals =
  FreeBusyIntervals
    { freeBusyIntervals = freeBusyIntervals,
      freeBusyIntervalsType = defaultFreeBusyTimeType
    }

-- | Time Transparency
--
-- === [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
--
-- @
-- Property Name:  TRANSP
--
-- Purpose:  This property defines whether or not an event is
--    transparent to busy time searches.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in a "VEVENT"
--    calendar component.
--
-- Description:  Time Transparency is the characteristic of an event
--    that determines whether it appears to consume time on a calendar.
--    Events that consume actual time for the individual or resource
--    associated with the calendar SHOULD be recorded as OPAQUE,
--    allowing them to be detected by free/busy time searches.  Other
--    events, which do not take up the individual's (or resource's) time
--    SHOULD be recorded as TRANSPARENT, making them invisible to free/
--    busy time searches.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     transp     = "TRANSP" transparam ":" transvalue CRLF
--
--     transparam = *(";" other-param)
--
--     transvalue = "OPAQUE"
--                 ;Blocks or opaque on busy time searches.
--                 / "TRANSPARENT"
--                 ;Transparent on busy time searches.
--     ;Default value is OPAQUE
--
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
data Transparency
  = -- | The event does not take up time
    --
    -- [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
    --
    -- @
    -- "TRANSPARENT"
    -- ;Transparent on busy time searches.
    -- @
    TransparencyTransparent
  | -- | The event takes up time
    --
    -- [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
    --
    -- @
    -- "OPAQUE"
    -- ;Blocks or opaque on busy time searches.
    -- @
    TransparencyOpaque
  deriving (Show, Eq, Ord, Generic)

instance Validity Transparency

instance NFData Transparency

instance IsProperty Transparency where
  propertyName Proxy = "TRANSP"

  -- [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
  --
  -- @
  -- transp     = "TRANSP" transparam ":" transvalue CRLF
  --
  -- transparam = *(";" other-param)
  --
  -- transvalue = "OPAQUE"
  --             ;Blocks or opaque on busy time searches.
  --             / "TRANSPARENT"
  --             ;Transparent on busy time searches.
  -- ;Default value is OPAQUE
  -- @
  propertyP = viaPropertyTypeP $ \t -> case parseTransparency t of
    Nothing -> unfixableError $ PropertyParseErrorUnknownTransparency t
    Just s -> pure s

  -- [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
  --
  -- @
  -- transp     = "TRANSP" transparam ":" transvalue CRLF
  --
  -- transparam = *(";" other-param)
  --
  -- transvalue = "OPAQUE"
  --             ;Blocks or opaque on busy time searches.
  --             / "TRANSPARENT"
  --             ;Transparent on busy time searches.
  -- ;Default value is OPAQUE
  -- @
  propertyB = propertyTypeB . renderTransparency

-- [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
--
-- @
-- transvalue = "OPAQUE"
--             ;Blocks or opaque on busy time searches.
--             / "TRANSPARENT"
--             ;Transparent on busy time searches.
-- ;Default value is OPAQUE
-- @
parseTransparency :: Text -> Maybe Transparency
parseTransparency t = case asciiToUpper t of
  "TRANSPARENT" -> pure TransparencyTransparent
  "OPAQUE" -> pure TransparencyOpaque
  _ -> Nothing

-- [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
--
-- @
-- transvalue = "OPAQUE"
--             ;Blocks or opaque on busy time searches.
--             / "TRANSPARENT"
--             ;Transparent on busy time searches.
-- ;Default value is OPAQUE
-- @
renderTransparency :: Transparency -> Text
renderTransparency = \case
  TransparencyTransparent -> "TRANSPARENT"
  TransparencyOpaque -> "OPAQUE"

-- | Default 'Transparency'
--
-- [section 3.8.2.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.7)
--
-- @
-- ;Default value is OPAQUE
-- @
defaultTransparency :: Transparency
defaultTransparency = TransparencyOpaque

-- [section 3.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3)
--
-- @
-- The following properties specify time zone information in calendar
-- components.
-- @

-- | Timezone Identifier
--
-- === [section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
--
-- @
-- Property Name:  TZID
--
-- Purpose:  This property specifies the text value that uniquely
--    identifies the "VTIMEZONE" calendar component in the scope of an
--    iCalendar object.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property MUST be specified in a "VTIMEZONE"
--    calendar component.
--
-- Description:  This is the label by which a time zone calendar
--    component is referenced by any iCalendar properties whose value
--    type is either DATE-TIME or TIME and not intended to specify a UTC
--    or a "floating" time.  The presence of the SOLIDUS character as a
--    prefix, indicates that this "TZID" represents an unique ID in a
--    globally defined time zone registry (when such registry is
--    defined).
--
--       Note: This document does not define a naming convention for
--       time zone identifiers.  Implementers may want to use the naming
--       conventions defined in existing time zone specifications such
--       as the public-domain TZ database [TZDB].  The specification of
--       globally unique time zone identifiers is not addressed by this
--       document and is left for future study.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     tzid       = "TZID" tzidpropparam ":" [tzidprefix] text CRLF
--
--     tzidpropparam      = *(";" other-param)
--
--     ;tzidprefix        = "/"
--     ; Defined previously. Just listed here for reader convenience.
--
-- Example:  The following are examples of non-globally unique time zone
--    identifiers:
--
--     TZID:America/New_York
--
--     TZID:America/Los_Angeles
--
--    The following is an example of a fictitious globally unique time
--    zone identifier:
--
--     TZID:/example.org/America/New_York
-- @
newtype TimeZoneIdentifier = TimeZoneIdentifier {unTimeZoneIdentifier :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity TimeZoneIdentifier where
  validate = validateTimeZoneIdentifier

{-# ANN validateTimeZoneIdentifier ("DisableMutations" :: String) #-}
validateTimeZoneIdentifier :: TimeZoneIdentifier -> Validation
validateTimeZoneIdentifier x =
  mconcat
    [ genericValidate x,
      validateTextValue (unTimeZoneIdentifier x)
    ]

instance NFData TimeZoneIdentifier

instance IsProperty TimeZoneIdentifier where
  propertyName Proxy = "TZID"

  -- [section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
  --
  -- @
  -- tzid       = "TZID" tzidpropparam ":" [tzidprefix] text CRLF
  --
  -- tzidpropparam      = *(";" other-param)
  --
  -- ;tzidprefix        = "/"
  -- ; Defined previously. Just listed here for reader convenience.
  -- @
  propertyP = wrapPropertyTypeP TimeZoneIdentifier

  -- [section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
  --
  -- @
  -- tzid       = "TZID" tzidpropparam ":" [tzidprefix] text CRLF
  --
  -- tzidpropparam      = *(";" other-param)
  --
  -- ;tzidprefix        = "/"
  -- ; Defined previously. Just listed here for reader convenience.
  -- @
  propertyB = propertyTypeB . unTimeZoneIdentifier

tzidParam :: TimeZoneIdentifier -> TimeZoneIdentifierParam
tzidParam = TimeZoneIdentifierParam . ciToParamValue . CI.mk . unTimeZoneIdentifier

-- | Whether a TZID parameter value refers to the VTIMEZONE with this
-- identifier.
--
-- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
--
-- @
-- Property parameter values that are not in quoted-strings are case-
-- insensitive.
-- @
timeZoneIdentifierParamRefersTo :: TimeZoneIdentifierParam -> TimeZoneIdentifier -> Bool
timeZoneIdentifierParamRefersTo (TimeZoneIdentifierParam pv) (TimeZoneIdentifier t) =
  case pv of
    ParamValueUnquoted ci -> ci == CI.mk t
    ParamValueQuoted q -> q == t

-- | Whether two TZID parameter values refer to the same VTIMEZONE.
--
-- An unquoted value refers to a VTIMEZONE whatever its case, and a calendar
-- cannot have two whose identifiers differ only in case.
-- So a quoted value and an unquoted one refer to the same VTIMEZONE when they
-- differ only in case, if they refer to any.
timeZoneIdentifierParamsReferToSame :: TimeZoneIdentifierParam -> TimeZoneIdentifierParam -> Bool
timeZoneIdentifierParamsReferToSame (TimeZoneIdentifierParam pv1) (TimeZoneIdentifierParam pv2) =
  paramValuesEquivalent pv1 pv2

-- | Timezone Name
--
-- === [section 3.8.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.2)
--
-- @
-- Property Name:  TZNAME
--
-- Purpose:  This property specifies the customary designation for a
--    time zone description.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, and language property
--    parameters can be specified on this property.
--
-- Conformance:  This property can be specified in "STANDARD" and
--    "DAYLIGHT" sub-components.
--
-- Description:  This property specifies a customary name that can be
--    used when displaying dates that occur during the observance
--    defined by the time zone sub-component.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     tzname     = "TZNAME" tznparam ":" text CRLF
--
--     tznparam   = *(
--                ;
--                ; The following is OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
-- Example:  The following are examples of this property:
--
--     TZNAME:EST
--
--     TZNAME;LANGUAGE=fr-CA:HNE
-- @
data TimeZoneName = TimeZoneName
  { timeZoneNameContents :: !Text,
    timeZoneNameLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity TimeZoneName where
  validate = validateTimeZoneName

{-# ANN validateTimeZoneName ("DisableMutations" :: String) #-}
validateTimeZoneName :: TimeZoneName -> Validation
validateTimeZoneName x =
  mconcat
    [ genericValidate x,
      validateTextValue (timeZoneNameContents x)
    ]

instance NFData TimeZoneName

instance IsString TimeZoneName where
  fromString = makeTimeZoneName . fromString

instance IsProperty TimeZoneName where
  propertyName Proxy = "TZNAME"

  -- [section 3.8.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.2)
  --
  -- @
  -- tzname     = "TZNAME" tznparam ":" text CRLF
  --
  -- tznparam   = *(
  -- [...]
  -- @
  propertyP clv = do
    timeZoneNameLanguage <- propertyParamP clv
    wrapPropertyTypeP (\timeZoneNameContents -> TimeZoneName {..}) clv

  -- [section 3.8.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.2)
  --
  -- @
  -- tzname     = "TZNAME" tznparam ":" text CRLF
  --
  -- tznparam   = *(
  -- [...]
  -- @
  propertyB TimeZoneName {..} =
    insertMParam timeZoneNameLanguage $
      propertyTypeB timeZoneNameContents

makeTimeZoneName :: Text -> TimeZoneName
makeTimeZoneName timeZoneNameContents =
  TimeZoneName
    { timeZoneNameContents = timeZoneNameContents,
      timeZoneNameLanguage = Nothing
    }

-- | Timezone Offset From
--
-- === [section 3.8.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.3)
--
-- @
-- Property Name:  TZOFFSETFROM
--
-- Purpose:  This property specifies the offset that is in use prior to
--    this time zone observance.
--
-- Value Type:  UTC-OFFSET
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property MUST be specified in "STANDARD" and
--    "DAYLIGHT" sub-components.
--
-- Description:  This property specifies the offset that is in use prior
--    to this time observance.  It is used to calculate the absolute
--    time at which the transition to a given observance takes place.
--    This property MUST only be specified in a "VTIMEZONE" calendar
--    component.  A "VTIMEZONE" calendar component MUST include this
--    property.  The property value is a signed numeric indicating the
--    number of hours and possibly minutes from UTC.  Positive numbers
--    represent time zones east of the prime meridian, or ahead of UTC.
--    Negative numbers represent time zones west of the prime meridian,
--    or behind UTC.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     tzoffsetfrom       = "TZOFFSETFROM" frmparam ":" utc-offset
--                          CRLF
--
--     frmparam   = *(";" other-param)
--
-- Example:  The following are examples of this property:
--
--     TZOFFSETFROM:-0500
--
--     TZOFFSETFROM:+1345
-- @
newtype TimeZoneOffsetFrom = TimeZoneOffsetFrom {unTimeZoneOffsetFrom :: UTCOffset}
  deriving (Show, Eq, Ord, Generic)

instance Validity TimeZoneOffsetFrom

instance NFData TimeZoneOffsetFrom

instance IsProperty TimeZoneOffsetFrom where
  propertyName Proxy = "TZOFFSETFROM"

  -- [section 3.8.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.3)
  --
  -- @
  -- tzoffsetfrom       = "TZOFFSETFROM" frmparam ":" utc-offset
  --                      CRLF
  --
  -- frmparam   = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP TimeZoneOffsetFrom

  -- [section 3.8.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.3)
  --
  -- @
  -- tzoffsetfrom       = "TZOFFSETFROM" frmparam ":" utc-offset
  --                      CRLF
  --
  -- frmparam   = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unTimeZoneOffsetFrom

-- | Timezone Offset To
--
-- === [section 3.8.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.4)
--
-- @
-- Property Name:  TZOFFSETTO
--
-- Purpose:  This property specifies the offset that is in use in this
--    time zone observance.
--
-- Value Type:  UTC-OFFSET
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property MUST be specified in "STANDARD" and
--    "DAYLIGHT" sub-components.
--
-- Description:  This property specifies the offset that is in use in
--    this time zone observance.  It is used to calculate the absolute
--    time for the new observance.  The property value is a signed
--    numeric indicating the number of hours and possibly minutes from
--    UTC.  Positive numbers represent time zones east of the prime
--    meridian, or ahead of UTC.  Negative numbers represent time zones
--    west of the prime meridian, or behind UTC.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     tzoffsetto = "TZOFFSETTO" toparam ":" utc-offset CRLF
--
--     toparam    = *(";" other-param)
--
-- Example:  The following are examples of this property:
--
--     TZOFFSETTO:-0400
--
--     TZOFFSETTO:+1245
--
-- @
newtype TimeZoneOffsetTo = TimeZoneOffsetTo {unTimeZoneOffsetTo :: UTCOffset}
  deriving (Show, Eq, Ord, Generic)

instance Validity TimeZoneOffsetTo

instance NFData TimeZoneOffsetTo

instance IsProperty TimeZoneOffsetTo where
  propertyName Proxy = "TZOFFSETTO"

  -- [section 3.8.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.4)
  --
  -- @
  -- tzoffsetto = "TZOFFSETTO" toparam ":" utc-offset CRLF
  --
  -- toparam    = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP TimeZoneOffsetTo

  -- [section 3.8.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.4)
  --
  -- @
  -- tzoffsetto = "TZOFFSETTO" toparam ":" utc-offset CRLF
  --
  -- toparam    = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unTimeZoneOffsetTo

-- | Time Zone URL
--
-- === [section 3.8.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.5)
--
-- @
-- Property Name:  TZURL
--
-- Purpose:  This property provides a means for a "VTIMEZONE" component
--    to point to a network location that can be used to retrieve an up-
--    to-date version of itself.
--
-- Value Type:  URI
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified in a "VTIMEZONE"
--    calendar component.
--
-- Description:  This property provides a means for a "VTIMEZONE"
--    component to point to a network location that can be used to
--    retrieve an up-to-date version of itself.  This provides a hook to
--    handle changes government bodies impose upon time zone
--    definitions.  Retrieval of this resource results in an iCalendar
--    object containing a single "VTIMEZONE" component and a "METHOD"
--    property set to PUBLISH.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     tzurl      = "TZURL" tzurlparam ":" uri CRLF
--
--     tzurlparam = *(";" other-param)
--
-- Example:  The following is an example of this property:
--
--  TZURL:http://timezones.example.org/tz/America-Los_Angeles.ics
-- @
--
-- [section 5](https://datatracker.ietf.org/doc/html/rfc5545#section-5)
--
-- @
-- 6.  "TZURL" values SHOULD NOT be specified as a file URI type.  This
--     URI form can be useful within an organization, but is problematic
--     in the Internet.
-- @
--
-- This library does not check for file URIs.
newtype TimeZoneURL = TimeZoneURL {unTimeZoneURL :: URI}
  deriving (Show, Eq, Ord, Generic)

instance Validity TimeZoneURL

instance NFData TimeZoneURL

instance IsProperty TimeZoneURL where
  propertyName Proxy = "TZURL"

  -- [section 3.8.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.5)
  --
  -- @
  -- tzurl      = "TZURL" tzurlparam ":" uri CRLF
  --
  -- tzurlparam = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP TimeZoneURL

  -- [section 3.8.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.5)
  --
  -- @
  -- tzurl      = "TZURL" tzurlparam ":" uri CRLF
  --
  -- tzurlparam = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unTimeZoneURL

-- [section 3.8.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4)
--
-- @
-- The following properties specify relationship information in calendar
-- components.
-- @

-- | Attendee
--
-- === [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
--
-- @
-- Property Name:  ATTENDEE
--
-- Purpose:  This property defines an "Attendee" within a calendar
--    component.
--
-- Value Type:  CAL-ADDRESS
--
-- Property Parameters:  IANA, non-standard, language, calendar user
--    type, group or list membership, participation role, participation
--    status, RSVP expectation, delegatee, delegator, sent by, common
--    name, or directory entry reference property parameters can be
--    specified on this property.
--
-- Conformance:  This property MUST be specified in an iCalendar object
--    that specifies a group-scheduled calendar entity.  This property
--    MUST NOT be specified in an iCalendar object when publishing the
--    calendar information (e.g., NOT in an iCalendar object that
--    specifies the publication of a calendar user's busy time, event,
--    to-do, or journal).  This property is not specified in an
--    iCalendar object that specifies only a time zone definition or
--    that defines calendar components that are not group-scheduled
--    components, but are components only on a single user's calendar.
--
-- Description:  This property MUST only be specified within calendar
--    components to specify participants, non-participants, and the
--    chair of a group-scheduled calendar entity.  The property is
--    specified within an "EMAIL" category of the "VALARM" calendar
--    component to specify an email address that is to receive the email
--    type of iCalendar alarm.
--
--    The property parameter "CN" is for the common or displayable name
--    associated with the calendar address; "ROLE", for the intended
--    role that the attendee will have in the calendar component;
--    "PARTSTAT", for the status of the attendee's participation;
--    "RSVP", for indicating whether the favor of a reply is requested;
--    "CUTYPE", to indicate the type of calendar user; "MEMBER", to
--    indicate the groups that the attendee belongs to; "DELEGATED-TO",
--    to indicate the calendar users that the original request was
--    delegated to; and "DELEGATED-FROM", to indicate whom the request
--    was delegated from; "SENT-BY", to indicate whom is acting on
--    behalf of the "ATTENDEE"; and "DIR", to indicate the URI that
--    points to the directory information corresponding to the attendee.
--    These property parameters can be specified on an "ATTENDEE"
--    property in either a "VEVENT", "VTODO", or "VJOURNAL" calendar
--    component.  They MUST NOT be specified in an "ATTENDEE" property
--    in a "VFREEBUSY" or "VALARM" calendar component.  If the
--
--    "LANGUAGE" property parameter is specified, the identified
--    language applies to the "CN" parameter.
--
--    A recipient delegated a request MUST inherit the "RSVP" and "ROLE"
--    values from the attendee that delegated the request to them.
--
--    Multiple attendees can be specified by including multiple
--    "ATTENDEE" properties within the calendar component.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     attendee   = "ATTENDEE" attparam ":" cal-address CRLF
--
--     attparam   = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" cutypeparam) / (";" memberparam) /
--                (";" roleparam) / (";" partstatparam) /
--                (";" rsvpparam) / (";" deltoparam) /
--                (";" delfromparam) / (";" sentbyparam) /
--                (";" cnparam) / (";" dirparam) /
--                (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
-- Example:  The following are examples of this property's use for a
--    to-do:
--
--     ATTENDEE;MEMBER="mailto:DEV-GROUP@example.com":
--      mailto:joecool@example.com
--     ATTENDEE;DELEGATED-FROM="mailto:immud@example.com":
--      mailto:ildoit@example.com
--
--    The following is an example of this property used for specifying
--    multiple attendees to an event:
--
--     ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=TENTATIVE;CN=Henry
--      Cabot:mailto:hcabot@example.com
--     ATTENDEE;ROLE=REQ-PARTICIPANT;DELEGATED-FROM="mailto:bob@
--      example.com";PARTSTAT=ACCEPTED;CN=Jane Doe:mailto:jdoe@
--      example.com
--
--    The following is an example of this property with a URI to the
--    directory information associated with the attendee:
--
--     ATTENDEE;CN=John Smith;DIR="ldap://example.com:6666/o=ABC%
--      20Industries,c=US???(cn=Jim%20Dolittle)":mailto:jimdo@
--      example.com
--
--    The following is an example of this property with "delegatee" and
--    "delegator" information for an event:
--
--     ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=TENTATIVE;DELEGATED-FROM=
--      "mailto:iamboss@example.com";CN=Henry Cabot:mailto:hcabot@
--      example.com
--     ATTENDEE;ROLE=NON-PARTICIPANT;PARTSTAT=DELEGATED;DELEGATED-TO=
--      "mailto:hcabot@example.com";CN=The Big Cheese:mailto:iamboss
--       @example.com
--     ATTENDEE;ROLE=REQ-PARTICIPANT;PARTSTAT=ACCEPTED;CN=Jane Doe
--      :mailto:jdoe@example.com
--
-- Example:  The following is an example of this property's use when
--    another calendar user is acting on behalf of the "Attendee":
--
--     ATTENDEE;SENT-BY=mailto:jan_doe@example.com;CN=John Smith:
--      mailto:jsmith@example.com
-- @
--
-- This last example is corrected in [Erratum 2516](https://www.rfc-editor.org/errata/eid2516):
--
-- @
-- Example:  The following is an example of this property's use when
--       another calendar user is acting on behalf of the "Attendee":
--
--        ATTENDEE;SENT-BY="mailto:jan_doe@example.com";CN=John Smith:
--                         ^                          ^
--         mailto:jsmith@example.com
-- @
--
-- This has everything but the "PARTSTAT", because that depends on the component.
-- 'EventAttendee', 'TodoAttendee' and 'JournalAttendee' have both.
data Attendee = Attendee
  { attendeeCalAddress :: !CalAddress,
    attendeeCommonName :: !(Maybe CommonName),
    attendeeCalendarUserType :: !CalendarUserType,
    attendeeDelegators :: ![Delegator],
    attendeeDelegatees :: ![Delegatee],
    attendeeDirectoryEntryReference :: !(Maybe DirectoryEntryReference),
    attendeeLanguage :: !(Maybe Language),
    attendeeMemberships :: ![Membership],
    attendeeParticipationRole :: !ParticipationRole,
    attendeeRSVPExpectation :: !RSVPExpectation,
    attendeeSentBy :: !(Maybe SentBy),
    -- | [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- Purpose:  To specify an email address that is used to identify or
    --    contact an organizer or attendee.
    -- @
    --
    -- No grammar limits how often it occurs, so this has every occurrence, in
    -- order.
    attendeeEmails :: ![Email]
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Attendee

instance NFData Attendee

-- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
--
-- @
-- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
--
-- attparam   = *(
-- [...]
-- @
attendeeP :: ContentLineValue -> Conform PropertyParseError PropertyFixableError Void Attendee
attendeeP clv = flip viaPropertyTypeP clv $ \attendeeCalAddress -> do
  attendeeCommonName <- propertyParamP clv
  attendeeCalendarUserType <- fromMaybe defaultCalendarUserType <$> propertyParamP clv
  attendeeDelegators <- propertyParamListP clv
  attendeeDelegatees <- propertyParamListP clv
  attendeeDirectoryEntryReference <- propertyParamP clv
  attendeeLanguage <- propertyParamP clv
  attendeeMemberships <- propertyParamListP clv
  attendeeParticipationRole <- propertyParamWithDefaultP defaultParticipationRole clv
  attendeeRSVPExpectation <- propertyParamWithDefaultP defaultRSVPExpectation clv
  attendeeSentBy <- propertyParamP clv
  attendeeEmails <- propertyParamListP clv
  pure Attendee {..}

-- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
--
-- @
-- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
--
-- attparam   = *(
-- [...]
-- @
attendeeB :: Attendee -> ContentLineValue
attendeeB Attendee {..} =
  insertMParam attendeeCommonName
    . insertParamWithDefault defaultCalendarUserType attendeeCalendarUserType
    . insertParamList attendeeDelegators
    . insertParamList attendeeDelegatees
    . insertMParam attendeeDirectoryEntryReference
    . insertMParam attendeeLanguage
    . insertParamList attendeeMemberships
    . insertParamWithDefault defaultParticipationRole attendeeParticipationRole
    . insertParamWithDefault defaultRSVPExpectation attendeeRSVPExpectation
    . insertMParam attendeeSentBy
    . insertParamRepeatedly attendeeEmails
    $ propertyTypeB attendeeCalAddress

makeAttendee :: CalAddress -> Attendee
makeAttendee calAddress =
  Attendee
    { attendeeCalAddress = calAddress,
      attendeeCommonName = Nothing,
      attendeeCalendarUserType = defaultCalendarUserType,
      attendeeDelegators = [],
      attendeeDelegatees = [],
      attendeeDirectoryEntryReference = Nothing,
      attendeeLanguage = Nothing,
      attendeeMemberships = [],
      attendeeParticipationRole = defaultParticipationRole,
      attendeeRSVPExpectation = defaultRSVPExpectation,
      attendeeSentBy = Nothing,
      attendeeEmails = []
    }

-- | An attendee of an event
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- The parameter values differ depending on whether
-- they are associated with a group-scheduled "VEVENT", "VTODO", or
-- "VJOURNAL".  The values MUST match one of the values allowed for
-- the given calendar component.
-- @
data EventAttendee = EventAttendee
  { eventAttendeeDetails :: !Attendee,
    eventAttendeeParticipationStatus :: !EventParticipationStatus
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity EventAttendee

instance NFData EventAttendee

instance IsProperty EventAttendee where
  propertyName Proxy = "ATTENDEE"

  -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
  --
  -- @
  -- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
  --
  -- attparam   = *(
  -- [...]
  -- @
  propertyP clv = do
    eventAttendeeDetails <- attendeeP clv
    eventAttendeeParticipationStatus <- propertyParamWithDefaultP defaultEventParticipationStatus clv
    pure EventAttendee {..}

  -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
  --
  -- @
  -- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
  --
  -- attparam   = *(
  -- [...]
  -- @
  propertyB EventAttendee {..} =
    insertParamWithDefault defaultEventParticipationStatus eventAttendeeParticipationStatus $
      attendeeB eventAttendeeDetails

makeEventAttendee :: Attendee -> EventAttendee
makeEventAttendee details =
  EventAttendee
    { eventAttendeeDetails = details,
      eventAttendeeParticipationStatus = defaultEventParticipationStatus
    }

-- | An attendee of a to-do
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- ; These are the participation statuses for a "VTODO".
-- @
data TodoAttendee = TodoAttendee
  { todoAttendeeDetails :: !Attendee,
    todoAttendeeParticipationStatus :: !TodoParticipationStatus
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity TodoAttendee

instance NFData TodoAttendee

instance IsProperty TodoAttendee where
  propertyName Proxy = "ATTENDEE"

  -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
  --
  -- @
  -- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
  --
  -- attparam   = *(
  -- [...]
  -- @
  propertyP clv = do
    todoAttendeeDetails <- attendeeP clv
    todoAttendeeParticipationStatus <- propertyParamWithDefaultP defaultTodoParticipationStatus clv
    pure TodoAttendee {..}

  -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
  --
  -- @
  -- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
  --
  -- attparam   = *(
  -- [...]
  -- @
  propertyB TodoAttendee {..} =
    insertParamWithDefault defaultTodoParticipationStatus todoAttendeeParticipationStatus $
      attendeeB todoAttendeeDetails

makeTodoAttendee :: Attendee -> TodoAttendee
makeTodoAttendee details =
  TodoAttendee
    { todoAttendeeDetails = details,
      todoAttendeeParticipationStatus = defaultTodoParticipationStatus
    }

-- | An attendee of a journal entry
--
-- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
--
-- @
-- ; These are the participation statuses for a "VJOURNAL".
-- @
data JournalAttendee = JournalAttendee
  { journalAttendeeDetails :: !Attendee,
    journalAttendeeParticipationStatus :: !JournalParticipationStatus
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity JournalAttendee

instance NFData JournalAttendee

instance IsProperty JournalAttendee where
  propertyName Proxy = "ATTENDEE"

  -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
  --
  -- @
  -- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
  --
  -- attparam   = *(
  -- [...]
  -- @
  propertyP clv = do
    journalAttendeeDetails <- attendeeP clv
    journalAttendeeParticipationStatus <- propertyParamWithDefaultP defaultJournalParticipationStatus clv
    pure JournalAttendee {..}

  -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
  --
  -- @
  -- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
  --
  -- attparam   = *(
  -- [...]
  -- @
  propertyB JournalAttendee {..} =
    insertParamWithDefault defaultJournalParticipationStatus journalAttendeeParticipationStatus $
      attendeeB journalAttendeeDetails

makeJournalAttendee :: Attendee -> JournalAttendee
makeJournalAttendee details =
  JournalAttendee
    { journalAttendeeDetails = details,
      journalAttendeeParticipationStatus = defaultJournalParticipationStatus
    }

-- | An attendee of a "VALARM" or a "VFREEBUSY"
--
-- This property has only the parameters that it may have in these components.
--
-- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
--
-- @
-- These property parameters can be specified on an "ATTENDEE"
-- property in either a "VEVENT", "VTODO", or "VJOURNAL" calendar
-- component.  They MUST NOT be specified in an "ATTENDEE" property
-- in a "VFREEBUSY" or "VALARM" calendar component.
-- @
--
-- That does not include "LANGUAGE", which the RFC only mentions after this,
-- nor "EMAIL", which a later specification added without this restriction.
--
-- Needs an erratum: The specifications of iTIP and of scheduling in CalDAV have
-- examples of a "VFREEBUSY" that break this rule.
-- We follow the rule, because neither of them says that it lifts it.
-- Issue: https://github.com/NorfairKing/ical/issues/185
-- Erratum: not submitted yet
data BareAttendee = BareAttendee
  { bareAttendeeCalAddress :: !CalAddress,
    bareAttendeeLanguage :: !(Maybe Language),
    -- | [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- Description:  This property parameter MAY be specified on "ORGANIZER"
    --    or "ATTENDEE" properties.
    -- @
    --
    -- No grammar limits how often it occurs, so this has every occurrence, in
    -- order.
    bareAttendeeEmails :: ![Email]
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity BareAttendee

instance NFData BareAttendee

instance IsProperty BareAttendee where
  propertyName Proxy = "ATTENDEE"

  -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
  --
  -- @
  -- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
  --
  -- attparam   = *(
  -- [...]
  -- @
  propertyP written = flip viaPropertyTypeP written $ \bareAttendeeCalAddress -> do
    clv <- infallible $ omitParticipationParameters written
    bareAttendeeLanguage <- propertyParamP clv
    bareAttendeeEmails <- propertyParamListP clv
    pure BareAttendee {..}

  -- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
  --
  -- @
  -- attendee   = "ATTENDEE" attparam ":" cal-address CRLF
  --
  -- attparam   = *(
  -- [...]
  -- @
  propertyB BareAttendee {..} =
    insertMParam bareAttendeeLanguage
      . insertParamRepeatedly bareAttendeeEmails
      $ propertyTypeB bareAttendeeCalAddress

-- | Leave out the parameters that say how the attendee takes part, because those
-- have no meaning for an alarm.
omitParticipationParameters :: ContentLineValue -> Conform Void PropertyFixableError Void ContentLineValue
omitParticipationParameters clv = do
  let (omitted, kept) = M.partitionWithKey (\name _ -> S.member name participationParameterNames) (contentLineValueParams clv)
  forM_ (paramList omitted) $ \(name, values) ->
    emitFixableError $ PropertyFixableErrorParticipationParameterOmitted name values
  pure clv {contentLineValueParams = kept}

-- | The parameters that an "ATTENDEE" may only have in a "VEVENT", a "VTODO"
-- or a "VJOURNAL"
--
-- [section 3.8.4.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.1)
--
-- @
-- The property parameter "CN" is for the common or displayable name
-- associated with the calendar address; "ROLE", for the intended
-- role that the attendee will have in the calendar component;
-- "PARTSTAT", for the status of the attendee's participation;
-- "RSVP", for indicating whether the favor of a reply is requested;
-- "CUTYPE", to indicate the type of calendar user; "MEMBER", to
-- indicate the groups that the attendee belongs to; "DELEGATED-TO",
-- to indicate the calendar users that the original request was
-- delegated to; and "DELEGATED-FROM", to indicate whom the request
-- was delegated from; "SENT-BY", to indicate whom is acting on
-- behalf of the "ATTENDEE"; and "DIR", to indicate the URI that
-- points to the directory information corresponding to the attendee.
-- @
participationParameterNames :: Set ParamName
participationParameterNames =
  S.fromList
    [ parameterName (Proxy @CommonName),
      parameterName (Proxy @ParticipationRole),
      parameterName (Proxy @TodoParticipationStatus),
      parameterName (Proxy @RSVPExpectation),
      parameterName (Proxy @CalendarUserType),
      parameterName (Proxy @Membership),
      parameterName (Proxy @Delegatee),
      parameterName (Proxy @Delegator),
      parameterName (Proxy @SentBy),
      parameterName (Proxy @DirectoryEntryReference)
    ]

makeBareAttendee :: CalAddress -> BareAttendee
makeBareAttendee calAddress =
  BareAttendee
    { bareAttendeeCalAddress = calAddress,
      bareAttendeeLanguage = Nothing,
      bareAttendeeEmails = []
    }

-- | Contact
--
-- === [section 3.8.4.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.2)
--
-- @
-- Property Name:  CONTACT
--
-- Purpose:  This property is used to represent contact information or
--    alternately a reference to contact information associated with the
--    calendar component.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, alternate text
--    representation, and language property parameters can be specified
--    on this property.
--
-- Conformance:  This property can be specified in a "VEVENT", "VTODO",
--    "VJOURNAL", or "VFREEBUSY" calendar component.
--
-- Description:  The property value consists of textual contact
--    information.  An alternative representation for the property value
--    can also be specified that refers to a URI pointing to an
--    alternate form, such as a vCard [RFC2426], for the contact
--    information.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     contact    = "CONTACT" contparam ":" text CRLF
--
--     contparam  = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" altrepparam) / (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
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
data Contact = Contact
  { contactInfo :: !Text,
    contactAlternateTextRepresentation :: !(Maybe AlternateTextRepresentation),
    contactLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Contact where
  validate = validateContact

{-# ANN validateContact ("DisableMutations" :: String) #-}
validateContact :: Contact -> Validation
validateContact x =
  mconcat
    [ genericValidate x,
      validateTextValue (contactInfo x)
    ]

instance NFData Contact

instance IsProperty Contact where
  propertyName Proxy = "CONTACT"

  -- [section 3.8.4.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.2)
  --
  -- @
  -- contact    = "CONTACT" contparam ":" text CRLF
  --
  -- contparam  = *(
  -- [...]
  -- @
  propertyP clv = flip viaPropertyTypeP clv $ \contactInfo -> do
    contactAlternateTextRepresentation <- propertyParamP clv
    contactLanguage <- propertyParamP clv
    pure Contact {..}

  -- [section 3.8.4.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.2)
  --
  -- @
  -- contact    = "CONTACT" contparam ":" text CRLF
  --
  -- contparam  = *(
  -- [...]
  -- @
  propertyB Contact {..} =
    insertMParam contactAlternateTextRepresentation
      . insertMParam contactLanguage
      $ propertyTypeB contactInfo

makeContact :: Text -> Contact
makeContact contactInfo =
  Contact
    { contactInfo = contactInfo,
      contactAlternateTextRepresentation = Nothing,
      contactLanguage = Nothing
    }

-- | Organizer
--
-- === [section 3.8.4.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.3)
--
-- @
-- Property Name:  ORGANIZER
--
-- Purpose:  This property defines the organizer for a calendar
--    component.
--
-- Value Type:  CAL-ADDRESS
--
-- Property Parameters:  IANA, non-standard, language, common name,
--    directory entry reference, and sent-by property parameters can be
--    specified on this property.
--
-- Conformance:  This property MUST be specified in an iCalendar object
--    that specifies a group-scheduled calendar entity.  This property
--    MUST be specified in an iCalendar object that specifies the
--    publication of a calendar user's busy time.  This property MUST
--    NOT be specified in an iCalendar object that specifies only a time
--    zone definition or that defines calendar components that are not
--    group-scheduled components, but are components only on a single
--    user's calendar.
--
-- Description:  This property is specified within the "VEVENT",
--    "VTODO", and "VJOURNAL" calendar components to specify the
--    organizer of a group-scheduled calendar entity.  The property is
--    specified within the "VFREEBUSY" calendar component to specify the
--    calendar user requesting the free or busy time.  When publishing a
--    "VFREEBUSY" calendar component, the property is used to specify
--    the calendar that the published busy time came from.
--
--    The property has the property parameters "CN", for specifying the
--    common or display name associated with the "Organizer", "DIR", for
--    specifying a pointer to the directory information associated with
--    the "Organizer", "SENT-BY", for specifying another calendar user
--    that is acting on behalf of the "Organizer".  The non-standard
--    parameters may also be specified on this property.  If the
--    "LANGUAGE" property parameter is specified, the identified
--    language applies to the "CN" parameter value.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     organizer  = "ORGANIZER" orgparam ":"
--                  cal-address CRLF
--
--     orgparam   = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" cnparam) / (";" dirparam) / (";" sentbyparam) /
--                (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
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
data Organizer = Organizer
  { organizerCalAddress :: !CalAddress,
    organizerCommonName :: !(Maybe CommonName),
    organizerDirectoryEntryReference :: !(Maybe DirectoryEntryReference),
    organizerLanguage :: !(Maybe Language),
    organizerSentBy :: !(Maybe SentBy),
    -- | [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- Purpose:  To specify an email address that is used to identify or
    --    contact an organizer or attendee.
    -- @
    --
    -- No grammar limits how often it occurs, so this has every occurrence, in
    -- order.
    organizerEmails :: ![Email]
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Organizer

instance NFData Organizer

instance IsProperty Organizer where
  propertyName Proxy = "ORGANIZER"

  -- [section 3.8.4.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.3)
  --
  -- @
  -- organizer  = "ORGANIZER" orgparam ":"
  --              cal-address CRLF
  --
  -- orgparam   = *(
  -- [...]
  -- @
  propertyP clv = flip viaPropertyTypeP clv $ \organizerCalAddress -> do
    organizerCommonName <- propertyParamP clv
    organizerDirectoryEntryReference <- propertyParamP clv
    organizerLanguage <- propertyParamP clv
    organizerSentBy <- propertyParamP clv
    organizerEmails <- propertyParamListP clv
    pure Organizer {..}

  -- [section 3.8.4.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.3)
  --
  -- @
  -- organizer  = "ORGANIZER" orgparam ":"
  --              cal-address CRLF
  --
  -- orgparam   = *(
  -- [...]
  -- @
  propertyB Organizer {..} =
    insertMParam organizerCommonName
      . insertMParam organizerDirectoryEntryReference
      . insertMParam organizerLanguage
      . insertMParam organizerSentBy
      . insertParamRepeatedly organizerEmails
      $ propertyTypeB organizerCalAddress

makeOrganizer :: CalAddress -> Organizer
makeOrganizer calAddress =
  Organizer
    { organizerCalAddress = calAddress,
      organizerCommonName = Nothing,
      organizerDirectoryEntryReference = Nothing,
      organizerLanguage = Nothing,
      organizerSentBy = Nothing,
      organizerEmails = []
    }

-- |
--
-- === [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
--
-- @
-- Property Name:  RECURRENCE-ID
--
-- Purpose:  This property is used in conjunction with the "UID" and
--    "SEQUENCE" properties to identify a specific instance of a
--    recurring "VEVENT", "VTODO", or "VJOURNAL" calendar component.
--    The property value is the original value of the "DTSTART" property
--    of the recurrence instance.
--
-- Value Type:  The default value type is DATE-TIME.  The value type can
--    be set to a DATE value type.  This property MUST have the same
--    value type as the "DTSTART" property contained within the
--    recurring component.  Furthermore, this property MUST be specified
--    as a date with local time if and only if the "DTSTART" property
--    contained within the recurring component is specified as a date
--    with local time.
--
-- Property Parameters:  IANA, non-standard, value data type, time zone
--    identifier, and recurrence identifier range parameters can be
--    specified on this property.
--
-- Conformance:  This property can be specified in an iCalendar object
--    containing a recurring calendar component.
--
-- Description:  The full range of calendar components specified by a
--    recurrence set is referenced by referring to just the "UID"
--    property value corresponding to the calendar component.  The
--    "RECURRENCE-ID" property allows the reference to an individual
--    instance within the recurrence set.
--
--    If the value of the "DTSTART" property is a DATE type value, then
--    the value MUST be the calendar date for the recurrence instance.
--
--    The DATE-TIME value is set to the time when the original
--    recurrence instance would occur; meaning that if the intent is to
--    change a Friday meeting to Thursday, the DATE-TIME is still set to
--    the original Friday meeting.
--
--    The "RECURRENCE-ID" property is used in conjunction with the "UID"
--    and "SEQUENCE" properties to identify a particular instance of a
--    recurring event, to-do, or journal.  For a given pair of "UID" and
--    "SEQUENCE" property values, the "RECURRENCE-ID" value for a
--    recurrence instance is fixed.
--
--    The "RANGE" parameter is used to specify the effective range of
--    recurrence instances from the instance specified by the
--    "RECURRENCE-ID" property value.  The value for the range parameter
--    can only be "THISANDFUTURE" to indicate a range defined by the
--    given recurrence instance and all subsequent instances.
--    Subsequent instances are determined by their "RECURRENCE-ID" value
--    and not their current scheduled start time.  Subsequent instances
--    defined in separate components are not impacted by the given
--    recurrence instance.  When the given recurrence instance is
--    rescheduled, all subsequent instances are also rescheduled by the
--    same time difference.  For instance, if the given recurrence
--    instance is rescheduled to start 2 hours later, then all
--    subsequent instances are also rescheduled 2 hours later.
--
--
--    Similarly, if the duration of the given recurrence instance is
--    modified, then all subsequence instances are also modified to have
--    this same duration.
--
--       Note: The "RANGE" parameter may not be appropriate to
--       reschedule specific subsequent instances of complex recurring
--       calendar component.  Assuming an unbounded recurring calendar
--       component scheduled to occur on Mondays and Wednesdays, the
--       "RANGE" parameter could not be used to reschedule only the
--       future Monday instances to occur on Tuesday instead.  In such
--       cases, the calendar application could simply truncate the
--       unbounded recurring calendar component (i.e., with the "COUNT"
--       or "UNTIL" rule parts), and create two new unbounded recurring
--       calendar components for the future instances.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     recurid    = "RECURRENCE-ID" ridparam ":" ridval CRLF
--
--     ridparam   = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
--                (";" tzidparam) / (";" rangeparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--     ridval     = date-time / date
--     ;Value MUST match value type
--
-- Example:  The following are examples of this property:
--
--     RECURRENCE-ID;VALUE=DATE:19960401
--
--     RECURRENCE-ID;RANGE=THISANDFUTURE:19960120T120000Z
-- @
data RecurrenceIdentifier
  = -- | The date of the instance
    --
    -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
    --
    -- @
    -- If the value of the "DTSTART" property is a DATE type value, then
    -- the value MUST be the calendar date for the recurrence instance.
    -- @
    RecurrenceIdentifierDate !(Maybe RecurrenceIdentifierRange) !Date
  | -- | The date and time of the instance
    --
    -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
    --
    -- @
    -- The DATE-TIME value is set to the time when the original
    -- recurrence instance would occur;
    -- @
    RecurrenceIdentifierDateTime !(Maybe RecurrenceIdentifierRange) !DateTime
  deriving (Show, Eq, Ord, Generic)

instance Validity RecurrenceIdentifier

instance NFData RecurrenceIdentifier

instance IsProperty RecurrenceIdentifier where
  propertyName Proxy = "RECURRENCE-ID"

  -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
  --
  -- @
  -- recurid    = "RECURRENCE-ID" ridparam ":" ridval CRLF
  --
  -- ridparam   = *(
  -- [...]
  -- ridval     = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyP clv = do
    mValue <- propertyParamP clv
    mRecurrenceRangeIdentifier <- propertyParamP clv
    case mValue of
      Just ValueDataTypeDateTime -> wrapDateTimeOrDateP (RecurrenceIdentifierDateTime mRecurrenceRangeIdentifier) (RecurrenceIdentifierDate mRecurrenceRangeIdentifier) clv
      Just ValueDataTypeDate -> wrapPropertyTypeP (RecurrenceIdentifierDate mRecurrenceRangeIdentifier) clv
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "RECURRENCE-ID" mValue (Just ValueDataTypeDateTime) [ValueDataTypeDate]
      -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
      --
      -- @
      -- Value Type:  The default value type is DATE-TIME.
      -- @
      Nothing -> wrapDateTimeOrDateP (RecurrenceIdentifierDateTime mRecurrenceRangeIdentifier) (RecurrenceIdentifierDate mRecurrenceRangeIdentifier) clv

  -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
  --
  -- @
  -- recurid    = "RECURRENCE-ID" ridparam ":" ridval CRLF
  --
  -- ridparam   = *(
  -- [...]
  -- ridval     = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyB = \case
    -- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
    --
    -- @
    -- Value Type:  The default value type is DATE-TIME.
    -- @
    RecurrenceIdentifierDateTime mRecurrenceRangeIdentifier dt -> insertMParam mRecurrenceRangeIdentifier $ propertyTypeB dt
    RecurrenceIdentifierDate mRecurrenceRangeIdentifier d -> insertMParam mRecurrenceRangeIdentifier $ typedPropertyTypeB d

-- | The time zone that a recurrence identifier is in, if any
recurrenceIdentifierTimeZoneIdentifierParams :: RecurrenceIdentifier -> Set TimeZoneIdentifierParam
recurrenceIdentifierTimeZoneIdentifierParams = \case
  RecurrenceIdentifierDate _ _ -> S.empty
  RecurrenceIdentifierDateTime _ dt -> dateTimeTimeZoneIdentifierParams dt

-- | Related To
--
-- === [section 3.8.4.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.5)
--
-- @
-- Property Name:  RELATED-TO
--
-- Purpose:  This property is used to represent a relationship or
--    reference between one calendar component and another.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, and relationship type
--    property parameters can be specified on this property.
--
-- Conformance:  This property can be specified in the "VEVENT",
--    "VTODO", and "VJOURNAL" calendar components.
--
-- Description:  The property value consists of the persistent, globally
--    unique identifier of another calendar component.  This value would
--    be represented in a calendar component by the "UID" property.
--
--    By default, the property value points to another calendar
--    component that has a PARENT relationship to the referencing
--    object.  The "RELTYPE" property parameter is used to either
--    explicitly state the default PARENT relationship type to the
--    referenced calendar component or to override the default PARENT
--    relationship type and specify either a CHILD or SIBLING
--    relationship.  The PARENT relationship indicates that the calendar
--    component is a subordinate of the referenced calendar component.
--    The CHILD relationship indicates that the calendar component is a
--    superior of the referenced calendar component.  The SIBLING
--    relationship indicates that the calendar component is a peer of
--    the referenced calendar component.
--
--    Changes to a calendar component referenced by this property can
--    have an implicit impact on the related calendar component.  For
--    example, if a group event changes its start or end date or time,
--    then the related, dependent events will need to have their start
--    and end dates changed in a corresponding way.  Similarly, if a
--    PARENT calendar component is cancelled or deleted, then there is
--    an implied impact to the related CHILD calendar components.  This
--    property is intended only to provide information on the
--    relationship of calendar components.  It is up to the target
--    calendar system to maintain any property implications of this
--    relationship.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     related    = "RELATED-TO" relparam ":" text CRLF
--
--     relparam   = *(
--                ;
--                ; The following is OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" reltypeparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--    The following is an example of this property:
--
--     RELATED-TO:jsmith.part7.19960817T083000.xyzMail@example.com
--
--     RELATED-TO:19960401-080045-4000F192713-0052@example.com
-- @
--
-- [section 9 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-9)
--
-- @
-- This specification updates the RELATED-TO property defined in
-- Section 3.8.4.5 of [RFC5545].  The contents of Section 9.1 replace
-- that section.
--
-- The RELTYPE parameter is extended to take new values defining
-- temporal relationships, a GAP parameter is defined to provide lead
-- and lag values, and RELATED-TO is extended to allow URI values.
-- These changes allow the RELATED-TO property to define a richer set of
-- relationships useful for project management.
-- @
--
-- [section 9.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
--
-- @
-- Property name:  RELATED-TO
--
-- Purpose:  This property is used to represent a relationship or
--    reference between one calendar component and another.  The
--    definition here extends the definition in Section 3.8.4.5 of
--    [RFC5545] by allowing URI or UID values and a GAP parameter.
--
-- Value Type:  URI, UID, or TEXT
--
-- Property Parameters:  Relationship type, IANA, and non-standard
--    property parameters can be specified on this property.
--
-- Conformance:  This property MAY be specified in any iCalendar
--    component.
--
-- Description:  By default or when VALUE=UID is specified, the property
--    value consists of the persistent, globally unique identifier of
--    another calendar component.  This value would be represented in a
--    calendar component by the UID property.
--
--    By default, the property value points to another calendar
--    component that has a PARENT relationship to the referencing
--    object.  The RELTYPE property parameter is used to either
--    explicitly state the default PARENT relationship type to the
--    referenced calendar component or to override the default PARENT
--    relationship type and specify either a CHILD or SIBLING
--    relationship or a temporal relationship.
--
--    The PARENT relationship indicates that the calendar component is a
--    subordinate of the referenced calendar component.  The CHILD
--    relationship indicates that the calendar component is a superior
--    of the referenced calendar component.  The SIBLING relationship
--    indicates that the calendar component is a peer of the referenced
--    calendar component.
--
--    To preserve backwards compatibility, the value type MUST be UID
--    when the PARENT, SIBLING, or CHILD relationships are specified.
--
--    The FINISHTOSTART, FINISHTOFINISH, STARTTOFINISH, or STARTTOSTART
--    relationships define temporal relationships, as specified in the
--    RELTYPE parameter definition.
--
--    The FIRST and NEXT define ordering relationships between calendar
--    components.
--
--    The DEPENDS-ON relationship indicates that the current calendar
--    component depends on the referenced calendar component in some
--    manner.  For example, a task may be blocked waiting on the other,
--    referenced, task.
--
--    The REFID and CONCEPT relationships establish a reference from the
--    current component to the referenced component.
--
--    Changes to a calendar component referenced by this property can
--    have an implicit impact on the related calendar component.  For
--    example, if a group event changes its start or end date or time,
--    then the related, dependent events will need to have their start
--    and end dates and times changed in a corresponding way.
--    Similarly, if a PARENT calendar component is canceled or deleted,
--    then there is an implied impact to the related CHILD calendar
--    components.  This property is intended only to provide information
--    on the relationship of calendar components.
--
--    Deletion of the target component, for example, the target of a
--    FIRST, NEXT, or temporal relationship, can result in broken links.
--
--    It is up to the target calendar system to maintain any property
--    implications of these relationships.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--       related    = "RELATED-TO" relparam ":"
--                                ( text / ; for VALUE=UID
--                                  uri /  ; for VALUE=URI
--                                  text ) ; for VALUE=TEXT or default
--                    CRLF
--
--       relparam   = ; the elements herein may appear in any order,
--                    ; and the order is not significant.
--                    [";" "VALUE" "=" ("UID" /
--                                      "URI" /
--                                      "TEXT")]
--                    [";" reltypeparam]
--                    [";" gapparam]
--                    *(";" other-param)
--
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
data RelatedTo = RelatedTo
  { relatedToRelative :: !Relative,
    relatedToRelationshipType :: !RelationshipType,
    -- | [RFC 9253 section 6.2](https://datatracker.ietf.org/doc/html/rfc9253#section-6.2)
    --
    -- @
    -- Purpose:  This property specifies the length of the gap, positive or
    --    negative, between two components with a temporal relationship.
    -- @
    relatedToGap :: !(Maybe Gap)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity RelatedTo where
  validate = validateRelatedTo

{-# ANN validateRelatedTo ("DisableMutations" :: String) #-}
validateRelatedTo :: RelatedTo -> Validation
validateRelatedTo x =
  mconcat
    [ genericValidate x,
      -- [section 9.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
      --
      -- @
      -- To preserve backwards compatibility, the value type MUST be UID
      -- when the PARENT, SIBLING, or CHILD relationships are specified.
      -- @
      declare "A hierarchical relationship has a UID as its value" $
        case relatedToRelative x of
          RelativeUID _ -> True
          RelativeURI _ -> not $ isHierarchicalRelationshipType $ relatedToRelationshipType x
          RelativeText _ -> not $ isHierarchicalRelationshipType $ relatedToRelationshipType x
    ]

instance NFData RelatedTo

instance IsProperty RelatedTo where
  propertyName Proxy = "RELATED-TO"

  -- [section 3.8.4.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.5)
  --
  -- @
  -- related    = "RELATED-TO" relparam ":" text CRLF
  --
  -- relparam   = *(
  -- [...]
  -- @
  --
  -- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
  --
  -- @
  -- related    = "RELATED-TO" relparam ":"
  --                          ( text / ; for VALUE=UID
  --                            uri /  ; for VALUE=URI
  --                            text ) ; for VALUE=TEXT or default
  --              CRLF
  --
  -- relparam   = ; the elements herein may appear in any order,
  --              ; and the order is not significant.
  --              [";" "VALUE" "=" ("UID" /
  --                                "URI" /
  --                                "TEXT")]
  --              [";" reltypeparam]
  --              [";" gapparam]
  --              *(";" other-param)
  -- @
  --
  -- Needs an erratum: The lists of property parameters of LINK, REFID and
  -- RELATED-TO leave out some that the grammar has, such as GAP here, and the
  -- introduction calls LINKREL by another name.
  -- We follow the grammar.
  -- Issue: https://github.com/NorfairKing/ical/issues/250
  -- Erratum: not submitted yet
  propertyP clv = do
    mValue <- propertyParamP clv
    relatedToRelationshipType <- propertyParamWithDefaultP defaultRelationshipType clv
    relatedToGap <- propertyParamP clv
    relative <- case mValue of
      -- [section 9.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
      --
      -- @
      -- By default or when VALUE=UID is specified, the property
      -- value consists of the persistent, globally unique identifier of
      -- another calendar component.
      -- @
      --
      -- @
      -- text ) ; for VALUE=TEXT or default
      -- @
      --
      -- Needs an erratum: The prose makes UID the default value type, but a
      -- comment in the grammar makes it TEXT.
      -- We follow the prose.
      -- Issue: https://github.com/NorfairKing/ical/issues/248
      -- Erratum: not submitted yet
      --
      -- The grammar is what settles an ambiguous text, but this text is not
      -- ambiguous.
      --
      -- [RFC 5545 section 1](https://datatracker.ietf.org/doc/html/rfc5545#section-1)
      --
      -- @
      -- This ABNF is required for
      -- the implementation of parsers and to serve as the definitive
      -- reference when ambiguities or questions arise in interpreting the
      -- descriptive prose definition of the memo.
      -- @
      --
      -- With TEXT as the default, a property with neither VALUE nor RELTYPE
      -- would be invalid, because it is a PARENT relationship and those must
      -- have a UID, yet the examples of the RFC are written that way.
      Nothing -> wrapPropertyTypeP RelativeUID clv
      Just ValueDataTypeUID -> wrapPropertyTypeP RelativeUID clv
      Just ValueDataTypeURI -> wrapPropertyTypeP RelativeURI clv
      Just ValueDataTypeText -> wrapPropertyTypeP RelativeText clv
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "RELATED-TO" mValue (Just ValueDataTypeUID) [ValueDataTypeURI, ValueDataTypeText]
    relatedToRelative <-
      if isHierarchicalRelationshipType relatedToRelationshipType
        then RelativeUID <$> hierarchicalRelativeP relatedToRelationshipType relative
        else pure relative
    pure RelatedTo {..}

  -- [section 3.8.4.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.5)
  --
  -- @
  -- related    = "RELATED-TO" relparam ":" text CRLF
  --
  -- relparam   = *(
  -- [...]
  -- @
  --
  -- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
  --
  -- @
  -- related    = "RELATED-TO" relparam ":"
  --                          ( text / ; for VALUE=UID
  --                            uri /  ; for VALUE=URI
  --                            text ) ; for VALUE=TEXT or default
  --              CRLF
  --
  -- relparam   = ; the elements herein may appear in any order,
  --              ; and the order is not significant.
  --              [";" "VALUE" "=" ("UID" /
  --                                "URI" /
  --                                "TEXT")]
  --              [";" reltypeparam]
  --              [";" gapparam]
  --              *(";" other-param)
  -- @
  propertyB RelatedTo {..} =
    insertParamWithDefault defaultRelationshipType relatedToRelationshipType $
      insertMParam relatedToGap $
        case relatedToRelative of
          -- Without a VALUE parameter, implementations of only RFC 5545 can
          -- read this too, as section 3.8.4.5 defines it.
          --
          -- [section 3.8.4.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.5)
          --
          -- @
          -- related    = "RELATED-TO" relparam ":" text CRLF
          -- @
          RelativeUID uid -> propertyTypeB uid
          RelativeURI uri -> typedPropertyTypeB uri
          RelativeText t -> typedPropertyTypeB t

-- | The UID of a relationship that allows only a UID
--
-- A TEXT is written the same way as a UID, so it is read as one.
-- A URI does not say which UID it stands for, so it is refused.
--
-- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
--
-- @
-- related    = "RELATED-TO" relparam ":"
--                          ( text / ; for VALUE=UID
--                            uri /  ; for VALUE=URI
--                            text ) ; for VALUE=TEXT or default
--              CRLF
-- @
hierarchicalRelativeP :: RelationshipType -> Relative -> Conform PropertyParseError PropertyFixableError Void UID
hierarchicalRelativeP relationshipType = \case
  RelativeUID uid -> pure uid
  RelativeText t -> do
    emitFixableError $ PropertyFixableErrorHierarchicalRelationshipWithText relationshipType t
    pure $ UID t
  RelativeURI uri -> unfixableError $ PropertyParseErrorHierarchicalRelationshipWithURI relationshipType uri

makeRelatedTo :: UID -> RelatedTo
makeRelatedTo uid =
  RelatedTo
    { relatedToRelative = RelativeUID uid,
      relatedToRelationshipType = defaultRelationshipType,
      relatedToGap = Nothing
    }

-- | What a component is related to
--
-- RFC 5545 only allows a UID. The other two come from RFC 9253.
--
-- [RFC 5545 section 3.8.4.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.5)
--
-- @
-- Description:  The property value consists of the persistent, globally
--    unique identifier of another calendar component.
-- @
--
-- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
--
-- @
-- definition here extends the definition in Section 3.8.4.5 of
-- [RFC5545] by allowing URI or UID values and a GAP parameter.
-- @
data Relative
  = -- | The UID of another component
    --
    -- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- By default or when VALUE=UID is specified, the property
    -- value consists of the persistent, globally unique identifier of
    -- another calendar component.
    -- @
    RelativeUID !UID
  | -- | The URI of something else
    --
    -- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- uri /  ; for VALUE=URI
    -- @
    RelativeURI !URI
  | -- | Any other text
    --
    -- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- text ) ; for VALUE=TEXT or default
    -- @
    RelativeText !Text
  deriving (Show, Eq, Ord, Generic)

instance Validity Relative where
  validate = validateRelative

{-# ANN validateRelative ("DisableMutations" :: String) #-}
validateRelative :: Relative -> Validation
validateRelative x =
  mconcat
    [ genericValidate x,
      case x of
        RelativeUID _ -> valid
        RelativeURI _ -> valid
        RelativeText t -> validateTextValue t
    ]

instance NFData Relative

-- | Uniform Resource Locator
--
-- === [section 3.8.4.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.6)
--
-- @
-- Property Name:  URL
--
-- Purpose:  This property defines a Uniform Resource Locator (URL)
--    associated with the iCalendar object.
--
-- Value Type:  URI
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in the "VEVENT",
--    "VTODO", "VJOURNAL", or "VFREEBUSY" calendar components.
--
-- Description:  This property may be used in a calendar component to
--    convey a location where a more dynamic rendition of the calendar
--    information associated with the calendar component can be found.
--    This memo does not attempt to standardize the form of the URI, nor
--    the format of the resource pointed to by the property value.  If
--    the URL property and Content-Location MIME header are both
--    specified, they MUST point to the same resource.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     url        = "URL" urlparam ":" uri CRLF
--
--     urlparam   = *(";" other-param)
--
-- Example:  The following is an example of this property:
--
--     URL:http://example.com/pub/calendars/jsmith/mytime.ics
-- @
--
-- === [section 5.5 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.5)
--
-- @
-- This specification modifies the definition of the "URL" property to
-- allow it to be defined in an iCalendar object.  The following
-- additions are made to the definition of this property, originally
-- specified in Section 3.8.4.6 of [RFC5545].
--
-- Purpose:  This property may be used to convey a location where a more
--    dynamic rendition of the calendar information can be found.
--
-- Conformance:  This property can be specified once in an iCalendar
--    object.
-- @
newtype URL = URL {unURL :: URI}
  deriving (Show, Eq, Ord, Generic)

instance Validity URL

instance NFData URL

instance IsProperty URL where
  propertyName Proxy = "URL"

  -- [section 3.8.4.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.6)
  --
  -- @
  -- url        = "URL" urlparam ":" uri CRLF
  --
  -- urlparam   = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP URL

  -- [section 3.8.4.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.6)
  --
  -- @
  -- url        = "URL" urlparam ":" uri CRLF
  --
  -- urlparam   = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unURL

-- | Unique Identifier
--
-- === [section 3.8.4.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.7)
--
-- @
-- Property Name:  UID
--
-- Purpose:  This property defines the persistent, globally unique
--    identifier for the calendar component.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  The property MUST be specified in the "VEVENT",
--    "VTODO", "VJOURNAL", or "VFREEBUSY" calendar components.
--
-- Description:  The "UID" itself MUST be a globally unique identifier.
--    The generator of the identifier MUST guarantee that the identifier
--    is unique.  There are several algorithms that can be used to
--    accomplish this.  A good method to assure uniqueness is to put the
--    domain name or a domain literal IP address of the host on which
--    the identifier was created on the right-hand side of an "@", and
--    on the left-hand side, put a combination of the current calendar
--    date and time of day (i.e., formatted in as a DATE-TIME value)
--    along with some other currently unique (perhaps sequential)
--    identifier available on the system (for example, a process id
--    number).  Using a DATE-TIME value on the left-hand side and a
--    domain name or domain literal on the right-hand side makes it
--    possible to guarantee uniqueness since no two hosts should be
--    using the same domain name or IP address at the same time.  Though
--    other algorithms will work, it is RECOMMENDED that the right-hand
--    side contain some domain identifier (either of the host itself or
--    otherwise) such that the generator of the message identifier can
--    guarantee the uniqueness of the left-hand side within the scope of
--    that domain.
--
--    This is the method for correlating scheduling messages with the
--    referenced "VEVENT", "VTODO", or "VJOURNAL" calendar component.
--    The full range of calendar components specified by a recurrence
--    set is referenced by referring to just the "UID" property value
--    corresponding to the calendar component.  The "RECURRENCE-ID"
--    property allows the reference to an individual instance within the
--    recurrence set.
--
--    This property is an important method for group-scheduling
--    applications to match requests with later replies, modifications,
--    or deletion requests.  Calendaring and scheduling applications
--    MUST generate this property in "VEVENT", "VTODO", and "VJOURNAL"
--    calendar components to assure interoperability with other group-
--    scheduling applications.  This identifier is created by the
--    calendar system that generates an iCalendar object.
--
--    Implementations MUST be able to receive and persist values of at
--    least 255 octets for this property, but they MUST NOT truncate
--    values in the middle of a UTF-8 multi-octet sequence.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     uid        = "UID" uidparam ":" text CRLF
--
--     uidparam   = *(";" other-param)
--
-- Example:  The following is an example of this property:
--
--     UID:19960401T080045Z-4000F192713-0052@example.com
-- @
--
-- === [section 5.3 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.3)
--
-- @
-- This specification modifies the definition of the "UID" property to
-- allow it to be defined in an iCalendar object.  The following
-- additions are made to the definition of this property, originally
-- specified in Section 3.8.4.7 of [RFC5545].
--
-- Purpose:  This property specifies the persistent, globally unique
--    identifier for the iCalendar object.  This can be used, for
--    example, to identify duplicate calendar streams that a client may
--    have been given access to.  It can be used in conjunction with the
--    "LAST-MODIFIED" property also specified on the "VCALENDAR" object
--    to identify the most recent version of a calendar.
--
-- Conformance:  This property can be specified once in an iCalendar
--    object.
--
-- The description of the "UID" property in [RFC5545] contains some
-- recommendations on how the value can be constructed.  In particular,
-- it suggests use of host names, IP addresses, and domain names to
-- construct the value.  However, this is no longer considered good
-- practice, particularly from a security and privacy standpoint, since
-- use of such values can leak key information about a calendar user or
-- their client and network environment.  This specification updates
-- [RFC5545] by stating that "UID" values MUST NOT include any data that
-- might identify a user, host, domain, or any other security- or
-- privacy-sensitive information.  It is RECOMMENDED that calendar user
-- agents now generate "UID" values that are hex-encoded random
-- Universally Unique Identifier (UUID) values as defined in
-- Sections 4.4 and 4.5 of [RFC4122].
--
-- The following is an example of such a property value:
--
-- UID:5FC53010-1267-4F8E-BC28-1D7AE55A7C99
--
-- Additionally, if calendar user agents choose to use other forms of
-- opaque identifiers for the "UID" value, they MUST have a length less
-- than 255 octets and MUST conform to the "iana-token" ABNF syntax
-- defined in Section 3.1 of [RFC5545].
-- @
newtype UID = UID {unUID :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity UID where
  validate = validateUID

{-# ANN validateUID ("DisableMutations" :: String) #-}
validateUID :: UID -> Validation
validateUID x =
  mconcat
    [ genericValidate x,
      validateTextValue (unUID x)
    ]

instance NFData UID

-- [section 7 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-7)
--
-- @
-- UID:  VALUE=UID indicates that the associated value is the UID for a
--    component.
-- @
instance IsPropertyType UID where
  propertyTypeValueType Proxy = ValueDataTypeUID

  -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
  --
  -- @
  -- text       = *(TSAFE-CHAR / ":" / DQUOTE / ESCAPED-CHAR)
  --    ; Folded according to description above
  -- @
  propertyTypeP = fmap UID . propertyTypeP

  -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
  --
  -- @
  -- text       = *(TSAFE-CHAR / ":" / DQUOTE / ESCAPED-CHAR)
  --    ; Folded according to description above
  -- @
  propertyTypeB = propertyTypeB . unUID

instance IsProperty UID where
  propertyName Proxy = "UID"

  -- [section 3.8.4.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.7)
  --
  -- @
  -- uid        = "UID" uidparam ":" text CRLF
  --
  -- uidparam   = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP UID

  -- [section 3.8.4.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.7)
  --
  -- @
  -- uid        = "UID" uidparam ":" text CRLF
  --
  -- uidparam   = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unUID

-- | Exception Date-Times
--
-- === [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
--
-- @
-- Property Name:  EXDATE
--
-- Purpose:  This property defines the list of DATE-TIME exceptions for
--    recurring events, to-dos, journal entries, or time zone
--    definitions.
--
-- Value Type:  The default value type for this property is DATE-TIME.
--    The value type can be set to DATE.
--
-- Property Parameters:  IANA, non-standard, value data type, and time
--    zone identifier property parameters can be specified on this
--    property.
--
-- Conformance:  This property can be specified in recurring "VEVENT",
--    "VTODO", and "VJOURNAL" calendar components as well as in the
--    "STANDARD" and "DAYLIGHT" sub-components of the "VTIMEZONE"
--    calendar component.
--
-- Description:  The exception dates, if specified, are used in
--    computing the recurrence set.  The recurrence set is the complete
--    set of recurrence instances for a calendar component.  The
--    recurrence set is generated by considering the initial "DTSTART"
--    property along with the "RRULE", "RDATE", and "EXDATE" properties
--    contained within the recurring component.  The "DTSTART" property
--    defines the first instance in the recurrence set.  The "DTSTART"
--    property value SHOULD match the pattern of the recurrence rule, if
--    specified.  The recurrence set generated with a "DTSTART" property
--    value that doesn't match the pattern of the rule is undefined.
--    The final recurrence set is generated by gathering all of the
--    start DATE-TIME values generated by any of the specified "RRULE"
--    and "RDATE" properties, and then excluding any start DATE-TIME
--    values specified by "EXDATE" properties.  This implies that start
--    DATE-TIME values specified by "EXDATE" properties take precedence
--    over those specified by inclusion properties (i.e., "RDATE" and
--    "RRULE").  When duplicate instances are generated by the "RRULE"
--    and "RDATE" properties, only one recurrence is considered.
--    Duplicate instances are ignored.
--
--    The "EXDATE" property can be used to exclude the value specified
--    in "DTSTART".  However, in such cases, the original "DTSTART" date
--    MUST still be maintained by the calendaring and scheduling system
--    because the original "DTSTART" value has inherent usage
--    dependencies by other properties such as the "RECURRENCE-ID".
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
--
--     exdtparam  = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
--                ;
--                (";" tzidparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--     exdtval    = date-time / date
--     ;Value MUST match value type
--
-- Example:  The following is an example of this property:
--
--     EXDATE:19960402T010000Z,19960403T010000Z,19960404T010000Z
-- @
--
-- The above does not include [Erratum 5215](https://www.rfc-editor.org/errata/eid5215),
-- which suggests that this property may not be included in time zone
-- definitions because the section on time zone definitions does not iclude the
-- exdate property:
--
-- @
-- Section 3.8.5.1 says:
--
--    Purpose:  This property defines the list of DATE-TIME exceptions for
--    recurring events, to-dos, journal entries, or time zone
--    definitions.
--
-- ...
--
--    Conformance:  This property can be specified in recurring "VEVENT",
--    "VTODO", and "VJOURNAL" calendar components as well as in the
--    "STANDARD" and "DAYLIGHT" sub-components of the "VTIMEZONE"
--    calendar component.
--
-- It should say:
--
--    Purpose:  This property defines the list of DATE-TIME exceptions for
--    recurring events, to-dos or journal entries.
--
-- ...
--
--    Conformance:  This property can be specified in recurring "VEVENT",
--    "VTODO", and "VJOURNAL" calendar components.
--
-- Notes:
--
-- Section 3.8.5.1 describes Exception Date-Times (EXDATE).
--
-- tzprop (section 3.6.5) does not allow EXDATE.
--
-- (Of course, the problem could be that 3.6.5 should include EXDATE.)
-- @
--
-- That erratum was rejected, so time zone definitions can have this property.
--
-- The above also does not include [Erratum 6316](https://www.rfc-editor.org/errata/eid6316)
-- because, while I agree with the sentiment, it adds an additional restriction
-- that is not adhered to in existing implementations.
-- As such we have to deal with the less restrictive version.
-- All implementations that we test with accept an EXDATE of another value type
-- than DTSTART.
--
-- @
-- Section 3.8.5.1 says:
--
--     Value Type:  The default value type for this property is DATE-TIME.
--        The value type can be set to DATE.
--
-- It should say:
--
--     Value Type:  The default value type for this property is DATE-TIME.
--        The value type can be set to DATE.  This property MUST have the same
--        value type as the "DTSTART" property contained within the
--        recurring component.  Furthermore, this property MUST be specified
--        as a date with local time if and only if the "DTSTART" property
--        contained within the recurring component is specified as a date
--        with local time.
--
-- Notes:
--
-- EXDATE excludes a specific instance of a recurring event and therefore
-- should have the same value type as DTSTART. This is analogous to
-- RECURRENCE-ID which overrides a specific instance and has the same value
-- type as DTSTART.
--
-- I will note however that there is iCalendar data in the wild with
-- DTSTART;VALUE=DATE-TIME and EXDATE;VALUE=DATE. If this errata is rejected as
-- incorrect, then a new errata should be opened with additional text
-- describing how EXDATE;VALUE=DATE is supposed to be handled when
-- DTSTART;VALUE=DATE-TIME. For instance, does EXDATE;VALUE=DATE exclude ALL
-- instances of a FREQ=HOURLY recurrence on the given day?
-- @
--
-- TODO check this SHOULD and warn about it:
-- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
--
-- @
--    defines the first instance in the recurrence set.  The "DTSTART"
--    property value SHOULD match the pattern of the recurrence rule, if
-- @
data ExceptionDateTimes
  = -- | Dates with a time
    --
    -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
    --
    -- @
    -- The default value type for this property is DATE-TIME.
    -- @
    ExceptionDateTimes !DateTimes
  | -- | Dates
    --
    -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
    --
    -- @
    -- exdtval    = date-time / date
    -- ;Value MUST match value type
    -- @
    ExceptionDateTimesDates !(NESet Date)
  deriving (Show, Eq, Ord, Generic)

instance Validity ExceptionDateTimes

instance NFData ExceptionDateTimes

instance IsProperty ExceptionDateTimes where
  propertyName Proxy = "EXDATE"

  -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
  --
  -- @
  -- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
  --
  -- exdtparam  = *(
  -- [...]
  -- exdtval    = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyP clv = do
    mValue <- propertyParamP clv
    -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
    --
    -- @
    -- Value Type:  The default value type for this property is DATE-TIME.
    -- @
    case mValue of
      Just ValueDataTypeDateTime -> wrapDateTimesOrDatesP ExceptionDateTimes ExceptionDateTimesDates clv
      Just ValueDataTypeDate -> wrapPropertyTypeP ExceptionDateTimesDates clv
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "EXDATE" mValue (Just ValueDataTypeDateTime) [ValueDataTypeDate]
      Nothing -> wrapDateTimesOrDatesP ExceptionDateTimes ExceptionDateTimesDates clv

  -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
  --
  -- @
  -- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
  --
  -- exdtparam  = *(
  -- [...]
  -- exdtval    = date-time / date
  -- ;Value MUST match value type
  -- @
  propertyB = \case
    ExceptionDateTimes dts -> propertyTypeB dts
    -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
    --
    -- @
    -- Value Type:  The default value type for this property is DATE-TIME.
    -- @
    ExceptionDateTimesDates ds -> typedPropertyTypeB ds

-- | The time zone that an EXDATE is in, if any
exceptionDateTimesTimeZoneIdentifierParams :: ExceptionDateTimes -> Set TimeZoneIdentifierParam
exceptionDateTimesTimeZoneIdentifierParams = \case
  ExceptionDateTimes dts -> dateTimesTimeZoneIdentifierParams dts
  ExceptionDateTimesDates _ -> S.empty

-- | Recurrence Date-Times
--
-- === [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
--
-- @
-- Property Name:  RDATE
--
-- Purpose:  This property defines the list of DATE-TIME values for
--    recurring events, to-dos, journal entries, or time zone
--    definitions.
--
-- Value Type:  The default value type for this property is DATE-TIME.
--    The value type can be set to DATE or PERIOD.
--
-- Property Parameters:  IANA, non-standard, value data type, and time
--    zone identifier property parameters can be specified on this
--    property.
--
-- Conformance:  This property can be specified in recurring "VEVENT",
--    "VTODO", and "VJOURNAL" calendar components as well as in the
--    "STANDARD" and "DAYLIGHT" sub-components of the "VTIMEZONE"
--    calendar component.
--
-- Description:  This property can appear along with the "RRULE"
--    property to define an aggregate set of repeating occurrences.
--    When they both appear in a recurring component, the recurrence
--
--    instances are defined by the union of occurrences defined by both
--    the "RDATE" and "RRULE".
--
--    The recurrence dates, if specified, are used in computing the
--    recurrence set.  The recurrence set is the complete set of
--    recurrence instances for a calendar component.  The recurrence set
--    is generated by considering the initial "DTSTART" property along
--    with the "RRULE", "RDATE", and "EXDATE" properties contained
--    within the recurring component.  The "DTSTART" property defines
--    the first instance in the recurrence set.  The "DTSTART" property
--    value SHOULD match the pattern of the recurrence rule, if
--    specified.  The recurrence set generated with a "DTSTART" property
--    value that doesn't match the pattern of the rule is undefined.
--    The final recurrence set is generated by gathering all of the
--    start DATE-TIME values generated by any of the specified "RRULE"
--    and "RDATE" properties, and then excluding any start DATE-TIME
--    values specified by "EXDATE" properties.  This implies that start
--    DATE-TIME values specified by "EXDATE" properties take precedence
--    over those specified by inclusion properties (i.e., "RDATE" and
--    "RRULE").  Where duplicate instances are generated by the "RRULE"
--    and "RDATE" properties, only one recurrence is considered.
--    Duplicate instances are ignored.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
--
--     rdtparam   = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" "VALUE" "=" ("DATE-TIME" / "DATE" / "PERIOD")) /
--                (";" tzidparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--     rdtval     = date-time / date / period
--     ;Value MUST match value type
--
--
--
--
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
-- These examples are corrected in [Erratum 2527](https://www.rfc-editor.org/errata/eid2527):
--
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
data RecurrenceDateTimes
  = -- | Dates with a time
    --
    -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- The default value type for this property is DATE-TIME.
    -- @
    RecurrenceDateTimes !DateTimes
  | -- | Dates
    --
    -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- The value type can be set to DATE or PERIOD.
    -- @
    RecurrenceDateTimesDates !(NESet Date)
  | -- | Periods, which also say how long the instance is
    --
    -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- The value type can be set to DATE or PERIOD.
    -- @
    RecurrenceDateTimesPeriods !(NESet Period)
  deriving (Show, Eq, Ord, Generic)

instance Validity RecurrenceDateTimes where
  validate = validateRecurrenceDateTimes

{-# ANN validateRecurrenceDateTimes ("DisableMutations" :: String) #-}
validateRecurrenceDateTimes :: RecurrenceDateTimes -> Validation
validateRecurrenceDateTimes recurrenceDateTimes =
  mconcat
    [ genericValidate recurrenceDateTimes,
      case recurrenceDateTimes of
        RecurrenceDateTimes _ -> valid
        RecurrenceDateTimesDates _ -> valid
        RecurrenceDateTimesPeriods periods -> validatePeriodsTimeZone (NES.toList periods)
    ]

instance NFData RecurrenceDateTimes

instance IsProperty RecurrenceDateTimes where
  propertyName Proxy = "RDATE"

  -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
  --
  -- @
  -- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
  --
  -- rdtparam   = *(
  -- [...]
  -- rdtval     = date-time / date / period
  -- ;Value MUST match value type
  -- @
  propertyP clv = do
    mValue <- propertyParamP clv
    case mValue of
      Just ValueDataTypeDateTime -> wrapDateTimesOrDatesP RecurrenceDateTimes RecurrenceDateTimesDates clv
      Just ValueDataTypePeriod ->
        conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $
          RecurrenceDateTimesPeriods . NES.fromList <$> periodsP clv
      Just ValueDataTypeDate -> wrapPropertyTypeP RecurrenceDateTimesDates clv
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "RDATE" mValue (Just ValueDataTypeDateTime) [ValueDataTypePeriod, ValueDataTypeDate]
      -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
      --
      -- @
      -- Value Type:  The default value type for this property is DATE-TIME.
      -- @
      Nothing -> wrapDateTimesOrDatesP RecurrenceDateTimes RecurrenceDateTimesDates clv

  -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
  --
  -- @
  -- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
  --
  -- rdtparam   = *(
  -- [...]
  -- rdtval     = date-time / date / period
  -- ;Value MUST match value type
  -- @
  propertyB = \case
    RecurrenceDateTimes dts -> propertyTypeB dts
    -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
    --
    -- @
    -- Value Type:  The default value type for this property is DATE-TIME.
    -- @
    RecurrenceDateTimesDates ds -> typedPropertyTypeB ds
    RecurrenceDateTimesPeriods ps -> insertParam ValueDataTypePeriod $ propertyTypeNESetB ps

-- | The time zone that an RDATE is in, if any
recurrenceDateTimesTimeZoneIdentifierParams :: RecurrenceDateTimes -> Set TimeZoneIdentifierParam
recurrenceDateTimesTimeZoneIdentifierParams = \case
  RecurrenceDateTimes dts -> dateTimesTimeZoneIdentifierParams dts
  RecurrenceDateTimesDates _ -> S.empty
  RecurrenceDateTimesPeriods periods -> foldMap periodTimeZoneIdentifierParams periods

-- | Recurrence Rule
--
-- === [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
--
-- @
-- Property Name:  RRULE
--
-- Purpose:  This property defines a rule or repeating pattern for
--    recurring events, to-dos, journal entries, or time zone
--    definitions.
--
-- Value Type:  RECUR
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified in recurring "VEVENT",
--    "VTODO", and "VJOURNAL" calendar components as well as in the
--    "STANDARD" and "DAYLIGHT" sub-components of the "VTIMEZONE"
--    calendar component, but it SHOULD NOT be specified more than once.
--    The recurrence set generated with multiple "RRULE" properties is
--    undefined.
--
-- Description:  The recurrence rule, if specified, is used in computing
--    the recurrence set.  The recurrence set is the complete set of
--    recurrence instances for a calendar component.  The recurrence set
--    is generated by considering the initial "DTSTART" property along
--    with the "RRULE", "RDATE", and "EXDATE" properties contained
--    within the recurring component.  The "DTSTART" property defines
--    the first instance in the recurrence set.  The "DTSTART" property
--    value SHOULD be synchronized with the recurrence rule, if
--    specified.  The recurrence set generated with a "DTSTART" property
--    value not synchronized with the recurrence rule is undefined.  The
--    final recurrence set is generated by gathering all of the start
--    DATE-TIME values generated by any of the specified "RRULE" and
--    "RDATE" properties, and then excluding any start DATE-TIME values
--    specified by "EXDATE" properties.  This implies that start DATE-
--    TIME values specified by "EXDATE" properties take precedence over
--    those specified by inclusion properties (i.e., "RDATE" and
--    "RRULE").  Where duplicate instances are generated by the "RRULE"
--    and "RDATE" properties, only one recurrence is considered.
--    Duplicate instances are ignored.
--
--    The "DTSTART" property specified within the iCalendar object
--    defines the first instance of the recurrence.  In most cases, a
--    "DTSTART" property of DATE-TIME value type used with a recurrence
--    rule, should be specified as a date with local time and time zone
--    reference to make sure all the recurrence instances start at the
--    same local time regardless of time zone changes.
--
--    If the duration of the recurring component is specified with the
--    "DTEND" or "DUE" property, then the same exact duration will apply
--    to all the members of the generated recurrence set.  Else, if the
--    duration of the recurring component is specified with the
--    "DURATION" property, then the same nominal duration will apply to
--    all the members of the generated recurrence set and the exact
--    duration of each recurrence instance will depend on its specific
--    start time.  For example, recurrence instances of a nominal
--    duration of one day will have an exact duration of more or less
--    than 24 hours on a day where a time zone shift occurs.  The
--    duration of a specific recurrence may be modified in an exception
--    component or simply by using an "RDATE" property of PERIOD value
--    type.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     rrule      = "RRULE" rrulparam ":" recur CRLF
--
--     rrulparam  = *(";" other-param)
--
-- Example:  All examples assume the Eastern United States time zone.
-- @
instance IsProperty RecurrenceRule where
  propertyName Proxy = "RRULE"

  -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
  --
  -- @
  -- rrule      = "RRULE" rrulparam ":" recur CRLF
  --
  -- rrulparam  = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP id

  -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
  --
  -- @
  -- rrule      = "RRULE" rrulparam ":" recur CRLF
  --
  -- rrulparam  = *(";" other-param)
  -- @
  propertyB = recurrenceRuleB

-- [section 3.8.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6)
--
-- @
-- The following properties specify alarm information in calendar
-- components.
-- @

-- | Action
--
-- === [section 3.8.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.1)
--
-- @
-- Property Name:  ACTION
--
-- Purpose:  This property defines the action to be invoked when an
--    alarm is triggered.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property MUST be specified once in a "VALARM"
--    calendar component.
--
-- Description:  Each "VALARM" calendar component has a particular type
--    of action with which it is associated.  This property specifies
--    the type of action.  Applications MUST ignore alarms with x-name
--    and iana-token values they don't recognize.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     action      = "ACTION" actionparam ":" actionvalue CRLF
--
--     actionparam = *(";" other-param)
--
--
--     actionvalue = "AUDIO" / "DISPLAY" / "EMAIL"
--                 / iana-token / x-name
--
-- Example:  The following are examples of this property in a "VALARM"
--    calendar component:
--
--     ACTION:AUDIO
--
--     ACTION:DISPLAY
-- @
--
-- [Appendix A.3](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.3)
--
-- @
-- 3.  The "PROCEDURE" value can no longer be used with the "ACTION"
--     property.
-- @
--
-- PROCEDURE parses as 'ActionOther', like any action this library does
-- not know.
data Action
  = -- | Play a sound
    --
    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
    -- An "ACTION" property value of
    -- AUDIO specifies an alarm that causes a sound to be played to alert
    -- the user;
    -- @
    ActionAudio
  | -- | Show a text
    --
    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
    -- DISPLAY specifies an alarm that causes a text message to
    -- be displayed to the user;
    -- @
    ActionDisplay
  | -- | Send an email
    --
    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
    -- EMAIL specifies an alarm that causes
    -- an electronic email message to be delivered to one or more email
    -- addresses.
    -- @
    ActionEmail
  | -- | An x-name or iana-token that ical does not know
    --
    -- [section 3.8.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.1)
    --
    -- @
    -- Applications MUST ignore alarms with x-name
    -- and iana-token values they don't recognize.
    -- @
    ActionOther !Text
  deriving (Show, Eq, Ord, Generic)

instance Validity Action where
  validate = validateAction

{-# ANN validateAction ("DisableMutations" :: String) #-}
validateAction :: Action -> Validation
validateAction x =
  mconcat
    [ genericValidate x,
      case x of
        ActionOther other ->
          mconcat
            [ validateTextValue other,
              declare "The action is not one of the known values" $ parseAction other == x
            ]
        ActionAudio -> valid
        ActionDisplay -> valid
        ActionEmail -> valid
    ]

instance NFData Action

instance IsProperty Action where
  propertyName Proxy = "ACTION"

  -- [section 3.8.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.1)
  --
  -- @
  -- action      = "ACTION" actionparam ":" actionvalue CRLF
  --
  -- actionparam = *(";" other-param)
  --
  -- actionvalue = "AUDIO" / "DISPLAY" / "EMAIL"
  --             / iana-token / x-name
  -- @
  propertyP = wrapPropertyTypeP parseAction

  -- [section 3.8.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.1)
  --
  -- @
  -- action      = "ACTION" actionparam ":" actionvalue CRLF
  --
  -- actionparam = *(";" other-param)
  --
  -- actionvalue = "AUDIO" / "DISPLAY" / "EMAIL"
  --             / iana-token / x-name
  -- @
  propertyB = propertyTypeB . renderAction

-- [section 3.8.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.1)
--
-- @
-- actionvalue = "AUDIO" / "DISPLAY" / "EMAIL"
--             / iana-token / x-name
-- @
parseAction :: Text -> Action
parseAction t = case asciiToUpper t of
  "AUDIO" -> ActionAudio
  "DISPLAY" -> ActionDisplay
  "EMAIL" -> ActionEmail
  _ -> ActionOther t

-- [section 3.8.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.1)
--
-- @
-- actionvalue = "AUDIO" / "DISPLAY" / "EMAIL"
--             / iana-token / x-name
-- @
renderAction :: Action -> Text
renderAction = \case
  ActionAudio -> "AUDIO"
  ActionDisplay -> "DISPLAY"
  ActionEmail -> "EMAIL"
  ActionOther t -> t

-- | Repeat Count
--
-- === [section 3.8.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.2)
--
-- @
-- Property Name:  REPEAT
--
-- Purpose:  This property defines the number of times the alarm should
--    be repeated, after the initial trigger.
--
-- Value Type:  INTEGER
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified in a "VALARM" calendar
--    component.
--
-- Description:  This property defines the number of times an alarm
--    should be repeated after its initial trigger.  If the alarm
--    triggers more than once, then this property MUST be specified
--    along with the "DURATION" property.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     repeat  = "REPEAT" repparam ":" integer CRLF
--     ;Default is "0", zero.
--
--     repparam   = *(";" other-param)
--
-- Example:  The following is an example of this property for an alarm
--    that repeats 4 additional times with a 5-minute delay after the
--    initial triggering of the alarm:
--
--     REPEAT:4
--     DURATION:PT5M
-- @
newtype Repeat = Repeat {unRepeat :: Int32}
  deriving (Show, Eq, Ord, Generic)

instance Validity Repeat

instance NFData Repeat

instance IsProperty Repeat where
  propertyName Proxy = "REPEAT"

  -- [section 3.8.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.2)
  --
  -- @
  -- repeat  = "REPEAT" repparam ":" integer CRLF
  -- ;Default is "0", zero.
  --
  -- repparam   = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP Repeat

  -- [section 3.8.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.2)
  --
  -- @
  -- repeat  = "REPEAT" repparam ":" integer CRLF
  -- ;Default is "0", zero.
  --
  -- repparam   = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unRepeat

-- | Trigger
--
-- === [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
--
-- @
-- Property Name:  TRIGGER
--
-- Purpose:  This property specifies when an alarm will trigger.
--
-- Value Type:  The default value type is DURATION.  The value type can
--    be set to a DATE-TIME value type, in which case the value MUST
--    specify a UTC-formatted DATE-TIME value.
-- Property Parameters:  IANA, non-standard, value data type, time zone
--    identifier, or trigger relationship property parameters can be
--    specified on this property.  The trigger relationship property
--    parameter MUST only be specified when the value type is
--    "DURATION".
--
-- Conformance:  This property MUST be specified in the "VALARM"
--    calendar component.
--
-- Description:  This property defines when an alarm will trigger.  The
--    default value type is DURATION, specifying a relative time for the
--    trigger of the alarm.  The default duration is relative to the
--    start of an event or to-do with which the alarm is associated.
--    The duration can be explicitly set to trigger from either the end
--    or the start of the associated event or to-do with the "RELATED"
--    parameter.  A value of START will set the alarm to trigger off the
--    start of the associated event or to-do.  A value of END will set
--    the alarm to trigger off the end of the associated event or to-do.
--
--    Either a positive or negative duration may be specified for the
--    "TRIGGER" property.  An alarm with a positive duration is
--    triggered after the associated start or end of the event or to-do.
--    An alarm with a negative duration is triggered before the
--    associated start or end of the event or to-do.
--
--    The "RELATED" property parameter is not valid if the value type of
--    the property is set to DATE-TIME (i.e., for an absolute date and
--    time alarm trigger).  If a value type of DATE-TIME is specified,
--    then the property value MUST be specified in the UTC time format.
--    If an absolute trigger is specified on an alarm for a recurring
--    event or to-do, then the alarm will only trigger for the specified
--    absolute DATE-TIME, along with any specified repeating instances.
--
--    If the trigger is set relative to START, then the "DTSTART"
--    property MUST be present in the associated "VEVENT" or "VTODO"
--    calendar component.  If an alarm is specified for an event with
--    the trigger set relative to the END, then the "DTEND" property or
--    the "DTSTART" and "DURATION " properties MUST be present in the
--    associated "VEVENT" calendar component.  If the alarm is specified
--    for a to-do with a trigger set relative to the END, then either
--    the "DUE" property or the "DTSTART" and "DURATION " properties
--    MUST be present in the associated "VTODO" calendar component.
--
--    Alarms specified in an event or to-do that is defined in terms of
--    a DATE value type will be triggered relative to 00:00:00 of the
--    user's configured time zone on the specified date, or relative to
--    00:00:00 UTC on the specified date if no configured time zone can
--    be found for the user.  For example, if "DTSTART" is a DATE value
--    set to 19980205 then the duration trigger will be relative to
--    19980205T000000 America/New_York for a user configured with the
--    America/New_York time zone.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     trigger    = "TRIGGER" (trigrel / trigabs) CRLF
--
--     trigrel    = *(
--                ;
--                ; The following are OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" "VALUE" "=" "DURATION") /
--                (";" trigrelparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                ) ":"  dur-value
--
--     trigabs    = *(
--                ;
--                ; The following is REQUIRED,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" "VALUE" "=" "DATE-TIME") /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                ) ":" date-time
--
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
data Trigger
  = -- | A time relative to the start or the end of the component
    --
    -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
    --
    -- @
    -- The
    -- default value type is DURATION, specifying a relative time for the
    -- trigger of the alarm.
    -- @
    TriggerDuration !AlarmTriggerRelationship !Duration
  | -- | An instant
    --
    -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
    --
    -- @
    -- The value type can
    -- be set to a DATE-TIME value type, in which case the value MUST
    -- specify a UTC-formatted DATE-TIME value.
    -- @
    TriggerDateTime !WholeUTCTime
  deriving (Show, Eq, Ord, Generic)

instance Validity Trigger

instance NFData Trigger

instance IsProperty Trigger where
  propertyName Proxy = "TRIGGER"

  -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
  --
  -- @
  -- trigger    = "TRIGGER" (trigrel / trigabs) CRLF
  --
  -- trigrel    = *(
  -- [...]
  -- trigabs    = *(
  -- [...]
  -- @
  --
  -- Needs an erratum: The prose allows a time zone identifier, but the grammar
  -- does not.
  -- We follow the grammar, so we ignore a TZID and never render one.
  -- Issue: https://github.com/NorfairKing/ical/issues/235
  -- Erratum: not submitted yet
  propertyP clv = do
    mValue <- propertyParamP clv
    let parseDurationTrigger = do
          duration <- conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $ propertyTypeP clv
          relationship <- propertyParamWithDefaultP defaultAlarmTriggerRelationship clv
          pure $ TriggerDuration relationship duration

    case mValue of
      -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
      --
      -- @
      -- The "RELATED" property parameter is not valid if the value type of
      -- the property is set to DATE-TIME (i.e., for an absolute date and
      -- time alarm trigger).
      -- @
      Just ValueDataTypeDateTime -> do
        withoutRelated <- infallible $ omitAlarmTriggerRelationship clv
        conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $ TriggerDateTime <$> dateTimeUTCP withoutRelated
      Just ValueDataTypeDuration -> parseDurationTrigger
      Just _ -> unfixableError $ PropertyParseErrorValueMismatch "TRIGGER" mValue (Just ValueDataTypeDuration) [ValueDataTypeDateTime]
      -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
      --
      -- @
      -- Value Type:  The default value type is DURATION.
      -- @
      Nothing -> parseDurationTrigger

  -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
  --
  -- @
  -- trigger    = "TRIGGER" (trigrel / trigabs) CRLF
  --
  -- trigrel    = *(
  -- [...]
  -- trigabs    = *(
  -- [...]
  -- @
  propertyB = \case
    TriggerDuration relationship duration ->
      insertParamWithDefault defaultAlarmTriggerRelationship relationship $
        propertyTypeB duration
    TriggerDateTime date -> typedPropertyTypeB (DateTimeUTC date)

-- | Leave out the RELATED parameter of a trigger at an absolute time, which has
-- nothing to relate to.
omitAlarmTriggerRelationship :: ContentLineValue -> Conform Void PropertyFixableError Void ContentLineValue
omitAlarmTriggerRelationship clv = do
  let name = parameterName (Proxy :: Proxy AlarmTriggerRelationship)
  let params = contentLineValueParams clv
  forM_ (M.lookup name params) $
    mapM_ $
      emitFixableError . PropertyFixableErrorPropertyType . PropertyTypeFixableErrorParameterOmitted name
  pure clv {contentLineValueParams = M.delete name params}

-- [section 3.8.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7)
--
-- @
-- The following properties specify change management information in
-- calendar components.
-- @

-- | Created
--
-- === [section 3.8.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.1)
--
-- @
-- Property Name:  CREATED
--
-- Purpose:  This property specifies the date and time that the calendar
--    information was created by the calendar user agent in the calendar
--    store.
--
--       Note: This is analogous to the creation date and time for a
--       file in the file system.
--
-- Value Type:  DATE-TIME
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  The property can be specified once in "VEVENT",
--    "VTODO", or "VJOURNAL" calendar components.  The value MUST be
--    specified as a date with UTC time.
--
-- Description:  This property specifies the date and time that the
--    calendar information was created by the calendar user agent in the
--    calendar store.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     created    = "CREATED" creaparam ":" date-time CRLF
--
--     creaparam  = *(";" other-param)
--
-- Example:  The following is an example of this property:
--
--     CREATED:19960329T133000Z
-- @
--
-- The value is a date with UTC time, so this holds a 'WholeUTCTime' rather
-- than a 'DateTime'.
newtype Created = Created {unCreated :: WholeUTCTime}
  deriving (Show, Eq, Ord, Generic)

instance Validity Created

instance NFData Created

instance IsProperty Created where
  propertyName Proxy = "CREATED"

  -- [section 3.8.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.1)
  --
  -- @
  -- created    = "CREATED" creaparam ":" date-time CRLF
  --
  -- creaparam  = *(";" other-param)
  -- @
  propertyP = ignoringWrongValueTypeP ValueDataTypeDateTime $ fmap Created . conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id . dateTimeUTCP

  -- [section 3.8.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.1)
  --
  -- @
  -- created    = "CREATED" creaparam ":" date-time CRLF
  --
  -- creaparam  = *(";" other-param)
  -- @
  propertyB = dateTimeUTCB . unCreated

-- |
--
-- === [section 3.8.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.2)
--
-- @
-- Property Name:  DTSTAMP
--
-- Purpose:  In the case of an iCalendar object that specifies a
--    "METHOD" property, this property specifies the date and time that
--    the instance of the iCalendar object was created.  In the case of
--    an iCalendar object that doesn't specify a "METHOD" property, this
--    property specifies the date and time that the information
--    associated with the calendar component was last revised in the
--    calendar store.
--
-- Value Type:  DATE-TIME
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property MUST be included in the "VEVENT",
--    "VTODO", "VJOURNAL", or "VFREEBUSY" calendar components.
--
-- Description:  The value MUST be specified in the UTC time format.
--
--    This property is also useful to protocols such as [2447bis] that
--    have inherent latency issues with the delivery of content.  This
--    property will assist in the proper sequencing of messages
--    containing iCalendar objects.
--
--    In the case of an iCalendar object that specifies a "METHOD"
--    property, this property differs from the "CREATED" and "LAST-
--    MODIFIED" properties.  These two properties are used to specify
--    when the particular calendar data in the calendar store was
--    created and last modified.  This is different than when the
--    iCalendar object representation of the calendar service
--    information was created or last modified.
--
--    In the case of an iCalendar object that doesn't specify a "METHOD"
--    property, this property is equivalent to the "LAST-MODIFIED"
--    property.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     dtstamp    = "DTSTAMP" stmparam ":" date-time CRLF
--
--     stmparam   = *(";" other-param)
--
-- Example:
--
--     DTSTAMP:19971210T080000Z
-- @
--
-- [Erratum 3038](https://www.rfc-editor.org/errata/eid3038)
--
-- @
-- It should say:
--
-- Value Type:  DATE-TIME. The time value MUST be in the DATE WITH UTC
--       TIME form defined for the DATE-TIME value type.
--
--    Property Parameters:  IANA and non-standard property parameters can
--       be specified on this property.
--
--    Conformance:  This property MUST be included in the "VEVENT",
--       "VTODO", "VJOURNAL", or "VFREEBUSY" calendar components.
--
--    Description:  This property is also useful to protocols such as
--       [2447bis] that have inherent latency issues with the delivery of
--       content.  This property will assist in the proper sequencing of
--       messages containing iCalendar objects.
-- @
newtype DateTimeStamp = DateTimeStamp {unDateTimeStamp :: WholeUTCTime}
  deriving (Show, Eq, Ord, Generic)

instance Validity DateTimeStamp

instance NFData DateTimeStamp

instance IsProperty DateTimeStamp where
  propertyName Proxy = "DTSTAMP"

  -- [section 3.8.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.2)
  --
  -- @
  -- dtstamp    = "DTSTAMP" stmparam ":" date-time CRLF
  --
  -- stmparam   = *(";" other-param)
  -- @
  propertyP = ignoringWrongValueTypeP ValueDataTypeDateTime $ fmap DateTimeStamp . utcDateTimeP

  -- [section 3.8.7.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.2)
  --
  -- @
  -- dtstamp    = "DTSTAMP" stmparam ":" date-time CRLF
  --
  -- stmparam   = *(";" other-param)
  -- @
  propertyB = dateTimeUTCB . unDateTimeStamp

-- | Last Modified
--
-- === [section 3.8.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.3)
--
-- @
-- Property Name:  LAST-MODIFIED
--
-- Purpose:  This property specifies the date and time that the
--    information associated with the calendar component was last
--    revised in the calendar store.
--
--       Note: This is analogous to the modification date and time for a
--       file in the file system.
--
-- Value Type:  DATE-TIME
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified in the "VEVENT",
--    "VTODO", "VJOURNAL", or "VTIMEZONE" calendar components.
--
-- Description:  The property value MUST be specified in the UTC time
--    format.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     last-mod   = "LAST-MODIFIED" lstparam ":" date-time CRLF
--
--     lstparam   = *(";" other-param)
--
-- Example:  The following is an example of this property:
--
--     LAST-MODIFIED:19960817T133000Z
-- @
--
-- === [section 5.4 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.4)
--
-- @
-- This specification modifies the definition of the "LAST-MODIFIED"
-- property to allow it to be defined in an iCalendar object.  The
-- following additions are made to the definition of this property,
-- originally specified in Section 3.8.7.3 of [RFC5545].
--
-- Purpose:  This property specifies the date and time that the
--    information associated with the calendar was last revised.
--
-- Conformance:  This property can be specified once in an iCalendar
--    object.
-- @
newtype LastModified = LastModified {unLastModified :: WholeUTCTime}
  deriving (Show, Eq, Ord, Generic)

instance Validity LastModified

instance NFData LastModified

instance IsProperty LastModified where
  propertyName Proxy = "LAST-MODIFIED"

  -- [section 3.8.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.3)
  --
  -- @
  -- last-mod   = "LAST-MODIFIED" lstparam ":" date-time CRLF
  --
  -- lstparam   = *(";" other-param)
  -- @
  propertyP = ignoringWrongValueTypeP ValueDataTypeDateTime $ fmap LastModified . conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id . dateTimeUTCP

  -- [section 3.8.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.3)
  --
  -- @
  -- last-mod   = "LAST-MODIFIED" lstparam ":" date-time CRLF
  --
  -- lstparam   = *(";" other-param)
  -- @
  propertyB = dateTimeUTCB . unLastModified

-- | Sequence Number
--
-- === [section 3.8.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.4)
--
-- @
-- Property Name:  SEQUENCE
--
-- Purpose:  This property defines the revision sequence number of the
--    calendar component within a sequence of revisions.
--
-- Value Type:  INTEGER
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  The property can be specified in "VEVENT", "VTODO", or
--    "VJOURNAL" calendar component.
--
-- Description:  When a calendar component is created, its sequence
--    number is 0.  It is monotonically incremented by the "Organizer's"
--    CUA each time the "Organizer" makes a significant revision to the
--    calendar component.
--
--    The "Organizer" includes this property in an iCalendar object that
--    it sends to an "Attendee" to specify the current version of the
--    calendar component.
--
--    The "Attendee" includes this property in an iCalendar object that
--    it sends to the "Organizer" to specify the version of the calendar
--    component to which the "Attendee" is referring.
--
--    A change to the sequence number is not the mechanism that an
--    "Organizer" uses to request a response from the "Attendees".  The
--    "RSVP" parameter on the "ATTENDEE" property is used by the
--    "Organizer" to indicate that a response from the "Attendees" is
--    requested.
--
--    Recurrence instances of a recurring component MAY have different
--    sequence numbers.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     seq = "SEQUENCE" seqparam ":" integer CRLF
--     ; Default is "0"
--
--     seqparam   = *(";" other-param)
--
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
-- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
--
-- @
-- The valid range
-- for "integer" is -2147483648 to 2147483647.
-- @
newtype SequenceNumber = SequenceNumber {unSequenceNumber :: Int32}
  deriving (Show, Eq, Ord, Generic)

instance Validity SequenceNumber

instance NFData SequenceNumber

instance IsProperty SequenceNumber where
  propertyName Proxy = "SEQUENCE"

  -- [section 3.8.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.4)
  --
  -- @
  -- seq = "SEQUENCE" seqparam ":" integer CRLF
  -- ; Default is "0"
  --
  -- seqparam   = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP SequenceNumber

  -- [section 3.8.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.4)
  --
  -- @
  -- seq = "SEQUENCE" seqparam ":" integer CRLF
  -- ; Default is "0"
  --
  -- seqparam   = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unSequenceNumber

-- [section 3.8.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.4)
--
-- @
--     ; Default is "0"
-- @
defaultSequenceNumber :: SequenceNumber
defaultSequenceNumber = SequenceNumber 0

-- [section 3.8.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8)
--
-- @
-- The following properties specify information about a number of
-- miscellaneous features of calendar components.
-- @

-- | Request Status
--
-- === [section 3.8.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.3)
--
-- @
-- Property Name:  REQUEST-STATUS
--
-- Purpose:  This property defines the status code returned for a
--    scheduling request.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, and language property
--    parameters can be specified on this property.
--
-- Conformance:  The property can be specified in the "VEVENT", "VTODO",
--    "VJOURNAL", or "VFREEBUSY" calendar component.
--
-- Description:  This property is used to return status code information
--    related to the processing of an associated iCalendar object.  The
--    value type for this property is TEXT.
--
--    The value consists of a short return status component, a longer
--    return status description component, and optionally a status-
--    specific data component.  The components of the value are
--    separated by the SEMICOLON character.
--
--    The short return status is a PERIOD character separated pair or
--    3-tuple of integers.  For example, "3.1" or "3.1.1".  The
--    successive levels of integers provide for a successive level of
--    status code granularity.
--
--    The following are initial classes for the return status code.
--    Individual iCalendar object methods will define specific return
--    status codes for these classes.  In addition, other classes for
--    the return status code may be defined using the registration
--    process defined later in this memo.
--
-- +--------+----------------------------------------------------------+
-- | Short  | Longer Return Status Description                         |
-- | Return |                                                          |
-- | Status |                                                          |
-- | Code   |                                                          |
-- +--------+----------------------------------------------------------+
-- | 1.xx   | Preliminary success.  This class of status code          |
-- |        | indicates that the request has been initially processed  |
-- |        | but that completion is pending.                          |
-- |        |                                                          |
-- | 2.xx   | Successful.  This class of status code indicates that    |
-- |        | the request was completed successfully.  However, the    |
-- |        | exact status code can indicate that a fallback has been  |
-- |        | taken.                                                   |
-- |        |                                                          |
-- | 3.xx   | Client Error.  This class of status code indicates that  |
-- |        | the request was not successful.  The error is the result |
-- |        | of either a syntax or a semantic error in the client-    |
-- |        | formatted request.  Request should not be retried until  |
-- |        | the condition in the request is corrected.               |
-- |        |                                                          |
-- | 4.xx   | Scheduling Error.  This class of status code indicates   |
-- |        | that the request was not successful.  Some sort of error |
-- |        | occurred within the calendaring and scheduling service,  |
-- |        | not directly related to the request itself.              |
-- +--------+----------------------------------------------------------+
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     rstatus    = "REQUEST-STATUS" rstatparam ":"
--                  statcode ";" statdesc [";" extdata]
--
--     rstatparam = *(
--                ;
--                ; The following is OPTIONAL,
--                ; but MUST NOT occur more than once.
--                ;
--                (";" languageparam) /
--                ;
--                ; The following is OPTIONAL,
--                ; and MAY occur more than once.
--                ;
--                (";" other-param)
--                ;
--                )
--
--     statcode   = 1*DIGIT 1*2("." 1*DIGIT)
--     ;Hierarchical, numeric return status code
--
--     statdesc   = text
--     ;Textual status description
--
--     extdata    = text
--     ;Textual exception data.  For example, the offending property
--     ;name and value or complete property line.
--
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
--
-- [Erratum 7945](https://www.rfc-editor.org/errata/eid7945)
--
-- @
-- It should say:
--
-- rstatus    = "REQUEST-STATUS" rstatparam ":"
--              statcode ";" statdesc [";" extdata] CRLF
-- @
data RequestStatus = RequestStatus
  { requestStatusCode :: !RequestStatusCode,
    requestStatusDescription :: !Text,
    requestStatusExceptionData :: !(Maybe Text),
    requestStatusLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity RequestStatus where
  validate = validateRequestStatus

{-# ANN validateRequestStatus ("DisableMutations" :: String) #-}
validateRequestStatus :: RequestStatus -> Validation
validateRequestStatus x@RequestStatus {..} =
  mconcat
    [ genericValidate x,
      validateTextValue requestStatusDescription,
      maybe valid validateTextValue requestStatusExceptionData
    ]

instance NFData RequestStatus

instance IsProperty RequestStatus where
  propertyName Proxy = "REQUEST-STATUS"

  -- [section 3.8.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.3)
  --
  -- @
  -- rstatus    = "REQUEST-STATUS" rstatparam ":"
  --              statcode ";" statdesc [";" extdata]
  --
  -- rstatparam = *(
  -- [...]
  -- statcode   = 1*DIGIT 1*2("." 1*DIGIT)
  -- ;Hierarchical, numeric return status code
  --
  -- statdesc   = text
  -- ;Textual status description
  --
  -- extdata    = text
  -- ;Textual exception data.  For example, the offending property
  -- ;name and value or complete property line.
  -- @
  --
  -- [Erratum 7945](https://www.rfc-editor.org/errata/eid7945)
  --
  -- @
  -- It should say:
  --
  -- rstatus    = "REQUEST-STATUS" rstatparam ":"
  --              statcode ";" statdesc [";" extdata] CRLF
  -- @
  --
  -- Needs an erratum: The prose says that the semicolons between the parts are
  -- escaped, but in the grammar and the examples they are not.
  -- We follow the grammar, and escape only within the parts.
  -- Issue: https://github.com/NorfairKing/ical/issues/238
  -- Erratum: not submitted yet
  propertyP = ignoringWrongValueTypeP ValueDataTypeText $ \clv -> do
    let t = contentLineValueRaw clv
    case splitOnSemicolons t of
      code : description : exceptionData -> do
        requestStatusCode <- case parseRequestStatusCode code of
          Nothing -> unfixableError $ PropertyParseErrorUnReadableStatusCode t
          Just c -> pure c
        requestStatusDescription <- infallible $ conformMapAll id PropertyFixableErrorPropertyType id $ parseText description
        requestStatusExceptionData <- infallible $ joinExceptionData exceptionData
        requestStatusLanguage <- propertyParamP clv
        pure RequestStatus {..}
      _ -> unfixableError $ PropertyParseErrorUnReadableStatusCode t

  -- [section 3.8.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.3)
  --
  -- @
  -- rstatus    = "REQUEST-STATUS" rstatparam ":"
  --              statcode ";" statdesc [";" extdata]
  --
  -- rstatparam = *(
  -- [...]
  -- statcode   = 1*DIGIT 1*2("." 1*DIGIT)
  -- ;Hierarchical, numeric return status code
  --
  -- statdesc   = text
  -- ;Textual status description
  --
  -- extdata    = text
  -- ;Textual exception data.  For example, the offending property
  -- ;name and value or complete property line.
  -- @
  --
  -- [Erratum 7945](https://www.rfc-editor.org/errata/eid7945)
  --
  -- @
  -- It should say:
  --
  -- rstatus    = "REQUEST-STATUS" rstatparam ":"
  --              statcode ";" statdesc [";" extdata] CRLF
  -- @
  propertyB RequestStatus {..} =
    insertMParam requestStatusLanguage $
      mkSimpleContentLineValue $
        T.intercalate ";" $
          map escapeText (renderRequestStatusCode requestStatusCode : requestStatusDescription : maybeToList requestStatusExceptionData)

-- | Join the parts of the exception data, which has semicolons that should have
-- been escaped if there is more than one part.
joinExceptionData :: [Text] -> Conform Void PropertyFixableError Void (Maybe Text)
joinExceptionData parts = do
  when (length parts > 1) $
    emitFixableError $
      PropertyFixableErrorRequestStatusUnescapedSemicolon (T.intercalate ";" parts)
  texts <- conformMapAll id PropertyFixableErrorPropertyType id $ mapM parseText parts
  pure $ if null texts then Nothing else Just (T.intercalate ";" texts)

-- | @statcode = 1*DIGIT 1*2("." 1*DIGIT)@
data RequestStatusCode = RequestStatusCode
  { requestStatusCodeClass :: !RequestStatusLevel,
    requestStatusCodeSubclass :: !RequestStatusLevel,
    requestStatusCodeDetail :: !(Maybe RequestStatusLevel)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity RequestStatusCode

instance NFData RequestStatusCode

-- | @1*DIGIT@, kept as written so that a code renders as it was parsed, leading
-- zeros included.
newtype RequestStatusLevel = RequestStatusLevel {unRequestStatusLevel :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity RequestStatusLevel where
  validate = validateRequestStatusLevel

{-# ANN validateRequestStatusLevel ("DisableMutations" :: String) #-}
validateRequestStatusLevel :: RequestStatusLevel -> Validation
validateRequestStatusLevel level@(RequestStatusLevel digits) =
  mconcat
    [ genericValidate level,
      declare "The level has a digit" $ not $ T.null digits,
      decorateText digits $ \c -> declare "The character is a digit" $ Char.isDigit c
    ]

instance NFData RequestStatusLevel

-- [section 3.8.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.3)
--
-- @
-- statcode   = 1*DIGIT 1*2("." 1*DIGIT)
-- ;Hierarchical, numeric return status code
-- @
parseRequestStatusCode :: Text -> Maybe RequestStatusCode
parseRequestStatusCode code = do
  let parseLevel :: Text -> Maybe RequestStatusLevel
      parseLevel digits =
        let level = RequestStatusLevel digits
         in if isValid level then Just level else Nothing
  levels <- mapM parseLevel (T.splitOn "." code)
  case levels of
    [levelClass, levelSubclass] ->
      Just
        RequestStatusCode
          { requestStatusCodeClass = levelClass,
            requestStatusCodeSubclass = levelSubclass,
            requestStatusCodeDetail = Nothing
          }
    [levelClass, levelSubclass, levelDetail] ->
      Just
        RequestStatusCode
          { requestStatusCodeClass = levelClass,
            requestStatusCodeSubclass = levelSubclass,
            requestStatusCodeDetail = Just levelDetail
          }
    _ -> Nothing

-- [section 3.8.8.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.3)
--
-- @
-- statcode   = 1*DIGIT 1*2("." 1*DIGIT)
-- ;Hierarchical, numeric return status code
-- @
renderRequestStatusCode :: RequestStatusCode -> Text
renderRequestStatusCode RequestStatusCode {..} =
  T.intercalate "." (map unRequestStatusLevel (requestStatusCodeClass : requestStatusCodeSubclass : maybeToList requestStatusCodeDetail))

makeRequestStatus :: RequestStatusCode -> Text -> RequestStatus
makeRequestStatus requestStatusCode requestStatusDescription =
  RequestStatus
    { requestStatusCode = requestStatusCode,
      requestStatusDescription = requestStatusDescription,
      requestStatusLanguage = Nothing,
      requestStatusExceptionData = Nothing
    }

-- Split on semicolons, but not escaped semicolons.
splitOnSemicolons :: Text -> [Text]
splitOnSemicolons = map T.pack . go [] . T.unpack
  where
    go :: String -> String -> [String]
    go acc = \case
      [] -> [reverse acc]
      '\\' : '\\' : rest -> go ('\\' : '\\' : acc) rest
      '\\' : ';' : rest -> go (';' : '\\' : acc) rest
      ';' : rest -> reverse acc : go [] rest
      c : rest -> go (c : acc) rest

-- | Image
--
-- === [section 5.10 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
--
-- @
-- Property Name:  IMAGE
--
-- Purpose:  This property specifies an image associated with the
--    calendar or a calendar component.
--
-- Value Type:  URI or BINARY -- no default.  The value MUST be data
--    with a media type of "image" or refer to such data.
--
-- Property Parameters:  IANA, non-standard, display, inline encoding,
--    and value data type property parameters can be specified on this
--    property.  The format type parameter can be specified on this
--    property and is RECOMMENDED for inline binary-encoded content
--    information.
--
-- Conformance:  This property can be specified multiple times in an
--    iCalendar object or in "VEVENT", "VTODO", or "VJOURNAL" calendar
--    components.
--
-- Description:  This property specifies an image for an iCalendar
--    object or a calendar component via a URI or directly with inline
--    data that can be used by calendar user agents when presenting the
--    calendar data to a user.  Multiple properties MAY be used to
--    specify alternative sets of images with, for example, varying
--    media subtypes, resolutions, or sizes.  When multiple properties
--    are present, calendar user agents SHOULD display only one of them,
--    picking one that provides the most appropriate image quality, or
--    display none.  The "DISPLAY" parameter is used to indicate the
--    intended display mode for the image.  The "ALTREP" parameter,
--
--    defined in [RFC5545], can be used to provide a "clickable" image
--    where the URI in the parameter value can be "launched" by a click
--    on the image in the calendar user agent.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
-- image      = "IMAGE" imageparam
--              (
--                (
--                  ";" "VALUE" "=" "URI"
--                  ":" uri
--                ) /
--                (
--                  ";" "ENCODING" "=" "BASE64"
--                  ";" "VALUE" "=" "BINARY"
--                  ":" binary
--                )
--              )
--              CRLF
--
-- imageparam = *(
--               ;
--               ; The following is OPTIONAL for a URI value,
--               ; RECOMMENDED for a BINARY value,
--               ; and MUST NOT occur more than once.
--               ;
--               (";" fmttypeparam) /
--               ;
--               ; The following are OPTIONAL,
--               ; and MUST NOT occur more than once.
--               ;
--               (";" altrepparam) / (";" displayparam) /
--               ;
--               ; The following is OPTIONAL,
--               ; and MAY occur more than once.
--               ;
--               (";" other-param)
--               ;
--               )
--
-- Example:  The following is an example of this property:
--
-- IMAGE;VALUE=URI;DISPLAY=BADGE;FMTTYPE=image/png:h
--  ttp://example.com/images/party.png
-- @
data Image = Image
  { imageContents :: !(Either URI Binary),
    imageFormatType :: !(Maybe FormatType),
    -- | Alternate representation
    -- [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
    --
    -- @
    -- The "ALTREP" parameter,
    -- defined in [RFC5545], can be used to provide a "clickable" image
    -- where the URI in the parameter value can be "launched" by a click
    -- on the image in the calendar user agent.
    -- @
    imageAlternateTextRepresentation :: !(Maybe AlternateTextRepresentation),
    imageDisplay :: !(NonEmpty Display)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Image where
  validate = validateImage

{-# ANN validateImage ("DisableMutations" :: String) #-}
validateImage :: Image -> Validation
validateImage image =
  mconcat
    [ genericValidate image,
      -- [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
      --
      -- @
      -- The value MUST be data
      -- with a media type of "image" or refer to such data.
      -- @
      declare "The format type is an image" $
        maybe True isImageFormatType (imageFormatType image)
    ]

instance NFData Image

instance IsProperty Image where
  propertyName Proxy = "IMAGE"

  -- [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
  --
  -- @
  -- image      = "IMAGE" imageparam
  --              (
  --                (
  --                  ";" "VALUE" "=" "URI"
  --                  ":" uri
  --                ) /
  --                (
  --                  ";" "ENCODING" "=" "BASE64"
  --                  ";" "VALUE" "=" "BINARY"
  --                  ":" binary
  --                )
  --              )
  --              CRLF
  --
  -- imageparam = *(
  -- [...]
  -- @
  --
  -- Needs an erratum: The grammar has VALUE after all other parameters, but the
  -- examples have it first.
  -- We follow the examples, and accept the parameters in any order.
  -- Issue: https://github.com/NorfairKing/ical/issues/245
  -- Erratum: not submitted yet
  propertyP clv = do
    mValue <- propertyParamP clv
    imageFormatType <- propertyParamP clv
    forM_ imageFormatType $ \formatType ->
      unless (isImageFormatType formatType) $
        unfixableError $
          PropertyParseErrorImageFormatTypeNotImage formatType
    imageAlternateTextRepresentation <- propertyParamP clv
    imageDisplay <- fromMaybe defaultDisplay . NE.nonEmpty <$> propertyParamListP clv

    -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
    --
    -- @
    -- iCalendar defines properties that can have different value types
    -- indicated by a "VALUE" parameter.  The definition of a property
    -- specifies a "default" value type that is assumed to be used when no
    -- "VALUE" parameter is present.  However, this poses a problem to the
    -- iCalendar parser/generator software that does not know about the
    -- default values for new properties.  For example, if a new property
    -- "FOO" were defined with a default value type of URI and a URI value
    -- with a comma was used, an iCalendar generator not aware of this fact
    -- would likely treat the property value as "TEXT" and apply backslash
    -- escaping to the comma in the value, effectively making it an invalid
    -- URI value.
    --
    -- To avoid this problem, this specification recommends that all
    -- properties not defined in [RFC5545] always include a "VALUE"
    -- parameter if the type is other than "TEXT".  That is, in the example
    -- above, the "FOO" property would have a "VALUE=URI" parameter.  This
    -- allows iCalendar parser/generator software to track the correct types
    -- of unknown properties.
    --
    -- New properties defined in this specification use the term "no
    -- default" in the "Value Type" definition to indicate that the "VALUE"
    -- parameter has to be included.
    -- @
    --
    -- IMAGE has no default value type, so its "VALUE" parameter is
    -- required, and rendering always includes it.
    case mValue of
      Just ValueDataTypeURI -> wrapPropertyTypeP (\u -> let imageContents = Left u in Image {..}) clv
      Just ValueDataTypeBinary -> wrapPropertyTypeP (\b -> let imageContents = Right b in Image {..}) clv
      _ -> unfixableError $ PropertyParseErrorValueMismatch "IMAGE" mValue Nothing [ValueDataTypeURI, ValueDataTypeBinary]

  -- [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
  --
  -- @
  -- image      = "IMAGE" imageparam
  --              (
  --                (
  --                  ";" "VALUE" "=" "URI"
  --                  ":" uri
  --                ) /
  --                (
  --                  ";" "ENCODING" "=" "BASE64"
  --                  ";" "VALUE" "=" "BINARY"
  --                  ":" binary
  --                )
  --              )
  --              CRLF
  --
  -- imageparam = *(
  -- [...]
  -- @
  propertyB Image {..} =
    insertMParam imageFormatType $
      insertMParam imageAlternateTextRepresentation $
        (if imageDisplay == defaultDisplay then id else insertParamNE imageDisplay) $
          case imageContents of
            Left uri -> typedPropertyTypeB uri
            Right binary -> typedPropertyTypeB binary

isImageFormatType :: FormatType -> Bool
isImageFormatType formatType = formatTypeName formatType == RegName "image"

makeURIImage :: URI -> Image
makeURIImage uri =
  Image
    { imageContents = Left uri,
      imageFormatType = Nothing,
      imageAlternateTextRepresentation = Nothing,
      imageDisplay = defaultDisplay
    }

makeBinaryImage :: Binary -> Image
makeBinaryImage binary =
  Image
    { imageContents = Right binary,
      imageFormatType = Nothing,
      imageAlternateTextRepresentation = Nothing,
      imageDisplay = defaultDisplay
    }

-- | Name
--
-- === [section 5.1 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
--
-- @
-- Property Name:  NAME
--
-- Purpose:  This property specifies the name of the calendar.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA, non-standard, alternate text
--    representation, and language property parameters can be specified
--    on this property.
--
-- Conformance:  This property can be specified multiple times in an
--    iCalendar object.  However, each property MUST represent the name
--    of the calendar in a different language.
--
-- Description:  This property is used to specify a name of the
--    iCalendar object that can be used by calendar user agents when
--    presenting the calendar data to a user.  Whilst a calendar only
--    has a single name, multiple language variants can be specified by
--    including this property multiple times with different "LANGUAGE"
--    parameter values on each.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
-- name       = "NAME" nameparam ":" text CRLF
--
-- nameparam  = *(
--               ;
--               ; The following are OPTIONAL,
--               ; but MUST NOT occur more than once.
--               ;
--               (";" altrepparam) / (";" languageparam) /
--               ;
--               ; The following is OPTIONAL,
--               ; and MAY occur more than once.
--               ;
--               (";" other-param)
--               ;
--               )
--
-- Example:  The following is an example of this property:
--
-- NAME:Company Vacation Days
-- @
data Name = Name
  { nameContents :: !Text,
    nameAlternateTextRepresentation :: !(Maybe AlternateTextRepresentation),
    nameLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Name where
  validate = validateName

{-# ANN validateName ("DisableMutations" :: String) #-}
validateName :: Name -> Validation
validateName x =
  mconcat
    [ genericValidate x,
      validateTextValue (nameContents x)
    ]

instance NFData Name

instance IsProperty Name where
  propertyName Proxy = "NAME"

  -- [RFC 7986 section 5.1](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
  --
  -- @
  -- name       = "NAME" nameparam ":" text CRLF
  --
  -- nameparam  = *(
  -- [...]
  -- @
  propertyP clv = do
    nameAlternateTextRepresentation <- propertyParamP clv
    nameLanguage <- propertyParamP clv
    wrapPropertyTypeP (\nameContents -> Name {..}) clv

  -- [RFC 7986 section 5.1](https://datatracker.ietf.org/doc/html/rfc7986#section-5.1)
  --
  -- @
  -- name       = "NAME" nameparam ":" text CRLF
  --
  -- nameparam  = *(
  -- [...]
  -- @
  propertyB Name {..} =
    insertMParam nameAlternateTextRepresentation $
      insertMParam nameLanguage $
        propertyTypeB nameContents

makeName :: Text -> Name
makeName nameContents =
  Name
    { nameContents = nameContents,
      nameAlternateTextRepresentation = Nothing,
      nameLanguage = Nothing
    }

-- | Refresh Interval
--
-- === [section 5.7 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.7)
--
-- @
-- Property Name:  REFRESH-INTERVAL
--
-- Purpose:  This property specifies a suggested minimum interval for
--    polling for changes of the calendar data from the original source
--    of that data.
--
-- Value Type:  DURATION -- no default
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in an iCalendar
--    object.
--
-- Description:  This property specifies a positive duration that gives
--    a suggested minimum polling interval for checking for updates to
--    the calendar data.  The value of this property SHOULD be used by
--    calendar user agents to limit the polling interval for calendar
--    data updates to the minimum interval specified.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
-- refresh      = "REFRESH-INTERVAL" refreshparam
--                  ":" dur-value CRLF
--                  ;consisting of a positive duration of time.
--
-- refreshparam = *(
--                 ;
--                 ; The following is REQUIRED,
--                 ; but MUST NOT occur more than once.
--                 ;
--                 (";" "VALUE" "=" "DURATION") /
--                 ;
--                 ; The following is OPTIONAL,
--                 ; and MAY occur more than once.
--                 ;
--                 (";" other-param)
--                 ;
--                 )
--
-- Example:  The following is an example of this property:
--
-- REFRESH-INTERVAL;VALUE=DURATION:P1W
-- @
newtype RefreshInterval = RefreshInterval {unRefreshInterval :: Duration}
  deriving (Show, Eq, Ord, Generic)

instance Validity RefreshInterval where
  validate = validateRefreshInterval

{-# ANN validateRefreshInterval ("DisableMutations" :: String) #-}
validateRefreshInterval :: RefreshInterval -> Validation
validateRefreshInterval ri@(RefreshInterval d) =
  mconcat
    [ genericValidate ri,
      declare "the duration is positive" $ durationSeconds d > 0
    ]

instance NFData RefreshInterval

instance IsProperty RefreshInterval where
  propertyName Proxy = "REFRESH-INTERVAL"

  -- [RFC 7986 section 5.7](https://datatracker.ietf.org/doc/html/rfc7986#section-5.7)
  --
  -- @
  -- refresh      = "REFRESH-INTERVAL" refreshparam
  --                  ":" dur-value CRLF
  --                  ;consisting of a positive duration of time.
  --
  -- refreshparam = *(
  -- [...]
  -- @
  propertyP = wrapPropertyTypeWithoutDefaultP RefreshInterval

  -- [RFC 7986 section 5.7](https://datatracker.ietf.org/doc/html/rfc7986#section-5.7)
  --
  -- @
  -- refresh      = "REFRESH-INTERVAL" refreshparam
  --                  ":" dur-value CRLF
  --                  ;consisting of a positive duration of time.
  --
  -- refreshparam = *(
  -- [...]
  -- @
  propertyB = typedPropertyTypeB . unRefreshInterval

-- | Source
--
-- === [section 5.8 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.8)
--
-- @
-- Property Name:  SOURCE
--
-- Purpose:  This property identifies a URI where calendar data can be
--    refreshed from.
--
-- Value Type:  URI -- no default
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in an iCalendar
--    object.
--
-- Description:  This property identifies a location where a client can
--    retrieve updated data for the calendar.  Clients SHOULD honor any
--    specified "REFRESH-INTERVAL" value when periodically retrieving
--    data.  Note that this property differs from the "URL" property in
--    that "URL" is meant to provide an alternative representation of
--    the calendar data rather than the original location of the data.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
-- source       = "SOURCE" sourceparam ":" uri CRLF
--
-- sourceparam = *(";" other-param)
--
-- Example:  The following is an example of this property:
--
-- SOURCE;VALUE=URI:https://example.com/holidays.ics
-- @
newtype Source = Source {unSource :: URI}
  deriving (Show, Eq, Ord, Generic)

instance Validity Source

instance NFData Source

instance IsProperty Source where
  propertyName Proxy = "SOURCE"

  -- [RFC 7986 section 5.8](https://datatracker.ietf.org/doc/html/rfc7986#section-5.8)
  --
  -- @
  -- source       = "SOURCE" sourceparam ":" uri CRLF
  --
  -- sourceparam = *(";" other-param)
  -- @
  --
  -- Needs an erratum: The prose requires VALUE, because there is no default
  -- value type, but the grammar does not.
  -- We follow the prose, because the grammar is what is incomplete here.
  -- Issue: https://github.com/NorfairKing/ical/issues/244
  -- Erratum: not submitted yet
  propertyP = wrapPropertyTypeWithoutDefaultP Source

  -- [RFC 7986 section 5.8](https://datatracker.ietf.org/doc/html/rfc7986#section-5.8)
  --
  -- @
  -- source       = "SOURCE" sourceparam ":" uri CRLF
  --
  -- sourceparam = *(";" other-param)
  -- @
  propertyB = typedPropertyTypeB . unSource

-- | Color
--
-- === [section 5.9 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
--
-- @
-- Property Name:  COLOR
--
-- Purpose:  This property specifies a color used for displaying the
--    calendar, event, todo, or journal data.
--
-- Value Type:  TEXT
--
-- Property Parameters:  IANA and non-standard property parameters can
--    be specified on this property.
--
-- Conformance:  This property can be specified once in an iCalendar
--    object or in "VEVENT", "VTODO", or "VJOURNAL" calendar components.
--
-- Description:  This property specifies a color that clients MAY use
--    when presenting the relevant data to a user.  Typically, this
--    would appear as the "background" color of events or tasks.  The
--    value is a case-insensitive color name taken from the CSS3 set of
--    names, defined in Section 4.3 of [W3C.REC-css3-color-20110607].
--
-- Format Definition:  This property is defined by the following
--    notation:
--
-- color          = "COLOR" colorparam ":" text CRLF
--                   ; Value is CSS3 color name
--
-- colorparam     = *(";" other-param)
--
-- Example:  The following is an example of this property:
--
-- COLOR:turquoise
-- @
--
-- The name is stored in lower case because the spec makes it
-- case-insensitive.
newtype Color = Color {unColor :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity Color where
  validate = validateColor

{-# ANN validateColor ("DisableMutations" :: String) #-}
validateColor :: Color -> Validation
validateColor c@(Color t) =
  mconcat
    [ genericValidate c,
      declare "the color is a lower case CSS3 color name" $ S.member t cssColorNames
    ]

instance NFData Color

instance IsProperty Color where
  propertyName Proxy = "COLOR"

  -- [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
  --
  -- @
  -- color          = "COLOR" colorparam ":" text CRLF
  --                   ; Value is CSS3 color name
  --
  -- colorparam     = *(";" other-param)
  -- @
  propertyP = viaPropertyTypeP $ \t -> case parseColor t of
    Nothing -> unfixableError $ PropertyParseErrorUnknownColor t
    Just c -> pure c

  -- [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
  --
  -- @
  -- color          = "COLOR" colorparam ":" text CRLF
  --                   ; Value is CSS3 color name
  --
  -- colorparam     = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unColor

-- [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
--
-- @
-- color          = "COLOR" colorparam ":" text CRLF
--                   ; Value is CSS3 color name
-- @
parseColor :: Text -> Maybe Color
parseColor t =
  let lowerCase = T.toLower t
   in if S.member lowerCase cssColorNames
        then Just (Color lowerCase)
        else Nothing

-- | The color names of
-- [section 4.3 of CSS Color Module Level 3](https://www.w3.org/TR/2011/REC-css3-color-20110607/#svg-color),
-- which is the set that RFC 7986 refers to.
--
-- [RFC 7986 section 5.9](https://datatracker.ietf.org/doc/html/rfc7986#section-5.9)
--
-- @
-- value is a case-insensitive color name taken from the CSS3 set of
-- names, defined in Section 4.3 of [W3C.REC-css3-color-20110607].
-- @
cssColorNames :: Set Text
cssColorNames =
  S.fromList
    [ "aliceblue",
      "antiquewhite",
      "aqua",
      "aquamarine",
      "azure",
      "beige",
      "bisque",
      "black",
      "blanchedalmond",
      "blue",
      "blueviolet",
      "brown",
      "burlywood",
      "cadetblue",
      "chartreuse",
      "chocolate",
      "coral",
      "cornflowerblue",
      "cornsilk",
      "crimson",
      "cyan",
      "darkblue",
      "darkcyan",
      "darkgoldenrod",
      "darkgray",
      "darkgreen",
      "darkgrey",
      "darkkhaki",
      "darkmagenta",
      "darkolivegreen",
      "darkorange",
      "darkorchid",
      "darkred",
      "darksalmon",
      "darkseagreen",
      "darkslateblue",
      "darkslategray",
      "darkslategrey",
      "darkturquoise",
      "darkviolet",
      "deeppink",
      "deepskyblue",
      "dimgray",
      "dimgrey",
      "dodgerblue",
      "firebrick",
      "floralwhite",
      "forestgreen",
      "fuchsia",
      "gainsboro",
      "ghostwhite",
      "gold",
      "goldenrod",
      "gray",
      "green",
      "greenyellow",
      "grey",
      "honeydew",
      "hotpink",
      "indianred",
      "indigo",
      "ivory",
      "khaki",
      "lavender",
      "lavenderblush",
      "lawngreen",
      "lemonchiffon",
      "lightblue",
      "lightcoral",
      "lightcyan",
      "lightgoldenrodyellow",
      "lightgray",
      "lightgreen",
      "lightgrey",
      "lightpink",
      "lightsalmon",
      "lightseagreen",
      "lightskyblue",
      "lightslategray",
      "lightslategrey",
      "lightsteelblue",
      "lightyellow",
      "lime",
      "limegreen",
      "linen",
      "magenta",
      "maroon",
      "mediumaquamarine",
      "mediumblue",
      "mediumorchid",
      "mediumpurple",
      "mediumseagreen",
      "mediumslateblue",
      "mediumspringgreen",
      "mediumturquoise",
      "mediumvioletred",
      "midnightblue",
      "mintcream",
      "mistyrose",
      "moccasin",
      "navajowhite",
      "navy",
      "oldlace",
      "olive",
      "olivedrab",
      "orange",
      "orangered",
      "orchid",
      "palegoldenrod",
      "palegreen",
      "paleturquoise",
      "palevioletred",
      "papayawhip",
      "peachpuff",
      "peru",
      "pink",
      "plum",
      "powderblue",
      "purple",
      "red",
      "rosybrown",
      "royalblue",
      "saddlebrown",
      "salmon",
      "sandybrown",
      "seagreen",
      "seashell",
      "sienna",
      "silver",
      "skyblue",
      "slateblue",
      "slategray",
      "slategrey",
      "snow",
      "springgreen",
      "steelblue",
      "tan",
      "teal",
      "thistle",
      "tomato",
      "turquoise",
      "violet",
      "wheat",
      "white",
      "whitesmoke",
      "yellow",
      "yellowgreen"
    ]

-- | Conference
--
-- === [section 5.11 of RFC 7986](https://datatracker.ietf.org/doc/html/rfc7986#section-5.11)
--
-- @
-- Property Name:  CONFERENCE
--
-- Purpose:  This property specifies information for accessing a
--    conferencing system.
--
-- Value Type:  URI -- no default.
--
-- Property Parameters:  IANA, non-standard, feature, and label property
--    parameters can be specified on this property.
--
-- Conformance:  This property can be specified multiple times in a
--    "VEVENT" or "VTODO" calendar component.
--
-- Description:  This property specifies information for accessing a
--    conferencing system for attendees of a meeting or task.  This
--    might be for a telephone-based conference number dial-in with
--    access codes included (such as a tel: URI [RFC3966] or a sip: or
--    sips: URI [RFC3261]), for a web-based video chat (such as an http:
--    or https: URI [RFC7230]), or for an instant messaging group chat
--    room (such as an xmpp: URI [RFC5122]).  If a specific URI for a
--    conferencing system is not available, a data: URI [RFC2397]
--    containing a text description can be used.
--
--    A conference system can be a bidirectional communication channel
--    or a uni-directional "broadcast feed".
--
--    The "FEATURE" property parameter is used to describe the key
--    capabilities of the conference system to allow a client to choose
--    the ones that give the required level of interaction from a set of
--    multiple properties.
--
--    The "LABEL" property parameter is used to convey additional
--    details on the use of the URI.  For example, the URIs or access
--    codes for the moderator and attendee of a teleconference system
--    could be different, and the "LABEL" property parameter could be
--    used to "tag" each "CONFERENCE" property to indicate which is
--    which.
--
--    The "LANGUAGE" property parameter can be used to specify the
--    language used for text values used with this property (as per
--    Section 3.2.10 of [RFC5545]).
--
-- Format Definition:  This property is defined by the following
--    notation:
--
-- conference = "CONFERENCE" confparam  ":" uri CRLF
--
-- confparam  = *(
--               ;
--               ; The following is REQUIRED,
--               ; but MUST NOT occur more than once.
--               ;
--               (";" "VALUE" "=" "URI") /
--               ;
--               ; The following are OPTIONAL,
--               ; and MUST NOT occur more than once.
--               ;
--               (";" featureparam) / (";" labelparam) /
--               (";" languageparam ) /
--               ;
--               ; The following is OPTIONAL,
--               ; and MAY occur more than once.
--               ;
--               (";" other-param)
--               ;
--               )
--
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
data Conference = Conference
  { conferenceURI :: !URI,
    conferenceFeatures :: ![Feature],
    conferenceLabel :: !(Maybe Label),
    conferenceLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Conference

instance NFData Conference

instance IsProperty Conference where
  propertyName Proxy = "CONFERENCE"

  -- [RFC 7986 section 5.11](https://datatracker.ietf.org/doc/html/rfc7986#section-5.11)
  --
  -- @
  -- conference = "CONFERENCE" confparam  ":" uri CRLF
  --
  -- confparam  = *(
  -- [...]
  -- @
  --
  -- Needs an erratum: The lists of property parameters of REFRESH-INTERVAL,
  -- IMAGE and CONFERENCE leave out some that the grammar has, such as LANGUAGE
  -- here.
  -- We follow the grammar.
  -- Issue: https://github.com/NorfairKing/ical/issues/247
  -- Erratum: not submitted yet
  propertyP clv = do
    conferenceFeatures <- propertyParamListP clv
    conferenceLabel <- propertyParamP clv
    conferenceLanguage <- propertyParamP clv
    wrapPropertyTypeWithoutDefaultP (\conferenceURI -> Conference {..}) clv

  -- [RFC 7986 section 5.11](https://datatracker.ietf.org/doc/html/rfc7986#section-5.11)
  --
  -- @
  -- conference = "CONFERENCE" confparam  ":" uri CRLF
  --
  -- confparam  = *(
  -- [...]
  -- @
  propertyB Conference {..} =
    insertParamList conferenceFeatures $
      insertMParam conferenceLabel $
        insertMParam conferenceLanguage $
          typedPropertyTypeB conferenceURI

makeConference :: URI -> Conference
makeConference conferenceURI =
  Conference
    { conferenceURI = conferenceURI,
      conferenceFeatures = [],
      conferenceLabel = Nothing,
      conferenceLanguage = Nothing
    }

-- | Concept
--
-- === [section 8.1 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
--
-- @
-- Property name:  CONCEPT
--
-- Purpose:  This property defines the formal categories for a calendar
--    component.
--
-- Value type:  URI
--
-- Property Parameters:  IANA and non-standard parameters can be
--    specified on this property.
--
-- Conformance:  This property can be specified zero or more times in
--    any iCalendar component.
--
-- Description:  This property is used to specify formal categories or
--    classifications of the calendar component.  The values are useful
--    in searching for a calendar component of a particular type and
--    category.
--
--    This categorization is distinct from the more informal "tagging"
--    of components provided by the existing CATEGORIES property.  It is
--    expected that the value of the CONCEPT property will reference an
--    external resource that provides information about the
--    categorization.
--
--    In addition, a structured URI value allows for hierarchical
--    categorization of events.
--
--    Possible category resources are the various proprietary systems,
--    for example, the Library of Congress, or an open source of
--    categorization data.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--      concept        =  "CONCEPT" conceptparam ":"
--                            uri CRLF
--
--      conceptparam = *(";" other-param)
--
-- Example:  The following is an example of this property.  It points to
--    a server acting as the source for the calendar object.
--
--      CONCEPT:https://example.com/event-types/arts/music
-- @
newtype Concept = Concept {unConcept :: URI}
  deriving (Show, Eq, Ord, Generic)

instance Validity Concept

instance NFData Concept

instance IsProperty Concept where
  propertyName Proxy = "CONCEPT"

  -- [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
  --
  -- @
  -- concept        =  "CONCEPT" conceptparam ":"
  --                       uri CRLF
  --
  -- conceptparam = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP Concept

  -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
  --
  -- @
  -- To avoid this problem, this specification recommends that all
  -- properties not defined in [RFC5545] always include a "VALUE"
  -- parameter if the type is other than "TEXT".
  -- @
  --
  -- [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
  --
  -- @
  -- concept        =  "CONCEPT" conceptparam ":"
  --                       uri CRLF
  --
  -- conceptparam = *(";" other-param)
  -- @
  propertyB = typedPropertyTypeB . unConcept

-- | Link
--
-- === [section 8.2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
--
-- @
-- Property name:  LINK
--
-- Purpose:  This property provides a reference to external information
--    related to a component.
--
-- Value type:  URI, UID, or XML-REFERENCE
--
-- Property Parameters:  The VALUE parameter is required.  Non-standard,
--    link relation type, format type, label, and language parameters
--    can also be specified on this property.  The LABEL parameter is
--    defined in [RFC7986].
--
-- Conformance:  This property can be specified zero or more times in
--    any iCalendar component.
--
-- Description:  When used in a component, the value of this property
--    points to additional information related to the component.  For
--    example, it may reference the originating web server.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--       link           = "LINK" linkparam ":"
--                          ( uri /  ; for VALUE=XML-REFERENCE
--                            uri /  ; for VALUE=URI
--                            text ) ; for VALUE=UID
--                        CRLF
--
--       linkparam      = (";" "VALUE" "=" ("XML-REFERENCE" /
--                                    "URI" /
--                                    "UID"))
--                        1*(";" linkrelparam)
--                        1*(";" fmttypeparam)
--                        1*(";" labelparam)
--                        1*(";" languageparam)
--                        *(";" other-param)
--                        ; the elements herein may appear in any order,
--                        ; and the order is not significant.
--
--    This property is a serialization of the model in [RFC8288], where
--    the link target is carried in the property value, the link context
--    is the containing calendar entity, and the link relation type and
--    any target attributes are carried in iCalendar property
--    parameters.
--
--    The LINK property parameters map to [RFC8288] attributes as
--    follows:
--
--    LABEL:  This parameter maps to the "title" attribute defined in
--       Section 3.4.1 of [RFC8288].
--
--    LANGUAGE:  This parameter maps to the "hreflang" attribute defined
--       in Section 3.4.1 of [RFC8288].
--
--    LINKREL:  This parameter maps to the link relation type defined in
--       Section 2.1 of [RFC8288].
--
--    FMTTYPE:  This parameter maps to the "type" attribute defined in
--       Section 3.4.1 of [RFC8288].
--
--    There is no mapping for "title*", "anchor", "rev", or "media"
--    [RFC8288].
--
-- Example:  The following is an example of this property, which
--    provides a reference to the source for the calendar object.
--
--      LINK;LINKREL=SOURCE;LABEL=Venue;VALUE=URI:
--       https://example.com/events
--
-- Example:  The following is an example of this property, which
--    provides a reference to an entity from which this one was derived.
--    The link relation is a vendor-defined value.
--
--      LINK;LINKREL="https://example.com/linkrel/derivedFrom";
--       VALUE=URI:
--       https://example.com/tasks/01234567-abcd1234.ics
--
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
--
-- [Erratum 8156](https://www.rfc-editor.org/errata/eid8156)
--
-- @
-- It should say:
--
--    linkparam      = (";" "VALUE" "=" ("XML-REFERENCE" /
--                                 "URI" /
--                                 "UID"))
--                     1*(";" linkrelparam)
--                     [";" fmttypeparam]
--                     [";" labelparam]
--                     [";" languageparam]
--                     *(";" other-param)
--                     ; the elements herein may appear in any order,
--                     ; and the order is not significant.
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
--
-- Both errata are only reported, so these are our own decisions:
--
-- * We follow erratum 8156.
--   None of the examples of the RFC has a FMTTYPE or a LANGUAGE, and the
--   implementations of this RFC that we test with, ical4j and Python's
--   icalendar, accept a LINK without them.
-- * We allow more than one LINKREL, as the grammar does.
--   The notes of erratum 8156 doubt that this was intended, but its corrected
--   grammar still allows it, and refusing it would refuse valid calendars.
--   ical4j keeps them all, icalendar only the last.
-- * We accept any token as a LINKREL, so also the SOURCE that erratum 8157
--   replaces because it is not a registered link relation type.
--   Registrations change, and both of those implementations accept it too.
data Link = Link
  { linkTarget :: !LinkTarget,
    linkRelations :: !(NonEmpty LinkRelation),
    linkFormatType :: !(Maybe FormatType),
    linkLabel :: !(Maybe Label),
    linkLanguage :: !(Maybe Language)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Link

instance NFData Link

instance IsProperty Link where
  propertyName Proxy = "LINK"

  -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
  --
  -- @
  -- link           = "LINK" linkparam ":"
  --                    ( uri /  ; for VALUE=XML-REFERENCE
  --                      uri /  ; for VALUE=URI
  --                      text ) ; for VALUE=UID
  --                  CRLF
  --
  -- linkparam      = (";" "VALUE" "=" ("XML-REFERENCE" /
  --                              "URI" /
  --                              "UID"))
  --                  1*(";" linkrelparam)
  --                  1*(";" fmttypeparam)
  --                  1*(";" labelparam)
  --                  1*(";" languageparam)
  --                  *(";" other-param)
  --                  ; the elements herein may appear in any order,
  --                  ; and the order is not significant.
  -- @
  --
  -- [Erratum 8156](https://www.rfc-editor.org/errata/eid8156)
  --
  -- @
  -- It should say:
  --
  --    linkparam      = (";" "VALUE" "=" ("XML-REFERENCE" /
  --                                 "URI" /
  --                                 "UID"))
  --                     1*(";" linkrelparam)
  --                     [";" fmttypeparam]
  --                     [";" labelparam]
  --                     [";" languageparam]
  --                     *(";" other-param)
  --                     ; the elements herein may appear in any order,
  --                     ; and the order is not significant.
  -- @
  propertyP clv = do
    mValue <- propertyParamP clv
    linkRelations <- requiredPropertyParamsP (propertyName (Proxy :: Proxy Link)) clv
    linkFormatType <- propertyParamP clv
    linkLabel <- propertyParamP clv
    linkLanguage <- propertyParamP clv
    linkTarget <- case mValue of
      Just ValueDataTypeURI -> wrapPropertyTypeP LinkTargetURI clv
      Just ValueDataTypeUID -> wrapPropertyTypeP LinkTargetUID clv
      Just ValueDataTypeXMLReference -> wrapPropertyTypeP LinkTargetXMLReference clv
      _ -> unfixableError $ PropertyParseErrorValueMismatch "LINK" mValue Nothing [ValueDataTypeURI, ValueDataTypeUID, ValueDataTypeXMLReference]
    pure Link {..}

  -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
  --
  -- @
  -- link           = "LINK" linkparam ":"
  --                    ( uri /  ; for VALUE=XML-REFERENCE
  --                      uri /  ; for VALUE=URI
  --                      text ) ; for VALUE=UID
  --                  CRLF
  --
  -- linkparam      = (";" "VALUE" "=" ("XML-REFERENCE" /
  --                              "URI" /
  --                              "UID"))
  --                  1*(";" linkrelparam)
  --                  1*(";" fmttypeparam)
  --                  1*(";" labelparam)
  --                  1*(";" languageparam)
  --                  *(";" other-param)
  --                  ; the elements herein may appear in any order,
  --                  ; and the order is not significant.
  -- @
  --
  -- [Erratum 8156](https://www.rfc-editor.org/errata/eid8156)
  --
  -- @
  -- It should say:
  --
  --    linkparam      = (";" "VALUE" "=" ("XML-REFERENCE" /
  --                                 "URI" /
  --                                 "UID"))
  --                     1*(";" linkrelparam)
  --                     [";" fmttypeparam]
  --                     [";" labelparam]
  --                     [";" languageparam]
  --                     *(";" other-param)
  --                     ; the elements herein may appear in any order,
  --                     ; and the order is not significant.
  -- @
  propertyB Link {..} =
    insertParamRepeatedly (NE.toList linkRelations) $
      insertMParam linkFormatType $
        insertMParam linkLabel $
          insertMParam linkLanguage $
            case linkTarget of
              LinkTargetURI uri -> typedPropertyTypeB uri
              LinkTargetUID uid -> typedPropertyTypeB uid
              LinkTargetXMLReference reference -> typedPropertyTypeB reference

makeLink :: LinkRelation -> LinkTarget -> Link
makeLink linkRelation linkTarget =
  Link
    { linkTarget = linkTarget,
      linkRelations = pure linkRelation,
      linkFormatType = Nothing,
      linkLabel = Nothing,
      linkLanguage = Nothing
    }

-- | What a link refers to
--
-- [section 2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-2)
--
-- @
-- The reference value in the LINK property defined below can take three
-- forms specified by the VALUE parameter:
--
-- URI:  This is a URI referring to the target.
--
-- UID:  This allows for linking within a single collection of calendar
--    components, and the value MUST refer to another component within
--    the same collection.
--
-- XML-REFERENCE:  In an XML environment, it may be necessary to refer
--    to a fragment of an external XML artifact.  This value is a URI
--    with an XPointer anchor value.  The XPointer is defined in
--    [W3C.WD-xptr-xpointer-20021219], and its use as an anchor is
--    defined in [W3C.REC-xptr-framework-20030325].
--
-- Note that UID references may need updating on import.  An example is
-- data to be imported from a file containing VTODO and VEVENT
-- components, with a VTODO referring to VEVENT components by UID.  When
-- imported into a CalDAV system, the VTODO components are typically
-- placed in a different collection from the VEVENT components.  This
-- would require the UID reference to be replaced with a URI.
-- @
data LinkTarget
  = -- | Something with a URI
    --
    -- [RFC 9253 section 2](https://datatracker.ietf.org/doc/html/rfc9253#section-2)
    --
    -- @
    -- URI:  This is a URI referring to the target.
    -- @
    LinkTargetURI !URI
  | -- | Another component in the same collection
    --
    -- [RFC 9253 section 2](https://datatracker.ietf.org/doc/html/rfc9253#section-2)
    --
    -- @
    -- UID:  This allows for linking within a single collection of calendar
    --    components, and the value MUST refer to another component within
    --    the same collection.
    -- @
    LinkTargetUID !UID
  | -- | A part of an XML document
    --
    -- [RFC 9253 section 2](https://datatracker.ietf.org/doc/html/rfc9253#section-2)
    --
    -- @
    -- XML-REFERENCE:  In an XML environment, it may be necessary to refer
    --    to a fragment of an external XML artifact.  This value is a URI
    --    with an XPointer anchor value.
    -- @
    LinkTargetXMLReference !XMLReference
  deriving (Show, Eq, Ord, Generic)

instance Validity LinkTarget

instance NFData LinkTarget

-- | Reference Identifier
--
-- === [section 8.3 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
--
-- @
-- Property name:  REFID
--
-- Purpose:  This property value acts as a key for associated iCalendar
--    entities.
--
-- Value type:  TEXT
--
-- Property Parameters:  Non-standard parameters can be specified on
--    this property.
--
-- Conformance:  This property can be specified zero or more times in
--    any iCalendar component.
--
-- Description:  The value of this property is free-form text that
--    creates an identifier for associated components.  All components
--    that use the same REFID value are associated through that value
--    and can be located or retrieved as a group.  For example, all of
--    the events in a travel itinerary would have the same REFID value,
--    so as to be grouped together.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--      refid      = "REFID" refidparam ":" text CRLF
--
--
--      refidparam      = *(";" other-param)
--
-- Example:  The following is an example of this property.
--
--      REFID:itinerary-2014-11-17
-- @
newtype ReferenceIdentifier = ReferenceIdentifier {unReferenceIdentifier :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity ReferenceIdentifier where
  validate = validateReferenceIdentifier

{-# ANN validateReferenceIdentifier ("DisableMutations" :: String) #-}
validateReferenceIdentifier :: ReferenceIdentifier -> Validation
validateReferenceIdentifier x =
  mconcat
    [ genericValidate x,
      validateTextValue (unReferenceIdentifier x)
    ]

instance NFData ReferenceIdentifier

instance IsProperty ReferenceIdentifier where
  propertyName Proxy = "REFID"

  -- [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
  --
  -- @
  -- refid      = "REFID" refidparam ":" text CRLF
  --
  -- refidparam      = *(";" other-param)
  -- @
  propertyP = wrapPropertyTypeP ReferenceIdentifier

  -- [RFC 9253 section 8.3](https://datatracker.ietf.org/doc/html/rfc9253#section-8.3)
  --
  -- @
  -- refid      = "REFID" refidparam ":" text CRLF
  --
  -- refidparam      = *(";" other-param)
  -- @
  propertyB = propertyTypeB . unReferenceIdentifier
