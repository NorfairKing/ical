{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.Class
  ( PropertyTypeParseError (..),
    PropertyTypeFixableError (..),
    IsPropertyType (..),

    -- * Helpers for defining IsPropertyType

    -- ** Parsers
    typedPropertyTypeP,
    propertyTypeValueTypeP,
    propertyTypeListP,
    propertyTypeSetP,
    textListP,
    valueListP,
    propertyTypeNESetP,
    propertyTypeParameterP,
    parseTimeStr,
    ignoreSurroundingWhitespace,

    -- ** Builders
    typedPropertyTypeB,
    propertyTypeListB,
    propertyTypeSetB,
    propertyTypeNonEmptyB,
    propertyTypeNESetB,

    -- ** Other
    proxyOf,
    escapeText,
    validateTextValue,
    parseText,
    asciiToUpper,
    splitOnCommas,
    NumberSign (..),
    NumberDigits (..),
    parseIntegerWith,
  )
where

import Conformance
import Control.Exception
import Control.Monad (forM_, unless, when)
import Data.Bits (Bits, toIntegralSized)
import Data.CaseInsensitive (CI)
import qualified Data.Char as Char
import Data.Either (partitionEithers)
import Data.Int
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time as Time
import Data.Validity
import Data.Validity.Text (decorateText)
import Data.Validity.Time ()
import Data.Void
import ICal.ContentLine
import ICal.Parameter.Class
import ICal.Parameter.ValueDataType
import ICal.Repair
import Text.Megaparsec
import Text.Read

data PropertyTypeParseError
  = PropertyTypeParseErrorParameter !ParameterParseError
  | PropertyTypeParseErrorTimeStr
      -- Format String
      !String
      -- Input String
      !String
  | PropertyTypeParseErrorUnexpectedValueType
      -- Actual
      !ValueDataType
      -- Expected
      !ValueDataType
  | PropertyTypeParseErrorUnparseableBinary
      -- Input
      !Text
      -- Error
      !Text
  | PropertyTypeParseErrorUnparseableBoolean !Text
  | PropertyTypeParseErrorUnparseableInteger !Text
  | PropertyTypeParseErrorUnparseableURI !Text
  | -- | An XML-REFERENCE without the anchor that it must have
    PropertyTypeParseErrorXMLReferenceWithoutAnchor !Text
  | PropertyTypeParseErrorUnparseableUTCOffset !Text
  | PropertyTypeParseErrorUnparseablePeriod !Text
  | PropertyTypeParseErrorUnparseableDuration !(ParseErrorBundle Text Void)
  | PropertyTypeParseErrorUnparseableFloatingPoint !Text
  | PropertyTypeParseErrorRecurrenceRulePartNotFound !Text
  | -- | A rule part value read, but fell outside the range the spec gives it
    --
    -- The rule part name and the value as it was written.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- seconds     = 1*2DIGIT       ;0 to 60
    -- [...]
    -- minutes     = 1*2DIGIT       ;0 to 59
    -- [...]
    -- hour        = 1*2DIGIT       ;0 to 23
    -- [...]
    -- ordwk       = 1*2DIGIT       ;1 to 53
    -- [...]
    -- ordmoday    = 1*2DIGIT       ;1 to 31
    -- [...]
    -- ordyrday    = 1*3DIGIT      ;1 to 366
    -- [...]
    -- monthnum    = 1*2DIGIT       ;1 to 12
    -- @
    PropertyTypeParseErrorRecurrenceRulePartOutOfRange !Text !Text
  | -- | A rule part that would change the dates of a rule, but that is not supported
    --
    -- The rule part name and its value.
    --
    -- Without the part, the rule would recur on other dates.
    -- Refusing the whole rule is one of the behaviours that RFC 7529 lists for
    -- software without support.
    --
    -- [RFC 7529 section 6](https://datatracker.ietf.org/doc/html/rfc7529#section-6)
    --
    -- @
    -- The calendar user agent can fall back to a non-recurring behavior
    -- for the iCalendar component containing the unrecognized "RSCALE"
    -- element or element value (effectively ignoring the "RRULE"
    -- property).
    -- @
    PropertyTypeParseErrorRecurrenceRulePartUnsupported !Text !Text
  | PropertyTypeParseErrorUnknownFrequency !Text
  | PropertyTypeParseErrorUnReadableInterval !Text
  | PropertyTypeParseErrorUnReadableCount !Text
  | PropertyTypeParseErrorUnReadableBySecond !Text
  | PropertyTypeParseErrorUnReadableByMinute !Text
  | PropertyTypeParseErrorUnReadableByHour !Text
  | PropertyTypeParseErrorUnReadableByDay !Text
  | PropertyTypeParseErrorUnReadableByMonthDay !Text
  | PropertyTypeParseErrorUnReadableByYearDay !Text
  | PropertyTypeParseErrorUnReadableByWeekNo !Text
  | PropertyTypeParseErrorUnReadableByMonth !Text
  | PropertyTypeParseErrorUnReadableBySetPos !Text
  | PropertyTypeParseErrorUnReadableDayOfWeek !(CI Text)
  | PropertyTypeParseErrorEmptyList
  deriving (Show, Eq, Ord)

instance Exception PropertyTypeParseError where
  displayException = \case
    -- [check:ref PropertyTypeParseErrorParameter]
    PropertyTypeParseErrorParameter pe -> displayException pe
    -- [check:ref PropertyTypeParseErrorTimeStr]
    PropertyTypeParseErrorTimeStr formatStr inputStr ->
      unlines
        [ unwords ["Could not parse time value:", show @String inputStr],
          unwords ["using format string:", show @String formatStr]
        ]
    -- [check:ref PropertyTypeParseErrorUnexpectedValueType]
    PropertyTypeParseErrorUnexpectedValueType actual expected ->
      unlines
        [ "Unexpected value type.",
          unwords ["actual:   ", show @ValueDataType actual],
          unwords ["expected: ", show @ValueDataType expected]
        ]
    -- [check:ref PropertyTypeParseErrorUnparseableBinary]
    PropertyTypeParseErrorUnparseableBinary t err ->
      unlines
        [ unwords ["Unparseable BINARY:", show @Text err],
          show @Text t
        ]
    -- [check:ref PropertyTypeParseErrorUnparseableBoolean]
    PropertyTypeParseErrorUnparseableBoolean t -> unwords ["Unparseable BOOLEAN", show @Text t]
    -- [check:ref PropertyTypeParseErrorUnparseableInteger]
    PropertyTypeParseErrorUnparseableInteger t -> unwords ["Unparseable INTEGER", show @Text t]
    -- [check:ref PropertyTypeParseErrorUnparseableURI]
    PropertyTypeParseErrorUnparseableURI t -> unwords ["Unparseable URI", show @Text t]
    -- [check:ref PropertyTypeParseErrorXMLReferenceWithoutAnchor]
    PropertyTypeParseErrorXMLReferenceWithoutAnchor t -> unwords ["The XML-REFERENCE has no anchor:", show @Text t]
    -- [check:ref PropertyTypeParseErrorUnparseableUTCOffset]
    PropertyTypeParseErrorUnparseableUTCOffset t -> unwords ["Unparseable UTC Offset", show @Text t]
    -- [check:ref PropertyTypeParseErrorUnparseablePeriod]
    PropertyTypeParseErrorUnparseablePeriod t -> unwords ["Unparseable Period", show @Text t]
    -- [check:ref PropertyTypeParseErrorUnparseableDuration]
    PropertyTypeParseErrorUnparseableDuration t -> unwords ["Unparseable Duration", show @(ParseErrorBundle Text Void) t]
    -- [check:ref PropertyTypeParseErrorRecurrenceRulePartNotFound]
    PropertyTypeParseErrorRecurrenceRulePartNotFound t -> unwords ["Recurrence rule part not found:", show @Text t]
    -- [check:ref PropertyTypeParseErrorRecurrenceRulePartOutOfRange]
    PropertyTypeParseErrorRecurrenceRulePartOutOfRange name t ->
      unwords ["Recurrence rule part", T.unpack name, "value out of range:", show @Text t]
    -- [check:ref PropertyTypeParseErrorRecurrenceRulePartUnsupported]
    PropertyTypeParseErrorRecurrenceRulePartUnsupported name t ->
      unwords ["Recurrence rule part", T.unpack name, "is not supported, and the rule would recur on other dates without it:", show @Text t]
    -- [check:ref PropertyTypeParseErrorUnparseableFloatingPoint]
    PropertyTypeParseErrorUnparseableFloatingPoint t -> unwords ["Unparseable Floating point number", show @Text t]
    -- [check:ref PropertyTypeParseErrorUnknownFrequency]
    PropertyTypeParseErrorUnknownFrequency s -> unwords ["Unknown FREQ value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableInterval]
    PropertyTypeParseErrorUnReadableInterval s -> unwords ["Unreadable INTERVAL value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableCount]
    PropertyTypeParseErrorUnReadableCount s -> unwords ["Unreadable COUNT value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableBySecond]
    PropertyTypeParseErrorUnReadableBySecond s -> unwords ["Unreadable BYSECOND value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableByMinute]
    PropertyTypeParseErrorUnReadableByMinute s -> unwords ["Unreadable BYMINUTE value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableByHour]
    PropertyTypeParseErrorUnReadableByHour s -> unwords ["Unreadable BYHOUR value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableByDay]
    PropertyTypeParseErrorUnReadableByDay s -> unwords ["Unreadable BYDAY value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableByMonthDay]
    PropertyTypeParseErrorUnReadableByMonthDay s -> unwords ["Unreadable BYMONTHDAY value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableByYearDay]
    PropertyTypeParseErrorUnReadableByYearDay s -> unwords ["Unreadable BYYEARDAY value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableByWeekNo]
    PropertyTypeParseErrorUnReadableByWeekNo s -> unwords ["Unreadable BYWEEKNO value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableByMonth]
    PropertyTypeParseErrorUnReadableByMonth s -> unwords ["Unreadable BYMONTH value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableBySetPos]
    PropertyTypeParseErrorUnReadableBySetPos s -> unwords ["Unreadable BYSETPOS value:", show @Text s]
    -- [check:ref PropertyTypeParseErrorUnReadableDayOfWeek]
    PropertyTypeParseErrorUnReadableDayOfWeek s -> unwords ["Unknown day of week value:", show @(CI Text) s]
    -- [check:ref PropertyTypeParseErrorEmptyList]
    PropertyTypeParseErrorEmptyList -> "Expected at least one value, but the list of values is empty."

data PropertyTypeFixableError
  = PropertyTypeFixableErrorParameter !ParameterParseFixableError
  | PropertyTypeFixableErrorUrlTextEncoded !Text
  | -- | An XML-REFERENCE with square brackets in its fragment, which were
    -- percent-encoded
    PropertyTypeFixableErrorXMLReferenceUnencodedBrackets !Text
  | -- | A recurrence rule specified both UNTIL and COUNT
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The UNTIL or COUNT rule parts are OPTIONAL,
    -- ; but they MUST NOT occur in the same 'recur'.
    -- @
    --
    -- The two values are carried as the text they were written as, because the
    -- types that would say it better are defined in a module that imports this
    -- one.
    PropertyTypeFixableErrorRecurrenceRuleHasBothUntilAndCount !Text !Text
  | -- | A recurrence rule with a rule part that is not in the grammar, which was
    -- ignored
    --
    -- The rule part name and its value.
    --
    -- [Appendix A.3](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.3)
    --
    -- @
    -- 5.  x-name rule parts can no longer be specified in properties of
    --     RECUR value type (e.g., "RRULE").
    -- @
    PropertyTypeFixableErrorRecurrenceRulePartUnknown !Text !Text
  | -- | A recurrence rule with more than one rule part of the same name, of
    -- which the last was kept
    --
    -- The rule part name and its values as they were written.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Individual rule parts MUST
    -- only be specified once.
    -- @
    PropertyTypeFixableErrorRecurrenceRulePartRepeated !Text !(NonEmpty Text)
  | -- | A recurrence rule with more than one rule part of the same name, of
    -- which the lists of values were combined
    --
    -- The rule part name and its lists of values as they were written.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Individual rule parts MUST
    -- only be specified once.
    -- @
    PropertyTypeFixableErrorRecurrenceRuleListPartRepeated !Text !(NonEmpty Text)
  | -- | A float outside the grammar, which was read as Haskell reads a number
    --
    -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
    --
    -- @
    -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
    -- @
    PropertyTypeFixableErrorFloatNotInGrammar !Text
  | -- | An integer outside the grammar, which was read as Haskell reads a number
    --
    -- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
    --
    -- @
    -- integer    = (["+"] / "-") 1*DIGIT
    -- @
    PropertyTypeFixableErrorIntegerNotInGrammar !Text
  | -- | Whitespace around a value that cannot have any, which was ignored
    PropertyTypeFixableErrorWhitespaceAroundValue !Text
  | -- | A UTC offset without a sign, which was read as ahead of UTC
    PropertyTypeFixableErrorUTCOffsetWithoutSign !Text
  | -- | A UTC offset of "-0000" or "-000000", which was read as no offset
    PropertyTypeFixableErrorUTCOffsetNegativeZero !Text
  | -- | A parameter that the value type reads, but that the value has no use
    -- for, which is omitted
    PropertyTypeFixableErrorParameterOmitted !ParamName !(NonEmpty ParamValue)
  | -- | A text with a backslash that does not start an escape, which is omitted
    -- in front of a double quote or a colon, and kept otherwise
    PropertyTypeFixableErrorUndefinedEscape !Text
  | -- | A text with a comma or a semicolon without a backslash, which is kept
    PropertyTypeFixableErrorUnescapedSeparator !Text
  | -- | A time in UTC with a second 60 that is not a leap second, which was read
    -- as the second 59
    --
    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- A time value MUST only specify the second 60 when specifying a
    -- positive leap second.
    -- @
    PropertyTypeFixableErrorNotLeapSecond !Text
  | -- | A value in a list that did not parse, which is omitted, with the reason
    -- why
    PropertyTypeFixableErrorUnparseableValueOmitted !Text !PropertyTypeParseError
  | -- | A value in UTC in a list with a TZID that applies to other values of the
    -- list, which is omitted
    --
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- The "TZID" property parameter MUST NOT be applied to DATE
    -- properties and DATE-TIME or TIME properties whose time values are
    -- specified in UTC.
    -- @
    PropertyTypeFixableErrorUTCValueOmitted !Text
  | -- | A list of values that cannot have a comma in them, with an escaped comma,
    -- which was read as a separator
    PropertyTypeFixableErrorEscapedListSeparator !Text
  deriving (Show, Eq, Ord)

instance Exception PropertyTypeFixableError where
  displayException = \case
    -- [check:ref PropertyTypeFixableErrorParameter]
    PropertyTypeFixableErrorParameter ppfe -> displayException ppfe
    -- [check:ref PropertyTypeFixableErrorParameterOmitted]
    PropertyTypeFixableErrorParameterOmitted name values -> unwords ["A parameter that the value has no use for was omitted:", show @ParamName name, show @(NonEmpty ParamValue) values]
    -- [check:ref PropertyTypeFixableErrorUrlTextEncoded]
    PropertyTypeFixableErrorUrlTextEncoded t -> unwords ["URL was TEXT-encoded but should not have been:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorUndefinedEscape]
    PropertyTypeFixableErrorUndefinedEscape t -> unwords ["The text has a backslash that does not start an escape that TEXT defines:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorUnescapedSeparator]
    PropertyTypeFixableErrorUnescapedSeparator t -> unwords ["The text has a comma or a semicolon that is not escaped, but should have been:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorNotLeapSecond]
    PropertyTypeFixableErrorNotLeapSecond t -> unwords ["The time in UTC has the second 60, but is not a leap second, because those are at 23:59:60, so it was read as the second 59:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorUnparseableValueOmitted]
    PropertyTypeFixableErrorUnparseableValueOmitted t err -> unwords ["Value omitted from a list because it did not parse:", show @Text t, displayException err]
    -- [check:ref PropertyTypeFixableErrorUTCValueOmitted]
    PropertyTypeFixableErrorUTCValueOmitted t -> unwords ["Value in UTC omitted from a list, because the list has a TZID, which must not apply to a value in UTC:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorEscapedListSeparator]
    PropertyTypeFixableErrorEscapedListSeparator t -> unwords ["A comma in a list of values was escaped, but no such value can have a comma in it, so it was read as a separator:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorXMLReferenceUnencodedBrackets]
    PropertyTypeFixableErrorXMLReferenceUnencodedBrackets t -> unwords ["The square brackets in the fragment of an XML-REFERENCE were not percent-encoded, but should have been:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorRecurrenceRuleHasBothUntilAndCount]
    PropertyTypeFixableErrorRecurrenceRuleHasBothUntilAndCount u c ->
      unwords
        [ "Recurrence rule specified both UNTIL",
          show @Text u,
          "and COUNT",
          show @Text c,
          "but must specify at most one of them. Kept the COUNT."
        ]
    -- [check:ref PropertyTypeFixableErrorRecurrenceRulePartUnknown]
    PropertyTypeFixableErrorRecurrenceRulePartUnknown name t ->
      unwords ["Recurrence rule part", show @Text name, "is unknown, so it was ignored:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorRecurrenceRulePartRepeated]
    PropertyTypeFixableErrorRecurrenceRulePartRepeated name values ->
      unwords ["Recurrence rule part", T.unpack name, "must occur at most once, so only the last of these was kept:", show @[Text] (NE.toList values)]
    -- [check:ref PropertyTypeFixableErrorRecurrenceRuleListPartRepeated]
    PropertyTypeFixableErrorRecurrenceRuleListPartRepeated name values ->
      unwords ["Recurrence rule part", T.unpack name, "must occur at most once, so these were combined:", show @[Text] (NE.toList values)]
    -- [check:ref PropertyTypeFixableErrorFloatNotInGrammar]
    PropertyTypeFixableErrorFloatNotInGrammar t ->
      unwords ["The float is not in the form that the grammar allows, so it was read as Haskell reads a number:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorIntegerNotInGrammar]
    PropertyTypeFixableErrorIntegerNotInGrammar t ->
      unwords ["The integer is not in the form that the grammar allows, so it was read as Haskell reads a number:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorWhitespaceAroundValue]
    PropertyTypeFixableErrorWhitespaceAroundValue t ->
      unwords ["The value has whitespace around it, which was ignored:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorUTCOffsetWithoutSign]
    PropertyTypeFixableErrorUTCOffsetWithoutSign t ->
      unwords ["The UTC offset has no sign, so it was read as ahead of UTC:", show @Text t]
    -- [check:ref PropertyTypeFixableErrorUTCOffsetNegativeZero]
    PropertyTypeFixableErrorUTCOffsetNegativeZero t ->
      unwords ["The UTC offset is a negative zero, which is not allowed, so it was read as no offset:", show @Text t]

-- | Property type
--
-- === [section 3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3)
--
-- @
-- The properties in an iCalendar object are strongly typed.  The
-- definition of each property restricts the value to be one of the
-- value data types, or simply value types, defined in this section.
-- The value type for a property will either be specified implicitly as
-- the default value type or will be explicitly specified with the
-- "VALUE" parameter.  If the value type of a property is one of the
-- alternate valid types, then it MUST be explicitly specified with the
-- "VALUE" parameter.
-- @
--
-- === Laws
--
-- * The property roundtrips through 'ContentLineValue'.
--
-- >>> forAllValid $ \property -> propertyTypeP (propertyTypeB property) == Right property
class IsPropertyType propertyType where
  propertyTypeValueType :: Proxy propertyType -> ValueDataType

  -- | Parser for the property type
  propertyTypeP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void propertyType

  -- | Builder for the property type
  propertyTypeB :: propertyType -> ContentLineValue

-- | Integer
--
-- === [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
--
-- @
-- Value Name:  INTEGER
--
-- Purpose:  This value type is used to identify properties that contain
--    a signed integer value.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     integer    = (["+"] / "-") 1*DIGIT
--
-- Description:  If the property permits, multiple "integer" values are
--    specified by a COMMA-separated list of values.  The valid range
--    for "integer" is -2147483648 to 2147483647.  If the sign is not
--    specified, then the value is assumed to be positive.
--
--    No additional content value encoding (i.e., BACKSLASH character
--    encoding, see Section 3.3.11) is defined for this value type.
--
-- Example:
--
--     1234567890
--     -1234567890
--     +1234567890
--     432109876
-- @
instance IsPropertyType Int32 where
  -- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
  --
  -- @
  -- The valid range
  -- for "integer" is -2147483648 to 2147483647.
  -- @
  propertyTypeValueType Proxy = ValueDataTypeInteger

  -- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
  --
  -- @
  -- integer    = (["+"] / "-") 1*DIGIT
  -- @
  propertyTypeP clv =
    let t = contentLineValueRaw clv
     in parseIntegerWith NumberSignAllowed NumberDigitsUnlimited (PropertyTypeParseErrorUnparseableInteger t) t

  -- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
  --
  -- @
  -- integer    = (["+"] / "-") 1*DIGIT
  -- @
  propertyTypeB = mkSimpleContentLineValue . T.pack . show @Int32

-- | Whether a number can have a sign
data NumberSign = NumberSignAllowed | NumberSignNotAllowed

-- | How many digits a number can have
data NumberDigits = NumberDigitsUnlimited | NumberDigitsAtMost !Int

-- | Parse an integer that has to fit in its type.
--
-- Anything else that Haskell's 'read' reads, such as @0x10@, is a fixable error.
--
-- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
--
-- @
-- integer    = (["+"] / "-") 1*DIGIT
-- @
parseIntegerWith ::
  (Integral a, Bits a) =>
  NumberSign ->
  NumberDigits ->
  -- | The error for a text that is not a number, or does not fit
  PropertyTypeParseError ->
  Text ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void a
parseIntegerWith sign digits unreadable t = do
  let withoutPlus = fromMaybe t (T.stripPrefix "+" t)
  -- The 'Read' instances of the fixed-width types wrap a number that does not
  -- fit around into a different one.
  case readMaybe @Integer (T.unpack withoutPlus) >>= toIntegralSized of
    Nothing -> unfixableError unreadable
    Just i -> i <$ infallible (reportIntegerNotInGrammar sign digits t)

-- | Report a readable integer that the grammar does not allow.
--
-- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
--
-- @
-- integer    = (["+"] / "-") 1*DIGIT
-- @
reportIntegerNotInGrammar :: NumberSign -> NumberDigits -> Text -> Conform Void PropertyTypeFixableError Void ()
reportIntegerNotInGrammar sign digits t = do
  let magnitude = case sign of
        NumberSignAllowed -> fromMaybe t (T.stripPrefix "+" t <|> T.stripPrefix "-" t)
        NumberSignNotAllowed -> t
  let fewEnoughDigits = case digits of
        NumberDigitsUnlimited -> True
        NumberDigitsAtMost most -> T.length magnitude <= most
  let inGrammar = T.all Char.isDigit magnitude && fewEnoughDigits
  unless inGrammar $ emitFixableError $ PropertyTypeFixableErrorIntegerNotInGrammar t

-- | Boolean
--
-- === [section 3.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.2)
--
-- @
-- Value Name:  BOOLEAN
--
-- Purpose:  This value type is used to identify properties that contain
--    either a "TRUE" or "FALSE" Boolean value.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     boolean    = "TRUE" / "FALSE"
--
-- Description:  These values are case-insensitive text.  No additional
--    content value encoding (i.e., BACKSLASH character encoding, see
--    Section 3.3.11) is defined for this value type.
--
-- Example:  The following is an example of a hypothetical property that
--    has a BOOLEAN value type:
--
--     TRUE
-- @
instance IsPropertyType Bool where
  propertyTypeValueType Proxy = ValueDataTypeBoolean

  -- [section 3.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.2)
  --
  -- @
  -- boolean    = "TRUE" / "FALSE"
  -- @
  --
  -- @
  -- These values are case-insensitive text.
  -- @
  propertyTypeP clv =
    let t = contentLineValueRaw clv
     in case asciiToUpper t of
          "TRUE" -> pure True
          "FALSE" -> pure False
          _ -> unfixableError $ PropertyTypeParseErrorUnparseableBoolean t

  -- [section 3.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.2)
  --
  -- @
  -- boolean    = "TRUE" / "FALSE"
  -- @
  propertyTypeB =
    mkSimpleContentLineValue . \case
      True -> "TRUE"
      False -> "FALSE"

-- | Text
--
-- === [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
--
-- @
-- Value Name:  TEXT
--
-- Purpose:  This value type is used to identify values that contain
--    human-readable text.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--     text       = *(TSAFE-CHAR / ":" / DQUOTE / ESCAPED-CHAR)
--        ; Folded according to description above
--
--     ESCAPED-CHAR = ("\\" / "\;" / "\," / "\N" / "\n")
--        ; \\ encodes \, \N or \n encodes newline
--        ; \; encodes ;, \, encodes ,
--
--     TSAFE-CHAR = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-5B /
--                  %x5D-7E / NON-US-ASCII
--        ; Any character except CONTROLs not needed by the current
--        ; character set, DQUOTE, ";", ":", "\", ","
--
-- Description:  If the property permits, multiple TEXT values are
--    specified by a COMMA-separated list of values.
--
--    The language in which the text is represented can be controlled by
--    the "LANGUAGE" property parameter.
--
--    An intentional formatted text line break MUST only be included in
--    a "TEXT" property value by representing the line break with the
--    character sequence of BACKSLASH, followed by a LATIN SMALL LETTER
--    N or a LATIN CAPITAL LETTER N, that is "\n" or "\N".
--
--    The "TEXT" property values may also contain special characters
--    that are used to signify delimiters, such as a COMMA character for
--    lists of values or a SEMICOLON character for structured values.
--    In order to support the inclusion of these special characters in
--    "TEXT" property values, they MUST be escaped with a BACKSLASH
--    character.  A BACKSLASH character in a "TEXT" property value MUST
--    be escaped with another BACKSLASH character.  A COMMA character in
--    a "TEXT" property value MUST be escaped with a BACKSLASH
--    character.  A SEMICOLON character in a "TEXT" property value MUST
--    be escaped with a BACKSLASH character.  However, a COLON character
--    in a "TEXT" property value SHALL NOT be escaped with a BACKSLASH
--    character.
--
-- Example:  A multiple line value of:
--
--     Project XYZ Final Review
--     Conference Room - 3B
--     Come Prepared.
--
--    would be represented as:
--
--     Project XYZ Final Review\nConference Room - 3B\nCome Prepared.
-- @
instance IsPropertyType Text where
  propertyTypeValueType Proxy = ValueDataTypeText

  -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
  --
  -- @
  -- text       = *(TSAFE-CHAR / ":" / DQUOTE / ESCAPED-CHAR)
  --    ; Folded according to description above
  --
  -- ESCAPED-CHAR = ("\\" / "\;" / "\," / "\N" / "\n")
  --    ; \\ encodes \, \N or \n encodes newline
  --    ; \; encodes ;, \, encodes ,
  --
  -- TSAFE-CHAR = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-5B /
  --              %x5D-7E / NON-US-ASCII
  --    ; Any character except CONTROLs not needed by the current
  --    ; character set, DQUOTE, ";", ":", "\", ","
  -- @
  propertyTypeP = infallible . parseText . contentLineValueRaw

  -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
  --
  -- @
  -- text       = *(TSAFE-CHAR / ":" / DQUOTE / ESCAPED-CHAR)
  --    ; Folded according to description above
  --
  -- ESCAPED-CHAR = ("\\" / "\;" / "\," / "\N" / "\n")
  --    ; \\ encodes \, \N or \n encodes newline
  --    ; \; encodes ;, \, encodes ,
  --
  -- TSAFE-CHAR = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-5B /
  --              %x5D-7E / NON-US-ASCII
  --    ; Any character except CONTROLs not needed by the current
  --    ; character set, DQUOTE, ";", ":", "\", ","
  -- @
  propertyTypeB = mkSimpleContentLineValue . escapeText

-- | [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
--
-- @
-- Some properties and parameters allow a list of values.  Values in a
-- list of values MUST be separated by a COMMA character.
-- @
propertyTypeListP ::
  (IsPropertyType propertyType) =>
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void [propertyType]
propertyTypeListP clv =
  if T.null (contentLineValueRaw clv)
    then pure []
    else
      let clvs = do
            raw <- splitOnCommas (contentLineValueRaw clv)
            pure (clv {contentLineValueRaw = raw})
       in mapM typedPropertyTypeP clvs

propertyTypeListB :: (IsPropertyType propertyType) => [propertyType] -> ContentLineValue
propertyTypeListB = \case
  [] -> emptyContentLineValue
  (pt : pts) ->
    let clv = propertyTypeB pt
        raw =
          T.intercalate "," $
            contentLineValueRaw clv : map (contentLineValueRaw . propertyTypeB) pts
     in clv {contentLineValueRaw = raw}

-- | Convert the ASCII letters to upper case, to match names and enumerated
-- values, which are case-insensitive
--
-- [section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
--
-- @
-- All names of properties, property parameters, enumerated property
-- values, and property parameter values are case-insensitive.
-- @
--
-- [RFC 5234 section 2.3](https://datatracker.ietf.org/doc/html/rfc5234#section-2.3)
--
-- @
-- ABNF strings are case insensitive and the character set for these
-- strings is US-ASCII.
-- @
--
-- Unicode case conversion would also accept characters outside of ASCII, such
-- as a ligature for the two letters that it stands for.
asciiToUpper :: Text -> Text
asciiToUpper = T.map $ \c -> if Char.isAsciiLower c then Char.toUpper c else c

-- Split on commas, but not escaped commas.
splitOnCommas :: Text -> [Text]
splitOnCommas = map T.pack . go [] . T.unpack
  where
    go :: String -> String -> [String]
    go acc = \case
      [] -> [reverse acc]
      '\\' : '\\' : rest -> go ('\\' : '\\' : acc) rest
      '\\' : ',' : rest -> go (',' : '\\' : acc) rest
      ',' : rest -> reverse acc : go [] rest
      c : rest -> go (c : acc) rest

propertyTypeSetP ::
  (Ord propertyType, IsPropertyType propertyType) =>
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (Set propertyType)
propertyTypeSetP = fmap S.fromList . propertyTypeListP

propertyTypeSetB ::
  (IsPropertyType propertyType) =>
  Set propertyType ->
  ContentLineValue
propertyTypeSetB = propertyTypeListB . S.toList

-- | A list of TEXT values that the grammar requires at least one value of.
--
-- An empty value is a list of one empty text.
--
-- [section 3.8.1.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.2)
--
-- @
-- categories = "CATEGORIES" catparam ":" text *("," text)
--              CRLF
-- @
textListP ::
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (NonEmpty Text)
textListP clv =
  case splitOnCommas (contentLineValueRaw clv) of
    [] -> unfixableError PropertyTypeParseErrorEmptyList
    raw : raws -> mapM (\r -> typedPropertyTypeP (clv {contentLineValueRaw = r})) (raw :| raws)

-- | A list of at least one value of a type other than TEXT.
--
-- A value that does not parse is omitted, as a fixable error, unless that
-- leaves no value.
--
-- This does not look at the VALUE or the TZID, because those are about the whole
-- list.
--
-- [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
--
-- @
-- Some properties and parameters allow a list of values.  Values in a
-- list of values MUST be separated by a COMMA character.
-- @
valueListP ::
  forall propertyType.
  (IsPropertyType propertyType) =>
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (NonEmpty propertyType)
valueListP clv = do
  writtenValues <- infallible $ splitValueList (contentLineValueRaw clv)
  let valueP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void (Either (Text, PropertyTypeParseError) propertyType)
      valueP written = do
        let parser = propertyTypeP (mkSimpleContentLineValue written)
        case runConformLenient parser of
          Left err -> pure $ Left (written, err)
          Right _ -> Right <$> parser
  (unparseable, parsed) <- partitionEithers <$> mapM valueP writtenValues
  case NE.nonEmpty parsed of
    Nothing -> unfixableError $ maybe PropertyTypeParseErrorEmptyList snd (listToMaybe unparseable)
    Just values -> do
      infallible $ reportUnparseableValuesOmitted unparseable
      pure values

-- | Split a list of values of a type other than TEXT at its commas.
--
-- An escaped comma separates two values too, as a fixable error, because none
-- of these types has a value with a comma in it, or an escape.
--
-- [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
--
-- @
-- Some properties and parameters allow a list of values.  Values in a
-- list of values MUST be separated by a COMMA character.
-- @
--
-- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- No additional content value encoding (i.e., BACKSLASH character
-- encoding, see Section 3.3.11) is defined for this value type.
-- @
splitValueList :: Text -> Conform Void PropertyTypeFixableError Void [Text]
splitValueList raw = do
  when ("\\," `T.isInfixOf` raw) $ emitFixableError $ PropertyTypeFixableErrorEscapedListSeparator raw
  pure $ if T.null raw then [] else T.splitOn "," (T.replace "\\," "," raw)

-- | Report each value that is left out of a list because it did not parse.
reportUnparseableValuesOmitted :: [(Text, PropertyTypeParseError)] -> Conform Void PropertyTypeFixableError Void ()
reportUnparseableValuesOmitted = mapM_ $ emitFixableError . uncurry PropertyTypeFixableErrorUnparseableValueOmitted

propertyTypeNonEmptyB ::
  (IsPropertyType propertyType) =>
  NonEmpty propertyType ->
  ContentLineValue
propertyTypeNonEmptyB = propertyTypeListB . NE.toList

-- | Not in validity-containers.
instance (Ord a, Validity a) => Validity (NESet a) where
  validate = validateNESet

{-# ANN validateNESet ("DisableMutations" :: String) #-}
validateNESet :: (Ord a, Validity a) => NESet a -> Validation
-- [allow:HsValidateExtendsGeneric] NESet has no Generic instance, and its
-- invariants are those of the Set it holds.
validateNESet = validate . NES.toSet

propertyTypeNESetP ::
  (Ord propertyType, IsPropertyType propertyType) =>
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (NESet propertyType)
propertyTypeNESetP = fmap NES.fromList . valueListP

propertyTypeNESetB ::
  (IsPropertyType propertyType) =>
  NESet propertyType ->
  ContentLineValue
propertyTypeNESetB = propertyTypeNonEmptyB . NES.toList

-- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
--
-- @
-- valuetypeparam = "VALUE" "=" valuetype
-- @
typedPropertyTypeP ::
  forall propertyType.
  (IsPropertyType propertyType) =>
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void propertyType
typedPropertyTypeP clv = do
  propertyTypeValueTypeP (propertyTypeValueType (Proxy :: Proxy propertyType)) clv
  propertyTypeP clv

-- | Refuse a value that says that it has another value type than this one
--
-- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
--
-- @
-- valuetypeparam = "VALUE" "=" valuetype
-- @
propertyTypeValueTypeP ::
  ValueDataType ->
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void ()
propertyTypeValueTypeP expected clv = do
  mValueDataType <-
    propertyTypeParameterP $
      optionalParam (contentLineValueParams clv)
  forM_ mValueDataType $ \actual ->
    when (actual /= expected) $
      unfixableError $
        PropertyTypeParseErrorUnexpectedValueType actual expected

propertyTypeParameterP ::
  Conform ParameterParseError ParameterParseFixableError Void param ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void param
propertyTypeParameterP = conformMapAll PropertyTypeParseErrorParameter PropertyTypeFixableErrorParameter id

-- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
--
-- @
-- valuetypeparam = "VALUE" "=" valuetype
-- @
typedPropertyTypeB ::
  forall propertyType.
  (IsPropertyType propertyType) =>
  propertyType ->
  ContentLineValue
typedPropertyTypeB =
  insertParam (propertyTypeValueType (Proxy :: Proxy propertyType))
    . propertyTypeB

-- | Escape 'Text'
--
-- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
--
-- @
-- ; \\ encodes \, \N or \n encodes newline
-- ; \; encodes ;, \, encodes ,
-- @
-- | A TEXT value holds no CONTROL character but HTAB, and the LF that it
-- escapes.
--
-- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
--
-- @
--     TSAFE-CHAR = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-5B /
--                  %x5D-7E / NON-US-ASCII
--        ; Any character except CONTROLs not needed by the current
--        ; character set, DQUOTE, ";", ":", "\", ","
-- @
{-# ANN validateTextValue ("DisableMutations" :: String) #-}
validateTextValue :: Text -> Validation
validateTextValue t =
  decorateText t $ \c ->
    declare "The character can be part of a TEXT value" $
      c == '\t' || c == '\n' || not (Char.ord c < 0x20 || c == '\DEL')

escapeText :: Text -> Text
escapeText = T.concatMap go
  where
    -- FIXME this could probably go a LOT faster but we need to benchmark it
    go = \case
      '\n' -> "\\n"
      ',' -> "\\,"
      ';' -> "\\;"
      '\\' -> "\\\\"
      c -> T.singleton c

-- | Parse a single TEXT, reporting backslashes that do not start an escape,
-- and separators that are not escaped
--
-- A backslash in front of a double quote or a colon is omitted, because that is
-- most likely an escape by mistake.
-- Any other backslash that does not start an escape is kept, because it may well
-- be part of the text, as in a Windows path, and omitting it would lose that.
--
-- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
--
-- @
-- text       = *(TSAFE-CHAR / ":" / DQUOTE / ESCAPED-CHAR)
--    ; Folded according to description above
--
-- ESCAPED-CHAR = ("\\" / "\;" / "\," / "\N" / "\n")
--    ; \\ encodes \, \N or \n encodes newline
--    ; \; encodes ;, \, encodes ,
--
-- TSAFE-CHAR = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-5B /
--              %x5D-7E / NON-US-ASCII
--    ; Any character except CONTROLs not needed by the current
--    ; character set, DQUOTE, ";", ":", "\", ","
-- @
--
-- @
-- However, a COLON character
-- in a "TEXT" property value SHALL NOT be escaped with a BACKSLASH
-- character.
-- @
parseText :: Text -> Conform Void PropertyTypeFixableError Void Text
parseText t = do
  when (hasUndefinedEscape t) $ emitFixableError $ PropertyTypeFixableErrorUndefinedEscape t
  when (hasUnescapedSeparator t) $ emitFixableError $ PropertyTypeFixableErrorUnescapedSeparator t
  -- FIXME this could probably go a LOT faster
  let unEscape :: String -> String
      unEscape = \case
        [] -> []
        '\\' : 'n' : rest -> '\n' : unEscape rest
        '\\' : 'N' : rest -> '\n' : unEscape rest
        '\\' : c : rest
          | c `elem` ("\\;,\":" :: String) -> c : unEscape rest
          | otherwise -> '\\' : c : unEscape rest
        c : rest -> c : unEscape rest
  pure $ T.pack $ unEscape $ T.unpack t

hasUndefinedEscape :: Text -> Bool
hasUndefinedEscape = go . T.unpack
  where
    go :: String -> Bool
    go = \case
      [] -> False
      ['\\'] -> True
      '\\' : c : rest -> c `notElem` ("\\;,Nn" :: String) || go rest
      _ : rest -> go rest

hasUnescapedSeparator :: Text -> Bool
hasUnescapedSeparator = go . T.unpack
  where
    go :: String -> Bool
    go = \case
      [] -> False
      '\\' : _ : rest -> go rest
      c : rest -> c `elem` (",;" :: String) || go rest

proxyOf :: a -> Proxy a
proxyOf !_ = Proxy

-- Whether the time library accepts surrounding whitespace makes no difference,
-- because there is none left by then.
{-# ANN parseTimeStr ("DisableMutation: BoolLit" :: String) #-}
parseTimeStr :: (Time.ParseTime t) => String -> String -> Conform PropertyTypeParseError PropertyTypeFixableError void t
parseTimeStr formatStr s = do
  value <- T.unpack <$> infallible (ignoreSurroundingWhitespace (T.pack s))
  let unparseable = unfixableError $ PropertyTypeParseErrorTimeStr formatStr s
  case value of
    -- The time library also reads a year with a sign.
    c : _ | Char.isDigit c -> maybe unparseable pure (Time.parseTimeM False Time.defaultTimeLocale formatStr value)
    _ -> unparseable

ignoreSurroundingWhitespace :: Text -> Conform Void PropertyTypeFixableError Void Text
ignoreSurroundingWhitespace t = do
  let stripped = T.strip t
  when (stripped /= t) $ emitFixableError $ PropertyTypeFixableErrorWhitespaceAroundValue t
  pure stripped
