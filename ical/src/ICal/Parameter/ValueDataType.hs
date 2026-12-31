{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.Parameter.ValueDataType where

import Control.DeepSeq
import Data.Proxy
import Data.Validity
import Data.Validity.Time ()
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter.Class

-- | Value Data Type
--
-- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
--
-- @
-- Parameter Name:  VALUE
--
-- Purpose:  To explicitly specify the value type format for a property
--    value.
--
-- Format Definition:  This property parameter is defined by the
--    following notation:
--
--     valuetypeparam = "VALUE" "=" valuetype
--
--     valuetype  = ("BINARY"
--                / "BOOLEAN"
--                / "CAL-ADDRESS"
--                / "DATE"
--                / "DATE-TIME"
--                / "DURATION"
--                / "FLOAT"
--                / "INTEGER"
--                / "PERIOD"
--                / "RECUR"
--                / "TEXT"
--                / "TIME"
--                / "URI"
--                / "UTC-OFFSET"
--                / x-name
--                ; Some experimental iCalendar value type.
--                / iana-token)
--                ; Some other IANA-registered iCalendar value type.
--
-- Description:  This parameter specifies the value type and format of
--    the property value.  The property values MUST be of a single value
--    type.  For example, a "RDATE" property cannot have a combination
--    of DATE-TIME and TIME value types.
--
--    If the property's value is the default value type, then this
--    parameter need not be specified.  However, if the property's
--    default value type is overridden by some other allowable value
--    type, then this parameter MUST be specified.
--
--    Applications MUST preserve the value data for x-name and iana-
--    token values that they don't recognize without attempting to
--    interpret or parse the value data.
-- @
--
-- [section 7 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-7)
--
-- @
-- This specification defines the following new value types to be used
-- with the VALUE property parameter:
--
-- UID:  VALUE=UID indicates that the associated value is the UID for a
--    component.
--
-- XML-REFERENCE:  VALUE=XML-REFERENCE indicates that the associated
--    value references an associated XML artifact and is a URI with an
--    XPointer anchor value.  The XPointer is defined in
--    [W3C.WD-xptr-xpointer-20021219], and its use as an anchor is
--    defined in [W3C.REC-xptr-framework-20030325].
-- @
--
-- [check:tag KnownValueDataTypes] A new value type needs a case in
-- 'valueDataTypeFromParamValue', an entry in 'knownValueDataTypes' and a
-- case in the generator of 'ValueDataType'.
data ValueDataType
  = -- | Binary data
    --
    -- [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
    --
    -- @
    -- This value type is used to identify properties that contain
    -- a character encoding of inline binary data.
    -- @
    ValueDataTypeBinary
  | -- | A boolean
    --
    -- [section 3.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.2)
    --
    -- @
    -- This value type is used to identify properties that contain
    -- either a "TRUE" or "FALSE" Boolean value.
    -- @
    ValueDataTypeBoolean
  | -- | The address of a calendar user
    --
    -- [section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
    --
    -- @
    -- This value type is used to identify properties that contain
    -- a calendar user address.
    -- @
    ValueDataTypeCalendarAddress
  | -- | A date
    --
    -- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
    --
    -- @
    -- This value type is used to identify values that contain a
    -- calendar date.
    -- @
    ValueDataTypeDate
  | -- | A date with a time
    --
    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- This value type is used to identify values that specify a
    -- precise calendar date and time of day.
    -- @
    ValueDataTypeDateTime
  | -- | A duration
    --
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- This value type is used to identify properties that contain
    -- a duration of time.
    -- @
    ValueDataTypeDuration
  | -- | A real number
    --
    -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
    --
    -- @
    -- This value type is used to identify properties that contain
    -- a real-number value.
    -- @
    ValueDataTypeFloat
  | -- | An integer
    --
    -- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
    --
    -- @
    -- This value type is used to identify properties that contain
    -- a signed integer value.
    -- @
    ValueDataTypeInteger
  | -- | A period of time
    --
    -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
    --
    -- @
    -- This value type is used to identify values that contain a
    -- precise period of time.
    -- @
    ValueDataTypePeriod
  | -- | A recurrence rule
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- This value type is used to identify properties that contain
    -- a recurrence rule specification.
    -- @
    ValueDataTypeRecur
  | -- | Text
    --
    -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
    --
    -- @
    -- This value type is used to identify values that contain
    -- human-readable text.
    -- @
    ValueDataTypeText
  | -- | A time of day
    --
    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- This value type is used to identify values that contain a
    -- time of day.
    -- @
    ValueDataTypeTime
  | -- | A URI
    --
    -- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
    --
    -- @
    -- This value type is used to identify values that contain a
    -- uniform resource identifier (URI) type of reference to the
    -- property value.
    -- @
    ValueDataTypeURI
  | -- | An offset from UTC
    --
    -- [section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
    --
    -- @
    -- This value type is used to identify properties that contain
    -- an offset from UTC to local time.
    -- @
    ValueDataTypeUTCOffset
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 7](https://datatracker.ietf.org/doc/html/rfc9253#section-7)
    --
    -- @
    -- UID:  VALUE=UID indicates that the associated value is the UID for a
    --    component.
    -- @
    ValueDataTypeUID
  | -- | From RFC 9253
    --
    -- [RFC 9253 section 7](https://datatracker.ietf.org/doc/html/rfc9253#section-7)
    --
    -- @
    -- XML-REFERENCE:  VALUE=XML-REFERENCE indicates that the associated
    --    value references an associated XML artifact and is a URI with an
    --    XPointer anchor value.
    -- @
    ValueDataTypeXMLReference
  | -- | Other value type
    --
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- Applications MUST preserve the value data for x-name and iana-
    -- token values that they don't recognize without attempting to
    -- interpret or parse the value data.
    -- @
    ValueDataTypeOther !ParamValue
  deriving stock (Show, Eq, Ord, Generic)

instance Validity ValueDataType where
  validate = validateValueDataType

{-# ANN validateValueDataType ("DisableMutations" :: String) #-}
validateValueDataType :: ValueDataType -> Validation
validateValueDataType vdt =
  mconcat
    [ genericValidate vdt,
      case vdt of
        ValueDataTypeOther pv ->
          validateOtherToken (map parameterB knownValueDataTypes) pv
        ValueDataTypeBinary -> valid
        ValueDataTypeBoolean -> valid
        ValueDataTypeCalendarAddress -> valid
        ValueDataTypeDate -> valid
        ValueDataTypeDateTime -> valid
        ValueDataTypeDuration -> valid
        ValueDataTypeFloat -> valid
        ValueDataTypeInteger -> valid
        ValueDataTypePeriod -> valid
        ValueDataTypeRecur -> valid
        ValueDataTypeText -> valid
        ValueDataTypeTime -> valid
        ValueDataTypeURI -> valid
        ValueDataTypeUTCOffset -> valid
        ValueDataTypeUID -> valid
        ValueDataTypeXMLReference -> valid
    ]

instance NFData ValueDataType

instance IsParameter ValueDataType where
  parameterName Proxy = "VALUE"

  -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
  --
  -- @
  -- valuetypeparam = "VALUE" "=" valuetype
  -- @
  --
  -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
  --
  -- @
  -- valuetypeparam = "VALUE" "=" valuetype
  --
  -- valuetype  = ("BINARY"
  --            / "BOOLEAN"
  --            / "CAL-ADDRESS"
  --            / "DATE"
  --            / "DATE-TIME"
  --            / "DURATION"
  --            / "FLOAT"
  --            / "INTEGER"
  --            / "PERIOD"
  --            / "RECUR"
  --            / "TEXT"
  --            / "TIME"
  --            / "URI"
  --            / "UTC-OFFSET"
  --            / x-name
  --            ; Some experimental iCalendar value type.
  --            / iana-token)
  --            ; Some other IANA-registered iCalendar value type.
  -- @
  parameterP = validUnquotedParameterP valueDataTypeFromParamValue

  -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
  --
  -- @
  -- valuetypeparam = "VALUE" "=" valuetype
  --
  -- valuetype  = ("BINARY"
  --            / "BOOLEAN"
  --            / "CAL-ADDRESS"
  --            / "DATE"
  --            / "DATE-TIME"
  --            / "DURATION"
  --            / "FLOAT"
  --            / "INTEGER"
  --            / "PERIOD"
  --            / "RECUR"
  --            / "TEXT"
  --            / "TIME"
  --            / "URI"
  --            / "UTC-OFFSET"
  --            / x-name
  --            ; Some experimental iCalendar value type.
  --            / iana-token)
  --            ; Some other IANA-registered iCalendar value type.
  -- @
  parameterB = \case
    ValueDataTypeBinary -> "BINARY"
    ValueDataTypeBoolean -> "BOOLEAN"
    ValueDataTypeCalendarAddress -> "CAL-ADDRESS"
    ValueDataTypeDate -> "DATE"
    ValueDataTypeDateTime -> "DATE-TIME"
    ValueDataTypeDuration -> "DURATION"
    ValueDataTypeFloat -> "FLOAT"
    ValueDataTypeInteger -> "INTEGER"
    ValueDataTypePeriod -> "PERIOD"
    ValueDataTypeRecur -> "RECUR"
    ValueDataTypeText -> "TEXT"
    ValueDataTypeTime -> "TIME"
    ValueDataTypeURI -> "URI"
    ValueDataTypeUTCOffset -> "UTC-OFFSET"
    ValueDataTypeUID -> "UID"
    ValueDataTypeXMLReference -> "XML-REFERENCE"
    ValueDataTypeOther pv -> pv

-- [check:ref KnownValueDataTypes]
valueDataTypeFromParamValue :: ParamValue -> ValueDataType
valueDataTypeFromParamValue pv = case paramValueCI pv of
  "BINARY" -> ValueDataTypeBinary
  "BOOLEAN" -> ValueDataTypeBoolean
  "CAL-ADDRESS" -> ValueDataTypeCalendarAddress
  "DATE" -> ValueDataTypeDate
  "DATE-TIME" -> ValueDataTypeDateTime
  "DURATION" -> ValueDataTypeDuration
  "FLOAT" -> ValueDataTypeFloat
  "INTEGER" -> ValueDataTypeInteger
  "PERIOD" -> ValueDataTypePeriod
  "RECUR" -> ValueDataTypeRecur
  "TEXT" -> ValueDataTypeText
  "TIME" -> ValueDataTypeTime
  "URI" -> ValueDataTypeURI
  "UTC-OFFSET" -> ValueDataTypeUTCOffset
  "UID" -> ValueDataTypeUID
  "XML-REFERENCE" -> ValueDataTypeXMLReference
  _ -> ValueDataTypeOther pv

-- | The value types that RFC 5545 and RFC 9253 define.
--
-- [RFC 5545 section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
--
-- @
-- valuetypeparam = "VALUE" "=" valuetype
--
-- valuetype  = ("BINARY"
--            / "BOOLEAN"
--            / "CAL-ADDRESS"
--            / "DATE"
--            / "DATE-TIME"
--            / "DURATION"
--            / "FLOAT"
--            / "INTEGER"
--            / "PERIOD"
--            / "RECUR"
--            / "TEXT"
--            / "TIME"
--            / "URI"
--            / "UTC-OFFSET"
--            / x-name
--            ; Some experimental iCalendar value type.
--            / iana-token)
--            ; Some other IANA-registered iCalendar value type.
-- @
--
-- [section 7 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-7)
--
-- @
-- This specification defines the following new value types to be used
-- with the VALUE property parameter:
--
-- UID:  VALUE=UID indicates that the associated value is the UID for a
--    component.
--
-- XML-REFERENCE:  VALUE=XML-REFERENCE indicates that the associated
--    value references an associated XML artifact and is a URI with an
--    XPointer anchor value.  The XPointer is defined in
--    [W3C.WD-xptr-xpointer-20021219], and its use as an anchor is
--    defined in [W3C.REC-xptr-framework-20030325].
-- @
--
-- [check:ref KnownValueDataTypes]
knownValueDataTypes :: [ValueDataType]
knownValueDataTypes =
  [ ValueDataTypeBinary,
    ValueDataTypeBoolean,
    ValueDataTypeCalendarAddress,
    ValueDataTypeDate,
    ValueDataTypeDateTime,
    ValueDataTypeDuration,
    ValueDataTypeFloat,
    ValueDataTypeInteger,
    ValueDataTypePeriod,
    ValueDataTypeRecur,
    ValueDataTypeText,
    ValueDataTypeTime,
    ValueDataTypeURI,
    ValueDataTypeUTCOffset,
    ValueDataTypeUID,
    ValueDataTypeXMLReference
  ]

isValueDataTypeOther :: ValueDataType -> Bool
isValueDataTypeOther = \case
  ValueDataTypeOther _ -> True
  ValueDataTypeBinary -> False
  ValueDataTypeBoolean -> False
  ValueDataTypeCalendarAddress -> False
  ValueDataTypeDate -> False
  ValueDataTypeDateTime -> False
  ValueDataTypeDuration -> False
  ValueDataTypeFloat -> False
  ValueDataTypeInteger -> False
  ValueDataTypePeriod -> False
  ValueDataTypeRecur -> False
  ValueDataTypeText -> False
  ValueDataTypeTime -> False
  ValueDataTypeURI -> False
  ValueDataTypeUTCOffset -> False
  ValueDataTypeUID -> False
  ValueDataTypeXMLReference -> False
