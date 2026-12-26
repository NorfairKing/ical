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
data ValueDataType
  = ValueDataTypeBinary
  | ValueDataTypeBoolean
  | ValueDataTypeCalendarAddress
  | ValueDataTypeDate
  | ValueDataTypeDateTime
  | ValueDataTypeDuration
  | ValueDataTypeFloat
  | ValueDataTypeInteger
  | ValueDataTypePeriod
  | ValueDataTypeRecur
  | ValueDataTypeText
  | ValueDataTypeTime
  | ValueDataTypeURI
  | ValueDataTypeUTCOffset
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

instance Validity ValueDataType

instance NFData ValueDataType

instance IsParameter ValueDataType where
  parameterName Proxy = "VALUE"
  parameterP =
    pure
      . ( \pv -> case paramValueCI pv of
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
            _ -> ValueDataTypeOther pv
        )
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
    ValueDataTypeOther pv -> pv
