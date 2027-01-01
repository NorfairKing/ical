{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The properties that a component has no field for.
--
-- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- Value Type:  The default value type is TEXT.  The value type can be
--    set to any value type.
-- @
module ICal.Property.Other
  ( OtherProperty (..),
    OtherPropertyValue (..),
    otherPropertyP,
    otherPropertyB,
    otherPropertyTimeZoneIdentifierParams,
    otherPropertyValueType,
    valueTypeParameterNames,
    knownParameterParsers,
  )
where

import Conformance
import Control.DeepSeq
import Data.Either (isRight)
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe)
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import Data.Validity
import Data.Validity.Text (decorateText)
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.Parameter.Known
import ICal.Property (UID (..))
import ICal.PropertyType
import ICal.Repair

-- | A property that a component has no field for.
data OtherProperty = OtherProperty
  { otherPropertyValue :: !OtherPropertyValue,
    -- | The parameters other than those that the value takes, such as VALUE,
    -- or the TZID of a date-time.
    --
    -- Any of them can occur more than once, also one that ical knows.
    --
    -- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
    --
    -- @
    -- x-prop = x-name *(";" icalparameter) ":" value CRLF
    -- @
    otherPropertyParameters :: !(Map ParamName (NonEmpty (NonEmpty ParamValue)))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity OtherProperty where
  validate = validateOtherProperty

{-# ANN validateOtherProperty ("DisableMutations" :: String) #-}
validateOtherProperty :: OtherProperty -> Validation
validateOtherProperty otherProperty@OtherProperty {..} =
  mconcat
    [ genericValidate otherProperty,
      declare "The parameters do not include those that the value takes" $
        M.disjoint otherPropertyParameters (contentLineValueParams (otherPropertyValueB otherPropertyValue)),
      declare "The parameters do not include those that the value type reads" $
        S.disjoint (M.keysSet otherPropertyParameters) (valueTypeParameterNames (otherPropertyValueType otherPropertyValue)),
      declare "The parameters do not include VALUE" $
        M.notMember (parameterName (Proxy :: Proxy ValueDataType)) otherPropertyParameters,
      decorateList (paramList otherPropertyParameters) $ \(name, values) ->
        declare "A parameter that ical knows has values that its grammar allows" $
          maybe True (\parser -> isRight (runConformStrict (parser values))) (M.lookup name knownParameterParsers)
    ]

instance NFData OtherProperty

-- | The value of a property that a component has no field for, of the value
-- type that its VALUE parameter gives.
--
-- DATE, DATE-TIME, DURATION, FLOAT, INTEGER, PERIOD and TIME hold a list of
-- values, because those are the value types whose definition describes one, for
-- properties that permit it, except for TEXT.
--
-- A TEXT is a single value here, although some properties have a list of them.
-- Many programs forget to escape a comma, so splitting a TEXT at its commas
-- would often take one text for several.
data OtherPropertyValue
  = OtherPropertyValueBinary !Binary
  | OtherPropertyValueBoolean !Bool
  | OtherPropertyValueCalendarAddress !CalAddress
  | OtherPropertyValueDate !(NonEmpty Date)
  | OtherPropertyValueDateTime !(NonEmpty DateTime)
  | OtherPropertyValueDuration !(NonEmpty Duration)
  | OtherPropertyValueFloat !(NonEmpty FloatingPoint)
  | OtherPropertyValueInteger !(NonEmpty Int32)
  | OtherPropertyValuePeriod !(NonEmpty Period)
  | OtherPropertyValueRecur !RecurrenceRule
  | OtherPropertyValueText !Text
  | OtherPropertyValueTime !(NonEmpty Time)
  | OtherPropertyValueURI !URI
  | OtherPropertyValueUTCOffset !UTCOffset
  | OtherPropertyValueUID !UID
  | OtherPropertyValueXMLReference !XMLReference
  | -- | A value type that ical does not know.
    --
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- Applications MUST preserve the value data for x-name and iana-
    -- token values that they don't recognize without attempting to
    -- interpret or parse the value data.
    -- @
    OtherPropertyValueOther
      -- | The value type, as the VALUE parameter gives it
      !ParamValue
      -- | The value data
      !Text
  deriving (Show, Eq, Ord, Generic)

instance Validity OtherPropertyValue where
  validate = validateOtherPropertyValue

{-# ANN validateOtherPropertyValue ("DisableMutations" :: String) #-}
validateOtherPropertyValue :: OtherPropertyValue -> Validation
validateOtherPropertyValue value =
  mconcat
    [ genericValidate value,
      case value of
        OtherPropertyValueOther valueType raw ->
          mconcat
            [ declare "The value type is not one that ical knows" $
                either (const False) isValueDataTypeOther $
                  runConformStrict (parameterP valueType :: Conform ParameterParseError ParameterParseFixableError Void ValueDataType),
              decorateText raw validateValueChar
            ]
        OtherPropertyValueBinary _ -> valid
        OtherPropertyValueBoolean _ -> valid
        OtherPropertyValueCalendarAddress _ -> valid
        OtherPropertyValueDate _ -> valid
        OtherPropertyValueDateTime dateTimes -> validateDateTimesTimeZone dateTimes
        OtherPropertyValueDuration _ -> valid
        OtherPropertyValueFloat _ -> valid
        OtherPropertyValueInteger _ -> valid
        OtherPropertyValuePeriod periods -> validatePeriodsTimeZone periods
        OtherPropertyValueRecur _ -> valid
        OtherPropertyValueText t -> validateTextValue t
        OtherPropertyValueTime times -> validateTimesTimeZone times
        OtherPropertyValueURI _ -> valid
        OtherPropertyValueUTCOffset _ -> valid
        OtherPropertyValueUID _ -> valid
        OtherPropertyValueXMLReference _ -> valid
    ]

instance NFData OtherPropertyValue

-- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- iana-prop = iana-token *(";" icalparameter) ":" value CRLF
-- @
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
--
-- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
--
-- @
-- icalparameter = altrepparam       ; Alternate text representation
-- [...]
-- other-param   = (iana-param / x-param)
--
-- iana-param  = iana-token "=" param-value *("," param-value)
-- ; Some other IANA-registered iCalendar parameter.
--
-- x-param     = x-name "=" param-value *("," param-value)
-- ; A non-standard, experimental parameter.
-- @
--
-- Needs an erratum: The prose allows only IANA, non-standard and language
-- parameters on a non-standard property, but the grammar allows any.
-- We follow the grammar, and accept any.
-- Issue: https://github.com/NorfairKing/ical/issues/239
-- Erratum: not submitted yet
--
-- Some value types describe a list of values, as DATE does.
-- Whether an unknown property permits one is unknown, so a list is accepted.
--
-- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- Description:  If the property permits, multiple "date" values are
--    specified as a COMMA-separated list of values.
-- @
otherPropertyP ::
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void OtherProperty
otherPropertyP clv = do
  mValueType <-
    conformMapAll PropertyTypeParseErrorParameter PropertyTypeFixableErrorParameter id $
      optionalParam (contentLineValueParams clv)
  -- This leaves out the VALUE parameter, which was just read, to not report what
  -- is wrong with it again for each value of a list.
  let listClv = clv {contentLineValueParams = M.delete (parameterName (Proxy :: Proxy ValueDataType)) (contentLineValueParams clv)}
  otherPropertyValue <- case fromMaybe ValueDataTypeText mValueType of
    ValueDataTypeBinary -> OtherPropertyValueBinary <$> propertyTypeP clv
    ValueDataTypeBoolean -> OtherPropertyValueBoolean <$> propertyTypeP clv
    ValueDataTypeCalendarAddress -> OtherPropertyValueCalendarAddress <$> propertyTypeP clv
    ValueDataTypeDate -> OtherPropertyValueDate <$> (infallible (withoutTimeZoneIdentifierP listClv) >>= propertyTypeNonEmptyP)
    ValueDataTypeDateTime -> OtherPropertyValueDateTime <$> dateTimeListP listClv
    ValueDataTypeDuration -> OtherPropertyValueDuration <$> propertyTypeNonEmptyP listClv
    ValueDataTypeFloat -> OtherPropertyValueFloat <$> propertyTypeNonEmptyP listClv
    ValueDataTypeInteger -> OtherPropertyValueInteger <$> propertyTypeNonEmptyP listClv
    ValueDataTypePeriod -> OtherPropertyValuePeriod <$> periodsP listClv
    ValueDataTypeRecur -> OtherPropertyValueRecur <$> propertyTypeP clv
    ValueDataTypeText -> OtherPropertyValueText <$> propertyTypeP clv
    ValueDataTypeTime -> OtherPropertyValueTime <$> timesP listClv
    ValueDataTypeURI -> OtherPropertyValueURI <$> propertyTypeP clv
    ValueDataTypeUTCOffset -> OtherPropertyValueUTCOffset <$> propertyTypeP clv
    ValueDataTypeUID -> OtherPropertyValueUID <$> propertyTypeP clv
    ValueDataTypeXMLReference -> OtherPropertyValueXMLReference <$> propertyTypeP clv
    ValueDataTypeOther valueType -> pure $ OtherPropertyValueOther valueType (contentLineValueRaw clv)
  let taken =
        S.insert
          (parameterName (Proxy :: Proxy ValueDataType))
          (valueTypeParameterNames (otherPropertyValueType otherPropertyValue))
  otherPropertyParameters <-
    conformMapAll PropertyTypeParseErrorParameter PropertyTypeFixableErrorParameter id $
      M.traverseMaybeWithKey knownParameterOccurrencesFixP (M.withoutKeys (contentLineValueParams clv) taken)
  pure OtherProperty {..}

-- | Fix each occurrence of a parameter on its own.
--
-- The result is nothing when that omits every occurrence.
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
knownParameterOccurrencesFixP ::
  ParamName ->
  NonEmpty (NonEmpty ParamValue) ->
  Conform ParameterParseError ParameterParseFixableError Void (Maybe (NonEmpty (NonEmpty ParamValue)))
knownParameterOccurrencesFixP name occurrences = do
  parsable <-
    infallible $
      occurrencesInsteadOfListP name occurrences >>= withoutUnparsableOccurrencesP name
  NE.nonEmpty . catMaybes <$> traverse (knownParameterFixP name) (NE.toList parsable)

-- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- iana-prop = iana-token *(";" icalparameter) ":" value CRLF
-- @
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
--
-- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
--
-- @
-- icalparameter = altrepparam       ; Alternate text representation
-- [...]
-- other-param   = (iana-param / x-param)
--
-- iana-param  = iana-token "=" param-value *("," param-value)
-- ; Some other IANA-registered iCalendar parameter.
--
-- x-param     = x-name "=" param-value *("," param-value)
-- ; A non-standard, experimental parameter.
-- @
otherPropertyB :: OtherProperty -> ContentLineValue
otherPropertyB OtherProperty {..} =
  let value = otherPropertyValueB otherPropertyValue
   in value {contentLineValueParams = M.union (contentLineValueParams value) otherPropertyParameters}

-- | TEXT is the default value type, so its value goes without a VALUE
-- parameter.
--
-- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- iana-prop = iana-token *(";" icalparameter) ":" value CRLF
-- @
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
otherPropertyValueB :: OtherPropertyValue -> ContentLineValue
otherPropertyValueB = \case
  OtherPropertyValueBinary v -> typedPropertyTypeB v
  OtherPropertyValueBoolean v -> typedPropertyTypeB v
  OtherPropertyValueCalendarAddress v -> typedPropertyTypeB v
  OtherPropertyValueDate vs -> otherPropertyValuesB vs
  OtherPropertyValueDateTime vs -> otherPropertyValuesB vs
  OtherPropertyValueDuration vs -> otherPropertyValuesB vs
  OtherPropertyValueFloat vs -> otherPropertyValuesB vs
  OtherPropertyValueInteger vs -> otherPropertyValuesB vs
  OtherPropertyValuePeriod vs -> otherPropertyValuesB vs
  OtherPropertyValueRecur v -> typedPropertyTypeB v
  OtherPropertyValueText v -> propertyTypeB v
  OtherPropertyValueTime vs -> otherPropertyValuesB vs
  OtherPropertyValueURI v -> typedPropertyTypeB v
  OtherPropertyValueUTCOffset v -> typedPropertyTypeB v
  OtherPropertyValueUID v -> typedPropertyTypeB v
  OtherPropertyValueXMLReference v -> typedPropertyTypeB v
  OtherPropertyValueOther valueType raw ->
    ContentLineValue
      { contentLineValueParams = M.singleton (parameterName (Proxy :: Proxy ValueDataType)) (pure (pure valueType)),
        contentLineValueRaw = raw
      }

-- | Render a list of values with their value type.
--
-- [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
--
-- @
-- Some properties and parameters allow a list of values.  Values in a
-- list of values MUST be separated by a COMMA character.
-- @
--
-- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- iana-prop = iana-token *(";" icalparameter) ":" value CRLF
-- @
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
otherPropertyValuesB ::
  forall propertyType.
  (IsPropertyType propertyType) =>
  NonEmpty propertyType ->
  ContentLineValue
otherPropertyValuesB =
  insertParam (propertyTypeValueType (Proxy :: Proxy propertyType))
    . propertyTypeNonEmptyB

-- | The time zone that the values of a property are in, if any
otherPropertyTimeZoneIdentifierParams :: OtherProperty -> Set TimeZoneIdentifierParam
otherPropertyTimeZoneIdentifierParams otherProperty = case otherPropertyValue otherProperty of
  OtherPropertyValueDateTime dateTimes -> foldMap dateTimeTimeZoneIdentifierParams dateTimes
  OtherPropertyValueTime times -> foldMap timeTimeZoneIdentifierParams times
  OtherPropertyValueBinary _ -> S.empty
  OtherPropertyValueBoolean _ -> S.empty
  OtherPropertyValueCalendarAddress _ -> S.empty
  OtherPropertyValueDate _ -> S.empty
  OtherPropertyValueDuration _ -> S.empty
  OtherPropertyValueFloat _ -> S.empty
  OtherPropertyValueInteger _ -> S.empty
  OtherPropertyValuePeriod periods -> foldMap periodTimeZoneIdentifierParams periods
  OtherPropertyValueRecur _ -> S.empty
  OtherPropertyValueText _ -> S.empty
  OtherPropertyValueURI _ -> S.empty
  OtherPropertyValueUTCOffset _ -> S.empty
  OtherPropertyValueUID _ -> S.empty
  OtherPropertyValueXMLReference _ -> S.empty
  OtherPropertyValueOther _ _ -> S.empty

-- | The parameters that parsing a value of this value type reads, even where
-- the value renders none of them, such as the TZID of a floating date-time.
valueTypeParameterNames :: ValueDataType -> Set ParamName
valueTypeParameterNames = \case
  ValueDataTypeBinary -> S.singleton (parameterName (Proxy :: Proxy Encoding))
  ValueDataTypeDateTime -> S.singleton (parameterName (Proxy :: Proxy TimeZoneIdentifierParam))
  ValueDataTypeTime -> S.singleton (parameterName (Proxy :: Proxy TimeZoneIdentifierParam))
  ValueDataTypePeriod -> S.singleton (parameterName (Proxy :: Proxy TimeZoneIdentifierParam))
  ValueDataTypeBoolean -> S.empty
  ValueDataTypeCalendarAddress -> S.empty
  ValueDataTypeDate -> S.singleton (parameterName (Proxy :: Proxy TimeZoneIdentifierParam))
  ValueDataTypeDuration -> S.empty
  ValueDataTypeFloat -> S.empty
  ValueDataTypeInteger -> S.empty
  ValueDataTypeRecur -> S.empty
  ValueDataTypeText -> S.empty
  ValueDataTypeURI -> S.empty
  ValueDataTypeUTCOffset -> S.empty
  ValueDataTypeUID -> S.empty
  ValueDataTypeXMLReference -> S.empty
  ValueDataTypeOther _ -> S.empty

otherPropertyValueType :: OtherPropertyValue -> ValueDataType
otherPropertyValueType = \case
  OtherPropertyValueBinary _ -> ValueDataTypeBinary
  OtherPropertyValueBoolean _ -> ValueDataTypeBoolean
  OtherPropertyValueCalendarAddress _ -> ValueDataTypeCalendarAddress
  OtherPropertyValueDate _ -> ValueDataTypeDate
  OtherPropertyValueDateTime _ -> ValueDataTypeDateTime
  OtherPropertyValueDuration _ -> ValueDataTypeDuration
  OtherPropertyValueFloat _ -> ValueDataTypeFloat
  OtherPropertyValueInteger _ -> ValueDataTypeInteger
  OtherPropertyValuePeriod _ -> ValueDataTypePeriod
  OtherPropertyValueRecur _ -> ValueDataTypeRecur
  OtherPropertyValueText _ -> ValueDataTypeText
  OtherPropertyValueTime _ -> ValueDataTypeTime
  OtherPropertyValueURI _ -> ValueDataTypeURI
  OtherPropertyValueUTCOffset _ -> ValueDataTypeUTCOffset
  OtherPropertyValueUID _ -> ValueDataTypeUID
  OtherPropertyValueXMLReference _ -> ValueDataTypeXMLReference
  OtherPropertyValueOther valueType _ -> ValueDataTypeOther valueType
