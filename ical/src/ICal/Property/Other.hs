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
    traverseOtherPropertyTimeZone,
    otherPropertyValueType,
    valueTypeParameterNames,
    knownParameterParsers,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad (forM_, unless)
import Data.Either (isRight)
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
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
import ICal.Property (UID (..))
import ICal.PropertyType

-- | A property that a component has no field for.
data OtherProperty = OtherProperty
  { otherPropertyValue :: !OtherPropertyValue,
    -- | The parameters other than those that the value takes, such as VALUE,
    -- or the TZID of a date-time.
    otherPropertyParameters :: !(Map ParamName (NonEmpty ParamValue))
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
      decorateList (M.toList otherPropertyParameters) $ \(name, values) ->
        declare "A parameter that ical knows has values that its grammar allows" $
          maybe True (\parser -> isRight (runConformStrict (parser values))) (M.lookup name knownParameterParsers)
    ]

instance NFData OtherProperty

-- | The value of a property that a component has no field for, of the value
-- type that its VALUE parameter gives.
data OtherPropertyValue
  = OtherPropertyValueBinary !Binary
  | OtherPropertyValueBoolean !Bool
  | OtherPropertyValueCalendarAddress !CalAddress
  | OtherPropertyValueDate !Date
  | OtherPropertyValueDateTime !DateTime
  | OtherPropertyValueDuration !Duration
  | OtherPropertyValueFloat !FloatingPoint
  | OtherPropertyValueInteger !Int32
  | OtherPropertyValuePeriod !Period
  | OtherPropertyValueRecur !RecurrenceRule
  | OtherPropertyValueText !Text
  | OtherPropertyValueTime !Time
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
        OtherPropertyValueDateTime _ -> valid
        OtherPropertyValueDuration _ -> valid
        OtherPropertyValueFloat _ -> valid
        OtherPropertyValueInteger _ -> valid
        OtherPropertyValuePeriod _ -> valid
        OtherPropertyValueRecur _ -> valid
        OtherPropertyValueText t -> validateTextValue t
        OtherPropertyValueTime _ -> valid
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
otherPropertyP ::
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void OtherProperty
otherPropertyP clv = do
  mValueType <-
    conformMapAll PropertyTypeParseErrorParameter PropertyTypeFixableErrorParameter id $
      optionalParam (contentLineValueParams clv)
  otherPropertyValue <- case fromMaybe ValueDataTypeText mValueType of
    ValueDataTypeBinary -> OtherPropertyValueBinary <$> propertyTypeP clv
    ValueDataTypeBoolean -> OtherPropertyValueBoolean <$> propertyTypeP clv
    ValueDataTypeCalendarAddress -> OtherPropertyValueCalendarAddress <$> propertyTypeP clv
    ValueDataTypeDate -> OtherPropertyValueDate <$> propertyTypeP clv
    ValueDataTypeDateTime -> OtherPropertyValueDateTime <$> propertyTypeP clv
    ValueDataTypeDuration -> OtherPropertyValueDuration <$> propertyTypeP clv
    ValueDataTypeFloat -> OtherPropertyValueFloat <$> propertyTypeP clv
    ValueDataTypeInteger -> OtherPropertyValueInteger <$> propertyTypeP clv
    ValueDataTypePeriod -> OtherPropertyValuePeriod <$> propertyTypeP clv
    ValueDataTypeRecur -> OtherPropertyValueRecur <$> propertyTypeP clv
    ValueDataTypeText -> OtherPropertyValueText <$> propertyTypeP clv
    ValueDataTypeTime -> OtherPropertyValueTime <$> propertyTypeP clv
    ValueDataTypeURI -> OtherPropertyValueURI <$> propertyTypeP clv
    ValueDataTypeUTCOffset -> OtherPropertyValueUTCOffset <$> propertyTypeP clv
    ValueDataTypeUID -> OtherPropertyValueUID <$> propertyTypeP clv
    ValueDataTypeXMLReference -> OtherPropertyValueXMLReference <$> propertyTypeP clv
    ValueDataTypeOther valueType -> pure $ OtherPropertyValueOther valueType (contentLineValueRaw clv)
  let rendered = M.keysSet (contentLineValueParams (otherPropertyValueB otherPropertyValue))
  let readParameters = valueTypeParameterNames (otherPropertyValueType otherPropertyValue)
  let unused = M.restrictKeys (contentLineValueParams clv) (S.difference readParameters rendered)
  forM_ (M.toList unused) $ \(name, values) ->
    emitFixableError $ PropertyTypeFixableErrorParameterOmitted name values
  let taken = S.insert (parameterName (Proxy :: Proxy ValueDataType)) readParameters
  otherPropertyParameters <-
    conformMapAll PropertyTypeParseErrorParameter PropertyTypeFixableErrorParameter id $
      M.traverseMaybeWithKey knownParameterFixP (M.withoutKeys (contentLineValueParams clv) taken)
  pure OtherProperty {..}

-- | Keep the values of a parameter as they are written if they are valid, and
-- otherwise fix them by the grammar of the parameter, if ical knows it.
-- That can omit the parameter.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- ; Each property defines the specific ABNF for the parameters
-- ; allowed on the property.  Refer to specific properties for
-- ; precise parameter ABNF.
-- [...]
-- param-value   = paramtext / quoted-string
-- @
knownParameterFixP ::
  ParamName ->
  NonEmpty ParamValue ->
  Conform ParameterParseError ParameterParseFixableError Void (Maybe (NonEmpty ParamValue))
knownParameterFixP name values =
  case M.lookup name knownParameterParsers of
    Nothing -> pure (Just values)
    Just parser -> case runConformStrict (parser values) of
      Right _ -> pure (Just values)
      Left _ -> parser values

-- | The parsers of the parameters that 'ICal.Parameter' has a type for, each of
-- which gives back the values that it parsed, rendered again, or nothing when
-- it omits the parameter.
-- A parameter means the same on any property.
--
-- [check:tag KnownParameters] Keep this in sync with the parameters in
-- ICal.Parameter and with the generator of the parameters of an
-- OtherProperty.
knownParameterParsers ::
  Map
    ParamName
    (NonEmpty ParamValue -> Conform ParameterParseError ParameterParseFixableError Void (Maybe (NonEmpty ParamValue)))
knownParameterParsers =
  M.fromList
    [ singleParameterP (Proxy :: Proxy AlternateTextRepresentation),
      singleParameterP (Proxy :: Proxy CommonName),
      singleParameterP (Proxy :: Proxy CalendarUserType),
      listParameterP (Proxy :: Proxy Delegator),
      listParameterP (Proxy :: Proxy Delegatee),
      singleParameterP (Proxy :: Proxy DirectoryEntryReference),
      singleParameterP (Proxy :: Proxy Encoding),
      singleParameterP (Proxy :: Proxy FormatType),
      singleParameterP (Proxy :: Proxy FreeBusyTimeType),
      singleParameterP (Proxy :: Proxy Language),
      listParameterP (Proxy :: Proxy Membership),
      singleParameterP (Proxy :: Proxy ParticipationStatus),
      singleParameterP (Proxy :: Proxy RecurrenceIdentifierRange),
      singleParameterP (Proxy :: Proxy AlarmTriggerRelationship),
      singleParameterP (Proxy :: Proxy RelationshipType),
      singleParameterP (Proxy :: Proxy ParticipationRole),
      singleParameterP (Proxy :: Proxy RSVPExpectation),
      singleParameterP (Proxy :: Proxy SentBy),
      singleParameterP (Proxy :: Proxy TimeZoneIdentifierParam),
      listParameterP (Proxy :: Proxy Display),
      singleParameterP (Proxy :: Proxy Email),
      listParameterP (Proxy :: Proxy Feature),
      singleParameterP (Proxy :: Proxy Label),
      listParameterP (Proxy :: Proxy LinkRelation),
      singleParameterP (Proxy :: Proxy Gap)
    ]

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
singleParameterP ::
  forall param.
  (IsParameter param) =>
  Proxy param ->
  (ParamName, NonEmpty ParamValue -> Conform ParameterParseError ParameterParseFixableError Void (Maybe (NonEmpty ParamValue)))
singleParameterP proxy =
  ( parameterName proxy,
    \values@(value :| rest) -> do
      unless (null rest) $ emitFixableError $ ParameterParseFixableErrorMultipleParametersFound values
      mParameter <- omittableParameterP value
      pure $ (\parameter -> parameterB (parameter :: param) :| []) <$> mParameter
  )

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
listParameterP ::
  forall param.
  (IsParameter param) =>
  Proxy param ->
  (ParamName, NonEmpty ParamValue -> Conform ParameterParseError ParameterParseFixableError Void (Maybe (NonEmpty ParamValue)))
listParameterP proxy =
  ( parameterName proxy,
    fmap Just . traverse (\value -> parameterB <$> (parameterP value :: Conform ParameterParseError ParameterParseFixableError Void param))
  )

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
  OtherPropertyValueDate v -> typedPropertyTypeB v
  OtherPropertyValueDateTime v -> typedPropertyTypeB v
  OtherPropertyValueDuration v -> typedPropertyTypeB v
  OtherPropertyValueFloat v -> typedPropertyTypeB v
  OtherPropertyValueInteger v -> typedPropertyTypeB v
  OtherPropertyValuePeriod v -> typedPropertyTypeB v
  OtherPropertyValueRecur v -> typedPropertyTypeB v
  OtherPropertyValueText v -> propertyTypeB v
  OtherPropertyValueTime v -> typedPropertyTypeB v
  OtherPropertyValueURI v -> typedPropertyTypeB v
  OtherPropertyValueUTCOffset v -> typedPropertyTypeB v
  OtherPropertyValueUID v -> typedPropertyTypeB v
  OtherPropertyValueXMLReference v -> typedPropertyTypeB v
  OtherPropertyValueOther valueType raw ->
    ContentLineValue
      { contentLineValueParams = M.singleton (parameterName (Proxy :: Proxy ValueDataType)) (pure valueType),
        contentLineValueRaw = raw
      }

-- | Visit the time zone of a date-time or time value, which becomes floating
-- when the visit gives no time zone.
traverseOtherPropertyTimeZone ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  OtherProperty ->
  f OtherProperty
traverseOtherPropertyTimeZone visit otherProperty =
  (\value -> otherProperty {otherPropertyValue = value}) <$> case otherPropertyValue otherProperty of
    OtherPropertyValueDateTime dateTime -> OtherPropertyValueDateTime <$> traverseDateTimeTimeZone visit dateTime
    OtherPropertyValueTime time -> OtherPropertyValueTime <$> traverseTimeTimeZone visit time
    value@(OtherPropertyValueBinary _) -> pure value
    value@(OtherPropertyValueBoolean _) -> pure value
    value@(OtherPropertyValueCalendarAddress _) -> pure value
    value@(OtherPropertyValueDate _) -> pure value
    value@(OtherPropertyValueDuration _) -> pure value
    value@(OtherPropertyValueFloat _) -> pure value
    value@(OtherPropertyValueInteger _) -> pure value
    value@(OtherPropertyValuePeriod _) -> pure value
    value@(OtherPropertyValueRecur _) -> pure value
    value@(OtherPropertyValueText _) -> pure value
    value@(OtherPropertyValueURI _) -> pure value
    value@(OtherPropertyValueUTCOffset _) -> pure value
    value@(OtherPropertyValueUID _) -> pure value
    value@(OtherPropertyValueXMLReference _) -> pure value
    value@(OtherPropertyValueOther _ _) -> pure value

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
  ValueDataTypeDate -> S.empty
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
