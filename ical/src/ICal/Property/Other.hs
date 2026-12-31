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
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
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
        OtherPropertyValueDateTime dateTimes -> validateSharedParameters dateTimes
        OtherPropertyValueDuration _ -> valid
        OtherPropertyValueFloat _ -> valid
        OtherPropertyValueInteger _ -> valid
        OtherPropertyValuePeriod _ -> valid
        OtherPropertyValueRecur _ -> valid
        OtherPropertyValueText t -> validateTextValue t
        OtherPropertyValueTime times -> validateSharedParameters times
        OtherPropertyValueURI _ -> valid
        OtherPropertyValueUTCOffset _ -> valid
        OtherPropertyValueUID _ -> valid
        OtherPropertyValueXMLReference _ -> valid
    ]

-- | The parameters of a property apply to each of its values.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
{-# ANN validateSharedParameters ("DisableMutations" :: String) #-}
validateSharedParameters :: (IsPropertyType propertyType) => NonEmpty propertyType -> Validation
validateSharedParameters (value :| values) =
  let parametersOf = contentLineValueParams . propertyTypeB
   in declare "The values have the same parameters" $
        all ((== parametersOf value) . parametersOf) values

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
    ValueDataTypeDate -> OtherPropertyValueDate <$> otherPropertyValuesP clv
    ValueDataTypeDateTime -> OtherPropertyValueDateTime <$> (withParsedTimeZoneP clv >>= otherPropertyValuesP)
    ValueDataTypeDuration -> OtherPropertyValueDuration <$> otherPropertyValuesP clv
    ValueDataTypeFloat -> OtherPropertyValueFloat <$> otherPropertyValuesP clv
    ValueDataTypeInteger -> OtherPropertyValueInteger <$> otherPropertyValuesP clv
    ValueDataTypePeriod -> OtherPropertyValuePeriod <$> otherPropertyValuesP clv
    ValueDataTypeRecur -> OtherPropertyValueRecur <$> propertyTypeP clv
    ValueDataTypeText -> OtherPropertyValueText <$> propertyTypeP clv
    ValueDataTypeTime -> OtherPropertyValueTime <$> (withParsedTimeZoneP clv >>= otherPropertyValuesP)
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

-- | Fix the TZID that the values of a property share before parsing them, so
-- that a problem with it is not reported for each value.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param         = param-name "=" param-value *("," param-value)
-- @
withParsedTimeZoneP ::
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void ContentLineValue
withParsedTimeZoneP clv = do
  mTimeZone <- propertyTypeParameterP (optionalParam (contentLineValueParams clv))
  pure $ insertMParam (mTimeZone :: Maybe TimeZoneIdentifierParam) clv

-- | A list of values, for the value types that describe one, as DATE does:
--
-- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- Description:  If the property permits, multiple "date" values are
--    specified as a COMMA-separated list of values.
-- @
--
-- Whether an unknown property permits that is unknown, so a list is accepted.
--
-- The caller has already read the VALUE parameter, so this leaves it out, to
-- not report what is wrong with it again for each value.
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
otherPropertyValuesP ::
  (IsPropertyType propertyType) =>
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (NonEmpty propertyType)
otherPropertyValuesP clv =
  propertyTypeNonEmptyP
    clv {contentLineValueParams = M.delete (parameterName (Proxy :: Proxy ValueDataType)) (contentLineValueParams clv)}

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
      { contentLineValueParams = M.singleton (parameterName (Proxy :: Proxy ValueDataType)) (pure valueType),
        contentLineValueRaw = raw
      }

-- | The inverse of 'otherPropertyValuesP'.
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

-- | Visit the time zone of a date-time or time value, which becomes floating
-- when the visit gives no time zone.
traverseOtherPropertyTimeZone ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  OtherProperty ->
  f OtherProperty
traverseOtherPropertyTimeZone visit otherProperty =
  (\value -> otherProperty {otherPropertyValue = value}) <$> case otherPropertyValue otherProperty of
    OtherPropertyValueDateTime dateTimes ->
      let timeZoneOf :: DateTime -> Maybe TimeZoneIdentifierParam
          timeZoneOf = \case
            DateTimeZoned timeZone _ -> Just timeZone
            DateTimeFloating _ -> Nothing
            DateTimeUTC _ -> Nothing
       in OtherPropertyValueDateTime
            <$> traverseSharedTimeZone visit timeZoneOf (\new -> runIdentity . traverseDateTimeTimeZone (const (Identity new))) dateTimes
    OtherPropertyValueTime times ->
      let timeZoneOf :: Time -> Maybe TimeZoneIdentifierParam
          timeZoneOf = \case
            TimeZoned timeZone _ -> Just timeZone
            TimeFloating _ -> Nothing
            TimeUTC _ -> Nothing
       in OtherPropertyValueTime
            <$> traverseSharedTimeZone visit timeZoneOf (\new -> runIdentity . traverseTimeTimeZone (const (Identity new))) times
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

-- | Visit the time zone that the values of one property share, only once, so
-- that a problem with it is not reported for each value.
traverseSharedTimeZone ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  (value -> Maybe TimeZoneIdentifierParam) ->
  (Maybe TimeZoneIdentifierParam -> value -> value) ->
  NonEmpty value ->
  f (NonEmpty value)
traverseSharedTimeZone visit timeZoneOf withTimeZone values =
  case mapMaybe timeZoneOf (NE.toList values) of
    [] -> pure values
    timeZone : _ -> (\new -> NE.map (withTimeZone new) values) <$> visit timeZone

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
