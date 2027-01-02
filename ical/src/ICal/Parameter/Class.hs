{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module ICal.Parameter.Class where

import Conformance
import Control.Exception
import Control.Monad
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Proxy
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Text (decorateText)
import Data.Validity.Time ()
import Data.Void
import ICal.ContentLine
import ICal.Repair
import Text.Megaparsec

deriving instance (Ord s) => Ord (PosState s)

deriving instance (Ord s, Ord (Token s), Ord e) => Ord (ParseError s e)

deriving instance (Ord s, Ord (Token s), Ord e) => Ord (ParseErrorBundle s e)

data ParameterParseError
  = ParameterParseErrorUnquotedParameterFound !(CI Text)
  | ParameterParseErrorUnknownEncoding !ParamValue
  | -- These three parameters have a default value, so an unknown value could
    -- be a fixable error that guesses the default instead, which it is not yet.
    ParameterParseErrorUnknownRecurrenceIdentifierRange !ParamValue
  | ParameterParseErrorUnknownRSVPExpectation !ParamValue
  | ParameterParseErrorUnknownAlarmTriggerRelationship !ParamValue
  | ParameterParseErrorInvalidCalAddress !Text
  | ParameterParseErrorNotMailtoURI !ParamName !Text
  | ParameterParseErrorNotLanguageTag !Text
  | ParameterParseErrorInvalidURI !Text
  | ParameterParseErrorInvalidValue !ParamValue
  deriving (Show, Eq, Ord)

instance Exception ParameterParseError where
  displayException = \case
    -- [check:ref ParameterParseErrorUnquotedParameterFound]
    ParameterParseErrorUnquotedParameterFound value ->
      unlines
        [ "An unquoted parameter value found where a quoted one was expected.",
          "value:",
          show @(CI Text) value
        ]
    -- [check:ref ParameterParseErrorUnknownEncoding]
    ParameterParseErrorUnknownEncoding pv ->
      unlines
        [ "Unknown ENCODING Value:",
          show @ParamValue pv
        ]
    -- [check:ref ParameterParseErrorUnknownRecurrenceIdentifierRange]
    ParameterParseErrorUnknownRecurrenceIdentifierRange pv ->
      unlines
        [ "Unknown RANGE Value:",
          show @ParamValue pv
        ]
    -- [check:ref ParameterParseErrorUnknownRSVPExpectation]
    ParameterParseErrorUnknownRSVPExpectation pv ->
      unlines
        [ "Unknown RSVP Value:",
          show @ParamValue pv
        ]
    -- [check:ref ParameterParseErrorUnknownAlarmTriggerRelationship]
    ParameterParseErrorUnknownAlarmTriggerRelationship pv ->
      unlines
        [ "Unknown RELATED Value:",
          show @ParamValue pv
        ]
    -- [check:ref ParameterParseErrorInvalidCalAddress]
    ParameterParseErrorInvalidCalAddress t ->
      unlines
        [ "Invalid cal-address in a parameter",
          show @Text t
        ]
    -- [check:ref ParameterParseErrorNotMailtoURI]
    ParameterParseErrorNotMailtoURI name t ->
      unlines
        [ "A parameter value must be a mailto URI, but is not.",
          "parameter:",
          show @ParamName name,
          "value:",
          show @Text t
        ]
    -- [check:ref ParameterParseErrorNotLanguageTag]
    ParameterParseErrorNotLanguageTag t ->
      unwords ["A LANGUAGE must be a language tag, but is not:", show @Text t]
    -- [check:ref ParameterParseErrorInvalidValue]
    ParameterParseErrorInvalidValue pv ->
      unwords ["Invalid parameter value:", show @ParamValue pv]
    -- [check:ref ParameterParseErrorInvalidURI]
    ParameterParseErrorInvalidURI t ->
      unlines
        [ "Invalid uri in a parameter",
          show @Text t
        ]

data ParameterParseFixableError
  = ParameterParseFixableErrorMultipleParametersFound !(NonEmpty ParamValue)
  | ParameterParseFixableErrorQuotedValue !ParamName !Text
  | ParameterParseFixableErrorNotMailtoURIOmitted !ParamName !Text
  | ParameterParseFixableErrorNotLanguageTagOmitted !Text
  | -- | A language tag with underscores, which are read as hyphens
    ParameterParseFixableErrorUnderscoresInLanguageTag !Text
  | -- | A parameter that occurs more than once with different values, where the
    -- property can only have one, which is read as the last of them
    --
    -- [section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- The
    -- property values MUST be of a single value type.
    -- @
    ParameterParseFixableErrorConflictingOccurrences !ParamName !(NonEmpty (NonEmpty ParamValue))
  | -- | An occurrence of a repeated parameter that does not parse, which is
    -- omitted because another occurrence does
    ParameterParseFixableErrorUnparsableOccurrenceOmitted !ParamName !(NonEmpty ParamValue) !ParameterParseError
  | -- | A list of values for a parameter that is repeated instead, whose values
    -- are all kept
    --
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- param         = param-name "=" param-value *("," param-value)
    -- ; Each property defines the specific ABNF for the parameters
    -- ; allowed on the property.
    -- @
    --
    -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- 1*(";" linkrelparam)
    -- @
    --
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- emailparam = "EMAIL" "=" param-value
    -- @
    ParameterParseFixableErrorListInsteadOfOccurrences !ParamName !(NonEmpty ParamValue)
  deriving (Show, Eq, Ord)

instance Exception ParameterParseFixableError where
  displayException = \case
    -- [check:ref ParameterParseFixableErrorMultipleParametersFound]
    ParameterParseFixableErrorMultipleParametersFound values ->
      unlines
        [ "Multiple parameter values found where one was expected.",
          "values:",
          show @(NonEmpty ParamValue) values
        ]
    -- [check:ref ParameterParseFixableErrorQuotedValue]
    ParameterParseFixableErrorQuotedValue name value ->
      unlines
        [ "A parameter value is quoted where the grammar has no quotes.",
          "parameter:",
          show @ParamName name,
          "value:",
          show @Text value
        ]
    -- [check:ref ParameterParseFixableErrorNotMailtoURIOmitted]
    ParameterParseFixableErrorNotMailtoURIOmitted name value ->
      unlines
        [ "A parameter was omitted because its value must be a mailto URI, but is not.",
          "parameter:",
          show @ParamName name,
          "value:",
          show @Text value
        ]
    -- [check:ref ParameterParseFixableErrorNotLanguageTagOmitted]
    ParameterParseFixableErrorNotLanguageTagOmitted t ->
      unwords ["A LANGUAGE was omitted because it must be a language tag, but is not:", show @Text t]
    -- [check:ref ParameterParseFixableErrorUnderscoresInLanguageTag]
    ParameterParseFixableErrorUnderscoresInLanguageTag t ->
      unwords ["A LANGUAGE has underscores, which were read as hyphens:", show @Text t]
    -- [check:ref ParameterParseFixableErrorConflictingOccurrences]
    ParameterParseFixableErrorConflictingOccurrences name occurrences ->
      unwords ["The parameter occurs more than once with different values, so only its last occurrence was kept:", show @ParamName name, show @(NonEmpty (NonEmpty ParamValue)) occurrences]
    -- [check:ref ParameterParseFixableErrorUnparsableOccurrenceOmitted]
    ParameterParseFixableErrorUnparsableOccurrenceOmitted name values err ->
      unlines
        [ unwords ["An occurrence of a repeated parameter does not parse, so it was omitted:", show @ParamName name, show @(NonEmpty ParamValue) values],
          displayException err
        ]
    -- [check:ref ParameterParseFixableErrorListInsteadOfOccurrences]
    ParameterParseFixableErrorListInsteadOfOccurrences name values ->
      unwords ["The parameter allows only one value for each time that it occurs, so its values were read as separate occurrences:", show @Text (CI.original (unParamName name)), show @[ParamValue] (NE.toList values)]

-- | Parses a parameter whose value the grammar restricts more than
-- @param-value@ does, by requiring the parsed parameter to be valid.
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
validParameterP ::
  (Validity param) =>
  (ParamValue -> param) ->
  ParamValue ->
  Conform ParameterParseError ParameterParseFixableError Void param
validParameterP func pv =
  let param = func pv
   in if isValid param
        then pure param
        else unfixableError $ ParameterParseErrorInvalidValue pv

-- | Like 'validParameterP', for a parameter whose grammar has no quotes.
validUnquotedParameterP ::
  forall param.
  (Validity param, IsParameter param) =>
  (ParamValue -> param) ->
  ParamValue ->
  Conform ParameterParseError ParameterParseFixableError Void param
validUnquotedParameterP func pv =
  infallible (unquotedParameterValueP (parameterName (Proxy :: Proxy param)) pv) >>= validParameterP func

-- | Unquote the value of a parameter whose grammar has no quotes, as a
-- fixable error.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- paramtext     = *SAFE-CHAR
-- @
unquotedParameterValueP ::
  ParamName ->
  ParamValue ->
  Conform Void ParameterParseFixableError Void ParamValue
unquotedParameterValueP name pv = case pv of
  ParamValueUnquoted _ -> pure pv
  ParamValueQuoted t -> do
    emitFixableError $ ParameterParseFixableErrorQuotedValue name t
    pure $ ParamValueUnquoted $ CI.mk t

-- | Parameters
--
-- === Laws
--
-- * The 'NonEmpty ParamValue' that is built is valid:
--
-- >>> forAllValid $ \parameter -> isValid (parameterB parameter)
--
-- * Anything parsed is valid:
--
-- >>> forAllValid $ \paramValue -> isValid (parameterP paramValue)
--
-- * The parameter roundtrips through 'ContentLineValue'.
--
-- >>> forAllValid $ \parameter -> runConformStrict (parameterP (parameterB parameter)) == Right parameter
class IsParameter param where
  -- Name of the parameter
  parameterName :: Proxy param -> ParamName

  -- | Parser for the parameter
  parameterP :: ParamValue -> Conform ParameterParseError ParameterParseFixableError Void param

  -- | Builder for the parameter
  parameterB :: param -> ParamValue

lookupParam ::
  forall param.
  (IsParameter param) =>
  Map ParamName (NonEmpty (NonEmpty ParamValue)) ->
  Maybe (Conform ParameterParseError ParameterParseFixableError Void param)
lookupParam m = do
  let name = parameterName (Proxy :: Proxy param)
  occurrences <- M.lookup name m
  pure $ NE.last <$> (infallible (agreeingOccurrencesP name occurrences) >>= traverse parameterP)

-- | Read a list of values as separate occurrences, for a parameter that is
-- repeated instead.
--
-- [RFC 9253 section 6.1](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
--
-- @
-- linkrelparam = "LINKREL" "="
--                 (DQUOTE uri DQUOTE
--                / iana-token)   ; Other IANA registered type
-- @
--
-- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
--
-- @
-- emailparam = "EMAIL" "=" param-value
-- @
occurrencesInsteadOfListP ::
  ParamName ->
  NonEmpty (NonEmpty ParamValue) ->
  Conform Void ParameterParseFixableError Void (NonEmpty (NonEmpty ParamValue))
occurrencesInsteadOfListP name occurrences =
  if isRepeatedInsteadOfList name
    then do
      forM_ occurrences $ \values ->
        unless (null (NE.tail values)) $
          emitFixableError $
            ParameterParseFixableErrorListInsteadOfOccurrences name values
      pure $ NE.map pure $ sconcat occurrences
    else pure occurrences

-- | Whether a parameter is given several values by repeating it, instead of by
-- a list of values.
--
-- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
--
-- @
-- 1*(";" linkrelparam)
-- @
--
-- [RFC 9253 section 6.1](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
--
-- @
-- linkrelparam = "LINKREL" "="
--                 (DQUOTE uri DQUOTE
--                / iana-token)   ; Other IANA registered type
-- @
--
-- No grammar limits how often EMAIL occurs either.
--
-- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
--
-- @
-- emailparam = "EMAIL" "=" param-value
-- @
isRepeatedInsteadOfList :: ParamName -> Bool
isRepeatedInsteadOfList = (`elem` ["EMAIL", "LINKREL"])

-- | The value of each occurrence to parse, for a parameter that a property can
-- only have one value of.
--
-- Every occurrence has to parse when they agree, and only the last one counts
-- when they do not.
--
-- Nothing forbids that the parameter occurs more than once in general, so that
-- is only a mistake when the occurrences contradict each other.
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
agreeingOccurrencesP ::
  ParamName ->
  NonEmpty (NonEmpty ParamValue) ->
  Conform Void ParameterParseFixableError Void (NonEmpty ParamValue)
agreeingOccurrencesP name occurrences =
  if occurrencesAgree occurrences
    then traverse singleValueP occurrences
    else do
      emitFixableError $ ParameterParseFixableErrorConflictingOccurrences name occurrences
      pure <$> singleValueP (NE.last occurrences)

-- | Whether all occurrences of a parameter have equivalent values, in the same
-- order.
--
-- Every occurrence has to agree with every other one.
-- A value without quotes agrees with quoted ones that do not agree with each
-- other, so the one to compare them all with takes quoted values where there are
-- any.
--
-- Two values that agree are equivalent whichever comes first, so no test can
-- tell when they are switched.
{-# ANN occurrencesAgree ("DisableMutation: SwitchFunctionArguments" :: String) #-}
occurrencesAgree :: NonEmpty (NonEmpty ParamValue) -> Bool
occurrencesAgree occurrences =
  let preferQuoted :: ParamValue -> ParamValue -> ParamValue
      preferQuoted value1 value2 = case value1 of
        ParamValueQuoted _ -> value1
        ParamValueUnquoted _ -> value2
      strictest :: NonEmpty ParamValue
      strictest = foldr (NE.zipWith preferQuoted) (NE.last occurrences) occurrences
      agrees :: NonEmpty ParamValue -> Bool
      agrees occurrence =
        length occurrence == length strictest
          && and (NE.zipWith paramValuesEquivalent occurrence strictest)
   in all agrees occurrences

-- | The value of one occurrence of a parameter that has one value.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param         = param-name "=" param-value *("," param-value)
-- ; Each property defines the specific ABNF for the parameters
-- ; allowed on the property.  Refer to specific properties for
-- ; precise parameter ABNF.
-- @
singleValueP ::
  NonEmpty ParamValue ->
  Conform Void ParameterParseFixableError Void ParamValue
singleValueP values@(value :| rest) = do
  unless (null rest) $ emitFixableError $ ParameterParseFixableErrorMultipleParametersFound values
  pure value

optionalParam ::
  forall param.
  (IsParameter param) =>
  Map ParamName (NonEmpty (NonEmpty ParamValue)) ->
  Conform ParameterParseError ParameterParseFixableError Void (Maybe param)
optionalParam m = do
  let name = parameterName (Proxy :: Proxy param)
  fmap join $ forM (M.lookup name m) $ \occurrences ->
    NE.last <$> (infallible (agreeingOccurrencesP name occurrences) >>= traverse omittableParameterP)

-- | Parse the value of an optional parameter, or omit the parameter as a
-- fixable error if its value must be a mailto URI, but is another URI or no URI
-- at all, or if it must be a language tag, but is not.
--
-- An unfixable error would omit the whole property instead.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param-value   = paramtext / quoted-string
-- @
omittableParameterP ::
  forall param.
  (IsParameter param) =>
  ParamValue ->
  Conform ParameterParseError ParameterParseFixableError Void (Maybe param)
omittableParameterP value =
  let parsed :: Conform ParameterParseError ParameterParseFixableError Void param
      parsed = parameterP value
   in case runConformLenient parsed of
        Left (ParameterParseErrorNotMailtoURI name t) -> Nothing <$ infallible (reportOmittedNotMailtoURI name t)
        Left (ParameterParseErrorNotLanguageTag t) -> Nothing <$ infallible (reportOmittedNotLanguageTag t)
        _ -> Just <$> parsed

-- | Report a parameter that is omitted because its value is no mailto URI.
reportOmittedNotMailtoURI :: ParamName -> Text -> Conform Void ParameterParseFixableError Void ()
reportOmittedNotMailtoURI name t = emitFixableError $ ParameterParseFixableErrorNotMailtoURIOmitted name t

-- | Report a @LANGUAGE@ that is omitted because its value is no language tag.
reportOmittedNotLanguageTag :: Text -> Conform Void ParameterParseFixableError Void ()
reportOmittedNotLanguageTag t = emitFixableError $ ParameterParseFixableErrorNotLanguageTagOmitted t

-- | The values of all occurrences of a parameter
listParam ::
  forall param.
  (IsParameter param) =>
  Map ParamName (NonEmpty (NonEmpty ParamValue)) ->
  Conform ParameterParseError ParameterParseFixableError Void [param]
listParam m = do
  let name = parameterName (Proxy :: Proxy param)
  let paramValues = maybe [] (concatMap NE.toList) (M.lookup name m)
  mapM parameterP paramValues

insertParam :: forall param. (IsParameter param) => param -> ContentLineValue -> ContentLineValue
insertParam param = insertParamNE (param :| [])

insertMParam :: forall param. (IsParameter param) => Maybe param -> ContentLineValue -> ContentLineValue
insertMParam = maybe id insertParam

-- | Insert one occurrence of a parameter, with a list of values
insertParamNE :: forall param. (IsParameter param) => NonEmpty param -> ContentLineValue -> ContentLineValue
insertParamNE params = insertParamOccurrences (params :| [])

-- | Insert a parameter, with the values of each of its occurrences
insertParamOccurrences :: forall param. (IsParameter param) => NonEmpty (NonEmpty param) -> ContentLineValue -> ContentLineValue
insertParamOccurrences occurrences clv =
  clv
    { contentLineValueParams =
        M.insert (parameterName (Proxy :: Proxy param)) (NE.map (NE.map parameterB) occurrences) (contentLineValueParams clv)
    }

insertParamList :: forall param. (IsParameter param) => [param] -> ContentLineValue -> ContentLineValue
insertParamList params clv =
  case NE.nonEmpty params of
    Nothing -> clv
    Just paramsNE -> insertParamNE paramsNE clv

-- | Insert one occurrence of a parameter for each value
insertParamRepeatedly :: forall param. (IsParameter param) => [param] -> ContentLineValue -> ContentLineValue
insertParamRepeatedly params clv =
  case NE.nonEmpty params of
    Nothing -> clv
    Just paramsNE -> insertParamOccurrences (NE.map pure paramsNE) clv

insertParamWithDefault ::
  forall param.
  (Eq param, IsParameter param) =>
  param ->
  param ->
  ContentLineValue ->
  ContentLineValue
insertParamWithDefault defaultParam param clv =
  if param == defaultParam
    then clv
    else insertParam param clv

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- All names of properties, property parameters, enumerated property
-- values and property parameter values are case-insensitive.
-- @
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param-value   = paramtext / quoted-string
-- @
anySingleParamP ::
  (CI Text -> Conform ParameterParseError ParameterParseFixableError void a) ->
  ParamValue ->
  Conform ParameterParseError ParameterParseFixableError void a
anySingleParamP func = \case
  ParamValueUnquoted c -> func c
  ParamValueQuoted t -> func (CI.mk t)

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- quoted-string = DQUOTE *QSAFE-CHAR DQUOTE
-- @
quotedParamP ::
  (Text -> Conform ParameterParseError ParameterParseFixableError void a) ->
  ParamValue ->
  Conform ParameterParseError ParameterParseFixableError void a
quotedParamP func = \case
  ParamValueQuoted t -> func t
  -- Every parameter that must be quoted holds a URI or a calendar user address.
  -- Those contain a colon, which an unquoted value cannot, so there is no
  -- unquoted value that could be read as one instead.
  ParamValueUnquoted ci -> unfixableError $ ParameterParseErrorUnquotedParameterFound ci

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- quoted-string = DQUOTE *QSAFE-CHAR DQUOTE
-- @
quotedParamB :: (a -> Text) -> a -> ParamValue
quotedParamB func = ParamValueQuoted . func

-- | @x-name / iana-token@, other than the values that a constructor of its own
-- represents.
{-# ANN validateOtherToken ("DisableMutations" :: String) #-}
validateOtherToken :: [ParamValue] -> ParamValue -> Validation
validateOtherToken known pv =
  let t = CI.original (paramValueCI pv)
   in mconcat
        [ declare "The value is not quoted" $ case pv of
            ParamValueUnquoted _ -> True
            ParamValueQuoted _ -> False,
          declare "The value is not empty" $ not $ T.null t,
          decorateText t validateNameChar,
          declare "The value is not one of the known values" $
            paramValueCI pv `notElem` map paramValueCI known
        ]
