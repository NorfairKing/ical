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
  unquotedParameterValueP (parameterName (Proxy :: Proxy param)) pv >>= validParameterP func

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
  Conform ParameterParseError ParameterParseFixableError Void ParamValue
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
  Map ParamName (NonEmpty ParamValue) ->
  Maybe (Conform ParameterParseError ParameterParseFixableError Void param)
lookupParam m = do
  let name = parameterName (Proxy :: Proxy param)
  ne@(paramValue :| rest) <- M.lookup name m
  pure $ do
    when (not (null rest)) $ emitFixableError $ ParameterParseFixableErrorMultipleParametersFound ne
    parameterP paramValue

optionalParam ::
  forall param.
  (IsParameter param) =>
  Map ParamName (NonEmpty ParamValue) ->
  Conform ParameterParseError ParameterParseFixableError Void (Maybe param)
optionalParam m = do
  let name = parameterName (Proxy :: Proxy param)
  fmap join $ forM (M.lookup name m) $ \ne@(paramValue :| rest) -> do
    when (not (null rest)) $ emitFixableError $ ParameterParseFixableErrorMultipleParametersFound ne
    omittableParameterP paramValue

-- | Parse the value of an optional parameter, or omit the parameter as a
-- fixable error if its value must be a mailto URI, but is another URI or no URI
-- at all.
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
        Left (ParameterParseErrorNotMailtoURI name t) -> do
          emitFixableError $ ParameterParseFixableErrorNotMailtoURIOmitted name t
          pure Nothing
        _ -> Just <$> parsed

listParam ::
  forall param.
  (IsParameter param) =>
  Map ParamName (NonEmpty ParamValue) ->
  Conform ParameterParseError ParameterParseFixableError Void [param]
listParam m = do
  let name = parameterName (Proxy :: Proxy param)
  let paramValues = maybe [] NE.toList (M.lookup name m)
  mapM parameterP paramValues

insertParam :: forall param. (IsParameter param) => param -> ContentLineValue -> ContentLineValue
insertParam param clv =
  clv
    { contentLineValueParams =
        M.insert (parameterName (Proxy :: Proxy param)) (parameterB param :| []) (contentLineValueParams clv)
    }

insertMParam :: forall param. (IsParameter param) => Maybe param -> ContentLineValue -> ContentLineValue
insertMParam = maybe id insertParam

insertParamNE :: forall param. (IsParameter param) => NonEmpty param -> ContentLineValue -> ContentLineValue
insertParamNE params clv =
  clv
    { contentLineValueParams =
        M.insert (parameterName (Proxy :: Proxy param)) (NE.map parameterB params) (contentLineValueParams clv)
    }

insertParamList :: forall param. (IsParameter param) => [param] -> ContentLineValue -> ContentLineValue
insertParamList params clv =
  case NE.nonEmpty params of
    Nothing -> clv
    Just paramsNE -> insertParamNE paramsNE clv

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
