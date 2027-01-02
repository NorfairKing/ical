{-# LANGUAGE ScopedTypeVariables #-}

-- | What ical knows about a parameter by its name alone, whatever property it
-- is on.
module ICal.Parameter.Known
  ( withoutUnparsableOccurrencesP,
    knownParameterFixP,
    knownParameterParsers,
  )
where

import Conformance
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Proxy
import Data.Void
import ICal.ContentLine
import ICal.Parameter
import ICal.Repair

-- | Omit the occurrences of a parameter that do not parse.
--
-- If none of them does, then this keeps the last one, because whether that can
-- be omitted or costs the property depends on the parameter.
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
withoutUnparsableOccurrencesP ::
  ParamName ->
  NonEmpty (NonEmpty ParamValue) ->
  Conform Void ParameterParseFixableError Void (NonEmpty (NonEmpty ParamValue))
withoutUnparsableOccurrencesP name occurrences = do
  let tryOut :: NonEmpty ParamValue -> Either [ParameterParseFixableError] (NonEmpty ParamValue)
      tryOut values = case runConformLenient (knownParameterFixP name values) of
        Left err -> Left [ParameterParseFixableErrorOmitted name values err]
        Right (Nothing, notes) -> Left (notesFixableErrors notes)
        Right (Just _, _) -> Right values
  let (errors, parsable) = partitionEithers $ map tryOut $ NE.toList occurrences
  case NE.nonEmpty parsable of
    Nothing -> do
      mapM_ emitFixableError $ concat $ take (length occurrences - 1) errors
      pure $ pure $ NE.last occurrences
    Just kept -> do
      mapM_ emitFixableError $ concat errors
      pure kept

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
-- That generator has no VALUE, because it belongs to the value of the property.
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
      singleParameterP (Proxy :: Proxy ValueDataType),
      listParameterP (Proxy :: Proxy Display),
      singleParameterP (Proxy :: Proxy Email),
      listParameterP (Proxy :: Proxy Feature),
      singleParameterP (Proxy :: Proxy Label),
      singleParameterP (Proxy :: Proxy LinkRelation),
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
    \values -> do
      mParameter <- infallible (singleValueP values) >>= omittableParameterP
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
    \values -> do
      parameters <- infallible $ catMaybes <$> mapM parameterOrOmittedP (NE.toList values)
      pure $ NE.map (\parameter -> parameterB (parameter :: param)) <$> NE.nonEmpty parameters
  )
