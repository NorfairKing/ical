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
import Control.Monad (forM_)
import Data.Bifunctor (first)
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Proxy
import Data.Void
import ICal.ContentLine
import ICal.Parameter
import ICal.Repair

-- | Omit the occurrences of a parameter that do not parse, unless none of them
-- does.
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
  let tryOut :: NonEmpty ParamValue -> Either (NonEmpty ParamValue, ParameterParseError) (NonEmpty ParamValue)
      tryOut values = first ((,) values) $ values <$ runConformLenient (knownParameterFixP name values)
  let (errors, parsable) = partitionEithers $ map tryOut $ NE.toList occurrences
  case NE.nonEmpty parsable of
    Nothing -> pure occurrences
    Just kept -> do
      forM_ errors $ \(values, err) ->
        emitFixableError $ ParameterParseFixableErrorUnparsableOccurrenceOmitted name values err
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
-- A parameter means the same on any property, except for a PARTSTAT, whose values
-- depend on the component.
-- A property that ical does not know can be in any component, so there it may have
-- the values for a to-do, which include those for the others.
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
      singleParameterP (Proxy :: Proxy TodoParticipationStatus),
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
    fmap Just . traverse (\value -> parameterB <$> (parameterP value :: Conform ParameterParseError ParameterParseFixableError Void param))
  )
