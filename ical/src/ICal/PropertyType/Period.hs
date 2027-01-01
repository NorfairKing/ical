{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.PropertyType.Period
  ( Period (..),
    UTCPeriod (..),
    LocalPeriod (..),
    isUTCPeriod,
    periodsP,
    validatePeriodsTimeZone,
    traversePeriodsTimeZone,
  )
where

import Conformance
import Control.DeepSeq
import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Proxy
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.PropertyType.DateTime
import ICal.PropertyType.Duration
import ICal.WholeTime

-- | Period
--
-- === [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- Value Name:  PERIOD
--
-- Purpose:  This value type is used to identify values that contain a
--    precise period of time.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     period     = period-explicit / period-start
--
--     period-explicit = date-time "/" date-time
--     ; [ISO.8601.2004] complete representation basic format for a
--     ; period of time consisting of a start and end.  The start MUST
--     ; be before the end.
--
--     period-start = date-time "/" dur-value
--     ; [ISO.8601.2004] complete representation basic format for a
--     ; period of time consisting of a start and positive duration
--     ; of time.
--
-- Description:  If the property permits, multiple "period" values are
--    specified by a COMMA-separated list of values.  There are two
--    forms of a period of time.  First, a period of time is identified
--    by its start and its end.  This format is based on the
--    [ISO.8601.2004] complete representation, basic format for "DATE-
--    TIME" start of the period, followed by a SOLIDUS character
--    followed by the "DATE-TIME" of the end of the period.  The start
--    of the period MUST be before the end of the period.  Second, a
--    period of time can also be defined by a start and a positive
--    duration of time.  The format is based on the [ISO.8601.2004]
--    complete representation, basic format for the "DATE-TIME" start of
--    the period, followed by a SOLIDUS character, followed by the
--    [ISO.8601.2004] basic format for "DURATION" of the period.
--
-- Example:  The period starting at 18:00:00 UTC, on January 1, 1997 and
--    ending at 07:00:00 UTC on January 2, 1997 would be:
--
--     19970101T180000Z/19970102T070000Z
--
--    The period start at 18:00:00 on January 1, 1997 and lasting 5
--    hours and 30 minutes would be:
--
--     19970101T180000Z/PT5H30M
--
--    No additional content value encoding (i.e., BACKSLASH character
--    encoding, see Section 3.3.11) is defined for this value type.
-- @
--
-- [Erratum 7332](https://www.rfc-editor.org/errata/eid7332)
--
-- @
-- It should say:
--
-- The period start at 18:00:00 on January 1, 1997 and lasting 5
-- hours and 30 minutes would be:
--
-- 19970101T180000/PT5H30M
-- @
--
-- A period has a 'DateTime' in one of its three forms, and its start and its
-- end have the same form.
-- Otherwise there would be no telling that the start is before the end.
data Period
  = -- | A period in local time, without a time zone
    --
    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- FORM #1: DATE WITH LOCAL TIME
    -- @
    PeriodFloating !LocalPeriod
  | -- | A period in UTC
    --
    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- FORM #2: DATE WITH UTC TIME
    -- @
    PeriodUTC !UTCPeriod
  | -- | A period in the local time of a time zone
    --
    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- FORM #3: DATE WITH LOCAL TIME AND TIME ZONE REFERENCE
    -- @
    PeriodZoned !TimeZoneIdentifierParam !LocalPeriod
  deriving (Show, Eq, Ord, Generic)

instance Validity Period

instance NFData Period

instance IsPropertyType Period where
  propertyTypeValueType Proxy = ValueDataTypePeriod

  -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
  --
  -- @
  -- period     = period-explicit / period-start
  --
  -- period-explicit = date-time "/" date-time
  -- ; [ISO.8601.2004] complete representation basic format for a
  -- ; period of time consisting of a start and end.  The start MUST
  -- ; be before the end.
  --
  -- period-start = date-time "/" dur-value
  -- ; [ISO.8601.2004] complete representation basic format for a
  -- ; period of time consisting of a start and positive duration
  -- ; of time.
  -- @
  propertyTypeP clv = do
    period <- parsePeriod (contentLineValueRaw clv)
    NE.head <$> withPeriodsTimeZoneP clv (period :| [])

  -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
  --
  -- @
  -- period     = period-explicit / period-start
  --
  -- period-explicit = date-time "/" date-time
  -- ; [ISO.8601.2004] complete representation basic format for a
  -- ; period of time consisting of a start and end.  The start MUST
  -- ; be before the end.
  --
  -- period-start = date-time "/" dur-value
  -- ; [ISO.8601.2004] complete representation basic format for a
  -- ; period of time consisting of a start and positive duration
  -- ; of time.
  -- @
  propertyTypeB = \case
    PeriodFloating period -> mkSimpleContentLineValue (renderLocalPeriod period)
    PeriodUTC period -> mkSimpleContentLineValue (renderUTCPeriod period)
    PeriodZoned tzid period -> insertParam tzid (mkSimpleContentLineValue (renderLocalPeriod period))

-- | A period in UTC, such as in a FREEBUSY.
data UTCPeriod
  = -- | A period from its start to its end
    --
    -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
    --
    -- @
    -- period-explicit = date-time "/" date-time
    -- ; [ISO.8601.2004] complete representation basic format for a
    -- ; period of time consisting of a start and end.  The start MUST
    -- ; be before the end.
    -- @
    UTCPeriodStartEnd !WholeUTCTime !WholeUTCTime
  | -- | A period from its start, with its length
    --
    -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
    --
    -- @
    -- period-start = date-time "/" dur-value
    -- ; [ISO.8601.2004] complete representation basic format for a
    -- ; period of time consisting of a start and positive duration
    -- ; of time.
    -- @
    UTCPeriodStartDuration !WholeUTCTime !Duration
  deriving (Show, Eq, Ord, Generic)

instance Validity UTCPeriod where
  validate = validateUTCPeriod

{-# ANN validateUTCPeriod ("DisableMutations" :: String) #-}
validateUTCPeriod :: UTCPeriod -> Validation
validateUTCPeriod period =
  mconcat
    [ genericValidate period,
      case period of
        UTCPeriodStartEnd start end ->
          declare "The start is before the end" $
            start < end
        UTCPeriodStartDuration _ duration ->
          declare "The duration is positive" $
            durationSeconds duration > 0
    ]

instance NFData UTCPeriod

instance IsPropertyType UTCPeriod where
  propertyTypeValueType Proxy = ValueDataTypePeriod

  -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
  --
  -- @
  -- period     = period-explicit / period-start
  --
  -- period-explicit = date-time "/" date-time
  -- ; [ISO.8601.2004] complete representation basic format for a
  -- ; period of time consisting of a start and end.  The start MUST
  -- ; be before the end.
  --
  -- period-start = date-time "/" dur-value
  -- ; [ISO.8601.2004] complete representation basic format for a
  -- ; period of time consisting of a start and positive duration
  -- ; of time.
  -- @
  propertyTypeP clv = do
    (startStr, endStr) <- splitPeriod (contentLineValueRaw clv)
    start <- parseDateTimeUTC startStr
    parseUTCPeriodFrom (contentLineValueRaw clv) start endStr

  -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
  --
  -- @
  -- period     = period-explicit / period-start
  --
  -- period-explicit = date-time "/" date-time
  -- ; [ISO.8601.2004] complete representation basic format for a
  -- ; period of time consisting of a start and end.  The start MUST
  -- ; be before the end.
  --
  -- period-start = date-time "/" dur-value
  -- ; [ISO.8601.2004] complete representation basic format for a
  -- ; period of time consisting of a start and positive duration
  -- ; of time.
  -- @
  propertyTypeB = mkSimpleContentLineValue . renderUTCPeriod

-- | A period in local time, either floating or in a time zone.
--
-- The start is before the end as they are written.
-- The definition of the time zone is not here, so around a clock change this
-- can differ from the order of the actual times.
-- For example, if the clock moves from 02:00 to 03:00, then 02:30 is the same
-- time as 03:30, which is after 03:15.
data LocalPeriod
  = -- | A period from its start to its end
    --
    -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
    --
    -- @
    -- period-explicit = date-time "/" date-time
    -- ; [ISO.8601.2004] complete representation basic format for a
    -- ; period of time consisting of a start and end.  The start MUST
    -- ; be before the end.
    -- @
    LocalPeriodStartEnd !WholeLocalTime !WholeLocalTime
  | -- | A period from its start, with its length
    --
    -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
    --
    -- @
    -- period-start = date-time "/" dur-value
    -- ; [ISO.8601.2004] complete representation basic format for a
    -- ; period of time consisting of a start and positive duration
    -- ; of time.
    -- @
    LocalPeriodStartDuration !WholeLocalTime !Duration
  deriving (Show, Eq, Ord, Generic)

instance Validity LocalPeriod where
  validate = validateLocalPeriod

{-# ANN validateLocalPeriod ("DisableMutations" :: String) #-}
validateLocalPeriod :: LocalPeriod -> Validation
validateLocalPeriod period =
  mconcat
    [ genericValidate period,
      case period of
        LocalPeriodStartEnd start end ->
          declare "The start is before the end" $
            start < end
        LocalPeriodStartDuration _ duration ->
          declare "The duration is positive" $
            durationSeconds duration > 0
    ]

instance NFData LocalPeriod

-- | Parse the periods of one property, which share their TZID, so that a
-- problem with it is only reported once.
--
-- A list can have both floating periods and periods in UTC.
--
-- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
--
-- @
-- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
-- [...]
-- rdtval     = date-time / date / period
-- ;Value MUST match value type
-- @
periodsP ::
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (NonEmpty Period)
periodsP clv = do
  let tzidName = parameterName (Proxy :: Proxy TimeZoneIdentifierParam)
  periods <- propertyTypeNonEmptyP clv {contentLineValueParams = M.delete tzidName (contentLineValueParams clv)}
  withPeriodsTimeZoneP clv periods

-- | Put periods that were parsed without their TZID in that time zone.
--
-- A TZID can neither apply to nor be left out of a list with both local periods
-- and periods in UTC, so that list is refused.
--
-- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
--
-- @
-- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
-- @
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
withPeriodsTimeZoneP ::
  ContentLineValue ->
  NonEmpty Period ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (NonEmpty Period)
withPeriodsTimeZoneP clv periods = do
  let tzidName = parameterName (Proxy :: Proxy TimeZoneIdentifierParam)
  let params = contentLineValueParams clv
  case (M.lookup tzidName params, lookupParam params) of
    (Just values, Just conformTzid)
      | all isUTCPeriod periods -> conformMapAll absurd id id $ omitTimeZoneOfUTCPeriodsP values periods
      | otherwise -> case traverse floatingPeriod periods of
          Nothing -> unfixableError $ PropertyTypeParseErrorUnparseablePeriod (contentLineValueRaw clv)
          Just localPeriods -> do
            tzid <- propertyTypeParameterP conformTzid
            pure $ NE.map (PeriodZoned tzid) localPeriods
    _ -> pure periods

-- | Omit the TZID of periods that are all in UTC, as a fixable error.
--
-- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
--
-- @
-- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
-- @
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
omitTimeZoneOfUTCPeriodsP ::
  NonEmpty ParamValue ->
  NonEmpty Period ->
  Conform Void PropertyTypeFixableError Void (NonEmpty Period)
omitTimeZoneOfUTCPeriodsP values periods = do
  let tzidName = parameterName (Proxy :: Proxy TimeZoneIdentifierParam)
  emitFixableError $ PropertyTypeFixableErrorParameterOmitted tzidName values
  pure periods

floatingPeriod :: Period -> Maybe LocalPeriod
floatingPeriod = \case
  PeriodFloating period -> Just period
  PeriodUTC _ -> Nothing
  PeriodZoned _ _ -> Nothing

isUTCPeriod :: Period -> Bool
isUTCPeriod = \case
  PeriodFloating _ -> False
  PeriodUTC _ -> True
  PeriodZoned _ _ -> False

periodTimeZone :: Period -> Maybe TimeZoneIdentifierParam
periodTimeZone = \case
  PeriodFloating _ -> Nothing
  PeriodUTC _ -> Nothing
  PeriodZoned tzid _ -> Just tzid

-- | That periods can be the values of one property, whose TZID applies to all
-- of them.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
{-# ANN validatePeriodsTimeZone ("DisableMutations" :: String) #-}
validatePeriodsTimeZone :: NonEmpty Period -> Validation
validatePeriodsTimeZone (period :| periods) =
  declare "The periods have the same TZID, or all have none" $
    all ((== periodTimeZone period) . periodTimeZone) periods

-- | Visit the time zone that the periods of one property share, only once.
-- The periods become floating when the visit gives no time zone.
traversePeriodsTimeZone ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  NonEmpty Period ->
  f (NonEmpty Period)
traversePeriodsTimeZone visit periods@(period :| _) =
  let withTimeZone :: Maybe TimeZoneIdentifierParam -> Period -> Period
      withTimeZone mTzid = \case
        PeriodFloating p -> PeriodFloating p
        PeriodUTC p -> PeriodUTC p
        PeriodZoned _ p -> maybe (PeriodFloating p) (`PeriodZoned` p) mTzid
   in case periodTimeZone period of
        Nothing -> pure periods
        Just tzid -> (\mTzid -> NE.map (withTimeZone mTzid) periods) <$> visit tzid

-- | Parse a period without a time zone, so it is either floating or in UTC.
--
-- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- period     = period-explicit / period-start
--
-- period-explicit = date-time "/" date-time
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and end.  The start MUST
-- ; be before the end.
--
-- period-start = date-time "/" dur-value
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and positive duration
-- ; of time.
-- @
parsePeriod :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void Period
parsePeriod t = do
  (startStr, endStr) <- splitPeriod t
  if canBeUTC startStr
    then do
      start <- parseDateTimeUTC startStr
      PeriodUTC <$> parseUTCPeriodFrom t start endStr
    else do
      start <- parseDateTimeFloating startStr
      PeriodFloating <$> parseLocalPeriodFrom t start endStr

-- | Whether a text is a time in UTC, maybe with a fixable error.
--
-- Trying out the other forms after strict parsing stopped at a fixable error
-- would report an unfixable error instead.
canBeUTC :: Text -> Bool
canBeUTC = isRight . runConformLenient . parseDateTimeUTC

-- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- period     = period-explicit / period-start
--
-- period-explicit = date-time "/" date-time
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and end.  The start MUST
-- ; be before the end.
--
-- period-start = date-time "/" dur-value
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and positive duration
-- ; of time.
-- @
splitPeriod :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void (Text, Text)
splitPeriod t = case T.splitOn "/" t of
  [startStr, endStr] -> pure (startStr, endStr)
  _ -> unfixableError $ PropertyTypeParseErrorUnparseablePeriod t

-- | Parse the end or the duration of a period, given its whole text, for the
-- error, and its start.
--
-- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- period     = period-explicit / period-start
--
-- period-explicit = date-time "/" date-time
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and end.  The start MUST
-- ; be before the end.
--
-- period-start = date-time "/" dur-value
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and positive duration
-- ; of time.
-- @
parseUTCPeriodFrom :: Text -> WholeUTCTime -> Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void UTCPeriod
parseUTCPeriodFrom t start endStr = do
  -- Otherwise the whitespace would stop the strict parsing of each alternative,
  -- so that the error of the last one hides that it is fixable.
  strippedEndStr <- ignoreSurroundingWhitespace endStr
  period <-
    if canBeUTC strippedEndStr
      then UTCPeriodStartEnd start <$> parseDateTimeUTC strippedEndStr
      else
        (UTCPeriodStartDuration start <$> parseDuration strippedEndStr)
          `altConform` unfixableError (PropertyTypeParseErrorUnparseablePeriod t)
  if isValid period
    then pure period
    else unfixableError $ PropertyTypeParseErrorUnparseablePeriod t

-- | Parse the end or the duration of a period, given its whole text, for the
-- error, and its start.
--
-- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- period     = period-explicit / period-start
--
-- period-explicit = date-time "/" date-time
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and end.  The start MUST
-- ; be before the end.
--
-- period-start = date-time "/" dur-value
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and positive duration
-- ; of time.
-- @
parseLocalPeriodFrom :: Text -> WholeLocalTime -> Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void LocalPeriod
parseLocalPeriodFrom t start endStr = do
  -- Otherwise the whitespace would stop the strict parsing of each alternative,
  -- so that the error of the last one hides that it is fixable.
  strippedEndStr <- ignoreSurroundingWhitespace endStr
  period <-
    (LocalPeriodStartEnd start <$> parseDateTimeFloating strippedEndStr)
      `altConform` (LocalPeriodStartDuration start <$> parseDuration strippedEndStr)
      `altConform` unfixableError (PropertyTypeParseErrorUnparseablePeriod t)
  if isValid period
    then pure period
    else unfixableError $ PropertyTypeParseErrorUnparseablePeriod t

-- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- period     = period-explicit / period-start
--
-- period-explicit = date-time "/" date-time
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and end.  The start MUST
-- ; be before the end.
--
-- period-start = date-time "/" dur-value
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and positive duration
-- ; of time.
-- @
renderUTCPeriod :: UTCPeriod -> Text
renderUTCPeriod = \case
  UTCPeriodStartEnd start end -> T.intercalate "/" [renderDateTimeUTC start, renderDateTimeUTC end]
  UTCPeriodStartDuration start duration -> T.intercalate "/" [renderDateTimeUTC start, renderDuration duration]

-- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- period     = period-explicit / period-start
--
-- period-explicit = date-time "/" date-time
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and end.  The start MUST
-- ; be before the end.
--
-- period-start = date-time "/" dur-value
-- ; [ISO.8601.2004] complete representation basic format for a
-- ; period of time consisting of a start and positive duration
-- ; of time.
-- @
renderLocalPeriod :: LocalPeriod -> Text
renderLocalPeriod = \case
  LocalPeriodStartEnd start end -> T.intercalate "/" [renderDateTimeFloating start, renderDateTimeFloating end]
  LocalPeriodStartDuration start duration -> T.intercalate "/" [renderDateTimeFloating start, renderDuration duration]
