{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.PropertyType.Period (Period (..)) where

import Conformance
import Control.DeepSeq
import Data.Data
import Data.Set.NonEmpty (NESet)
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Validity
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.PropertyType.DateTime
import ICal.PropertyType.Duration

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
-- TODO these should probably contain DATE-TIME values, but it's not clear.
--
-- TODO Erratum 7332 suggests that a period may be started by a datetime
-- without the 'Z' characted.
-- Should we support this?
data Period
  = PeriodStartEnd !Time.UTCTime !Time.UTCTime
  | PeriodStartDuration !Time.UTCTime !Duration
  deriving (Show, Eq, Ord, Generic)

instance Validity Period where
  validate = validatePeriod

{-# ANN validatePeriod ("DisableMutations" :: String) #-}
validatePeriod :: Period -> Validation
validatePeriod p =
  mconcat
    [ genericValidate p,
      case p of
        PeriodStartEnd start end ->
          mconcat
            [ validateImpreciseUTCTime start,
              validateImpreciseUTCTime end,
              declare "The start is before the end" $
                start < end
            ]
        PeriodStartDuration start duration ->
          mconcat
            [ validateImpreciseUTCTime start,
              declare "The duration is positive" $
                durationNominalDiffTime duration > 0
            ]
    ]

instance NFData Period

instance IsPropertyType Period where
  propertyTypeValueType Proxy = ValueDataTypePeriod
  propertyTypeP clv = do
    let t = contentLineValueRaw clv
    case T.splitOn "/" t of
      [startStr, endOrDurationStr] -> do
        startDateTime <- parseDateTimeUTC startStr
        endOrDuration <-
          (Left <$> parseDateTimeUTC endOrDurationStr)
            `altConform` (Right <$> parseDuration endOrDurationStr)
        let period = case endOrDuration of
              Left end -> PeriodStartEnd startDateTime end
              Right duration -> PeriodStartDuration startDateTime duration
        if isValid period
          then pure period
          else unfixableError $ PropertyTypeParseErrorUnparseablePeriod t
      _ -> unfixableError $ PropertyTypeParseErrorUnparseablePeriod t
  propertyTypeB =
    mkSimpleContentLineValue
      . T.intercalate "/"
      . ( \case
            PeriodStartEnd start end ->
              [ renderDateTimeUTC start,
                renderDateTimeUTC end
              ]
            PeriodStartDuration start duration ->
              [ renderDateTimeUTC start,
                renderDuration duration
              ]
        )

instance IsPropertyType (NESet Period) where
  propertyTypeValueType Proxy = ValueDataTypePeriod
  propertyTypeP = propertyTypeNESetP
  propertyTypeB = propertyTypeNESetB
