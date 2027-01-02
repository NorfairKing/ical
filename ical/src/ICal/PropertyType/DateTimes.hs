{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.DateTimes
  ( DateTimes (..),
    dateTimesB,
    dateTimesP,
    dateTimeListP,
    validateDateTimesTimeZone,
    dateTimesTimeZoneIdentifierParams,
  )
where

import Conformance
import Control.DeepSeq
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isNothing)
import Data.Proxy
import Data.Set (Set)
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.PropertyType.Date
import ICal.PropertyType.DateTime
import ICal.Repair
import ICal.WholeTime

-- | The date-times of one EXDATE or RDATE
--
-- A list can have both floating date-times and date-times in UTC.
--
-- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
--
-- @
-- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
-- [...]
-- exdtval    = date-time / date
-- ;Value MUST match value type
-- @
newtype DateTimes = DateTimes {unDateTimes :: NESet DateTime}
  deriving (Show, Eq, Ord, Generic)

instance Validity DateTimes where
  validate = validateDateTimes

{-# ANN validateDateTimes ("DisableMutations" :: String) #-}
validateDateTimes :: DateTimes -> Validation
validateDateTimes dateTimes =
  mconcat
    [ genericValidate dateTimes,
      validateDateTimesTimeZone (NES.toList (unDateTimes dateTimes))
    ]

instance NFData DateTimes

instance IsPropertyType DateTimes where
  propertyTypeValueType Proxy = ValueDataTypeDateTime
  propertyTypeP = dateTimesP
  propertyTypeB = dateTimesB

-- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
--
-- @
-- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
-- [...]
-- exdtval    = date-time / date
-- ;Value MUST match value type
-- @
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- date-time  = date "T" time ;As specified in the DATE and TIME
--                            ;value definitions
-- @
dateTimesP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void DateTimes
dateTimesP = fmap (DateTimes . NES.fromList) . dateTimeListP

-- | Parse the date-times of one property, in order and with any duplicates.
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- date-time  = date "T" time ;As specified in the DATE and TIME
--                            ;value definitions
-- [...]
-- Description:  If the property permits, multiple "DATE-TIME" values
--    are specified as a COMMA-separated list of values.
-- @
--
-- The TZID applies to the whole list.
-- If all values are in UTC, then it is omitted, as a fixable error.
-- If only some of them are, then it can neither apply to nor be left out of the
-- list, so that is refused.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
dateTimeListP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void (NonEmpty DateTime)
dateTimeListP clv = do
  dateTimes <- valueListP clv
  case lookupParam (contentLineValueParams clv) of
    Nothing -> pure dateTimes
    Just conformTzid
      | all (isNothing . floatingLocalTime) dateTimes -> dateTimes <$ infallible (withoutTimeZoneIdentifierP clv)
      | otherwise -> case traverse floatingLocalTime dateTimes of
          Nothing -> unfixableError $ PropertyTypeParseErrorTimeStr dateTimeZonedFormatStr (T.unpack (contentLineValueRaw clv))
          Just localTimes -> do
            tzid <- propertyTypeParameterP conformTzid
            pure $ NE.map (DateTimeZoned tzid) localTimes

floatingLocalTime :: DateTime -> Maybe WholeLocalTime
floatingLocalTime = \case
  DateTimeFloating localTime -> Just localTime
  DateTimeUTC _ -> Nothing
  DateTimeZoned _ _ -> Nothing

-- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
--
-- @
-- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
-- [...]
-- exdtval    = date-time / date
-- ;Value MUST match value type
-- @
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- date-time  = date "T" time ;As specified in the DATE and TIME
--                            ;value definitions
-- @
dateTimesB :: DateTimes -> ContentLineValue
dateTimesB = propertyTypeNESetB . unDateTimes

-- | That date-times can be the values of one property, whose TZID applies to
-- all of them.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
{-# ANN validateDateTimesTimeZone ("DisableMutations" :: String) #-}
validateDateTimesTimeZone :: NonEmpty DateTime -> Validation
validateDateTimesTimeZone (dateTime :| dateTimes) =
  declare "The date-times have the same TZID, or all have none" $
    all ((== dateTimeTimeZone dateTime) . dateTimeTimeZone) dateTimes

-- | The time zone that these are in, if any
dateTimesTimeZoneIdentifierParams :: DateTimes -> Set TimeZoneIdentifierParam
dateTimesTimeZoneIdentifierParams = foldMap dateTimeTimeZoneIdentifierParams . unDateTimes
