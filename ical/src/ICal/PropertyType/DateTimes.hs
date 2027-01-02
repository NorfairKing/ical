{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.DateTimes
  ( DateTimes (..),
    dateTimesB,
    dateTimesP,
    dateTimesTimesInTimeZones,
  )
where

import Conformance
import Control.DeepSeq
import Data.List.NonEmpty (NonEmpty (..))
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
import ICal.PropertyType.Time (TimeInTimeZone)
import ICal.Repair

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

-- | The TZID of a property applies to all of its values.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
{-# ANN validateDateTimes ("DisableMutations" :: String) #-}
validateDateTimes :: DateTimes -> Validation
validateDateTimes dateTimes =
  mconcat
    [ genericValidate dateTimes,
      let dateTime :| others = NES.toList (unDateTimes dateTimes)
       in declare "The date-times have the same TZID, or all have none" $
            all ((== dateTimeTimeZone dateTime) . dateTimeTimeZone) others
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
dateTimesP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void DateTimes
dateTimesP clv = case T.splitOn "," (contentLineValueRaw clv) of
  value : otherValues | not (T.null (contentLineValueRaw clv)) -> do
    let values = value :| otherValues
    ContentLineValue {contentLineValueParams} <-
      if all endsInUTCDesignator values
        then infallible $ withoutTimeZoneIdentifierP clv
        else pure clv
    DateTimes . NES.fromList <$> case lookupParam contentLineValueParams of
      Nothing -> mapM (dateTimeP . mkSimpleContentLineValue) values
      Just conformTzid -> do
        tzid <- propertyTypeParameterP conformTzid
        mapM (fmap (DateTimeZoned tzid) . parseDateTimeFloating) values
  _ -> unfixableError PropertyTypeParseErrorEmptyList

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

-- | These times, if they are in a time zone
dateTimesTimesInTimeZones :: DateTimes -> Set TimeInTimeZone
dateTimesTimesInTimeZones = foldMap dateTimeTimesInTimeZones . unDateTimes
