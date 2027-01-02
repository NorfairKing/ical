{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.Date
  ( Date (..),
    parseDate,
    renderDate,
    dateB,
    dateP,
    withoutTimeZoneIdentifierP,
    reportUTCValuesOmitted,
    endsInUTCDesignator,

    -- * Computation
    dateAddDays,
    diffDates,

    -- * Helpers
    dateFormatStr,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad (forM_)
import qualified Data.Map.Strict as M
import Data.Proxy
import Data.Set.NonEmpty (NESet)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.Repair
import ICal.WholeTime (validateDay)

-- | Date
--
-- === [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- Value Name:  DATE
--
-- Purpose:  This value type is used to identify values that contain a
--    calendar date.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     date               = date-value
--
--     date-value         = date-fullyear date-month date-mday
--     date-fullyear      = 4DIGIT
--     date-month         = 2DIGIT        ;01-12
--     date-mday          = 2DIGIT        ;01-28, 01-29, 01-30, 01-31
--                                        ;based on month/year
--
-- Description:  If the property permits, multiple "date" values are
--    specified as a COMMA-separated list of values.  The format for the
--    value type is based on the [ISO.8601.2004] complete
--    representation, basic format for a calendar date.  The textual
--    format specifies a four-digit year, two-digit month, and two-digit
--    day of the month.  There are no separator characters between the
--    year, month, and day component text.
--
--    No additional content value encoding (i.e., BACKSLASH character
--    encoding, see Section 3.3.11) is defined for this value type.
--
-- Example:  The following represents July 14, 1997:
--
--     19970714
-- @
newtype Date = Date {unDate :: Time.Day}
  deriving (Show, Eq, Ord, Generic)

instance Validity Date where
  validate = validateDate

{-# ANN validateDate ("DisableMutations" :: String) #-}
validateDate :: Date -> Validation
validateDate date =
  mconcat
    [ genericValidate date,
      validateDay (unDate date)
    ]

instance NFData Date

instance IsPropertyType Date where
  propertyTypeValueType Proxy = ValueDataTypeDate
  propertyTypeP = dateP
  propertyTypeB = dateB

instance IsPropertyType (NESet Date) where
  propertyTypeValueType Proxy = ValueDataTypeDate

  -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
  --
  -- @
  -- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
  -- @
  propertyTypeP clv = infallible (withoutTimeZoneIdentifierP clv) >>= propertyTypeNESetP

  propertyTypeB = propertyTypeNESetB

diffDates :: Date -> Date -> Integer
diffDates (Date a) (Date b) = Time.diffDays a b

dateAddDays :: Integer -> Date -> Date
dateAddDays diff (Date a) = Date $ Time.addDays diff a

-- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- date               = date-value
-- @
dateP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void Date
dateP clv = infallible (withoutTimeZoneIdentifierP clv) >>= parseDate . contentLineValueRaw

-- | Omit the TZID of a DATE or of a time in UTC, as a fixable error.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- tzidparam  = "TZID" "=" [tzidprefix] paramtext
-- [...]
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
--
-- [Erratum 5505](https://www.rfc-editor.org/errata/eid5505)
--
-- @
-- It should say:
--
--        tzidparam  = "TZID" "=" [tzidprefix] param-value
-- @
--
-- A parser of a list of values must use this on the whole list, because the
-- parser of each value does not see the parameters.
withoutTimeZoneIdentifierP :: ContentLineValue -> Conform Void PropertyTypeFixableError Void ContentLineValue
withoutTimeZoneIdentifierP clv = do
  let name = parameterName (Proxy :: Proxy TimeZoneIdentifierParam)
  let params = contentLineValueParams clv
  forM_ (M.lookup name params) $ mapM_ $ emitFixableError . PropertyTypeFixableErrorParameterOmitted name
  pure clv {contentLineValueParams = M.delete name params}

-- | Report each value in UTC that is left out of a list with a TZID.
--
-- Such a list contradicts itself, because the TZID must not apply to the values
-- in UTC.
-- Without the TZID, the other values would be floating, which can be another
-- time for each of them, so it is the values in UTC that are left out.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
reportUTCValuesOmitted :: [Text] -> Conform Void PropertyTypeFixableError Void ()
reportUTCValuesOmitted = mapM_ $ emitFixableError . PropertyTypeFixableErrorUTCValueOmitted

-- | Whether a time says that it is in UTC.
--
-- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- time-utc     = "Z"
-- @
endsInUTCDesignator :: Text -> Bool
endsInUTCDesignator = T.isSuffixOf "Z" . asciiToUpper . T.stripEnd

-- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- date               = date-value
-- @
dateB :: Date -> ContentLineValue
dateB = mkSimpleContentLineValue . renderDate

-- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- date               = date-value
--
-- date-value         = date-fullyear date-month date-mday
--
-- date-fullyear      = 4DIGIT
--
-- date-month         = 2DIGIT        ;01-12
--
-- date-mday          = 2DIGIT        ;01-28, 01-29, 01-30, 01-31
--                                    ;based on month/year
-- @
parseDate :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError void Date
parseDate = fmap Date . parseTimeStr dateFormatStr . T.unpack

-- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- date               = date-value
--
-- date-value         = date-fullyear date-month date-mday
--
-- date-fullyear      = 4DIGIT
--
-- date-month         = 2DIGIT        ;01-12
--
-- date-mday          = 2DIGIT        ;01-28, 01-29, 01-30, 01-31
--                                    ;based on month/year
-- @
renderDate :: Date -> Text
renderDate = T.pack . Time.formatTime Time.defaultTimeLocale dateFormatStr . unDate

dateFormatStr :: String
dateFormatStr = "%0Y%m%d"
