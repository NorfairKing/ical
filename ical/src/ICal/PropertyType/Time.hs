{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.Time
  ( Time (..),
    timeP,
    timesP,
    timeB,
    timeTimeZone,
    timeTimeZoneIdentifierParams,
    validateTimesTimeZone,
    withoutUnknownLeapSecond,

    -- * Helpers
  )
where

import Conformance
import Control.DeepSeq
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isNothing, maybeToList)
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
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
import ICal.PropertyType.Date (endsInUTCDesignator, withoutTimeZoneIdentifierP)
import ICal.Repair
import ICal.WholeTime

-- | Time
--
-- === [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- Value Name:  TIME
--
-- Purpose:  This value type is used to identify values that contain a
--    time of day.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     time         = time-hour time-minute time-second [time-utc]
--
--     time-hour    = 2DIGIT        ;00-23
--     time-minute  = 2DIGIT        ;00-59
--     time-second  = 2DIGIT        ;00-60
--     ;The "60" value is used to account for positive "leap" seconds.
--
--     time-utc     = "Z"
--
-- Description:  If the property permits, multiple "time" values are
--    specified by a COMMA-separated list of values.  No additional
--    content value encoding (i.e., BACKSLASH character encoding, see
--    Section 3.3.11) is defined for this value type.
--
--    The "TIME" value type is used to identify values that contain a
--    time of day.  The format is based on the [ISO.8601.2004] complete
--    representation, basic format for a time of day.  The text format
--    consists of a two-digit, 24-hour of the day (i.e., values 00-23),
--    two-digit minute in the hour (i.e., values 00-59), and two-digit
--    seconds in the minute (i.e., values 00-60).  The seconds value of
--    60 MUST only be used to account for positive "leap" seconds.
--    Fractions of a second are not supported by this format.
--
--    In parallel to the "DATE-TIME" definition above, the "TIME" value
--    type expresses time values in three forms:
--
--    The form of time with UTC offset MUST NOT be used.  For example,
--    the following is not valid for a time value:
--
--     230000-0800        ;Invalid time format
--
--    FORM #1 LOCAL TIME
--
--    The local time form is simply a time value that does not contain
--    the UTC designator nor does it reference a time zone.  For
--    example, 11:00 PM:
--
--     230000
--    Time values of this type are said to be "floating" and are not
--    bound to any time zone in particular.  They are used to represent
--    the same hour, minute, and second value regardless of which time
--    zone is currently being observed.  For example, an event can be
--    defined that indicates that an individual will be busy from 11:00
--    AM to 1:00 PM every day, no matter which time zone the person is
--    in.  In these cases, a local time can be specified.  The recipient
--    of an iCalendar object with a property value consisting of a local
--    time, without any relative time zone information, SHOULD interpret
--    the value as being fixed to whatever time zone the "ATTENDEE" is
--    in at any given moment.  This means that two "Attendees", may
--    participate in the same event at different UTC times; floating
--    time SHOULD only be used where that is reasonable behavior.
--
--    In most cases, a fixed time is desired.  To properly communicate a
--    fixed time in a property value, either UTC time or local time with
--    time zone reference MUST be specified.
--
--    The use of local time in a TIME value without the "TZID" property
--    parameter is to be interpreted as floating time, regardless of the
--    existence of "VTIMEZONE" calendar components in the iCalendar
--    object.
--
--    FORM #2: UTC TIME
--
--    UTC time, or absolute time, is identified by a LATIN CAPITAL
--    LETTER Z suffix character, the UTC designator, appended to the
--    time value.  For example, the following represents 07:00 AM UTC:
--
--     070000Z
--
--    The "TZID" property parameter MUST NOT be applied to TIME
--    properties whose time values are specified in UTC.
--
--    FORM #3: LOCAL TIME AND TIME ZONE REFERENCE
--
--    The local time with reference to time zone information form is
--    identified by the use the "TZID" property parameter to reference
--    the appropriate time zone definition.  "TZID" is discussed in
--    detail in Section 3.2.19.
--
-- Example:  The following represents 8:30 AM in New York in winter,
--    five hours behind UTC, in each of the three formats:
--
--     083000
--     133000Z
--     TZID=America/New_York:083000
-- @
--
-- TODO figure out if we can adhere to this SHOULD:
-- @
--    The recipient
--    of an iCalendar object with a property value consisting of a local
--    time, without any relative time zone information, SHOULD interpret
--    the value as being fixed to whatever time zone the "ATTENDEE" is
--    in at any given moment.
-- @
--
-- [section 5](https://datatracker.ietf.org/doc/html/rfc5545#section-5)
--
-- @
-- 5.  If seconds of the minute are not supported by an implementation,
--     then a value of "00" SHOULD be specified for the seconds
--     component in a time value.
-- @
--
-- This library supports seconds.
data Time
  = -- |
    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- FORM #1 LOCAL TIME
    -- @
    TimeFloating !WholeTimeOfDay
  | -- |
    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- FORM #2: UTC TIME
    -- @
    TimeUTC !WholeTimeOfDay
  | -- |
    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- FORM #3: LOCAL TIME AND TIME ZONE REFERENCE
    -- @
    TimeZoned !TimeZoneIdentifierParam !WholeTimeOfDay
  deriving (Show, Eq, Ord, Generic)

instance Validity Time where
  validate = validateTime

{-# ANN validateTime ("DisableMutations" :: String) #-}
validateTime :: Time -> Validation
validateTime time =
  mconcat
    [ genericValidate time,
      case time of
        TimeFloating _ -> valid
        TimeUTC timeOfDay -> validateUTCTimeOfDay timeOfDay
        TimeZoned _ _ -> valid
    ]

instance NFData Time

instance IsPropertyType Time where
  propertyTypeValueType Proxy = ValueDataTypeTime
  propertyTypeP = timeP
  propertyTypeB = timeB

-- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- time         = time-hour time-minute time-second [time-utc]
--
-- time-hour    = 2DIGIT        ;00-23
--
-- time-minute  = 2DIGIT        ;00-59
--
-- time-second  = 2DIGIT        ;00-60
-- ;The "60" value is used to account for positive "leap" seconds.
--
-- time-utc     = "Z"
-- @
--
-- A value that ends in "Z" is in UTC, so a TZID on it is omitted, as a fixable
-- error.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
timeP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void Time
timeP clv@ContentLineValue {..}
  | endsInUTCDesignator contentLineValueRaw = do
      _ <- infallible $ withoutTimeZoneIdentifierP clv
      TimeUTC <$> parseTimeOfDayUTC (T.unpack contentLineValueRaw)
  | otherwise = case lookupParam contentLineValueParams of
      Nothing -> TimeFloating <$> parseTimeOfDay timeFloatingFormatStr (T.unpack contentLineValueRaw)
      Just conformTzid ->
        TimeZoned
          <$> propertyTypeParameterP conformTzid
          <*> parseTimeOfDay timeZonedFormatStr (T.unpack contentLineValueRaw)

-- | Parse the times of one property, in order and with any duplicates.
--
-- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- time         = time-hour time-minute time-second [time-utc]
-- [...]
-- Description:  If the property permits, multiple "time" values are
--    specified by a COMMA-separated list of values.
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
timesP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void (NonEmpty Time)
timesP clv = do
  times <- valueListP clv
  case lookupParam (contentLineValueParams clv) of
    Nothing -> pure times
    Just conformTzid
      | all (isNothing . floatingTimeOfDay) times -> times <$ infallible (withoutTimeZoneIdentifierP clv)
      | otherwise -> case traverse floatingTimeOfDay times of
          Nothing -> unfixableError $ PropertyTypeParseErrorTimeStr timeZonedFormatStr (T.unpack (contentLineValueRaw clv))
          Just timesOfDay -> do
            tzid <- propertyTypeParameterP conformTzid
            pure $ NE.map (TimeZoned tzid) timesOfDay

floatingTimeOfDay :: Time -> Maybe WholeTimeOfDay
floatingTimeOfDay = \case
  TimeFloating timeOfDay -> Just timeOfDay
  TimeUTC _ -> Nothing
  TimeZoned _ _ -> Nothing

-- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- time         = time-hour time-minute time-second [time-utc]
--
-- time-hour    = 2DIGIT        ;00-23
--
-- time-minute  = 2DIGIT        ;00-59
--
-- time-second  = 2DIGIT        ;00-60
-- ;The "60" value is used to account for positive "leap" seconds.
--
-- time-utc     = "Z"
-- @
timeB :: Time -> ContentLineValue
timeB =
  \case
    TimeFloating tod -> mkSimpleContentLineValue $ renderTimeOfDay timeFloatingFormatStr tod
    TimeUTC tod -> mkSimpleContentLineValue $ renderTimeOfDay timeUTCFormatStr tod
    TimeZoned tzidParam tod ->
      insertParam tzidParam $
        mkSimpleContentLineValue $
          renderTimeOfDay timeZonedFormatStr tod

-- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- time         = time-hour time-minute time-second [time-utc]
--
-- time-hour    = 2DIGIT        ;00-23
--
-- time-minute  = 2DIGIT        ;00-59
--
-- time-second  = 2DIGIT        ;00-60
-- ;The "60" value is used to account for positive "leap" seconds.
--
-- time-utc     = "Z"
-- @
parseTimeOfDayUTC :: String -> Conform PropertyTypeParseError PropertyTypeFixableError void WholeTimeOfDay
parseTimeOfDayUTC s = parseTimeOfDay timeUTCFormatStr s >>= infallible . withoutUnknownLeapSecond (T.pack s)

-- | Read a second 60 in UTC that is not a leap second as the second 59, given
-- the whole text, for the report.
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- Implementations that do not support leap seconds SHOULD interpret
-- the second 60 as equivalent to the second 59.
-- @
withoutUnknownLeapSecond :: Text -> WholeTimeOfDay -> Conform Void PropertyTypeFixableError Void WholeTimeOfDay
withoutUnknownLeapSecond t timeOfDay =
  if validationIsValid (validateUTCTimeOfDay timeOfDay)
    then pure timeOfDay
    else do
      emitFixableError $ PropertyTypeFixableErrorNotLeapSecond t
      pure timeOfDay {wholeTimeOfDaySecond = 59}

-- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- time         = time-hour time-minute time-second [time-utc]
--
-- time-hour    = 2DIGIT        ;00-23
--
-- time-minute  = 2DIGIT        ;00-59
--
-- time-second  = 2DIGIT        ;00-60
-- ;The "60" value is used to account for positive "leap" seconds.
--
-- time-utc     = "Z"
-- @
parseTimeOfDay :: String -> String -> Conform PropertyTypeParseError PropertyTypeFixableError void WholeTimeOfDay
parseTimeOfDay formatStr s = floorTimeOfDay <$> parseTimeStr formatStr s

-- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- time         = time-hour time-minute time-second [time-utc]
--
-- time-hour    = 2DIGIT        ;00-23
--
-- time-minute  = 2DIGIT        ;00-59
--
-- time-second  = 2DIGIT        ;00-60
-- ;The "60" value is used to account for positive "leap" seconds.
--
-- time-utc     = "Z"
-- @
renderTimeOfDay :: String -> WholeTimeOfDay -> Text
renderTimeOfDay formatStr = T.pack . Time.formatTime Time.defaultTimeLocale formatStr . toTimeOfDay

timeFloatingFormatStr :: String
timeFloatingFormatStr = "%H%M%S"

timeUTCFormatStr :: String
timeUTCFormatStr = "%H%M%SZ"

timeZonedFormatStr :: String
timeZonedFormatStr = "%H%M%S"

-- | The time zone that this is in, if any
timeTimeZoneIdentifierParams :: Time -> Set TimeZoneIdentifierParam
timeTimeZoneIdentifierParams = S.fromList . maybeToList . timeTimeZone

timeTimeZone :: Time -> Maybe TimeZoneIdentifierParam
timeTimeZone = \case
  TimeFloating _ -> Nothing
  TimeUTC _ -> Nothing
  TimeZoned tzid _ -> Just tzid

-- | That times can be the values of one property, whose TZID applies to all of
-- them.
--
-- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
--
-- @
-- The "TZID" property parameter MUST NOT be applied to DATE
-- properties and DATE-TIME or TIME properties whose time values are
-- specified in UTC.
-- @
{-# ANN validateTimesTimeZone ("DisableMutations" :: String) #-}
validateTimesTimeZone :: NonEmpty Time -> Validation
validateTimesTimeZone (time :| times) =
  declare "The times have the same TZID, or all have none" $
    all ((== timeTimeZone time) . timeTimeZone) times
