{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.UTCOffset
  ( UTCOffset (..),
    parseUTCOffset,
    renderUTCOffset,

    -- * Computation
    utcOffsetLocalTimeToUTC,
    utcOffsetUTCToLocalTime,
    utcOffsetAllowsLocalTime,

    -- * Helpers
    utcOffsetAbsBound,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad (when)
import qualified Data.Char as Char
import Data.Int
import Data.Proxy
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
import ICal.WholeTime
import Text.Read

-- | UTC Offset
--
-- === [section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
--
-- @
--    Value Name:  UTC-OFFSET
--
--    Purpose:  This value type is used to identify properties that contain
--       an offset from UTC to local time.
--
--    Format Definition:  This value type is defined by the following
--       notation:
--
--        utc-offset = time-numzone
--
--        time-numzone = ("+" / "-") time-hour time-minute [time-second]
--
--    Description:  The PLUS SIGN character MUST be specified for positive
--       UTC offsets (i.e., ahead of UTC).  The HYPHEN-MINUS character MUST
--       be specified for negative UTC offsets (i.e., behind of UTC).  The
--
--       value of "-0000" and "-000000" are not allowed.  The time-second,
--       if present, MUST NOT be 60; if absent, it defaults to zero.
--
--       No additional content value encoding (i.e., BACKSLASH character
--       encoding, see Section 3.3.11) is defined for this value type.
--
--    Example:  The following UTC offsets are given for standard time for
--       New York (five hours behind UTC) and Geneva (one hour ahead of
--       UTC):
--
--        -0500
--
--        +0100
-- @
newtype UTCOffset = UTCOffset {unUTCOffset :: Int32}
  deriving (Show, Eq, Ord, Generic)

instance Validity UTCOffset where
  validate = validateUTCOffset

{-# ANN validateUTCOffset ("DisableMutations" :: String) #-}
validateUTCOffset :: UTCOffset -> Validation
validateUTCOffset uo@(UTCOffset offsetSeconds) =
  mconcat
    [ genericValidate uo,
      -- time-hour = 2DIGIT ;00-23
      declare "the offset is less than a day" $
        -utcOffsetAbsBound < offsetSeconds && offsetSeconds < utcOffsetAbsBound
    ]

-- | Exclusive, because the time-hour of an offset is at most 23.
utcOffsetAbsBound :: Int32
utcOffsetAbsBound = 24 * 60 * 60

instance NFData UTCOffset

instance IsPropertyType UTCOffset where
  propertyTypeValueType Proxy = ValueDataTypeUTCOffset

  -- [section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
  --
  -- @
  -- utc-offset = time-numzone
  -- @
  propertyTypeP ContentLineValue {..} = parseUTCOffset contentLineValueRaw

  -- [section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
  --
  -- @
  -- utc-offset = time-numzone
  -- @
  propertyTypeB = mkSimpleContentLineValue . renderUTCOffset

-- | @utc-offset = time-numzone@, where a missing sign and a negative zero are
-- fixable errors.
--
-- [section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
--
-- @
-- utc-offset = time-numzone
--
-- time-numzone = ("+" / "-") time-hour time-minute [time-second]
-- @
parseUTCOffset :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void UTCOffset
parseUTCOffset t = do
  let readBounded :: Int32 -> String -> Maybe Int32
      readBounded bound digits =
        if all Char.isDigit digits
          then do
            n <- readMaybe digits
            if n <= bound then pure n else Nothing
          else Nothing
  let unsignedP :: String -> Conform PropertyTypeParseError PropertyTypeFixableError Void Int32
      unsignedP str =
        maybe (unfixableError $ PropertyTypeParseErrorUnparseableUTCOffset t) pure $ case str of
          [h1, h2, m1, m2] -> do
            h <- readBounded 23 [h1, h2]
            m <- readBounded 59 [m1, m2]
            pure $ (h * 60 + m) * 60
          [h1, h2, m1, m2, s1, s2] -> do
            h <- readBounded 23 [h1, h2]
            m <- readBounded 59 [m1, m2]
            -- The time-second, if present, MUST NOT be 60
            s <- readBounded 59 [s1, s2]
            pure $ (h * 60 + m) * 60 + s
          _ -> Nothing
  UTCOffset <$> case T.unpack t of
    ('+' : rest) -> unsignedP rest
    ('-' : rest) -> do
      offset <- unsignedP rest
      infallible $ reportNegativeZeroUTCOffset t offset
      pure $ negate offset
    str -> do
      offset <- unsignedP str
      infallible $ reportUTCOffsetWithoutSign t
      pure offset

-- | Report an offset of zero that was written with a minus.
--
-- [section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
--
-- @
-- value of "-0000" and "-000000" are not allowed.
-- @
reportNegativeZeroUTCOffset :: Text -> Int32 -> Conform Void PropertyTypeFixableError Void ()
reportNegativeZeroUTCOffset t offset =
  when (offset == 0) $ emitFixableError $ PropertyTypeFixableErrorUTCOffsetNegativeZero t

-- | Report an offset without a sign, and that it was read as a positive one.
reportUTCOffsetWithoutSign :: Text -> Conform Void PropertyTypeFixableError Void ()
reportUTCOffsetWithoutSign = emitFixableError . PropertyTypeFixableErrorUTCOffsetWithoutSign

-- [section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
--
-- @
-- utc-offset = time-numzone
--
-- time-numzone = ("+" / "-") time-hour time-minute [time-second]
-- @
renderUTCOffset :: UTCOffset -> Text
renderUTCOffset =
  T.pack
    . ( \i ->
          let sign = if i >= 0 then '+' else '-'
              a = abs i
              (totalMinutes, seconds) = a `quotRem` 60
              zeroPad = \case
                [] -> "00"
                [c] -> ['0', c]
                s -> s
              secondStr = zeroPad $ show @Int32 seconds
              (hours, minutes) = totalMinutes `quotRem` 60
              minutesStr = zeroPad $ show @Int32 minutes
              hoursStr = zeroPad $ show @Int32 hours
           in sign : hoursStr ++ minutesStr ++ (if seconds == 0 then "" else secondStr)
      )
    . unUTCOffset

-- | The instant of a local time at an offset from UTC
--
-- This keeps the seconds of the offset, which a 'Time.TimeZone' cannot hold.
utcOffsetLocalTimeToUTC :: UTCOffset -> WholeLocalTime -> WholeUTCTime
utcOffsetLocalTimeToUTC offset =
  let (timeZone, seconds) = splitUTCOffset offset
      -- Adding even zero seconds would move a leap second to the next day.
      subtractSeconds :: WholeUTCTime -> WholeUTCTime
      subtractSeconds = if seconds == 0 then id else addSecondsToUTCTime (negate seconds)
   in subtractSeconds . wholeLocalTimeToUTC timeZone

-- | The local time of an instant at an offset from UTC
--
-- This keeps the seconds of the offset, which a 'Time.TimeZone' cannot hold.
utcOffsetUTCToLocalTime :: UTCOffset -> WholeUTCTime -> WholeLocalTime
utcOffsetUTCToLocalTime offset =
  let (timeZone, seconds) = splitUTCOffset offset
      -- Adding even zero seconds would move a leap second to the next minute.
      addSeconds :: WholeLocalTime -> WholeLocalTime
      addSeconds = if seconds == 0 then id else addSecondsToLocalTime seconds
   in addSeconds . wholeUTCToLocalTime timeZone

-- | Whether a local time can be one at this offset from UTC
--
-- A positive leap second is the last second of a day in UTC, so the offset
-- decides which local times can have the second 60.
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- A time value MUST only specify the second 60 when specifying a
-- positive leap second.
-- @
utcOffsetAllowsLocalTime :: UTCOffset -> WholeLocalTime -> Bool
utcOffsetAllowsLocalTime offset localTime =
  wholeTimeOfDaySecond (wholeLocalTimeTimeOfDay localTime) <= 59
    || wholeUTCTimeSecondOfDay (utcOffsetLocalTimeToUTC offset localTime) == 86400

-- | The whole minutes of an offset, and the seconds that are left
--
-- This is not exported, because the time zone alone is not the offset.
splitUTCOffset :: UTCOffset -> (Time.TimeZone, Integer)
splitUTCOffset (UTCOffset offset) =
  let (minutes, seconds) = offset `quotRem` 60
   in (Time.minutesToTimeZone (fromIntegral minutes), toInteger seconds)
