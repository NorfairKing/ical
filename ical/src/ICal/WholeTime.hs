{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE RecordWildCards #-}

-- | Times that hold a whole number of seconds
--
-- iCalendar cannot represent a fraction of a second, but the types in
-- "Data.Time" can hold one, so a value of those types may be impossible to
-- render without losing part of it.
-- They can also hold a year that four digits cannot write.
-- A valid value of the types in this module can always be rendered.
module ICal.WholeTime
  ( -- * Day
    validateDay,

    -- * Time of day
    WholeTimeOfDay (..),
    wholeMidnight,
    toTimeOfDay,
    floorTimeOfDay,
    validateUTCTimeOfDay,

    -- * Local time
    WholeLocalTime (..),
    toLocalTime,
    floorLocalTime,
    addSecondsToLocalTime,
    diffLocalTimeSeconds,
    interpretLeapSecond,

    -- * UTC time
    WholeUTCTime (..),
    toUTCTime,
    floorUTCTime,
    addSecondsToUTCTime,
    diffUTCTimeSeconds,

    -- * Between local time and UTC time
    wholeUTCToLocalTime,
    wholeLocalTimeToUTC,
  )
where

import Control.DeepSeq
import qualified Data.Time as Time
import Data.Validity
import Data.Validity.Time ()
import Data.Word
import GHC.Generics (Generic)
import ICal.Number

-- | A day that a @date-value@ can write.
--
-- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
--     date-fullyear      = 4DIGIT
-- @
validateDay :: Time.Day -> Validation
validateDay day =
  let (year, _, _) = Time.toGregorian day
   in declare "The year has four digits" $ 0 <= year && year <= 9999

-- | A time of day, without a fraction of a second.
--
-- The second can be 60, for a leap second, like in 'Time.TimeOfDay'.
data WholeTimeOfDay = WholeTimeOfDay
  { wholeTimeOfDayHour :: !Word8,
    wholeTimeOfDayMinute :: !Word8,
    wholeTimeOfDaySecond :: !Word8
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity WholeTimeOfDay where
  validate = validateWholeTimeOfDay

{-# ANN validateWholeTimeOfDay ("DisableMutations" :: String) #-}
validateWholeTimeOfDay :: WholeTimeOfDay -> Validation
validateWholeTimeOfDay timeOfDay@WholeTimeOfDay {..} =
  mconcat
    [ genericValidate timeOfDay,
      declare "The hour is at most 23" $ wholeTimeOfDayHour <= 23,
      declare "The minute is at most 59" $ wholeTimeOfDayMinute <= 59,
      declare "The second is at most 60" $ wholeTimeOfDaySecond <= 60
    ]

instance NFData WholeTimeOfDay

wholeMidnight :: WholeTimeOfDay
wholeMidnight =
  WholeTimeOfDay
    { wholeTimeOfDayHour = 0,
      wholeTimeOfDayMinute = 0,
      wholeTimeOfDaySecond = 0
    }

toTimeOfDay :: WholeTimeOfDay -> Time.TimeOfDay
toTimeOfDay WholeTimeOfDay {..} =
  Time.TimeOfDay
    { Time.todHour = fromIntegral wholeTimeOfDayHour,
      Time.todMin = fromIntegral wholeTimeOfDayMinute,
      Time.todSec = word8ToPico wholeTimeOfDaySecond
    }

-- | Drop the fraction of the second.
floorTimeOfDay :: Time.TimeOfDay -> WholeTimeOfDay
floorTimeOfDay Time.TimeOfDay {..} =
  WholeTimeOfDay
    { wholeTimeOfDayHour = intToWord8Clamped todHour,
      wholeTimeOfDayMinute = intToWord8Clamped todMin,
      wholeTimeOfDaySecond = integerToWord8Clamped (floor todSec)
    }

-- | A time of day that UTC can have.
--
-- A positive leap second is the last second of a day in UTC, so the second can
-- only be 60 there.
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- A time value MUST only specify the second 60 when specifying a
-- positive leap second.
-- @
validateUTCTimeOfDay :: WholeTimeOfDay -> Validation
validateUTCTimeOfDay timeOfDay =
  declare "The second is at most 59, or this is the leap second 23:59:60" $
    wholeTimeOfDaySecond timeOfDay <= 59 || timeOfDay == WholeTimeOfDay 23 59 60

-- | A local date and time, without a fraction of a second.
data WholeLocalTime = WholeLocalTime
  { wholeLocalTimeDay :: !Time.Day,
    wholeLocalTimeTimeOfDay :: !WholeTimeOfDay
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity WholeLocalTime where
  validate = validateWholeLocalTime

{-# ANN validateWholeLocalTime ("DisableMutations" :: String) #-}
validateWholeLocalTime :: WholeLocalTime -> Validation
validateWholeLocalTime localTime@WholeLocalTime {..} =
  mconcat
    [ genericValidate localTime,
      validateDay wholeLocalTimeDay
    ]

instance NFData WholeLocalTime

toLocalTime :: WholeLocalTime -> Time.LocalTime
toLocalTime WholeLocalTime {..} =
  Time.LocalTime
    { Time.localDay = wholeLocalTimeDay,
      Time.localTimeOfDay = toTimeOfDay wholeLocalTimeTimeOfDay
    }

-- | Drop the fraction of the second.
floorLocalTime :: Time.LocalTime -> WholeLocalTime
floorLocalTime Time.LocalTime {..} =
  WholeLocalTime
    { wholeLocalTimeDay = localDay,
      wholeLocalTimeTimeOfDay = floorTimeOfDay localTimeOfDay
    }

-- | This can leave the years that four digits can write.
addSecondsToLocalTime :: Integer -> WholeLocalTime -> WholeLocalTime
addSecondsToLocalTime seconds localTime =
  let timeOfDay = wholeLocalTimeTimeOfDay localTime
      (days, second) = (timeOfDaySeconds timeOfDay + seconds) `divMod` 86400
   in WholeLocalTime
        { wholeLocalTimeDay = Time.addDays days (wholeLocalTimeDay localTime),
          wholeLocalTimeTimeOfDay = secondsTimeOfDay second
        }

-- | The number of seconds since midnight
timeOfDaySeconds :: WholeTimeOfDay -> Integer
timeOfDaySeconds WholeTimeOfDay {..} =
  (toInteger wholeTimeOfDayHour * 60 + toInteger wholeTimeOfDayMinute) * 60 + toInteger wholeTimeOfDaySecond

-- | The time of day at a number of seconds since midnight, without a leap
-- second
secondsTimeOfDay :: Integer -> WholeTimeOfDay
secondsTimeOfDay seconds =
  let (minutes, second) = seconds `divMod` 60
      (hour, minute) = minutes `divMod` 60
   in WholeTimeOfDay
        { wholeTimeOfDayHour = integerToWord8Clamped hour,
          wholeTimeOfDayMinute = integerToWord8Clamped minute,
          wholeTimeOfDaySecond = integerToWord8Clamped second
        }

-- | Interpret second 60 as second 59
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- Implementations that do not support leap seconds SHOULD interpret
-- the second 60 as equivalent to the second 59.
-- @
interpretLeapSecond :: WholeLocalTime -> WholeLocalTime
interpretLeapSecond localTime =
  let timeOfDay = wholeLocalTimeTimeOfDay localTime
   in localTime
        { wholeLocalTimeTimeOfDay =
            timeOfDay {wholeTimeOfDaySecond = min 59 (wholeTimeOfDaySecond timeOfDay)}
        }

-- | The number of seconds from the second time to the first.
diffLocalTimeSeconds :: WholeLocalTime -> WholeLocalTime -> Integer
diffLocalTimeSeconds end start =
  floor $ Time.diffLocalTime (toLocalTime end) (toLocalTime start)

-- | An instant, without a fraction of a second.
data WholeUTCTime = WholeUTCTime
  { wholeUTCTimeDay :: !Time.Day,
    -- | The number of seconds since midnight
    --
    -- This can be 86400, for a leap second, like in 'Time.UTCTime'.
    wholeUTCTimeSecondOfDay :: !Word32
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity WholeUTCTime where
  validate = validateWholeUTCTime

{-# ANN validateWholeUTCTime ("DisableMutations" :: String) #-}
validateWholeUTCTime :: WholeUTCTime -> Validation
validateWholeUTCTime utcTime@WholeUTCTime {..} =
  mconcat
    [ genericValidate utcTime,
      validateDay wholeUTCTimeDay,
      declare "The second of the day is at most 86400" $ wholeUTCTimeSecondOfDay <= 86400
    ]

instance NFData WholeUTCTime

toUTCTime :: WholeUTCTime -> Time.UTCTime
toUTCTime WholeUTCTime {..} =
  Time.UTCTime
    { Time.utctDay = wholeUTCTimeDay,
      Time.utctDayTime = word32ToDiffTime wholeUTCTimeSecondOfDay
    }

-- | Drop the fraction of the second.
floorUTCTime :: Time.UTCTime -> WholeUTCTime
floorUTCTime Time.UTCTime {..} =
  WholeUTCTime
    { wholeUTCTimeDay = utctDay,
      wholeUTCTimeSecondOfDay = integerToWord32Clamped (floor utctDayTime)
    }

-- | This can leave the years that four digits can write.
addSecondsToUTCTime :: Integer -> WholeUTCTime -> WholeUTCTime
addSecondsToUTCTime seconds =
  floorUTCTime . Time.addUTCTime (integerToNominalDiffTime seconds) . toUTCTime

-- | The number of seconds from the second time to the first.
diffUTCTimeSeconds :: WholeUTCTime -> WholeUTCTime -> Integer
diffUTCTimeSeconds end start =
  floor $ Time.diffUTCTime (toUTCTime end) (toUTCTime start)

wholeUTCToLocalTime :: Time.TimeZone -> WholeUTCTime -> WholeLocalTime
wholeUTCToLocalTime timeZone = floorLocalTime . Time.utcToLocalTime timeZone . toUTCTime

-- | The instant of a local time
--
-- The second 60 is valid in any local time, but UTC only has an instant for it
-- where it can have a leap second.
-- Everywhere else, this gives the instant of the second 59.
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- Implementations that do not support leap seconds SHOULD interpret
-- the second 60 as equivalent to the second 59.
-- @
wholeLocalTimeToUTC :: Time.TimeZone -> WholeLocalTime -> WholeUTCTime
wholeLocalTimeToUTC timeZone WholeLocalTime {..} =
  let localMinutes = toInteger (wholeTimeOfDayHour wholeLocalTimeTimeOfDay) * 60 + toInteger (wholeTimeOfDayMinute wholeLocalTimeTimeOfDay)
      (extraDays, minuteOfDay) = (localMinutes - toInteger (Time.timeZoneMinutes timeZone)) `divMod` 1440
      (hour, minute) = minuteOfDay `divMod` 60
      shiftedTimeOfDay =
        wholeLocalTimeTimeOfDay
          { wholeTimeOfDayHour = integerToWord8Clamped hour,
            wholeTimeOfDayMinute = integerToWord8Clamped minute
          }
      timeOfDayOfInstant =
        if validationIsValid (validateUTCTimeOfDay shiftedTimeOfDay)
          then shiftedTimeOfDay
          else shiftedTimeOfDay {wholeTimeOfDaySecond = 59}
   in WholeUTCTime
        { wholeUTCTimeDay = Time.addDays extraDays wholeLocalTimeDay,
          wholeUTCTimeSecondOfDay = integerToWord32Clamped (timeOfDaySeconds timeOfDayOfInstant)
        }
