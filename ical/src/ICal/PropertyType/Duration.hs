{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.Duration
  ( Duration (..),
    durationNominalDiffTime,
    durationSeconds,
    durationDays,
    secondsPerDay,
    nominalDiffTimeDuration,
    durationOneDay,
    addOneDay,
    oneDayCountsAs24Hours,
    durationIsWholeDays,
    parseDuration,
    renderDuration,
    Sign (..),
    durationSign,
    DurTime (..),
    durTimeSeconds,
    DurDate (..),
    durDateSeconds,
    DurWeek (..),
    durWeekSeconds,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad
import Data.Bits (toIntegralSized)
import Data.Data
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Validity
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Number
import ICal.Parameter.ValueDataType
import ICal.PropertyType.Class
import ICal.Repair
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer

-- | Duration
--
-- === [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- Value Name:  DURATION
--
-- Purpose:  This value type is used to identify properties that contain
--    a duration of time.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
--
--     dur-date   = dur-day [dur-time]
--     dur-time   = "T" (dur-hour / dur-minute / dur-second)
--     dur-week   = 1*DIGIT "W"
--     dur-hour   = 1*DIGIT "H" [dur-minute]
--     dur-minute = 1*DIGIT "M" [dur-second]
--     dur-second = 1*DIGIT "S"
--     dur-day    = 1*DIGIT "D"
--
-- Description:  If the property permits, multiple "duration" values are
--    specified by a COMMA-separated list of values.  The format is
--    based on the [ISO.8601.2004] complete representation basic format
--    with designators for the duration of time.  The format can
--    represent nominal durations (weeks and days) and accurate
--    durations (hours, minutes, and seconds).  Note that unlike
--    [ISO.8601.2004], this value type doesn't support the "Y" and "M"
--    designators to specify durations in terms of years and months.
--
--    The duration of a week or a day depends on its position in the
--    calendar.  In the case of discontinuities in the time scale, such
--    as the change from standard time to daylight time and back, the
--    computation of the exact duration requires the subtraction or
--    addition of the change of duration of the discontinuity.  Leap
--    seconds MUST NOT be considered when computing an exact duration.
--    When computing an exact duration, the greatest order time
--    components MUST be added first, that is, the number of days MUST
--    be added first, followed by the number of hours, number of
--    minutes, and number of seconds.
--
--    Negative durations are typically used to schedule an alarm to
--    trigger before an associated time (see Section 3.8.6.3).
--
--    No additional content value encoding (i.e., BACKSLASH character
--    encoding, see Section 3.3.11) are defined for this value type.
--
-- Example:  A duration of 15 days, 5 hours, and 20 seconds would be:
--
--     P15DT5H0M20S
--
--    A duration of 7 weeks would be:
--
--     P7W
-- @
data Duration
  = -- | A number of days, with an optional time
    --
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- dur-date   = dur-day [dur-time]
    -- @
    DurationDate !DurDate
  | -- | Hours, minutes and seconds
    --
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- dur-time   = "T" (dur-hour / dur-minute / dur-second)
    -- @
    DurationTime !DurTime
  | -- | A number of weeks
    --
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- dur-week   = 1*DIGIT "W"
    -- @
    DurationWeek !DurWeek
  deriving (Show, Eq, Ord, Generic)

instance Validity Duration

instance NFData Duration

instance IsPropertyType Duration where
  propertyTypeValueType Proxy = ValueDataTypeDuration

  -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
  --
  -- @
  -- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
  -- @
  propertyTypeP = parseDuration . contentLineValueRaw

  -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
  --
  -- @
  -- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
  -- @
  propertyTypeB = mkSimpleContentLineValue . renderDuration

durationOneDay :: Duration
durationOneDay =
  DurationDate
    DurDate
      { durDateSign = SignPositive,
        durDateDay = 1,
        durDateHour = 0,
        durDateMinute = 0,
        durDateSecond = 0
      }

-- | Add a day to the days of a duration, and leave its time as it is
--
-- A day is not always as long as 24 hours are, so the two are not the same.
--
-- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- The format can
-- represent nominal durations (weeks and days) and accurate
-- durations (hours, minutes, and seconds).
-- @
addOneDay :: Duration -> Duration
addOneDay duration
  | oneDayCountsAs24Hours duration = accurateDuration (durationSeconds duration + secondsPerDay)
  | otherwise = case duration of
      DurationDate durDate -> addOneDayToDate durDate
      DurationTime DurTime {..} ->
        addOneDayToDate
          DurDate
            { -- A negative time counts the day as 24 hours, so it does not get here.
              durDateSign = SignPositive,
              durDateDay = 0,
              durDateHour = durTimeHour,
              durDateMinute = durTimeMinute,
              durDateSecond = durTimeSecond
            }
      DurationWeek DurWeek {..} ->
        addOneDayToDate
          DurDate
            { durDateSign = durWeekSign,
              durDateDay = integerToWordClamped (toInteger durWeekWeek * 7),
              durDateHour = 0,
              durDateMinute = 0,
              durDateSecond = 0
            }

-- | Whether adding a day to this duration takes counting it as 24 hours
--
-- One sign applies to all of a duration, so a day forward and a time backward do
-- not fit in one.
--
-- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
-- @
oneDayCountsAs24Hours :: Duration -> Bool
oneDayCountsAs24Hours duration = case duration of
  DurationDate durDate -> durDateDay durDate == 0 && durationSeconds duration < 0
  DurationTime _ -> durationSeconds duration < 0
  DurationWeek _ -> False

addOneDayToDate :: DurDate -> Duration
addOneDayToDate durDate = case durDateSign durDate of
  SignPositive -> DurationDate durDate {durDateDay = integerToWordClamped (toInteger (durDateDay durDate) + 1)}
  SignNegative -> case durDateDay durDate of
    -- Without days, only a duration of nothing at all gets here.
    0 -> durationOneDay
    1 -> accurateDuration (durDateSeconds durDate + secondsPerDay)
    days -> DurationDate durDate {durDateDay = days - 1}

-- | A number of seconds as hours, minutes and seconds, without any days
accurateDuration :: Integer -> Duration
accurateDuration totalSeconds =
  let (totalMinutes, seconds) = abs totalSeconds `quotRem` 60
      (hours, minutes) = totalMinutes `quotRem` 60
   in DurationTime
        DurTime
          { durTimeSign = if totalSeconds < 0 then SignNegative else SignPositive,
            durTimeHour = integerToWordClamped hours,
            durTimeMinute = integerToWordClamped minutes,
            durTimeSecond = integerToWordClamped seconds
          }

-- | Whether a duration has only days or weeks, and no time
durationIsWholeDays :: Duration -> Bool
durationIsWholeDays = \case
  DurationDate DurDate {..} -> durDateHour == 0 && durDateMinute == 0 && durDateSecond == 0
  DurationTime _ -> False
  DurationWeek _ -> True

nominalDiffTimeDuration :: Time.NominalDiffTime -> Duration
nominalDiffTimeDuration ndt =
  let sign = if ndt < 0 then SignNegative else SignPositive
      totalSeconds :: Integer
      totalSeconds = truncate (abs ndt)
      (totalMinutes, seconds) = totalSeconds `quotRem` 60
      (totalHours, minutes) = totalMinutes `quotRem` 60
      (days, hours) = totalHours `quotRem` 24
   in if days > 0
        then
          DurationDate
            DurDate
              { durDateSign = sign,
                durDateDay = integerToWordClamped days,
                durDateHour = integerToWordClamped hours,
                durDateMinute = integerToWordClamped minutes,
                durDateSecond = integerToWordClamped seconds
              }
        else
          DurationTime
            DurTime
              { durTimeSign = sign,
                durTimeHour = integerToWordClamped hours,
                durTimeMinute = integerToWordClamped minutes,
                durTimeSecond = integerToWordClamped seconds
              }

durationNominalDiffTime :: Duration -> Time.NominalDiffTime
durationNominalDiffTime = integerToNominalDiffTime . durationSeconds

durationSeconds :: Duration -> Integer
durationSeconds = \case
  DurationDate durDate -> durDateSeconds durDate
  DurationTime durTime -> durTimeSeconds durTime
  DurationWeek durWeek -> durWeekSeconds durWeek

-- | The number of days in the nominal part of a duration
--
-- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- The format can
-- represent nominal durations (weeks and days) and accurate
-- durations (hours, minutes, and seconds).
-- @
--
-- The hours, minutes and seconds do not count, however many there are.
durationDays :: Duration -> Integer
durationDays = \case
  DurationDate DurDate {..} -> signSignum durDateSign * toInteger durDateDay
  DurationTime _ -> 0
  DurationWeek DurWeek {..} -> signSignum durWeekSign * toInteger durWeekWeek * 7

data DurDate = DurDate
  { durDateSign :: !Sign,
    durDateDay :: !Word,
    durDateHour :: !Word,
    durDateMinute :: !Word,
    durDateSecond :: !Word
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity DurDate

instance NFData DurDate

durDateSeconds :: DurDate -> Integer
durDateSeconds DurDate {..} =
  product
    [ signSignum durDateSign,
      toInteger durDateDay * secondsPerDay
        + (toInteger durDateHour * 60 + toInteger durDateMinute) * 60
        + toInteger durDateSecond
    ]

data DurTime = DurTime
  { durTimeSign :: !Sign,
    durTimeHour :: !Word,
    durTimeMinute :: !Word,
    durTimeSecond :: !Word
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity DurTime

instance NFData DurTime

durTimeSeconds :: DurTime -> Integer
durTimeSeconds DurTime {..} =
  product
    [ signSignum durTimeSign,
      (toInteger durTimeHour * 60 + toInteger durTimeMinute) * 60
        + toInteger durTimeSecond
    ]

data DurWeek = DurWeek
  { durWeekSign :: !Sign,
    durWeekWeek :: !Word
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity DurWeek

instance NFData DurWeek

durWeekSeconds :: DurWeek -> Integer
durWeekSeconds DurWeek {..} =
  product
    [ signSignum durWeekSign,
      toInteger durWeekWeek,
      7,
      secondsPerDay
    ]

data Sign = SignPositive | SignNegative
  deriving (Show, Eq, Ord, Generic)

instance Validity Sign

instance NFData Sign

durationSign :: Duration -> Sign
durationSign = \case
  DurationDate dd -> durDateSign dd
  DurationTime dt -> durTimeSign dt
  DurationWeek dw -> durWeekSign dw

secondsPerDay :: Integer
secondsPerDay = 24 * 60 * 60

signSignum :: Sign -> Integer
signSignum = \case
  SignPositive -> 1
  SignNegative -> -1

-- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
--
-- dur-date   = dur-day [dur-time]
-- dur-time   = "T" (dur-hour / dur-minute / dur-second)
-- dur-week   = 1*DIGIT "W"
-- dur-hour   = 1*DIGIT "H" [dur-minute]
-- dur-minute = 1*DIGIT "M" [dur-second]
-- dur-second = 1*DIGIT "S"
-- dur-day    = 1*DIGIT "D"
-- @
renderDuration :: Duration -> Text
renderDuration =
  T.pack . concat . \case
    DurationDate DurDate {..} ->
      concat
        [ [ renderSign durDateSign,
            ['P'],
            digitB 'D' durDateDay
          ],
          if durDateHour == 0 && durDateMinute == 0 && durDateSecond == 0
            then []
            else
              [ ['T'],
                hms durDateHour durDateMinute durDateSecond
              ]
        ]
    DurationTime DurTime {..} ->
      [ renderSign durTimeSign,
        ['P', 'T'],
        hms durTimeHour durTimeMinute durTimeSecond
      ]
    DurationWeek DurWeek {..} ->
      [ renderSign durWeekSign,
        ['P'],
        digitB 'W' durWeekWeek
      ]
  where
    hms :: Word -> Word -> Word -> String
    hms h m s =
      concat $
        concat
          [ [digitB 'H' h | h > 0 || (m <= 0 && s <= 0)],
            [digitB 'M' m | m > 0 || (h > 0 && s > 0)],
            [digitB 'S' s | s > 0]
          ]
    digitB :: Char -> Word -> String
    digitB c w = show @Word w ++ [c]

-- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
-- @
renderSign :: Sign -> [Char]
renderSign = \case
  SignPositive -> []
  SignNegative -> "-"

-- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
--
-- dur-date   = dur-day [dur-time]
--
-- dur-time   = "T" (dur-hour / dur-minute / dur-second)
--
-- dur-week   = 1*DIGIT "W"
--
-- dur-hour   = 1*DIGIT "H" [dur-minute]
--
-- dur-minute = 1*DIGIT "M" [dur-second]
--
-- dur-second = 1*DIGIT "S"
--
-- dur-day    = 1*DIGIT "D"
-- @
parseDuration :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void Duration
parseDuration = infallible . ignoreSurroundingWhitespace >=> either (unfixableError . PropertyTypeParseErrorUnparseableDuration) pure . parse (go <* eof) ""
  where
    -- [RFC 5545 section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
    --
    -- @
    -- The notation used in this memo is the ABNF notation of [RFC5234].
    -- @
    --
    -- [RFC 5234 section 2.3](https://datatracker.ietf.org/doc/html/rfc5234#section-2.3)
    --
    -- @
    -- ABNF strings are case insensitive and the character set for these
    -- strings is US-ASCII.
    -- @
    go :: Parsec Void Text Duration
    go = do
      sign <-
        fromMaybe SignPositive
          <$> optional ((SignPositive <$ char '+') <|> (SignNegative <$ char '-'))
      void $ char' 'P'
      let digitP :: Char -> Parsec Void Text Word
          digitP c = do
            number <- decimal
            void $ char' c
            maybe (fail "The number is too large.") pure (toIntegralSized (number :: Integer))
      let durSecondP = digitP 'S'
      let durMinuteP = do
            m <- digitP 'M'
            s <- fromMaybe 0 <$> optional durSecondP
            pure (m, s)
      let durHourP = do
            h <- digitP 'H'
            (m, s) <- fromMaybe (0, 0) <$> optional durMinuteP
            pure (h, m, s)
      let durTimeP = do
            void $ char' 'T'
            (h, m, s) <-
              try durHourP
                <|> try ((\(m, s) -> (0, m, s)) <$> durMinuteP)
                <|> ((\s -> (0, 0, s)) <$> durSecondP)
            pure
              DurTime
                { durTimeSign = sign,
                  durTimeHour = h,
                  durTimeMinute = m,
                  durTimeSecond = s
                }
      let durDayP = digitP 'D'
      let durDateP = do
            d <- durDayP
            mDurTime <- optional durTimeP
            pure $ case mDurTime of
              Nothing ->
                DurDate
                  { durDateSign = sign,
                    durDateDay = d,
                    durDateHour = 0,
                    durDateMinute = 0,
                    durDateSecond = 0
                  }
              Just DurTime {..} ->
                DurDate
                  { durDateSign = durTimeSign,
                    durDateDay = d,
                    durDateHour = durTimeHour,
                    durDateMinute = durTimeMinute,
                    durDateSecond = durTimeSecond
                  }
      let durWeekP = do
            w <- digitP 'W'
            pure
              DurWeek
                { durWeekSign = sign,
                  durWeekWeek = w
                }
      try (DurationDate <$> durDateP)
        <|> (DurationTime <$> durTimeP)
        <|> (DurationWeek <$> durWeekP)
