-- | Conversions between types of numbers, in one place so that each of them
-- says what happens to a number that does not fit.
module ICal.Number
  ( int32ToWord8Clamped,
    intToWord8Clamped,
    integerToWordClamped,
    integerToWord8Clamped,
    integerToWord32Clamped,
    integerToNominalDiffTime,
    word8ToPico,
    word32ToDiffTime,
  )
where

import Data.Bits (toIntegralSized)
import Data.Fixed (Pico)
import Data.Int (Int32)
import Data.Maybe (fromMaybe)
import Data.Time (DiffTime, NominalDiffTime)
import Data.Word (Word32, Word8)

int32ToWord8Clamped :: Int32 -> Word8
int32ToWord8Clamped = fromMaybe maxBound . toIntegralSized . max 0

intToWord8Clamped :: Int -> Word8
intToWord8Clamped = fromMaybe maxBound . toIntegralSized . max 0

integerToWordClamped :: Integer -> Word
integerToWordClamped = fromMaybe maxBound . toIntegralSized . max 0

integerToWord8Clamped :: Integer -> Word8
integerToWord8Clamped = fromMaybe maxBound . toIntegralSized . max 0

integerToWord32Clamped :: Integer -> Word32
integerToWord32Clamped = fromMaybe maxBound . toIntegralSized . max 0

-- | A 'NominalDiffTime' holds every whole number of seconds exactly.
integerToNominalDiffTime :: Integer -> NominalDiffTime
integerToNominalDiffTime = fromInteger

-- | A 'Pico' holds every whole number exactly.
word8ToPico :: Word8 -> Pico
word8ToPico = fromIntegral

-- | A 'DiffTime' holds every whole number of seconds exactly.
word32ToDiffTime :: Word32 -> DiffTime
word32ToDiffTime = fromIntegral
