{-# OPTIONS_GHC -Wno-orphans #-}

module ICal.WholeTime.Gen where

import Data.GenValidity
import Data.GenValidity.Time ()
import qualified Data.Time as Time
import ICal.WholeTime
import Test.QuickCheck

-- | A day in a year that four digits can write, mostly near the present.
genDay :: Gen Time.Day
genDay =
  frequency
    [ (8, genValid `suchThat` (validationIsValid . validateDay)),
      (1, Time.ModifiedJulianDay <$> choose (Time.toModifiedJulianDay firstDay, Time.toModifiedJulianDay lastDay)),
      (1, elements [firstDay, lastDay])
    ]

shrinkDay :: Time.Day -> [Time.Day]
shrinkDay = filter (validationIsValid . validateDay) . shrinkValid

firstDay :: Time.Day
firstDay = Time.fromGregorian 0 1 1

lastDay :: Time.Day
lastDay = Time.fromGregorian 9999 12 31

instance GenValid WholeTimeOfDay where
  genValid =
    WholeTimeOfDay
      <$> choose (0, 23)
      <*> choose (0, 59)
      <*> choose (0, 60)

instance GenValid WholeLocalTime where
  genValid = WholeLocalTime <$> genDay <*> genValid

instance GenValid WholeUTCTime where
  genValid = WholeUTCTime <$> genDay <*> choose (0, 86400)
