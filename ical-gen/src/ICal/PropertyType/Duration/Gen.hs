{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.Duration.Gen where

import Data.GenValidity
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Containers ()
import Data.GenValidity.Text ()
import Data.GenValidity.Time ()
import ICal.PropertyType.Duration
import ICal.Shrink.Gen
import Test.QuickCheck (Gen, elements, suchThat)

instance GenValid Duration where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

-- | A duration that a DURATION property can have
genPositiveDuration :: Gen Duration
genPositiveDuration = genValid `suchThat` ((> 0) . durationSeconds)

-- | A duration that a DURATION property beside a DTSTART that is a date can have
genPositiveWholeDaysDuration :: Gen Duration
genPositiveWholeDaysDuration = do
  number <- genValid `suchThat` (> 0)
  elements
    [ DurationDate (DurDate SignPositive number 0 0 0),
      DurationWeek (DurWeek SignPositive number)
    ]

instance GenValid DurDate where
  genValid =
    DurDate
      <$> genValid
      <*> genValid
      <*> genValid
      <*> genValid
      <*> genValid
  shrinkValid = shrinkValidFieldByField

instance GenValid DurTime where
  genValid =
    DurTime
      <$> genValid
      <*> genValid
      <*> genValid
      <*> genValid
  shrinkValid = shrinkValidFieldByField

instance GenValid DurWeek where
  genValid =
    DurWeek
      <$> genValid
      <*> genValid
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Sign where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
