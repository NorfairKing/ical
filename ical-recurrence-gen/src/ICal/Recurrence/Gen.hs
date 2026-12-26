{-# OPTIONS_GHC -Wno-orphans #-}

module ICal.Recurrence.Gen where

import Data.GenValidity
import Data.GenValidity.Containers ()
import Data.GenValidity.Time ()
import ICal.Component.Gen ()
import ICal.Property.Gen ()
import ICal.PropertyType.Gen ()
import ICal.PropertyType.RecurrenceRule.Gen ()
import ICal.Recurrence

instance GenValid Recurrence where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Timestamp where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid RecurrenceEnd where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance (GenValid component) => GenValid (Recurring component) where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance (GenValid component) => GenValid (Occurrence component) where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance (GenValid component) => GenValid (Resolved component) where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
