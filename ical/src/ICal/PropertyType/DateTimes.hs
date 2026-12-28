{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.DateTimes
  ( DateTimes (..),
    dateTimesB,
    dateTimesP,
    toSet,
    traverseDateTimesTimeZone,
  )
where

import Conformance
import Control.DeepSeq
import Data.Proxy
import qualified Data.Set as S
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import qualified Data.Time as Time
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.PropertyType.DateTime

data DateTimes
  = DateTimesFloating !(NESet Time.LocalTime)
  | DateTimesUTC !(NESet Time.UTCTime)
  | DateTimesZoned !TimeZoneIdentifierParam !(NESet Time.LocalTime)
  deriving (Show, Eq, Ord, Generic)

instance Validity DateTimes where
  validate = validateDateTimes

{-# ANN validateDateTimes ("DisableMutations" :: String) #-}
validateDateTimes :: DateTimes -> Validation
validateDateTimes dt =
  mconcat
    [ genericValidate dt,
      case dt of
        DateTimesFloating ls ->
          decorateList (S.toList (NES.toSet ls)) $ \l -> validateImpreciseLocalTime l
        DateTimesUTC us ->
          decorateList (S.toList (NES.toSet us)) $ \u -> validateImpreciseUTCTime u
        DateTimesZoned _ ls ->
          decorateList (S.toList (NES.toSet ls)) $ \l -> validateImpreciseLocalTime l
    ]

instance NFData DateTimes

instance IsPropertyType DateTimes where
  propertyTypeValueType Proxy = ValueDataTypeDateTime
  propertyTypeP = dateTimesP
  propertyTypeB = dateTimesB

dateTimesP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void DateTimes
dateTimesP ContentLineValue {..} =
  case lookupParam contentLineValueParams of
    Nothing ->
      (DateTimesUTC <$> parseTimesNESetText dateTimeUTCFormatStr contentLineValueRaw)
        `altConform` (DateTimesFloating <$> parseTimesNESetText dateTimeFloatingFormatStr contentLineValueRaw)
    Just conformTzid ->
      DateTimesZoned
        <$> conformMapAll PropertyTypeParseErrorParameter PropertyTypeFixableErrorParameter id conformTzid
        <*> parseTimesNESetText dateTimeZonedFormatStr contentLineValueRaw

dateTimesB :: DateTimes -> ContentLineValue
dateTimesB = propertyTypeNESetB . toSet

toSet :: DateTimes -> NESet DateTime
toSet = \case
  DateTimesFloating lts -> NES.map DateTimeFloating lts
  DateTimesUTC us -> NES.map DateTimeUTC us
  DateTimesZoned tzid lts -> NES.map (DateTimeZoned tzid) lts

-- | Visit the time zone of date-times, which become floating when the visit
-- gives no time zone.
traverseDateTimesTimeZone ::
  (Applicative f) =>
  (TimeZoneIdentifierParam -> f (Maybe TimeZoneIdentifierParam)) ->
  DateTimes ->
  f DateTimes
traverseDateTimesTimeZone visit = \case
  DateTimesFloating lts -> pure $ DateTimesFloating lts
  DateTimesUTC us -> pure $ DateTimesUTC us
  DateTimesZoned tzid lts -> maybe (DateTimesFloating lts) (`DateTimesZoned` lts) <$> visit tzid
