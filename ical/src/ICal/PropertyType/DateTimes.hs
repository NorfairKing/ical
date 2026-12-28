{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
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
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.PropertyType.DateTime
import ICal.WholeTime

data DateTimes
  = DateTimesFloating !(NESet WholeLocalTime)
  | DateTimesUTC !(NESet WholeUTCTime)
  | DateTimesZoned !TimeZoneIdentifierParam !(NESet WholeLocalTime)
  deriving (Show, Eq, Ord, Generic)

instance Validity DateTimes

instance NFData DateTimes

instance IsPropertyType DateTimes where
  propertyTypeValueType Proxy = ValueDataTypeDateTime
  propertyTypeP = dateTimesP
  propertyTypeB = dateTimesB

dateTimesP :: ContentLineValue -> Conform PropertyTypeParseError PropertyTypeFixableError Void DateTimes
dateTimesP ContentLineValue {..} =
  case lookupParam contentLineValueParams of
    Nothing ->
      (DateTimesUTC . NES.map floorUTCTime <$> parseTimesNESetText dateTimeUTCFormatStr contentLineValueRaw)
        `altConform` (DateTimesFloating . NES.map floorLocalTime <$> parseTimesNESetText dateTimeFloatingFormatStr contentLineValueRaw)
    Just conformTzid ->
      DateTimesZoned
        <$> conformMapAll PropertyTypeParseErrorParameter PropertyTypeFixableErrorParameter id conformTzid
        <*> (NES.map floorLocalTime <$> parseTimesNESetText dateTimeZonedFormatStr contentLineValueRaw)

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
