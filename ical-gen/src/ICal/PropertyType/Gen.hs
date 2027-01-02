{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.Gen where

import Conformance
import Control.Monad (join)
import Data.Fixed (Pico)
import Data.GenValidity
import Data.GenValidity.ByteString ()
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Containers ()
import Data.GenValidity.Text ()
import Data.GenValidity.Time ()
import Data.GenValidity.URI ()
import Data.Maybe (mapMaybe)
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.Time (fromGregorian, utc)
import GHC.Stack
import ICal.ContentLine
import ICal.Parameter (TimeZoneIdentifierParam)
import ICal.Parameter.Gen ()
import ICal.PropertyType
import ICal.PropertyType.CalAddress.Gen ()
import ICal.PropertyType.Duration.Gen
import ICal.PropertyType.URI.Gen ()
import ICal.PropertyType.XMLReference.Gen ()
import ICal.WholeTime
import ICal.WholeTime.Gen
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

-- | Not in genvalidity-containers.
instance (Ord a, GenValid a) => GenValid (NESet a) where
  genValid = NES.fromList <$> genValid
  shrinkValid = mapMaybe NES.nonEmptySet . shrinkValid . NES.toSet

instance GenValid Binary where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid FloatingPoint

instance GenValid Date where
  genValid = Date <$> genDay
  shrinkValid = fmap Date . shrinkDay . unDate

instance GenValid Time where
  genValid =
    oneof
      [ TimeFloating <$> genValid,
        genUTCTime,
        TimeZoned <$> genValid <*> genValid
      ]
  shrinkValid =
    filter isValid . \case
      TimeFloating tod -> TimeFloating <$> shrinkValid tod
      TimeUTC tod ->
        TimeFloating tod
          : (TimeUTC <$> shrinkValid tod)
      TimeZoned tzid tod ->
        TimeFloating tod
          : TimeUTC tod
          : (uncurry TimeZoned <$> shrinkValid (tzid, tod))

genUTCTime :: Gen Time
genUTCTime = TimeUTC <$> genValid `suchThat` (validationIsValid . validateUTCTimeOfDay)

instance GenValid DateTime where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = \case
    DateTimeFloating lt -> DateTimeFloating <$> shrinkValid lt
    DateTimeUTC ut ->
      DateTimeFloating (wholeUTCToLocalTime utc ut)
        : (DateTimeUTC <$> shrinkValid ut)
    DateTimeZoned tzid lt ->
      DateTimeFloating lt
        : DateTimeUTC (wholeLocalTimeToUTC utc lt)
        : (uncurry DateTimeZoned <$> shrinkValid (tzid, lt))

instance GenValid DateTimes where
  genValid = oneof [genUnzonedDateTimes, join $ genZonedDateTimes <$> genValid <*> genValid]

-- | Floating date-times, date-times in UTC, or both.
genUnzonedDateTimes :: Gen DateTimes
genUnzonedDateTimes = DateTimes . NES.fromList <$> genNonEmptyOf (oneof [DateTimeFloating <$> genValid, DateTimeUTC <$> genValid])

-- | Date-times in a time zone with these offsets from UTC
genZonedDateTimes :: TimeZoneIdentifierParam -> [UTCOffset] -> Gen DateTimes
genZonedDateTimes tzid offsets = DateTimes . NES.fromList <$> genNonEmptyOf (DateTimeZoned tzid <$> genLocalTimeAtOneOf offsets)

-- | A local time that there can be at one of these offsets from UTC
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- A time value MUST only specify the second 60 when specifying a
-- positive leap second.
-- @
--
-- So the second 60 comes at the end of the last minute of a day in UTC, which
-- only an offset of whole minutes moves to another second 60.
genLocalTimeAtOneOf :: [UTCOffset] -> Gen WholeLocalTime
genLocalTimeAtOneOf offsets =
  let genWithoutLeapSecond :: Gen WholeTimeOfDay
      genWithoutLeapSecond = WholeTimeOfDay <$> choose (0, 23) <*> choose (0, 59) <*> choose (0, 59)
      -- The day does not matter, because an offset is the same on every day.
      leapSecondInUTC :: WholeUTCTime
      leapSecondInUTC = WholeUTCTime (fromGregorian 2016 12 31) 86400
      leapSeconds :: [WholeTimeOfDay]
      leapSeconds =
        [ timeOfDay
        | offset <- offsets,
          let timeOfDay = wholeLocalTimeTimeOfDay (utcOffsetUTCToLocalTime offset leapSecondInUTC),
          wholeTimeOfDaySecond timeOfDay == 60
        ]
   in WholeLocalTime
        <$> genDay
        <*> frequency ((19, genWithoutLeapSecond) : [(1, elements leapSeconds) | not (null leapSeconds)])

instance GenValid Period where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = \case
    PeriodFloating period -> PeriodFloating <$> shrinkValid period
    PeriodUTC period -> PeriodUTC <$> shrinkValid period
    PeriodZoned tzid period ->
      PeriodFloating period
        : (uncurry PeriodZoned <$> shrinkValid (tzid, period))

instance GenValid UTCPeriod where
  genValid =
    oneof
      [ uncurry UTCPeriodStartEnd <$> genValid `suchThat` uncurry (<),
        UTCPeriodStartDuration <$> genValid <*> genPositiveDuration
      ]
  shrinkValid =
    filter isValid . \case
      UTCPeriodStartEnd start end ->
        concat
          [ map (`UTCPeriodStartEnd` end) (shrinkValid start),
            map (UTCPeriodStartEnd start) (shrinkValid end)
          ]
      UTCPeriodStartDuration start duration ->
        concat
          [ map (`UTCPeriodStartDuration` duration) (shrinkValid start),
            map (UTCPeriodStartDuration start) (shrinkValid duration)
          ]

-- | A period in local time at these offsets from UTC
genLocalPeriodAtOneOf :: [UTCOffset] -> Gen LocalPeriod
genLocalPeriodAtOneOf offsets =
  oneof
    [ uncurry LocalPeriodStartEnd <$> ((,) <$> genLocalTimeAtOneOf offsets <*> genLocalTimeAtOneOf offsets) `suchThat` uncurry (<),
      LocalPeriodStartDuration <$> genLocalTimeAtOneOf offsets <*> genPositiveDuration
    ]

instance GenValid LocalPeriod where
  genValid = genValid >>= genLocalPeriodAtOneOf
  shrinkValid =
    filter isValid . \case
      LocalPeriodStartEnd start end ->
        concat
          [ map (`LocalPeriodStartEnd` end) (shrinkValid start),
            map (LocalPeriodStartEnd start) (shrinkValid end)
          ]
      LocalPeriodStartDuration start duration ->
        concat
          [ map (`LocalPeriodStartDuration` duration) (shrinkValid start),
            map (LocalPeriodStartDuration start) (shrinkValid duration)
          ]

-- | Shrink in two bounds, towards the upper in the first and towards the lower in the second
shrinkRange2 :: (Ord a) => (a, a) -> (a, a) -> a -> [a]
shrinkRange2 t1@(_, upper1) t2@(lower2, _) value
  | value <= upper1 = shrinkRangeUp t1 value
  | value >= lower2 = shrinkRangeDown t2 value
  | otherwise = []

-- Shrink towards the lower bound
shrinkRangeDown :: (Ord a) => (a, a) -> a -> [a]
shrinkRangeDown (lower, upper) value
  | value <= lower = []
  | value > upper = [upper]
  | otherwise = [lower] -- Could maybe have more than this

-- Shrink towards the upper bound
shrinkRangeUp :: (Ord a) => (a, a) -> a -> [a]
shrinkRangeUp (lower, upper) value
  | value >= upper = []
  | value < lower = [lower]
  | otherwise = [upper] -- Could maybe have more than this

clampMaybe :: (Ord a) => a -> a -> a -> Maybe a
clampMaybe lower upper value =
  if lower <= value && value <= upper
    then Just value
    else Nothing

instance GenValid UTCOffset where
  genValid =
    let inclusiveBound = utcOffsetAbsBound - 1
     in UTCOffset
          <$> frequency
            [ (4, (* 3600) <$> choose (-23, 23)),
              (2, (* 60) <$> choose (-(24 * 60 - 1), 24 * 60 - 1)),
              (1, choose (-inclusiveBound, inclusiveBound)),
              (1, elements [-inclusiveBound, inclusiveBound])
            ]
  shrinkValid =
    let inclusiveBound = utcOffsetAbsBound - 1
     in fmap UTCOffset . shrinkRange2 (-inclusiveBound, 0) (0, inclusiveBound) . unUTCOffset

propertyTypeRenderExampleSpec ::
  ( Show propertyType,
    IsPropertyType propertyType,
    HasCallStack
  ) =>
  ContentLineValue ->
  propertyType ->
  Spec
propertyTypeRenderExampleSpec expected value =
  withFrozenCallStack $
    it "renders this example correctly" $
      context (show value) $
        propertyTypeB value `shouldBe` expected

propertyTypeParseExampleSpec ::
  ( Show propertyType,
    Eq propertyType,
    IsPropertyType propertyType,
    HasCallStack
  ) =>
  ContentLineValue ->
  propertyType ->
  Spec
propertyTypeParseExampleSpec clv expected = withFrozenCallStack $
  it "parses this example correctly" $
    context (show clv) $
      case runConformStrict $ propertyTypeP clv of
        Left err -> expectationFailure $ show err
        Right actual -> actual `shouldBe` expected

propertyTypeExampleSpec ::
  ( Show propertyType,
    IsPropertyType propertyType,
    Eq propertyType,
    HasCallStack
  ) =>
  ContentLineValue ->
  propertyType ->
  Spec
propertyTypeExampleSpec clv value = withFrozenCallStack $ do
  propertyTypeParseExampleSpec clv value
  propertyTypeRenderExampleSpec clv value

-- | Even lenient parsing must refuse this value, with exactly this error.
propertyTypeRefusesSpec ::
  forall a.
  (HasCallStack, Show a, IsPropertyType a) =>
  ContentLineValue ->
  PropertyTypeParseError ->
  Spec
propertyTypeRefusesSpec input expected = withFrozenCallStack $
  it "refuses this example with the right error" $
    context (show input) $
      case runConformLenient (propertyTypeP input) of
        Left err -> err `shouldBe` expected
        Right (value, _) ->
          expectationFailure $
            unlines ["Should have refused this value but parsed it into:", ppShow (value :: a)]

propertyTypeSpec ::
  forall a.
  (HasCallStack, Show a, Eq a, GenValid a, IsPropertyType a) =>
  Spec
propertyTypeSpec = withFrozenCallStack $ do
  it "always renders to a valid content line" $
    forAllValid $ \propertyType ->
      shouldBeValid $ propertyTypeB (propertyType :: a)

  it "parses only valid things" $
    forAllValid $ \a ->
      case runConformStrict $ propertyTypeP (propertyTypeB (a :: a)) of
        Left _ -> pure ()
        Right a' -> shouldBeValid (a' :: a)

  it "roundtrips through ContentLine" $
    forAllValid $ \propertyType ->
      let value = propertyTypeB (propertyType :: a)
       in context (show value) $
            case runConformStrict $ propertyTypeP value of
              Left err -> expectationFailure $ show err
              Right actual -> actual `shouldBe` propertyType

-- | A 'Pico' holds every whole number exactly.
intToPico :: Int -> Pico
intToPico = fromIntegral
