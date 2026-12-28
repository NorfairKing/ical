{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.Gen where

import Conformance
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
import Data.Time (Day (..), LocalTime (..), TimeOfDay (..), UTCTime (..), fromGregorian, localTimeToUTC, secondsToDiffTime, toModifiedJulianDay, utc, utcToLocalTime)
import GHC.Stack
import ICal.ContentLine
import ICal.Parameter ()
import ICal.Parameter.Gen ()
import ICal.PropertyType
import ICal.PropertyType.CalAddress.Gen ()
import ICal.PropertyType.Duration.Gen ()
import ICal.PropertyType.URI.Gen ()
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

-- | A day in a year that four digits can write, mostly near the present.
genDay :: Gen Day
genDay =
  frequency
    [ (8, genValid `suchThat` (validationIsValid . validateDay)),
      (1, ModifiedJulianDay <$> choose (toModifiedJulianDay firstDay, toModifiedJulianDay lastDay)),
      (1, elements [firstDay, lastDay])
    ]

shrinkDay :: Day -> [Day]
shrinkDay = filter (validationIsValid . validateDay) . shrinkValid

firstDay :: Day
firstDay = fromGregorian 0 1 1

lastDay :: Day
lastDay = fromGregorian 9999 12 31

instance GenValid Time where
  genValid = do
    lt <- genImpreciseTimeOfDay
    oneof
      [ pure $ TimeFloating lt,
        pure $ TimeUTC lt,
        TimeZoned <$> genValid <*> pure lt
      ]
  shrinkValid = \case
    TimeFloating tod -> TimeFloating <$> shrinkImpreciseTimeOfDay tod
    TimeUTC tod ->
      TimeFloating tod
        : (TimeUTC <$> shrinkImpreciseTimeOfDay tod)
    TimeZoned tzid tod ->
      TimeFloating tod
        : TimeUTC tod
        : ( do
              (tzid', tod') <- shrinkTuple shrinkValid shrinkImpreciseTimeOfDay (tzid, tod)
              pure (TimeZoned tzid' tod')
          )

instance GenValid DateTime where
  genValid =
    oneof
      [ DateTimeFloating <$> genImpreciseLocalTime,
        DateTimeUTC <$> genImpreciseUTCTime,
        DateTimeZoned <$> genValid <*> genImpreciseLocalTime
      ]
  shrinkValid = \case
    DateTimeFloating lt -> DateTimeFloating <$> shrinkImpreciseLocalTime lt
    DateTimeUTC ut ->
      DateTimeFloating (utcToLocalTime utc ut)
        : (DateTimeUTC <$> shrinkImpreciseUTCTime ut)
    DateTimeZoned tzid lt ->
      DateTimeFloating lt
        : DateTimeUTC (localTimeToUTC utc lt)
        : ( do
              (tzid', lt') <- shrinkTuple shrinkValid shrinkImpreciseLocalTime (tzid, lt)
              pure (DateTimeZoned tzid' lt')
          )

instance GenValid DateTimes

instance GenValid Period where
  genValid =
    oneof
      [ do
          start <- genImpreciseUTCTime
          end <- genImpreciseUTCTime
          pure $ PeriodStartEnd (min start end) (max start end),
        PeriodStartDuration <$> genImpreciseUTCTime <*> genValid
      ]
      `suchThat` isValid
  shrinkValid =
    filter isValid . \case
      PeriodStartEnd start end ->
        concat
          [ map (`PeriodStartEnd` end) (shrinkImpreciseUTCTime start),
            map (PeriodStartEnd start) (shrinkImpreciseUTCTime end)
          ]
      PeriodStartDuration start duration ->
        concat
          [ map (`PeriodStartDuration` duration) (shrinkImpreciseUTCTime start),
            map (PeriodStartDuration start) (shrinkValid duration)
          ]

genImpreciseUTCTime :: Gen UTCTime
genImpreciseUTCTime = localTimeToUTC utc <$> genImpreciseLocalTime

shrinkImpreciseUTCTime :: UTCTime -> [UTCTime]
shrinkImpreciseUTCTime (UTCTime d dt) = do
  (d', dt') <-
    shrinkTuple
      shrinkDay
      (fmap secondsToDiffTime . shrinkValid . floor)
      (d, dt)
  pure (UTCTime d' dt')

genImpreciseLocalTime :: Gen LocalTime
genImpreciseLocalTime = LocalTime <$> genDay <*> genImpreciseTimeOfDay

shrinkImpreciseLocalTime :: LocalTime -> [LocalTime]
shrinkImpreciseLocalTime (LocalTime d tod) = do
  (d', tod') <- shrinkTuple shrinkDay shrinkImpreciseTimeOfDay (d, tod)
  pure $ LocalTime d' tod'

genImpreciseTimeOfDay :: Gen TimeOfDay
genImpreciseTimeOfDay =
  TimeOfDay
    <$> choose (0, 23)
    <*> choose (0, 59)
    <*> (intToPico <$> choose (0, 60))

shrinkImpreciseTimeOfDay :: TimeOfDay -> [TimeOfDay]
shrinkImpreciseTimeOfDay (TimeOfDay h m s) = do
  (h', (m', s')) <-
    shrinkTuple
      (shrinkRangeDown (0, 23))
      ( shrinkTuple
          (shrinkRangeDown (0, 59))
          (fmap intToPico . shrinkRangeDown (0, 60) . floor)
      )
      (h, (m, s))
  pure $ TimeOfDay h' m' s'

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
