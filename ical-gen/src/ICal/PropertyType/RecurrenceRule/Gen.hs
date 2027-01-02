{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.RecurrenceRule.Gen where

import Conformance
import Conformance.TestUtils
import Data.GenValidity
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Containers
import Data.GenValidity.Text ()
import Data.GenValidity.Time ()
import Data.Set (Set)
import qualified Data.Set as S
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Stack
import ICal.PropertyType.Class (PropertyTypeParseError)
import ICal.PropertyType.Gen
import ICal.PropertyType.RecurrenceRule
import ICal.Shrink.Gen
import Test.QuickCheck (Gen, choose, elements, frequency, oneof, suchThat)
import Test.Syd
import Test.Syd.Validity

-- | Until we have it in time and then in genvalidity-time
instance GenValid Month where
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
  genValid = genValidStructurallyWithoutExtraChecking

instance GenValid Frequency where
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
  genValid = genValidStructurallyWithoutExtraChecking

instance GenValid Interval where
  shrinkValid = fmap Interval . filter (/= 0) . shrinkValid . unInterval
  genValid = Interval <$> genValid `suchThat` (/= 0)

instance GenValid Until where
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
  genValid =
    oneof
      [ UntilDate <$> genValid,
        UntilDateTimeFloating <$> genValid,
        UntilDateTimeUTC <$> genValid
      ]

instance GenValid Count where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid BySecond where
  shrinkValid = fmap BySecond . shrinkRangeDown (0, 60) . unBySecond
  genValid = BySecond <$> choose (0, 60)

instance GenValid ByMinute where
  shrinkValid = fmap ByMinute . shrinkRangeDown (0, 59) . unByMinute
  genValid = ByMinute <$> choose (0, 59)

instance GenValid ByHour where
  shrinkValid = fmap ByHour . shrinkRangeDown (0, 23) . unByHour
  genValid = ByHour <$> choose (0, 23)

instance GenValid ByDay where
  shrinkValid = \case
    ByDayEvery i -> ByDayEvery <$> shrinkValid i
    ByDaySpecific i dow ->
      ByDaySpecific
        <$> shrinkRange2 (-53, -1) (1, 53) i
        <*> shrinkValid dow
  genValid =
    oneof
      [ ByDayEvery <$> genValid,
        genSpecificByDay
      ]

genSpecificByDay :: Gen ByDay
genSpecificByDay =
  ByDaySpecific
    <$> oneof
      [ choose (1, 53),
        choose (-53, -1)
      ]
    <*> genValid

instance GenValid ByMonthDay where
  shrinkValid = fmap ByMonthDay . shrinkRange2 (-31, -1) (1, 31) . unByMonthDay
  genValid =
    ByMonthDay
      <$> oneof
        [ choose (1, 31),
          choose (-31, -1)
        ]

instance GenValid ByYearDay where
  shrinkValid = fmap ByYearDay . shrinkRange2 (-366, -1) (1, 366) . unByYearDay
  genValid =
    ByYearDay
      <$> oneof
        [ choose (1, 366),
          choose (-366, -1)
        ]

instance GenValid ByWeekNo where
  shrinkValid = fmap ByWeekNo . shrinkRange2 (-53, -1) (1, 53) . unByWeekNo
  genValid =
    ByWeekNo
      <$> oneof
        [ choose (1, 53),
          choose (-53, -1)
        ]

instance GenValid ByMonth where
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
  genValid = genValidStructurallyWithoutExtraChecking

instance GenValid WeekStart where
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
  genValid = genValidStructurallyWithoutExtraChecking

instance GenValid BySetPos where
  genValid =
    BySetPos
      <$> oneof
        [ choose (1, 366),
          choose (-366, -1),
          elements [-366, -1, 1, 366]
        ]

instance GenValid RecurrenceRule where
  shrinkValid = shrinkValidFieldByField
  genValid = genValid >>= genRecurrenceRuleWith

-- | A rule that ends like this, if it ends
genRecurrenceRuleWith :: Maybe (Either Until Count) -> Gen RecurrenceRule
genRecurrenceRuleWith untilCount = do
  bySecond <- genByPart genValid
  byMinute <- genByPart genValid
  byHour <- genByPart genValid
  genRecurrenceRuleWithTimeParts bySecond byMinute byHour untilCount

-- | A rule that ends like this, if it ends, and that can go with a DTSTART that
-- is a date
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The BYSECOND, BYMINUTE and BYHOUR rule parts MUST NOT be specified
-- when the associated "DTSTART" property has a DATE value type.
-- @
genRecurrenceRuleBesideDateWith :: Maybe (Either Until Count) -> Gen RecurrenceRule
genRecurrenceRuleBesideDateWith = genRecurrenceRuleWithTimeParts S.empty S.empty S.empty

genRecurrenceRuleWithTimeParts ::
  Set BySecond ->
  Set ByMinute ->
  Set ByHour ->
  Maybe (Either Until Count) ->
  Gen RecurrenceRule
genRecurrenceRuleWithTimeParts recurrenceRuleBySecond recurrenceRuleByMinute recurrenceRuleByHour recurrenceRuleUntilCount = do
  recurrenceRuleFrequency <- genValid
  recurrenceRuleInterval <- genValid
  recurrenceRuleByDay <-
    genByPart $
      case recurrenceRuleFrequency of
        FrequencyMonthly -> genValid
        -- Half of these have no numbers, so that they can go with BYWEEKNO.
        FrequencyYearly -> oneof [genValid, genSetOf (ByDayEvery <$> genValid)]
        FrequencySecondly -> genSetOf (ByDayEvery <$> genValid)
        FrequencyMinutely -> genSetOf (ByDayEvery <$> genValid)
        FrequencyHourly -> genSetOf (ByDayEvery <$> genValid)
        FrequencyDaily -> genSetOf (ByDayEvery <$> genValid)
        FrequencyWeekly -> genSetOf (ByDayEvery <$> genValid)
  recurrenceRuleByMonthDay <- case recurrenceRuleFrequency of
    FrequencyWeekly -> pure S.empty
    FrequencySecondly -> genByPart genValid
    FrequencyMinutely -> genByPart genValid
    FrequencyHourly -> genByPart genValid
    FrequencyDaily -> genByPart genValid
    FrequencyMonthly -> genByPart genValid
    FrequencyYearly -> genByPart genValid
  recurrenceRuleByYearDay <- case recurrenceRuleFrequency of
    FrequencyDaily -> pure S.empty
    FrequencyWeekly -> pure S.empty
    FrequencyMonthly -> pure S.empty
    FrequencySecondly -> genByPart genValid
    FrequencyMinutely -> genByPart genValid
    FrequencyHourly -> genByPart genValid
    FrequencyYearly -> genByPart genValid
  recurrenceRuleByWeekNo <- case recurrenceRuleFrequency of
    FrequencyYearly ->
      let isNumeric :: ByDay -> Bool
          isNumeric = \case
            ByDayEvery _ -> False
            ByDaySpecific _ _ -> True
       in if any isNumeric recurrenceRuleByDay
            then pure S.empty
            else genByPart genValid
    FrequencySecondly -> pure S.empty
    FrequencyMinutely -> pure S.empty
    FrequencyHourly -> pure S.empty
    FrequencyDaily -> pure S.empty
    FrequencyWeekly -> pure S.empty
    FrequencyMonthly -> pure S.empty
  recurrenceRuleByMonth <- genByPart genValid
  recurrenceRuleWeekStart <- genValid
  recurrenceRuleBySetPos <-
    let anyOtherBySpecified =
          any
            not
            [ S.null recurrenceRuleBySecond,
              S.null recurrenceRuleByMinute,
              S.null recurrenceRuleByHour,
              S.null recurrenceRuleByDay,
              S.null recurrenceRuleByMonthDay,
              S.null recurrenceRuleByYearDay,
              S.null recurrenceRuleByWeekNo,
              S.null recurrenceRuleByMonth
            ]
     in if anyOtherBySpecified
          then genByPart genValid
          else pure S.empty
  pure RecurrenceRule {..}

-- | Most recurrence rules have few BY parts, so leave each one out more often
-- than not.
genByPart :: Gen (Set a) -> Gen (Set a)
genByPart gen = frequency [(3, pure S.empty), (1, gen)]

recurrenceRulePartExampleSpec ::
  (HasCallStack, Show a, Eq a, IsRecurrenceRulePart a) =>
  Text ->
  a ->
  Spec
recurrenceRulePartExampleSpec text value = withFrozenCallStack $ do
  it "can parse this example correctly" $ do
    actual <- shouldConformStrict $ recurrenceRulePartP text
    actual `shouldBe` value
  it "can render this example correctly" $
    recurrenceRulePartB value `shouldBe` text

-- | A rule part value that reads but lies outside the range the spec gives for
-- it must be refused, rather than parsed into a value that fails its own
-- 'Validity'.
--
-- 'recurrenceRulePartSpec' cannot catch this.  Its "parses only valid things"
-- property feeds back the rendering of an already-valid value, so out-of-range
-- text never reaches the parser there.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- seconds     = 1*2DIGIT       ;0 to 60
-- [...]
-- minutes     = 1*2DIGIT       ;0 to 59
-- [...]
-- hour        = 1*2DIGIT       ;0 to 23
-- [...]
-- ordwk       = 1*2DIGIT       ;1 to 53
-- [...]
-- ordmoday    = 1*2DIGIT       ;1 to 31
-- [...]
-- ordyrday    = 1*3DIGIT      ;1 to 366
-- [...]
-- monthnum    = 1*2DIGIT       ;1 to 12
-- @
recurrenceRulePartRefusesSpec ::
  forall a.
  (HasCallStack, Show a, IsRecurrenceRulePart a) =>
  Text ->
  PropertyTypeParseError ->
  Spec
recurrenceRulePartRefusesSpec text expected = withFrozenCallStack $
  it (unwords ["refuses", show text, "with the right error"]) $
    case runConformLenient (recurrenceRulePartP text) of
      Left err -> err `shouldBe` expected
      Right (part, _) ->
        expectationFailure $
          unlines ["Should have refused this value but parsed it into:", ppShow (part :: a)]

-- | The specs of a rule part that is a list of values, of which the grammar
-- requires at least one
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- byhrlist    = ( hour *("," hour) )
-- @
recurrenceRuleListPartSpec ::
  forall a.
  (HasCallStack, Show a, Ord a, GenValid a, IsRecurrenceRulePart (Set a)) =>
  -- | The error for a list without values
  PropertyTypeParseError ->
  Spec
recurrenceRuleListPartSpec withoutValuesError = withFrozenCallStack $ do
  it "always renders a valid text values" $
    forAllValid $ \values ->
      shouldBeValid $ recurrenceRulePartB (NES.toSet (values :: NESet a))

  it "roundtrips through text values" $
    forAllValid $ \values -> do
      let part = NES.toSet (values :: NESet a)
      actual <- shouldConformStrict $ recurrenceRulePartP (recurrenceRulePartB part)
      shouldBeValid actual
      actual `shouldBe` part

  recurrenceRulePartRefusesSpec @(Set a) T.empty withoutValuesError

recurrenceRulePartSpec ::
  forall a.
  (HasCallStack, Show a, Eq a, GenValid a, IsRecurrenceRulePart a) =>
  Spec
recurrenceRulePartSpec = withFrozenCallStack $ do
  it "always renders a valid text values" $
    forAllValid $ \part ->
      shouldBeValid $ recurrenceRulePartB (part :: a)

  it "parses only valid things" $
    forAllValid $ \a ->
      case runConformStrict $ recurrenceRulePartP (recurrenceRulePartB (a :: a)) of
        Left _ -> pure ()
        Right a' -> shouldBeValid (a' :: a)

  it "roundtrips through text values" $
    forAllValid $ \part -> do
      let values = recurrenceRulePartB (part :: a)
      actual <- shouldConformStrict $ recurrenceRulePartP values
      actual `shouldBe` part
