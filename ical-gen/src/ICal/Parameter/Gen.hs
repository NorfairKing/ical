{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.Parameter.Gen where

import Conformance
import Conformance.TestUtils
import qualified Data.CaseInsensitive as CI
import Data.Char (toUpper)
import Data.GenValidity
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Text ()
import Data.GenValidity.Time ()
import Data.GenValidity.URI (genQuery)
import Data.List (intercalate)
import qualified Data.Text as T
import GHC.Stack
import ICal.ContentLine
import ICal.ContentLine.Gen (genNameChar, genNonEmptyTextBy)
import ICal.Parameter
import ICal.PropertyType.CalAddress
import ICal.PropertyType.CalAddress.Gen ()
import ICal.PropertyType.Duration.Gen ()
import ICal.PropertyType.URI.Gen ()
import Network.URI (URI (uriAuthority, uriQuery, uriScheme))
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

instance GenValid AlternateTextRepresentation where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid CommonName where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid CalendarUserType where
  genValid =
    oneof
      [ pure CalendarUserTypeIndividual,
        pure CalendarUserTypeGroup,
        pure CalendarUserTypeResource,
        pure CalendarUserTypeRoom,
        pure CalendarUserTypeUnknown,
        (CalendarUserTypeOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid Delegator where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Delegatee where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid DirectoryEntryReference where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Encoding where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid FormatType where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid RegName where
  genValid =
    RegName . CI.mk
      <$> genNonEmptyTextBy (elements (filter isRegNameChar ['\0' .. '\DEL'])) `suchThat` ((<= 127) . T.length)

instance GenValid FreeBusyTimeType where
  genValid =
    oneof
      [ pure FreeBusyTimeTypeFree,
        pure FreeBusyTimeTypeBusy,
        pure FreeBusyTimeTypeBusyUnavailable,
        pure FreeBusyTimeTypeBusyTentative,
        (FreeBusyTimeTypeOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid Language where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Membership where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid EventParticipationStatus where
  genValid =
    oneof
      [ pure EventParticipationStatusNeedsAction,
        pure EventParticipationStatusAccepted,
        pure EventParticipationStatusDeclined,
        pure EventParticipationStatusTentative,
        pure EventParticipationStatusDelegated,
        (EventParticipationStatusOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid TodoParticipationStatus where
  genValid =
    oneof
      [ pure TodoParticipationStatusNeedsAction,
        pure TodoParticipationStatusAccepted,
        pure TodoParticipationStatusDeclined,
        pure TodoParticipationStatusTentative,
        pure TodoParticipationStatusDelegated,
        pure TodoParticipationStatusCompleted,
        pure TodoParticipationStatusInProcess,
        (TodoParticipationStatusOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid JournalParticipationStatus where
  genValid =
    oneof
      [ pure JournalParticipationStatusNeedsAction,
        pure JournalParticipationStatusAccepted,
        pure JournalParticipationStatusDeclined,
        (JournalParticipationStatusOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid RecurrenceIdentifierRange where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid AlarmTriggerRelationship where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid RelationshipType where
  genValid =
    oneof
      [ pure RelationshipTypeParent,
        pure RelationshipTypeChild,
        pure RelationshipTypeSibling,
        pure RelationshipTypeFinishToStart,
        pure RelationshipTypeFinishToFinish,
        pure RelationshipTypeStartToFinish,
        pure RelationshipTypeStartToStart,
        pure RelationshipTypeFirst,
        pure RelationshipTypeNext,
        pure RelationshipTypeDependsOn,
        pure RelationshipTypeReferenceIdentifier,
        pure RelationshipTypeConcept,
        (RelationshipTypeOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid ParticipationRole where
  genValid =
    oneof
      [ pure ParticipationRoleChair,
        pure ParticipationRoleRequiredParticipant,
        pure ParticipationRoleOptionalParticipant,
        pure ParticipationRoleNonParticipant,
        (ParticipationRoleOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid RSVPExpectation where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid SentBy where
  genValid = (`suchThat` isValid) $ do
    CalAddress uri <- genValid
    scheme <- mapM (\c -> elements [c, toUpper c]) "mailto:"
    let genHeaderPart = filter (`notElem` ("?&=" :: String)) <$> genQuery
    let genHeader = (\name value -> concat [name, "=", value]) <$> genHeaderPart <*> genHeaderPart
    headers <- oneof [pure [], genListOf genHeader]
    pure $
      SentBy $
        CalAddress
          uri
            { uriScheme = scheme,
              uriAuthority = Nothing,
              uriQuery = if null headers then "" else '?' : intercalate "&" headers
            }

instance GenValid TimeZoneIdentifierParam where
  genValid = genValidStructurallyWithoutExtraChecking

  -- Shrink to 'UTC' and to a few given timezones before that.
  shrinkValid = \case
    TimeZoneIdentifierParam "UTC" -> []
    TimeZoneIdentifierParam "A" -> [TimeZoneIdentifierParam "UTC"]
    TimeZoneIdentifierParam "B" -> [TimeZoneIdentifierParam "UTC", TimeZoneIdentifierParam "A"]
    TimeZoneIdentifierParam "C" -> [TimeZoneIdentifierParam "UTC", TimeZoneIdentifierParam "A", TimeZoneIdentifierParam "B"]
    TimeZoneIdentifierParam _ -> [TimeZoneIdentifierParam "UTC", TimeZoneIdentifierParam "A", TimeZoneIdentifierParam "B", TimeZoneIdentifierParam "C"]

-- [check:ref KnownValueDataTypes]
instance GenValid ValueDataType where
  genValid =
    oneof
      [ pure ValueDataTypeBinary,
        pure ValueDataTypeBoolean,
        pure ValueDataTypeCalendarAddress,
        pure ValueDataTypeDate,
        pure ValueDataTypeDateTime,
        pure ValueDataTypeDuration,
        pure ValueDataTypeFloat,
        pure ValueDataTypeInteger,
        pure ValueDataTypePeriod,
        pure ValueDataTypeRecur,
        pure ValueDataTypeText,
        pure ValueDataTypeTime,
        pure ValueDataTypeURI,
        pure ValueDataTypeUTCOffset,
        pure ValueDataTypeUID,
        pure ValueDataTypeXMLReference,
        (ValueDataTypeOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid Email where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Feature where
  genValid =
    oneof
      [ pure FeatureAudio,
        pure FeatureChat,
        pure FeatureFeed,
        pure FeatureModerator,
        pure FeaturePhone,
        pure FeatureScreen,
        pure FeatureVideo,
        (FeatureOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

instance GenValid Label where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid LinkRelation where
  genValid =
    oneof
      [ LinkRelationURI <$> genValid,
        elements (map LinkRelationToken ["about", "related", "latest-version"]),
        LinkRelationToken . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar
      ]

instance GenValid Gap where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Display where
  genValid =
    oneof
      [ pure DisplayBadge,
        pure DisplayGraphic,
        pure DisplayFullSize,
        pure DisplayThumbnail,
        (DisplayOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
      ]

parameterExampleSpec ::
  (Show parameter, Eq parameter, IsParameter parameter, HasCallStack) =>
  ParamValue ->
  parameter ->
  Spec
parameterExampleSpec params val = withFrozenCallStack $ do
  parameterParseExampleSpec params val
  parameterRenderExampleSpec params val

parameterParseExampleSpec ::
  (Show parameter, Eq parameter, IsParameter parameter, HasCallStack) =>
  ParamValue ->
  parameter ->
  Spec
parameterParseExampleSpec params expected = withFrozenCallStack $ do
  it "parses this example correctly" $
    context (show params) $ do
      actual <- shouldConformStrict $ parameterP params
      actual `shouldBe` expected

parameterRenderExampleSpec ::
  (Show parameter, IsParameter parameter, HasCallStack) =>
  ParamValue ->
  parameter ->
  Spec
parameterRenderExampleSpec expected value = withFrozenCallStack $ do
  it "renders this example correctly" $
    context (show value) $
      let actual = parameterB value
       in actual `shouldBe` expected

-- | Even lenient parsing must refuse this parameter, with exactly this error.
parameterRefusesSpec ::
  forall a.
  (HasCallStack, Show a, IsParameter a) =>
  ParamValue ->
  ParameterParseError ->
  Spec
parameterRefusesSpec input expected = withFrozenCallStack $
  it "refuses this example with the right error" $
    context (show input) $
      case runConformLenient (parameterP input) of
        Left err -> err `shouldBe` expected
        Right (value, _) ->
          expectationFailure $
            unlines ["Should have refused this value but parsed it into:", ppShow (value :: a)]

parameterSpec ::
  forall a.
  (Show a, Eq a, GenValid a, IsParameter a) =>
  Spec
parameterSpec = do
  it "always renders a valid parameter values" $
    forAllValid $ \parameter ->
      shouldBeValid $ parameterB (parameter :: a)

  it "parses only valid things" $
    forAllValid $ \a ->
      case runConformStrict $ parameterP (parameterB (a :: a)) of
        Left _ -> pure ()
        Right a' -> shouldBeValid (a' :: a)

  it "roundtrips through parameter values" $
    forAllValid $ \parameter -> do
      let values = parameterB (parameter :: a)
      actual <- shouldConformStrict $ parameterP values
      actual `shouldBe` parameter
