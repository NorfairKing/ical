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
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Stack
import ICal.ContentLine
import ICal.ContentLine.Gen (genNameChar, genNonEmptyTextBy)
import ICal.Parameter
import ICal.Parameter.LanguageTag (irregularLanguageTags)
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
  genValid =
    Language . CI.mk
      <$> frequency
        [ (8, genNormalLanguageTag),
          (1, genPrivateUse),
          (1, CI.original <$> elements irregularLanguageTags)
        ]

-- | A language tag of the usual kind, mostly with few subtags
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- langtag       = language
--                 ["-" script]
--                 ["-" region]
--                 *("-" variant)
--                 *("-" extension)
--                 ["-" privateuse]
-- @
genNormalLanguageTag :: Gen Text
genNormalLanguageTag = do
  language <- genLanguageSubtags
  script <- genOptionalSubtag $ genSubtagOf 4 4 genAsciiLetter
  region <- genOptionalSubtag $ oneof [genSubtagOf 2 2 genAsciiLetter, genSubtagOf 3 3 genDigit]
  variants <- genFewSubtags genVariant
  extensions <- genFewSubtags genExtension
  privateUse <- genOptionalSubtag genPrivateUse
  pure $ T.intercalate "-" $ concat [language, script, region, variants, extensions, privateUse]

-- | [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- language      = 2*3ALPHA            ; shortest ISO 639 code
--                 ["-" extlang]       ; sometimes followed by
--                                     ; extended language subtags
--               / 4ALPHA              ; or reserved for future use
--               / 5*8ALPHA            ; or registered language subtag
--
-- extlang       = 3ALPHA              ; selected ISO 639 codes
--                 *2("-" 3ALPHA)      ; permanently reserved
-- @
genLanguageSubtags :: Gen [Text]
genLanguageSubtags = do
  let genExtended :: Gen [Text]
      genExtended = do
        count <- frequency [(6, pure 0), (1, choose (1, 3))]
        vectorOf count $ genSubtagOf 3 3 genAsciiLetter
  frequency
    [ (8, (:) <$> genSubtagOf 2 3 genAsciiLetter <*> genExtended),
      (1, pure <$> genSubtagOf 4 8 genAsciiLetter)
    ]

-- | [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- variant       = 5*8alphanum         ; registered variants
--               / (DIGIT 3alphanum)
-- @
genVariant :: Gen Text
genVariant =
  oneof
    [ genSubtagOf 5 8 genAlphanumeric,
      T.cons <$> genDigit <*> genSubtagOf 3 3 genAlphanumeric
    ]

-- | [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- extension     = singleton 1*("-" (2*8alphanum))
--
--                                     ; Single alphanumerics
--                                     ; "x" reserved for private use
-- @
genExtension :: Gen Text
genExtension = do
  singleton <- elements $ concat [['0' .. '9'], ['a' .. 'w'], ['y', 'z'], ['A' .. 'W'], ['Y', 'Z']]
  subtag <- genSubtagOf 2 8 genAlphanumeric
  subtags <- genFewSubtags $ genSubtagOf 2 8 genAlphanumeric
  pure $ T.intercalate "-" (T.singleton singleton : subtag : subtags)

-- | [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- privateuse    = "x" 1*("-" (1*8alphanum))
-- @
genPrivateUse :: Gen Text
genPrivateUse = do
  x <- elements ["x", "X"]
  subtag <- genSubtagOf 1 8 genAlphanumeric
  subtags <- genFewSubtags $ genSubtagOf 1 8 genAlphanumeric
  pure $ T.intercalate "-" (x : subtag : subtags)

genOptionalSubtag :: Gen Text -> Gen [Text]
genOptionalSubtag gen = oneof [pure [], pure <$> gen]

genFewSubtags :: Gen Text -> Gen [Text]
genFewSubtags = scale (`div` 10) . genListOf

-- | A subtag with a length between these two
genSubtagOf :: Int -> Int -> Gen Char -> Gen Text
genSubtagOf shortest longest genChar = do
  len <- choose (shortest, longest)
  T.pack <$> vectorOf len genChar

genAsciiLetter :: Gen Char
genAsciiLetter = elements $ ['a' .. 'z'] ++ ['A' .. 'Z']

genDigit :: Gen Char
genDigit = elements ['0' .. '9']

genAlphanumeric :: Gen Char
genAlphanumeric = oneof [genAsciiLetter, genDigit]

instance GenValid Membership where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid ParticipationStatus where
  genValid =
    oneof
      [ pure ParticipationStatusNeedsAction,
        pure ParticipationStatusAccepted,
        pure ParticipationStatusDeclined,
        pure ParticipationStatusTentative,
        pure ParticipationStatusDelegated,
        pure ParticipationStatusCompleted,
        pure ParticipationStatusInProcess,
        (ParticipationStatusOther . ParamValueUnquoted . CI.mk <$> genNonEmptyTextBy genNameChar) `suchThat` isValid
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
