{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.Property.Gen where

import Conformance
import Control.Monad (when)
import qualified Data.CaseInsensitive as CI
import qualified Data.Char as Char
import Data.GenValidity
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Containers (genMapOf)
import Data.GenValidity.Text (genTextBy)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Proxy (Proxy (..))
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Void (Void)
import GHC.Stack
import ICal.ContentLine
import ICal.ContentLine.Gen (genNameChar, genNonEmptyTextBy, genValueChar)
import ICal.Parameter
import ICal.Parameter.Gen ()
import ICal.Property
import ICal.Property.Other
import ICal.PropertyType
import ICal.PropertyType.Gen
import ICal.PropertyType.RecurrenceRule.Gen ()
import ICal.Shrink.Gen
import ICal.UnfoldedLine
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

instance GenValid Method where
  genValid = Method <$> genNonEmptyTextBy genNameChar

instance GenValid CalendarTimeZoneIdentifier

instance GenValid ProductIdentifier

instance GenValid Version where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid VersionIdentifier where
  genValid =
    oneof
      [ pure (versionMaximum version20),
        genValidStructurallyWithoutExtraChecking `suchThat` isValid
      ]

instance GenValid CalendarScale where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Attachment where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidFieldByField

instance GenValid Categories where
  shrinkValid = shrinkValidFieldByField

instance GenValid RecurrenceIdentifier where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid UID

instance GenValid TimeZoneIdentifier

instance GenValid DateTimeStamp where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid DateTimeCompleted where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid DateTimeDue where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid DateTimeStart where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Classification

instance GenValid Organizer where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidFieldByField

instance GenValid Created where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Summary where
  shrinkValid = shrinkValidFieldByField

instance GenValid Description where
  shrinkValid = shrinkValidFieldByField

instance GenValid Name where
  shrinkValid = shrinkValidFieldByField

instance GenValid RefreshInterval

instance GenValid Color where
  genValid = elements (map Color (S.toList cssColorNames))
  shrinkValid _ = []

instance GenValid Conference where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidFieldByField

instance GenValid Source where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid GeographicPosition where
  genValid =
    GeographicPosition
      <$> frequency
        [ (4, choose (-90, 90)),
          (4, genValid `suchThat` (\latitude -> -90 <= latitude && latitude <= 90)),
          (1, elements [-90, 90])
        ]
      <*> genValid `suchThat` (\longitude -> not (isNaN longitude || isInfinite longitude))
  shrinkValid (GeographicPosition lat lon) =
    GeographicPosition
      <$> shrinkRange2 (-90, 0) (0, 90) lat
      <*> shrinkRange2 (-360, 0) (0, 360) lon

instance GenValid LastModified where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Location where
  shrinkValid = shrinkValidFieldByField

instance GenValid PercentComplete where
  genValid = PercentComplete <$> choose (0, 100)

instance GenValid Priority where
  genValid = Priority <$> choose (0, 9)

instance GenValid Resources where
  shrinkValid = shrinkValidFieldByField

instance GenValid EventStatus where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid TodoStatus where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid JournalStatus where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid RelatedTo where
  shrinkValid = shrinkValidFieldByField

instance GenValid Relative

instance GenValid Concept where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Link where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidFieldByField

instance GenValid LinkTarget where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid ReferenceIdentifier

instance GenValid URL where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid DateTimeEnd where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid FreeBusyIntervals where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidFieldByField

instance GenValid Transparency where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Attendee where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidFieldByField

instance GenValid BareAttendee where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidFieldByField

instance GenValid Contact where
  shrinkValid = shrinkValidFieldByField

instance GenValid TimeZoneName where
  shrinkValid = shrinkValidFieldByField

instance GenValid Comment where
  shrinkValid = shrinkValidFieldByField

instance GenValid TimeZoneOffsetFrom where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid TimeZoneOffsetTo where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid TimeZoneURL where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid ExceptionDateTimes where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid RecurrenceDateTimes where
  genValid =
    oneof
      [ RecurrenceDateTimes <$> genValid,
        RecurrenceDateTimesDates <$> genValid,
        RecurrenceDateTimesPeriods <$> genPeriods
      ]

instance GenValid Action

instance GenValid Repeat where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Trigger where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid SequenceNumber where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid RequestStatus where
  shrinkValid = shrinkValidFieldByField

instance GenValid RequestStatusCode where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid RequestStatusLevel where
  genValid = RequestStatusLevel <$> genNonEmptyTextBy (elements ['0' .. '9'])

instance GenValid Image where
  genValid = do
    image <- genValidStructurallyWithoutExtraChecking
    typeName <- RegName . CI.mk . T.pack <$> traverse (\c -> elements [c, Char.toUpper c]) "image"
    pure image {imageFormatType = (\formatType -> formatType {formatTypeName = typeName}) <$> imageFormatType image}
  shrinkValid = shrinkValidFieldByField

propertyRenderExampleSpec ::
  ( Show property,
    IsProperty property,
    HasCallStack
  ) =>
  ContentLine ->
  property ->
  Spec
propertyRenderExampleSpec expected value =
  withFrozenCallStack $
    it "renders this example correctly" $
      context (show value) $
        let cl = propertyContentLineB value
         in context (T.unpack (renderUnfoldedLines [renderContentLineToUnfoldedLine cl])) $
              cl `shouldBe` expected

propertyParseExampleSpec ::
  ( IsProperty property,
    Show property,
    Eq property,
    HasCallStack
  ) =>
  ContentLine ->
  property ->
  Spec
propertyParseExampleSpec cl expected = withFrozenCallStack $
  it "parses this example correctly" $
    context (show cl) $
      case runConformStrict $ propertyContentLineP cl of
        Left err -> expectationFailure $ show err
        Right actual -> actual `shouldBe` expected

propertyExampleSpec ::
  ( IsProperty property,
    Show property,
    Eq property,
    HasCallStack
  ) =>
  ContentLine ->
  property ->
  Spec
propertyExampleSpec cl v = withFrozenCallStack $ do
  propertyParseExampleSpec cl v
  propertyRenderExampleSpec cl v

-- | Even lenient parsing must refuse this content line, with exactly this error.
propertyRefusesSpec ::
  forall a.
  (HasCallStack, Show a, IsProperty a) =>
  ContentLine ->
  PropertyParseError ->
  Spec
propertyRefusesSpec input expected = withFrozenCallStack $
  it "refuses this example with the right error" $
    context (show input) $
      case runConformLenient (propertyContentLineP input) of
        Left err -> err `shouldBe` expected
        Right (value, _) ->
          expectationFailure $
            unlines ["Should have refused this value but parsed it into:", ppShow (value :: a)]

-- | Strict parsing must refuse this content line, and lenient parsing must read
-- it as this value, with exactly these fixable errors.
propertyFixesSpec ::
  forall a.
  (HasCallStack, Show a, Eq a, IsProperty a) =>
  ContentLine ->
  a ->
  NonEmpty PropertyFixableError ->
  Spec
propertyFixesSpec input expected fixableErrors = withFrozenCallStack $ do
  it "refuses this example when parsing strictly" $
    context (show input) $
      case runConformStrict (propertyContentLineP input) of
        Left _ -> pure ()
        Right value ->
          expectationFailure $
            unlines ["Should have refused this value but parsed it into:", ppShow (value :: a)]
  it "fixes this example with exactly the right errors when parsing leniently" $
    context (show input) $
      runConformLenient (propertyContentLineP input)
        `shouldBe` Right
          ( expected,
            Notes
              { notesFixableErrors = NE.toList fixableErrors,
                notesWarnings = []
              }
          )

propertySpec ::
  forall a.
  (HasCallStack, Show a, Eq a, GenValid a, IsProperty a) =>
  Spec
propertySpec = withFrozenCallStack $ do
  it "always renders to a valid content line" $
    forAllValid $ \a ->
      shouldBeValid $ propertyContentLineB (a :: a)

  it "parses only valid things" $
    forAllValid $ \a ->
      case runConformStrict $ propertyContentLineP (propertyContentLineB (a :: a)) of
        Left _ -> pure ()
        Right a' -> shouldBeValid (a' :: a)

  it "roundtrips through ContentLine" $
    forAllValid $ \a ->
      let rendered = propertyContentLineB (a :: a)
       in context (show rendered) $
            case runConformStrict $ propertyContentLineP rendered of
              Left err -> expectationFailure $ show err
              Right actual -> actual `shouldBe` a

  it "refuses a value type that the property cannot have, when parsing strictly" $
    forAllValid $ \a -> do
      let ContentLine name value = propertyContentLineB (a :: a)
      let valueType = ValueDataTypeOther (ParamValueUnquoted (CI.mk (T.pack "X-OTHER")))
      let mistyped = ContentLine name (insertParam valueType value)
      context (show mistyped) $
        case runConformStrict $ propertyContentLineP mistyped of
          Left _ -> pure ()
          Right actual ->
            expectationFailure $
              unlines ["Should have refused this value but parsed it into:", ppShow (actual :: a)]

  it "refuses a TZID on a DATE or a UTC time when parsing strictly, and omits it when parsing leniently" $
    forAllValid $ \a ->
      forAllValid $ \timeZone -> do
        let ContentLine name value = propertyContentLineB (a :: a)
        let withTimeZone = ContentLine name (insertParam (timeZone :: TimeZoneIdentifierParam) value)
        let fixableError =
              PropertyFixableErrorPropertyType $
                PropertyTypeFixableErrorParameterOmitted
                  (parameterName (Proxy :: Proxy TimeZoneIdentifierParam))
                  (parameterB timeZone :| [])
        when (hasDateOrUTCTime value) $
          context (show withTimeZone) $ do
            runConform (propertyContentLineP withTimeZone :: Conform PropertyParseError PropertyFixableError Void a)
              `shouldBe` Left (HaltedBecauseOfStrictness fixableError)
            runConformLenient (propertyContentLineP withTimeZone)
              `shouldBe` Right
                ( a,
                  Notes
                    { notesFixableErrors = [fixableError],
                      notesWarnings = []
                    }
                )

-- | Whether the value is a DATE or a time in UTC, or a list of only those.
--
-- Without a VALUE parameter, this goes by the form of the value, so that it does
-- not need to know the default value type of each property.
-- A generated TEXT practically never has that form.
hasDateOrUTCTime :: ContentLineValue -> Bool
hasDateOrUTCTime ContentLineValue {..} =
  let starts = map (mkSimpleContentLineValue . T.takeWhile (/= '/')) (T.splitOn (T.pack ",") contentLineValueRaw)
      areUTCDateTimes = flip all starts $ \start -> case runConformStrict (dateTimeP start) of
        Right (DateTimeUTC _) -> True
        _ -> False
      areUTCTimes = flip all starts $ \start -> case runConformStrict (timeP start) of
        Right (TimeUTC _) -> True
        _ -> False
   in case runConformStrict (optionalParam contentLineValueParams) of
        Right (Just ValueDataTypeDate) -> True
        Right (Just ValueDataTypeDateTime) -> areUTCDateTimes
        Right (Just ValueDataTypePeriod) -> areUTCDateTimes
        Right (Just ValueDataTypeTime) -> areUTCTimes
        Right Nothing -> areUTCDateTimes
        _ -> False

instance GenValid OtherPropertyValue where
  genValid =
    oneof
      [ OtherPropertyValueBinary <$> genValid,
        OtherPropertyValueBoolean <$> genValid,
        OtherPropertyValueCalendarAddress <$> genValid,
        OtherPropertyValueDate <$> genValid,
        OtherPropertyValueDateTime <$> genValid,
        OtherPropertyValueDuration <$> genValid,
        OtherPropertyValueFloat <$> genValid,
        OtherPropertyValueInteger <$> genValid,
        OtherPropertyValuePeriod <$> genValid,
        OtherPropertyValueRecur <$> genValid,
        (OtherPropertyValueText <$> genValid) `suchThat` isValid,
        OtherPropertyValueTime <$> genValid,
        OtherPropertyValueURI <$> genValid,
        OtherPropertyValueUTCOffset <$> genValid,
        OtherPropertyValueUID <$> genValid,
        OtherPropertyValueXMLReference <$> genValid,
        ( OtherPropertyValueOther . ParamValueUnquoted . CI.mk
            <$> genNonEmptyTextBy genNameChar
            <*> genTextBy genValueChar
        )
          `suchThat` isValid
      ]

instance GenValid OtherProperty where
  shrinkValid = shrinkValidFieldByField
  genValid = do
    value <- genValid
    -- A random name is almost never one of the parameters whose values
    -- validity restricts.
    parameters <-
      genMapOf (oneof [(,) <$> genValid <*> genValid, genKnownParameter])
        `suchThat` ( \candidate ->
                       isValid
                         OtherProperty
                           { otherPropertyValue = value,
                             otherPropertyParameters = candidate
                           }
                   )
    pure
      OtherProperty
        { otherPropertyValue = value,
          otherPropertyParameters = parameters
        }

-- | A parameter with a type of its own, with values that its grammar allows.
--
-- [check:ref KnownParameters]
genKnownParameter :: Gen (ParamName, NonEmpty (NonEmpty ParamValue))
genKnownParameter =
  oneof
    [ genSingleParameter (Proxy :: Proxy AlternateTextRepresentation),
      genSingleParameter (Proxy :: Proxy CommonName),
      genSingleParameter (Proxy :: Proxy CalendarUserType),
      genListParameter (Proxy :: Proxy Delegator),
      genListParameter (Proxy :: Proxy Delegatee),
      genSingleParameter (Proxy :: Proxy DirectoryEntryReference),
      genSingleParameter (Proxy :: Proxy Encoding),
      genSingleParameter (Proxy :: Proxy FormatType),
      genSingleParameter (Proxy :: Proxy FreeBusyTimeType),
      genSingleParameter (Proxy :: Proxy Language),
      genListParameter (Proxy :: Proxy Membership),
      genSingleParameter (Proxy :: Proxy ParticipationStatus),
      genSingleParameter (Proxy :: Proxy RecurrenceIdentifierRange),
      genSingleParameter (Proxy :: Proxy AlarmTriggerRelationship),
      genSingleParameter (Proxy :: Proxy RelationshipType),
      genSingleParameter (Proxy :: Proxy ParticipationRole),
      genSingleParameter (Proxy :: Proxy RSVPExpectation),
      genSingleParameter (Proxy :: Proxy SentBy),
      genSingleParameter (Proxy :: Proxy TimeZoneIdentifierParam),
      genListParameter (Proxy :: Proxy Display),
      genSingleParameter (Proxy :: Proxy Email),
      genListParameter (Proxy :: Proxy Feature),
      genSingleParameter (Proxy :: Proxy Label),
      genSingleParameter (Proxy :: Proxy LinkRelation),
      genSingleParameter (Proxy :: Proxy Gap)
    ]

genSingleParameter :: forall param. (IsParameter param, GenValid param) => Proxy param -> Gen (ParamName, NonEmpty (NonEmpty ParamValue))
genSingleParameter proxy = (\parameters -> (parameterName proxy, NE.map (pure . parameterB) (parameters :: NonEmpty param))) <$> genValid

genListParameter :: forall param. (IsParameter param, GenValid param) => Proxy param -> Gen (ParamName, NonEmpty (NonEmpty ParamValue))
genListParameter proxy = (\occurrences -> (parameterName proxy, NE.map (NE.map parameterB) (occurrences :: NonEmpty (NonEmpty param)))) <$> genValid
