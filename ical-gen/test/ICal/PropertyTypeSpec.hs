{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyTypeSpec (spec) where

import Conformance
import Control.Exception (displayException)
import Control.Monad (forM_)
import Data.GenValidity.Text
import Data.Int
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, fromGregorian)
import Data.Void (Void)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType
import ICal.PropertyType.Gen
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "splitOnCommas" $ do
    it "can split two empty strings" $
      splitOnCommas "," `shouldBe` ["", ""]
    it "can split three empty strings" $
      splitOnCommas ",," `shouldBe` ["", "", ""]
    it "does not split on an escaped comma" $
      splitOnCommas "a\\,b,c" `shouldBe` ["a\\,b", "c"]
    it "splits on a comma after an escaped backslash" $
      splitOnCommas "a\\\\,b" `shouldBe` ["a\\\\", "b"]
    it "roundtrips with intercalate" $
      forAll (genTextBy (oneof [pure ',', genValid])) $ \t ->
        T.intercalate "," (splitOnCommas t) `shouldBe` t

  describe "asciiToUpper" $ do
    it "converts ASCII letters and nothing else" $
      asciiToUpper "aZ-1 azAZ" `shouldBe` "AZ-1 AZAZ"
    it "keeps letters outside of ASCII, even if their upper case is in ASCII" $
      asciiToUpper "\383\305\233\64257" `shouldBe` "\383\305\233\64257"

  describe "Integer" $ do
    propertyTypeSpec @Int32
    -- [check:tag PropertyTypeParseErrorUnparseableInteger] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @Int32 (mkSimpleContentLineValue "many") (PropertyTypeParseErrorUnparseableInteger "many")
    propertyTypeRefusesSpec @Int32 (mkSimpleContentLineValue "2147483648") (PropertyTypeParseErrorUnparseableInteger "2147483648")
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "4")
      (4 :: Int32)
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "+5")
      (5 :: Int32)
    propertyTypeRenderExampleSpec
      (mkSimpleContentLineValue "5")
      (5 :: Int32)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "-6")
      (-6 :: Int32)
    -- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
    --
    -- @
    -- Example:
    --
    --     1234567890
    --     -1234567890
    --     +1234567890
    --     432109876
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "1234567890")
      (1234567890 :: Int32)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "-1234567890")
      (-1234567890 :: Int32)
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "+1234567890")
      (1234567890 :: Int32)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "432109876")
      (432109876 :: Int32)
    -- [section 3.3.8](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.8)
    --
    -- @
    -- integer    = (["+"] / "-") 1*DIGIT
    -- @
    --
    -- [check:tag PropertyTypeFixableErrorIntegerNotInGrammar] Make sure that this still reaches the error.
    forM_ [("+-1", -1), ("0x10", 16), (" 1", 1), ("1 ", 1), ("(1)", 1)] $ \(input, expected) ->
      it (unwords ["reads", show @Text input, "with a fixable error"]) $
        runConformLenient (propertyTypeP @Int32 (mkSimpleContentLineValue input))
          `shouldBe` Right
            ( expected,
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorIntegerNotInGrammar input],
                  notesWarnings = []
                }
            )
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "007")
      (7 :: Int32)

  describe "Boolean" $ do
    propertyTypeSpec @Bool
    -- [check:tag PropertyTypeParseErrorUnparseableBoolean] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @Bool (mkSimpleContentLineValue "MAYBE") (PropertyTypeParseErrorUnparseableBoolean "MAYBE")
    -- [section 3.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.2)
    --
    -- @
    -- Example:  The following is an example of a hypothetical property that
    --    has a BOOLEAN value type:
    --
    --     TRUE
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "TRUE")
      True
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "FALSE")
      False
    -- [section 3.3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.2)
    --
    -- @
    -- These values are case-insensitive text.
    -- @
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "true")
      True
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "False")
      False
    -- Unicode case conversion would make this long s the letter "S".
    propertyTypeRefusesSpec @Bool (mkSimpleContentLineValue "FAL\383E") (PropertyTypeParseErrorUnparseableBoolean "FAL\383E")

  describe "Text" $ do
    propertyTypeSpec @Text
    -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
    --
    -- @
    -- Example:  A multiple line value of:
    --
    --     Project XYZ Final Review
    --     Conference Room - 3B
    --     Come Prepared.
    --
    --    would be represented as:
    --
    --     Project XYZ Final Review\nConference Room - 3B\nCome Prepared.
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "Project XYZ Final Review\\nConference Room - 3B\\nCome Prepared.")
      ("Project XYZ Final Review\nConference Room - 3B\nCome Prepared." :: Text)
    -- [check:tag PropertyTypeFixableErrorUndefinedEscape] Make sure that this still reaches the error.
    it "drops the backslash in front of a double quote, with a fixable error" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "a \\\"b\\\"\\, c"))
        `shouldBe` Right
          ( "a \"b\", c" :: Text,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorUndefinedEscape "a \\\"b\\\"\\, c"],
                notesWarnings = []
              }
          )
    it "drops the backslash in front of a colon, also after a defined escape" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "a\\, b\\:c"))
        `shouldBe` Right
          ( "a, b:c" :: Text,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorUndefinedEscape "a\\, b\\:c"],
                notesWarnings = []
              }
          )
    it "keeps the backslash in front of any other character, with a fixable error" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "C:\\temp\\\"a\\\""))
        `shouldBe` Right
          ( "C:\\temp\"a\"" :: Text,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorUndefinedEscape "C:\\temp\\\"a\\\""],
                notesWarnings = []
              }
          )
    it "keeps a backslash at the end, with a fixable error" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "a\\"))
        `shouldBe` Right
          ( "a\\" :: Text,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorUndefinedEscape "a\\"],
                notesWarnings = []
              }
          )
    -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
    --
    -- @
    -- TSAFE-CHAR = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-5B /
    --              %x5D-7E / NON-US-ASCII
    -- @
    -- [check:tag PropertyTypeFixableErrorUnescapedSeparator] Make sure that this still reaches the error.
    it "keeps an unescaped comma and semicolon, with a fixable error" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "a, b; c"))
        `shouldBe` Right
          ( "a, b; c" :: Text,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorUnescapedSeparator "a, b; c"],
                notesWarnings = []
              }
          )
    it "finds a separator after an escaped backslash" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue "a\\\\;b"))
        `shouldBe` Right
          ( "a\\;b" :: Text,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorUnescapedSeparator "a\\\\;b"],
                notesWarnings = []
              }
          )
    it "splits a list on its commas without a fixable error" $
      runConformStrict (propertyTypeListP (mkSimpleContentLineValue "a,b\\,c")) `shouldBe` Right ["a", "b,c" :: Text]
    it "does not take the second half of an escaped backslash for an escape" $
      runConformStrict (propertyTypeP (mkSimpleContentLineValue "a\\\\b")) `shouldBe` Right ("a\\b" :: Text)

  let fancyCharacters = genTextBy $ elements ['\n', 'r', '\t', ' ', ';', ',', '\\']
  describe "escapeText" $ do
    it "escapes this diverse example correctly" $
      escapeText "hello world\n\\,;," `shouldBe` "hello world\\n\\\\\\,\\;\\,"

  describe "parseText" $ do
    it "unescapes this diverse example correctly" $
      runConformStrict (parseText "hello world\\n\\N\\\\\\,\\;\\,") `shouldBe` Right "hello world\n\n\\,;,"

    it "roundtrips with escapeText" $
      forAllValid $ \text ->
        runConformStrict (parseText (escapeText text)) `shouldBe` Right text

    it "roundtrips with escapeText for fancy characters" $
      forAll fancyCharacters $ \text ->
        runConformStrict (parseText (escapeText text)) `shouldBe` Right text

  describe "propertyTypeValueType" $
    it "is the value type that the spec gives" $ do
      propertyTypeValueType (Proxy @Binary) `shouldBe` ValueDataTypeBinary
      propertyTypeValueType (Proxy @Bool) `shouldBe` ValueDataTypeBoolean
      propertyTypeValueType (Proxy @CalAddress) `shouldBe` ValueDataTypeCalendarAddress
      propertyTypeValueType (Proxy @Date) `shouldBe` ValueDataTypeDate
      propertyTypeValueType (Proxy @DateTime) `shouldBe` ValueDataTypeDateTime
      propertyTypeValueType (Proxy @DateTimes) `shouldBe` ValueDataTypeDateTime
      propertyTypeValueType (Proxy @Duration) `shouldBe` ValueDataTypeDuration
      propertyTypeValueType (Proxy @FloatingPoint) `shouldBe` ValueDataTypeFloat
      propertyTypeValueType (Proxy @Int32) `shouldBe` ValueDataTypeInteger
      propertyTypeValueType (Proxy @Period) `shouldBe` ValueDataTypePeriod
      propertyTypeValueType (Proxy @UTCPeriod) `shouldBe` ValueDataTypePeriod
      propertyTypeValueType (Proxy @RecurrenceRule) `shouldBe` ValueDataTypeRecur
      propertyTypeValueType (Proxy @Text) `shouldBe` ValueDataTypeText
      propertyTypeValueType (Proxy @Time) `shouldBe` ValueDataTypeTime
      propertyTypeValueType (Proxy @URI) `shouldBe` ValueDataTypeURI
      propertyTypeValueType (Proxy @UTCOffset) `shouldBe` ValueDataTypeUTCOffset

  describe "propertyTypeListP" $
    it "roundtrips with propertyTypeListB" $
      forAllValid $ \is ->
        runConformStrict (propertyTypeListP (propertyTypeListB (is :: [Int32]))) `shouldBe` Right is

  describe "propertyTypeSetP" $
    it "roundtrips with propertyTypeSetB" $
      forAllValid $ \is ->
        runConformStrict (propertyTypeSetP (propertyTypeSetB (is :: Set Int32))) `shouldBe` Right is

  describe "parseTimeStr" $ do
    -- [check:tag PropertyTypeFixableErrorWhitespaceAroundValue] Make sure that this still reaches the error.
    it "ignores surrounding whitespace, with a fixable error" $
      runConformLenient (parseTimeStr "%Y%m%d" " 20200102 " :: Conform PropertyTypeParseError PropertyTypeFixableError Void Day)
        `shouldBe` Right
          ( fromGregorian 2020 1 2,
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorWhitespaceAroundValue " 20200102 "],
                notesWarnings = []
              }
          )
    it "does not parse a year with a sign" $
      runConformLenient (parseTimeStr "%Y%m%d" "-20200102" :: Conform PropertyTypeParseError PropertyTypeFixableError Void Day)
        `shouldBe` Left (PropertyTypeParseErrorTimeStr "%Y%m%d" "-20200102")

  describe "parseTimesSetText" $ do
    it "parses an empty text as an empty set" $
      runConformStrict (parseTimesSetText "%Y%m%d" "" :: Conform PropertyTypeParseError PropertyTypeFixableError Void (Set Day))
        `shouldBe` Right S.empty
    it "parses every time in the text" $
      runConformStrict (parseTimesSetText "%Y%m%d" "20200103,20200102" :: Conform PropertyTypeParseError PropertyTypeFixableError Void (Set Day))
        `shouldBe` Right (S.fromList [fromGregorian 2020 1 2, fromGregorian 2020 1 3])

  describe "displayException" $
    it "renders every PropertyTypeParseError the same way as before" $
      pureGoldenStringFile "test_resources/error/property-type-parse-error.txt" $
        unlines $
          map
            (displayException @PropertyTypeParseError)
            [ PropertyTypeParseErrorParameter (ParameterParseErrorInvalidURI "no uri"),
              PropertyTypeParseErrorTimeStr "%Y%m%d" "yesterday",
              PropertyTypeParseErrorXMLReferenceWithoutAnchor "https://example.com/a.xml",
              PropertyTypeParseErrorUnexpectedValueType ValueDataTypeText ValueDataTypeURI,
              PropertyTypeParseErrorUnexpectedValueType ValueDataTypeURI ValueDataTypeText,
              PropertyTypeParseErrorUnparseableBinary "%%%" "not base64",
              PropertyTypeParseErrorUnparseableBoolean "foo",
              PropertyTypeParseErrorUnparseableInteger "foo",
              PropertyTypeParseErrorUnparseableURI "foo",
              PropertyTypeParseErrorUnparseableUTCOffset "foo",
              PropertyTypeParseErrorUnparseablePeriod "foo",
              PropertyTypeParseErrorUnparseableFloatingPoint "foo",
              PropertyTypeParseErrorRecurrenceRulePartNotFound "FREQ",
              PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYHOUR" "24",
              PropertyTypeParseErrorRecurrenceRulePartUnsupported "RSCALE" "CHINESE",
              PropertyTypeParseErrorUnknownFrequency "FORTNIGHTLY",
              PropertyTypeParseErrorUnReadableInterval "foo",
              PropertyTypeParseErrorUnReadableCount "foo",
              PropertyTypeParseErrorUnReadableBySecond "foo",
              PropertyTypeParseErrorUnReadableByMinute "foo",
              PropertyTypeParseErrorUnReadableByHour "foo",
              PropertyTypeParseErrorUnReadableByDay "foo",
              PropertyTypeParseErrorUnReadableByMonthDay "foo",
              PropertyTypeParseErrorUnReadableByYearDay "foo",
              PropertyTypeParseErrorUnReadableByWeekNo "foo",
              PropertyTypeParseErrorUnReadableByMonth "foo",
              PropertyTypeParseErrorUnReadableBySetPos "foo",
              PropertyTypeParseErrorUnReadableDayOfWeek "foo",
              PropertyTypeParseErrorEmptyList
            ]
