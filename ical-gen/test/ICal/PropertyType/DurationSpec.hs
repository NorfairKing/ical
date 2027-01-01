{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.DurationSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad (forM_, when)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (NominalDiffTime)
import ICal.ContentLine
import ICal.PropertyType.Class
import ICal.PropertyType.Duration
import ICal.PropertyType.Duration.Gen (genPositiveWholeDaysDuration)
import ICal.PropertyType.Gen
import Test.QuickCheck (checkCoverage, cover, forAll)
import Test.Syd
import Test.Syd.Validity
import Text.Megaparsec (ErrorItem (..), ParseError (..), ParseErrorBundle (..), PosState (..), defaultTabWidth, initialPos)

spec :: Spec
spec = do
  describe "Sign" $
    genValidSpec @Sign
  describe "Duration" $ do
    genValidSpec @DurDate
    genValidSpec @DurTime
    genValidSpec @DurWeek
    genValidSpec @Duration
    it "generates durations of any size" $
      checkCoverage $
        forAllValid $ \duration ->
          cover 1 (abs (durationNominalDiffTime duration) > 1000 * 86400) "over a thousand days" True
    propertyTypeSpec @Duration
    -- [check:tag PropertyTypeParseErrorUnparseableDuration] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @Duration
      (mkSimpleContentLineValue "soon")
      ( PropertyTypeParseErrorUnparseableDuration
          ParseErrorBundle
            { bundleErrors =
                TrivialError
                  0
                  (Just (Tokens (NE.singleton 's')))
                  (S.fromList (map (Tokens . NE.singleton) ['+', '-', 'P', 'p']))
                  :| [],
              bundlePosState =
                PosState
                  { pstateInput = "soon",
                    pstateOffset = 0,
                    pstateSourcePos = initialPos "",
                    pstateTabWidth = defaultTabWidth,
                    pstateLinePrefix = ""
                  }
            }
      )
  describe "durationP" $ do
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
    --
    -- dur-date   = dur-day [dur-time]
    -- dur-time   = "T" (dur-hour / dur-minute / dur-second)
    -- dur-week   = 1*DIGIT "W"
    -- @
    forM_ ["P1D1H", "P1W2D", "PT1Hfoo", "PT1H/P1D"] $ \input ->
      it (unwords ["does not parse", show @Text input, "as only its start"]) $
        runConformLenient (propertyTypeP @Duration (mkSimpleContentLineValue input)) `shouldSatisfy` isLeft
    it "does not parse a number that does not fit" $
      runConformLenient (propertyTypeP @Duration (mkSimpleContentLineValue "P18446744073709551617D")) `shouldSatisfy` isLeft
    it "ignores surrounding whitespace, with a fixable error" $
      runConformLenient (propertyTypeP (mkSimpleContentLineValue " P1W "))
        `shouldBe` Right
          ( DurationWeek (DurWeek SignPositive 1),
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorWhitespaceAroundValue " P1W "],
                notesWarnings = []
              }
          )
    -- [RFC 5234 section 2.3](https://datatracker.ietf.org/doc/html/rfc5234#section-2.3)
    --
    -- @
    -- ABNF strings are case insensitive and the character set for these
    -- strings is US-ASCII.
    -- @
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "p1dt2h3m4s")
      (DurationDate (DurDate SignPositive 1 2 3 4))
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "-p1w")
      (DurationWeek (DurWeek SignNegative 1))
    propertyTypeParseExampleSpec (mkSimpleContentLineValue "+P1W") (DurationWeek (DurWeek SignPositive 1))
    -- From the spec:
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- Example:  A duration of 15 days, 5 hours, and 20 seconds would be:
    --
    --     P15DT5H0M20S
    --
    --    A duration of 7 weeks would be:
    --
    --     P7W
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "P15DT5H0M20S")
      ( DurationDate $
          DurDate
            { durDateSign = SignPositive,
              durDateDay = 15,
              durDateHour = 5,
              durDateMinute = 0,
              durDateSecond = 20
            }
      )
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "P15D")
      ( DurationDate $
          DurDate
            { durDateSign = SignPositive,
              durDateDay = 15,
              durDateHour = 0,
              durDateMinute = 0,
              durDateSecond = 0
            }
      )
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "P7W")
      ( DurationWeek $
          DurWeek
            { durWeekSign = SignPositive,
              durWeekWeek = 7
            }
      )
    -- [section 3.8.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.6.3)
    --
    -- @
    -- Example:  A trigger set 15 minutes prior to the start of the event or
    --    to-do.
    --
    --     TRIGGER:-PT15M
    --
    --    A trigger set five minutes after the end of an event or the due
    --    date of a to-do.
    --
    --     TRIGGER;RELATED=END:PT5M
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "-PT15M")
      ( DurationTime
          ( DurTime
              { durTimeSign = SignNegative,
                durTimeHour = 0,
                durTimeMinute = 15,
                durTimeSecond = 0
              }
          )
      )
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "PT5M")
      ( DurationTime
          ( DurTime
              { durTimeSign = SignPositive,
                durTimeHour = 0,
                durTimeMinute = 5,
                durTimeSecond = 0
              }
          )
      )
    -- [section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
    --
    -- @
    -- TRIGGER;RELATED=END:-P2D
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "-P2D")
      ( DurationDate
          DurDate
            { durDateSign = SignNegative,
              durDateDay = 2,
              durDateHour = 0,
              durDateMinute = 0,
              durDateSecond = 0
            }
      )
    describe "times" $ do
      let time h m s =
            DurationTime
              DurTime
                { durTimeSign = SignPositive,
                  durTimeHour = h,
                  durTimeMinute = m,
                  durTimeSecond = s
                }
      propertyTypeExampleSpec (mkSimpleContentLineValue "PT0H") (time 0 0 0)
      propertyTypeExampleSpec (mkSimpleContentLineValue "PT1H") (time 1 0 0)
      propertyTypeExampleSpec (mkSimpleContentLineValue "PT1M") (time 0 1 0)
      propertyTypeExampleSpec (mkSimpleContentLineValue "PT1S") (time 0 0 1)
      propertyTypeExampleSpec (mkSimpleContentLineValue "PT1H1M") (time 1 1 0)
      propertyTypeExampleSpec (mkSimpleContentLineValue "PT1H0M1S") (time 1 0 1)
      propertyTypeExampleSpec (mkSimpleContentLineValue "PT1M1S") (time 0 1 1)
      propertyTypeExampleSpec (mkSimpleContentLineValue "PT1H1M1S") (time 1 1 1)
  describe "durationSign" $
    it "is the sign of any duration" $
      forAllValid $ \sign ->
        forAllValid $ \w -> do
          durationSign (DurationDate (DurDate sign w 0 0 0)) `shouldBe` sign
          durationSign (DurationTime (DurTime sign w 0 0)) `shouldBe` sign
          durationSign (DurationWeek (DurWeek sign w)) `shouldBe` sign
  describe "durationOneDay" $ do
    it "is valid" $
      shouldBeValid durationOneDay
    it "is one day" $
      durationOneDay `shouldBe` DurationDate (DurDate SignPositive 1 0 0 0)
  describe "durationIsWholeDays" $ do
    let examples :: [(Text, Bool)]
        examples =
          [ ("P1D", True),
            ("-P2D", True),
            ("P1W", True),
            ("P1DT1H", False),
            ("P1DT1M", False),
            ("P1DT1S", False),
            ("PT24H", False),
            ("PT0S", False)
          ]
    forM_ examples $ \(input, expected) ->
      it (unwords ["is", show expected, "for", T.unpack input]) $ do
        duration <- shouldConformStrict $ parseDuration input
        durationIsWholeDays duration `shouldBe` expected
  describe "genPositiveWholeDaysDuration" $ do
    it "generates valid durations" $
      genGeneratesValid genPositiveWholeDaysDuration
    it "generates positive durations in whole days" $
      forAll genPositiveWholeDaysDuration $ \duration -> do
        durationSeconds duration `shouldSatisfy` (> 0)
        durationIsWholeDays duration `shouldBe` True
  describe "durationNominalDiffTime" $ do
    it "produces valid valid" $
      producesValid durationNominalDiffTime
    it "adds up the parts of a date duration" $
      durationNominalDiffTime
        ( DurationDate
            DurDate
              { durDateSign = SignPositive,
                durDateDay = 2,
                durDateHour = 3,
                durDateMinute = 4,
                durDateSecond = 5
              }
        )
        `shouldBe` 183845
    it "adds up the parts of a time duration" $
      durationNominalDiffTime
        ( DurationTime
            DurTime
              { durTimeSign = SignNegative,
                durTimeHour = 3,
                durTimeMinute = 4,
                durTimeSecond = 5
              }
        )
        `shouldBe` (-11045)
    it "counts a positive week" $
      durationNominalDiffTime (DurationWeek (DurWeek SignPositive 1)) `shouldBe` 604800
    it "counts seven days per week" $
      durationNominalDiffTime
        ( DurationWeek
            DurWeek
              { durWeekSign = SignNegative,
                durWeekWeek = 2
              }
        )
        `shouldBe` (-1209600)
  describe "durationDays" $ do
    it "produces valid values" $
      producesValid durationDays
    it "counts only the days of a date duration" $ do
      durationDays (DurationDate (DurDate SignPositive 2 30 4 5)) `shouldBe` 2
      durationDays (DurationDate (DurDate SignNegative 2 30 4 5)) `shouldBe` (-2)
    it "counts no days in a time duration" $
      durationDays (DurationTime (DurTime SignPositive 48 0 0)) `shouldBe` 0
    it "counts seven days per week" $ do
      durationDays (DurationWeek (DurWeek SignPositive 2)) `shouldBe` 14
      durationDays (DurationWeek (DurWeek SignNegative 2)) `shouldBe` (-14)
  describe "addOneDay" $ do
    let examples :: [(Text, Text)]
        examples =
          [ ("PT24H", "P1DT24H"),
            ("PT1H", "P1DT1H"),
            ("P1DT1H2M3S", "P2DT1H2M3S"),
            ("P1W", "P8D"),
            ("-P1W", "-P6D"),
            ("-P2DT1H", "-P1DT1H"),
            ("-P1DT25H2M3S", "-PT25H2M3S"),
            ("-P1D", "PT0H"),
            ("-P0D", "P1D"),
            ("-PT0S", "P1D"),
            ("-P0W", "P1D"),
            ("-P0DT15M", "PT23H45M"),
            ("-PT15M", "PT23H45M"),
            ("-PT1H2M3S", "PT22H57M57S"),
            ("-PT48H", "-PT24H")
          ]
    forM_ examples $ \(input, output) ->
      it (unwords ["turns", T.unpack input, "into", T.unpack output]) $ do
        duration <- shouldConformStrict $ parseDuration input
        renderDuration (addOneDay duration) `shouldBe` output
    it "produces valid durations" $
      producesValid addOneDay
    it "adds 24 hours to any duration" $
      forAllValid $ \duration ->
        let expected = durationSeconds duration + secondsPerDay
         in -- A longer duration may not fit in the number of hours.
            when (abs expected `quot` 3600 <= toInteger (maxBound :: Word)) $
              durationSeconds (addOneDay duration) `shouldBe` expected

  describe "oneDayCountsAs24Hours" $ do
    let examples :: [(Text, Bool)]
        examples =
          [ ("-PT15M", True),
            ("-PT48H", True),
            ("-P0DT15M", True),
            ("-P1DT15M", False),
            ("-P1D", False),
            ("-P1W", False),
            ("-PT0S", False),
            ("PT15M", False),
            ("P0DT15M", False)
          ]
    forM_ examples $ \(text, expected) ->
      it (unwords ["is", show expected, "for", T.unpack text]) $ do
        duration <- shouldConformStrict $ parseDuration text
        oneDayCountsAs24Hours duration `shouldBe` expected

  describe "nominalDiffTimeDuration" $ do
    it "produces valid" $
      producesValid
        nominalDiffTimeDuration
    it "turns nothing into a positive time" $
      nominalDiffTimeDuration 0 `shouldBe` DurationTime (DurTime SignPositive 0 0 0)
    it "turns less than a day into a time" $
      nominalDiffTimeDuration (-86399) `shouldBe` DurationTime (DurTime SignNegative 23 59 59)
    it "turns a day into a date" $
      nominalDiffTimeDuration 86400 `shouldBe` DurationDate (DurDate SignPositive 1 0 0 0)
    it "turns more than a day into a date" $
      nominalDiffTimeDuration (-93784) `shouldBe` DurationDate (DurDate SignNegative 1 2 3 4)
    it "roundtrips for whole seconds" $
      forAllValid $ \seconds ->
        let intToNominalDiffTime :: Int -> NominalDiffTime
            intToNominalDiffTime = fromIntegral
            ndt = intToNominalDiffTime seconds
         in durationNominalDiffTime (nominalDiffTimeDuration ndt) `shouldBe` ndt
