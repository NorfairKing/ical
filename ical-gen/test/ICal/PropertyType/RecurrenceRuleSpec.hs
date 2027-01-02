{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.RecurrenceRuleSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Exception (displayException)
import Control.Monad (forM_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (DayOfWeek (..), fromGregorian, utc)
import ICal
import ICal.PropertyType.Gen
import ICal.PropertyType.RecurrenceRule.Gen
import Test.QuickCheck (checkCoverage, cover)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Frequency" $ do
    genValidSpec @Frequency
    recurrenceRulePartSpec @Frequency
    -- [check:tag PropertyTypeParseErrorUnknownFrequency] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @Frequency "FORTNIGHTLY" (PropertyTypeParseErrorUnknownFrequency "FORTNIGHTLY")
  describe "Interval" $ do
    genValidSpec @Interval
    it "generates intervals of any size" $
      checkCoverage $
        forAllValid $ \interval ->
          cover 1 (unInterval interval > 1000) "large interval" True
    recurrenceRulePartSpec @Interval
    -- [check:tag PropertyTypeParseErrorUnReadableInterval] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @Interval "-1" (PropertyTypeParseErrorUnReadableInterval "-1")
    recurrenceRulePartExampleSpec "1" (Interval 1)
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    --    The INTERVAL rule part contains a positive integer representing at
    --    which intervals the recurrence rule repeats.
    -- @
    recurrenceRulePartRefusesSpec @Interval "many" (PropertyTypeParseErrorUnReadableInterval "many")
    -- [check:tag PropertyTypeParseErrorRecurrenceRulePartOutOfRange] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @Interval "0" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "INTERVAL" "0")

  describe "Until" $ do
    genValidSpec @Until
    recurrenceRulePartSpec @Until
    recurrenceRulePartExampleSpec
      "20220622"
      (UntilDate $ Date $ fromGregorian 2022 06 22)
    recurrenceRulePartExampleSpec
      "20220622T124500Z"
      (UntilDateTimeUTC $ wholeLocalTimeToUTC utc $ WholeLocalTime (fromGregorian 2022 06 22) (WholeTimeOfDay 12 45 00))

  describe "Count" $ do
    genValidSpec @Count
    recurrenceRulePartSpec @Count
    -- [check:tag PropertyTypeParseErrorUnReadableCount] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @Count "-1" (PropertyTypeParseErrorUnReadableCount "-1")
    recurrenceRulePartRefusesSpec @Count "many" (PropertyTypeParseErrorUnReadableCount "many")
    recurrenceRulePartExampleSpec "1" (Count 1)
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The COUNT rule part defines the number of occurrences at which to
    -- range-bound the recurrence.  The "DTSTART" property value always
    -- counts as the first occurrence.
    -- @
    --
    -- That is the whole of what the spec says about COUNT: it bounds the value
    -- nowhere.  A weekly meeting for two years is an ordinary count and must be
    -- valid.
    it "considers an ordinary count valid" $
      shouldBeValid (Count 100)
    recurrenceRulePartExampleSpec "100" (Count 100)

  describe "BySecond" $ do
    genValidSpec @BySecond
    recurrenceRuleListPartSpec @BySecond (PropertyTypeParseErrorUnReadableBySecond "")
    -- [check:tag PropertyTypeParseErrorUnReadableBySecond] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set BySecond) "18446744073709551616" (PropertyTypeParseErrorUnReadableBySecond "18446744073709551616")
    recurrenceRulePartExampleSpec @(Set BySecond) "1" [BySecond 1]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Valid values are 0 to 60.
    -- @
    recurrenceRulePartRefusesSpec @(Set BySecond) "many" (PropertyTypeParseErrorUnReadableBySecond "many")
    recurrenceRulePartRefusesSpec @(Set BySecond) "61" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYSECOND" "61")

  describe "ByMinute" $ do
    genValidSpec @ByMinute
    recurrenceRuleListPartSpec @ByMinute (PropertyTypeParseErrorUnReadableByMinute "")
    -- [check:tag PropertyTypeParseErrorUnReadableByMinute] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set ByMinute) "18446744073709551616" (PropertyTypeParseErrorUnReadableByMinute "18446744073709551616")
    recurrenceRulePartExampleSpec @(Set ByMinute) "1" [ByMinute 1]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Valid values are 0 to 59.
    -- @
    recurrenceRulePartRefusesSpec @(Set ByMinute) "many" (PropertyTypeParseErrorUnReadableByMinute "many")
    recurrenceRulePartRefusesSpec @(Set ByMinute) "60" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYMINUTE" "60")

  describe "ByHour" $ do
    genValidSpec @ByHour
    recurrenceRuleListPartSpec @ByHour (PropertyTypeParseErrorUnReadableByHour "")
    -- [check:tag PropertyTypeParseErrorUnReadableByHour] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set ByHour) "18446744073709551616" (PropertyTypeParseErrorUnReadableByHour "18446744073709551616")
    recurrenceRulePartExampleSpec @(Set ByHour) "1" [ByHour 1]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Valid values are 0 to 23.
    -- @
    recurrenceRulePartRefusesSpec @(Set ByHour) "many" (PropertyTypeParseErrorUnReadableByHour "many")
    recurrenceRulePartRefusesSpec @(Set ByHour) "24" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYHOUR" "24")

  describe "ByDay" $ do
    genValidSpec @ByDay
    recurrenceRuleListPartSpec @ByDay (PropertyTypeParseErrorUnReadableByDay "")
    it "parses a positive ordinal with a sign" $ do
      actual <- shouldConformStrict $ recurrenceRulePartP "+1MO"
      actual `shouldBe` ([ByDaySpecific 1 Monday] :: Set ByDay)
    -- [check:tag PropertyTypeParseErrorUnReadableByDay] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set ByDay) "18446744073709551617MO" (PropertyTypeParseErrorUnReadableByDay "18446744073709551617MO")
    recurrenceRulePartRefusesSpec @(Set ByDay) "+-1MO" (PropertyTypeParseErrorUnReadableByDay "+-1MO")
    recurrenceRulePartRefusesSpec @(Set ByDay) "XX" (PropertyTypeParseErrorUnReadableByDay "XX")
    -- [check:tag PropertyTypeParseErrorUnReadableDayOfWeek] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set ByDay) "1XX" (PropertyTypeParseErrorUnReadableDayOfWeek "XX")
    recurrenceRulePartExampleSpec @(Set ByDay)
      "SU"
      [ByDayEvery Sunday]
    recurrenceRulePartExampleSpec @(Set ByDay)
      "-1MO"
      [ByDaySpecific (-1) Monday]
    recurrenceRulePartExampleSpec @(Set ByDay)
      "2TU"
      [ByDaySpecific 2 Tuesday]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    --     weekdaynum  = [[plus / minus] ordwk] weekday
    --
    -- [...]
    --
    --     ordwk       = 1*2DIGIT       ;1 to 53
    -- @
    --
    -- Two digits, so up to 53.  Within a YEARLY rule the number is an offset
    -- within the year, which is where the larger ones are meant:
    --
    -- [Erratum 3779](https://www.rfc-editor.org/errata/eid3779)
    --
    -- @
    -- The numeric value in a
    -- BYDAY rule part with the FREQ rule part set to YEARLY corresponds
    -- to an offset within the month when the BYMONTH rule part is
    -- present, and corresponds to an offset within the year when the
    -- BYMONTH rule part is not present.
    -- @
    recurrenceRulePartExampleSpec @(Set ByDay)
      "10MO"
      [ByDaySpecific 10 Monday]
    recurrenceRulePartExampleSpec @(Set ByDay)
      "53SU"
      [ByDaySpecific 53 Sunday]
    recurrenceRulePartExampleSpec @(Set ByDay)
      "-53MO"
      [ByDaySpecific (-53) Monday]
    recurrenceRulePartRefusesSpec @(Set ByDay) "54MO" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYDAY" "54MO")
    it "considers the largest ordinal valid" $ do
      shouldBeValid (ByDaySpecific 53 Monday)
      shouldBeValid (ByDaySpecific (-53) Monday)
    it "rejects an ordinal past the number of weeks in a year" $ do
      isValid (ByDaySpecific 54 Monday) `shouldBe` False
      isValid (ByDaySpecific (-54) Monday) `shouldBe` False

  describe "ByMonthDay" $ do
    genValidSpec @ByMonthDay
    recurrenceRuleListPartSpec @ByMonthDay (PropertyTypeParseErrorUnReadableByMonthDay "")
    -- [check:tag PropertyTypeParseErrorUnReadableByMonthDay] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set ByMonthDay) "18446744073709551617" (PropertyTypeParseErrorUnReadableByMonthDay "18446744073709551617")
    recurrenceRulePartExampleSpec @(Set ByMonthDay) "1" [ByMonthDay 1]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Valid values are 1 to 31 or -31 to -1.
    -- @
    recurrenceRulePartRefusesSpec @(Set ByMonthDay) "many" (PropertyTypeParseErrorUnReadableByMonthDay "many")
    recurrenceRulePartRefusesSpec @(Set ByMonthDay) "32" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYMONTHDAY" "32")
    recurrenceRulePartRefusesSpec @(Set ByMonthDay) "0" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYMONTHDAY" "0")

  describe "ByYearDay" $ do
    genValidSpec @ByYearDay
    recurrenceRuleListPartSpec @ByYearDay (PropertyTypeParseErrorUnReadableByYearDay "")
    -- [check:tag PropertyTypeParseErrorUnReadableByYearDay] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set ByYearDay) "18446744073709551617" (PropertyTypeParseErrorUnReadableByYearDay "18446744073709551617")
    recurrenceRulePartExampleSpec @(Set ByYearDay) "1" [ByYearDay 1]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Valid values are 1 to 366 or -366 to -1.
    -- @
    recurrenceRulePartRefusesSpec @(Set ByYearDay) "many" (PropertyTypeParseErrorUnReadableByYearDay "many")
    recurrenceRulePartRefusesSpec @(Set ByYearDay) "367" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYYEARDAY" "367")
    recurrenceRulePartRefusesSpec @(Set ByYearDay) "0" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYYEARDAY" "0")

  describe "ByWeekNo" $ do
    genValidSpec @ByWeekNo
    recurrenceRuleListPartSpec @ByWeekNo (PropertyTypeParseErrorUnReadableByWeekNo "")
    -- [check:tag PropertyTypeParseErrorUnReadableByWeekNo] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set ByWeekNo) "18446744073709551617" (PropertyTypeParseErrorUnReadableByWeekNo "18446744073709551617")
    recurrenceRulePartExampleSpec @(Set ByWeekNo) "1" [ByWeekNo 1]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Valid values are 1 to 53 or -53 to -1.
    -- @
    recurrenceRulePartRefusesSpec @(Set ByWeekNo) "many" (PropertyTypeParseErrorUnReadableByWeekNo "many")
    recurrenceRulePartRefusesSpec @(Set ByWeekNo) "54" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYWEEKNO" "54")
    recurrenceRulePartRefusesSpec @(Set ByWeekNo) "0" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYWEEKNO" "0")

  describe "Month" $
    genValidSpec @Month
  describe "ByMonth" $ do
    genValidSpec @ByMonth
    recurrenceRuleListPartSpec @ByMonth (PropertyTypeParseErrorUnReadableByMonth "")
    -- [check:tag PropertyTypeParseErrorUnReadableByMonth] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set ByMonth) "18446744073709551617" (PropertyTypeParseErrorUnReadableByMonth "18446744073709551617")
    recurrenceRulePartRefusesSpec @(Set ByMonth) "13" (PropertyTypeParseErrorUnReadableByMonth "13")
    recurrenceRulePartExampleSpec @(Set ByMonth) "1" [ByMonth MonthJanuary]

  describe "BySetPos" $ do
    genValidSpec @BySetPos
    it "generates the set positions at the bounds" $
      checkCoverage $
        forAllValid $ \setPos ->
          cover 1 (abs (unBySetPos setPos) == 366) "bound" True
    recurrenceRuleListPartSpec @BySetPos (PropertyTypeParseErrorUnReadableBySetPos "")
    -- [check:tag PropertyTypeParseErrorUnReadableBySetPos] Make sure that this still reaches the error.
    recurrenceRulePartRefusesSpec @(Set BySetPos) "18446744073709551617" (PropertyTypeParseErrorUnReadableBySetPos "18446744073709551617")
    recurrenceRulePartExampleSpec @(Set BySetPos) "1" [BySetPos 1]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Valid values are 1 to 366 or -366 to -1.
    -- @
    recurrenceRulePartRefusesSpec @(Set BySetPos) "many" (PropertyTypeParseErrorUnReadableBySetPos "many")
    recurrenceRulePartRefusesSpec @(Set BySetPos) "367" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYSETPOS" "367")
    recurrenceRulePartRefusesSpec @(Set BySetPos) "0" (PropertyTypeParseErrorRecurrenceRulePartOutOfRange "BYSETPOS" "0")
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYSETPOS rule part specifies a COMMA-separated list of values
    -- that corresponds to the nth occurrence within the set of
    -- recurrence instances specified by the rule.  [...]  Valid values
    -- are 1 to 366 or -366 to -1.
    -- @
    it "considers the largest set position valid" $ do
      shouldBeValid (BySetPos 366)
      shouldBeValid (BySetPos (-366))
    it "rejects a set position past the number of days in a year" $ do
      isValid (BySetPos 367) `shouldBe` False
      isValid (BySetPos (-367)) `shouldBe` False

  describe "WeekStart" $
    genValidSpec @WeekStart
  describe "RecurrenceRule" $ do
    genValidSpec @RecurrenceRule
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Furthermore, the BYDAY rule part
    -- MUST NOT be specified with a numeric value with the FREQ rule part
    -- set to YEARLY when the BYWEEKNO rule part is specified.
    -- @
    it "is not valid with a numeric BYDAY and a BYWEEKNO" $
      shouldBeInvalid
        (makeRecurrenceRule FrequencyYearly)
          { recurrenceRuleByWeekNo = [ByWeekNo 20],
            recurrenceRuleByDay = [ByDaySpecific 1 Monday]
          }
    it "generates rules without BY parts" $
      checkCoverage $
        forAllValid $ \rule ->
          let plainRule =
                (makeRecurrenceRule (recurrenceRuleFrequency rule))
                  { recurrenceRuleInterval = recurrenceRuleInterval rule,
                    recurrenceRuleUntilCount = recurrenceRuleUntilCount rule,
                    recurrenceRuleWeekStart = recurrenceRuleWeekStart rule
                  }
           in cover 5 (rule == plainRule) "no BY parts" True
    propertyTypeSpec @RecurrenceRule
    -- [check:tag PropertyTypeParseErrorRecurrenceRulePartNotFound] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @RecurrenceRule (mkSimpleContentLineValue "COUNT=1") (PropertyTypeParseErrorRecurrenceRulePartNotFound "FREQ")
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "FREQ=YEARLY;INTERVAL=2;BYMINUTE=30;BYHOUR=8,9;BYDAY=SU;BYMONTH=1")
      ( (makeRecurrenceRule FrequencyYearly)
          { recurrenceRuleFrequency = FrequencyYearly,
            recurrenceRuleInterval = Interval {unInterval = 2},
            recurrenceRuleByMinute = [ByMinute {unByMinute = 30}],
            recurrenceRuleByHour = [ByHour {unByHour = 8}, ByHour {unByHour = 9}],
            recurrenceRuleByDay = [ByDayEvery Sunday],
            recurrenceRuleByMonth = [ByMonth {unByMonth = MonthJanuary}]
          }
      )

    describe "UNTIL and COUNT together" $ do
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The UNTIL or COUNT rule parts are OPTIONAL,
      -- ; but they MUST NOT occur in the same 'recur'.
      -- @
      --
      -- The spec forbids both and does not say which one wins, so which one
      -- survives is arbitrary.  It is pinned here so that it is at least
      -- deterministic and written down, the same way the precedence between
      -- colliding time zone observances was settled.
      let both = "FREQ=DAILY;UNTIL=20200201T000000Z;COUNT=3"
      it "does not parse without fixing something" $
        case runConform (parseRecurrenceRule both) of
          Left _ -> pure ()
          Right (rule, _) ->
            expectationFailure $
              unlines ["Should have needed fixing but parsed cleanly into:", ppShow rule]
      it "keeps the count and drops the until when parsed leniently" $ do
        rule <- shouldConformLenient $ parseRecurrenceRule both
        recurrenceRuleUntilCount rule `shouldBe` Just (Right (Count 3))

    -- [RFC 5234 section 2.3](https://datatracker.ietf.org/doc/html/rfc5234#section-2.3)
    --
    -- @
    -- ABNF strings are case insensitive and the character set for these
    -- strings is US-ASCII.
    -- @
    it "reads rule parts in any case" $
      shouldConform (parseRecurrenceRule "freq=weekly;Until=20200101t000000z;byday=mo;WKST=su")
        `shouldReturn` (makeRecurrenceRule FrequencyWeekly)
          { recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 2020 1 1) 0))),
            recurrenceRuleByDay = [ByDayEvery Monday],
            recurrenceRuleWeekStart = WeekStart Sunday
          }

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- / ( "COUNT" "=" 1*DIGIT )
    -- / ( "INTERVAL" "=" 1*DIGIT )
    -- [...]
    -- seconds     = 1*2DIGIT       ;0 to 60
    -- [...]
    -- minutes     = 1*2DIGIT       ;0 to 59
    -- [...]
    -- hour        = 1*2DIGIT       ;0 to 23
    -- [...]
    -- weekdaynum  = [[plus / minus] ordwk] weekday
    -- [...]
    -- ordwk       = 1*2DIGIT       ;1 to 53
    -- [...]
    -- monthdaynum = [plus / minus] ordmoday
    -- [...]
    -- ordmoday    = 1*2DIGIT       ;1 to 31
    -- [...]
    -- yeardaynum  = [plus / minus] ordyrday
    -- [...]
    -- ordyrday    = 1*3DIGIT      ;1 to 366
    -- [...]
    -- weeknum     = [plus / minus] ordwk
    -- [...]
    -- monthnum    = 1*2DIGIT       ;1 to 12
    -- [...]
    -- setposday   = yeardaynum
    -- @
    describe "numbers" $ do
      let yearly = makeRecurrenceRule FrequencyYearly
      let inGrammar :: [(Text, RecurrenceRule)]
          inGrammar =
            [ ("COUNT=007", yearly {recurrenceRuleUntilCount = Just (Right (Count 7))}),
              ("INTERVAL=007", yearly {recurrenceRuleInterval = Interval 7}),
              ("BYSECOND=07", yearly {recurrenceRuleBySecond = [BySecond 7]}),
              ("BYMINUTE=07", yearly {recurrenceRuleByMinute = [ByMinute 7]}),
              ("BYHOUR=07", yearly {recurrenceRuleByHour = [ByHour 7]}),
              ("BYDAY=+07MO", yearly {recurrenceRuleByDay = [ByDaySpecific 7 Monday]}),
              ("BYMONTHDAY=+07", yearly {recurrenceRuleByMonthDay = [ByMonthDay 7]}),
              ("BYYEARDAY=+007", yearly {recurrenceRuleByYearDay = [ByYearDay 7]}),
              ("BYWEEKNO=+07", yearly {recurrenceRuleByWeekNo = [ByWeekNo 7]}),
              ("BYMONTH=07", yearly {recurrenceRuleByMonth = [ByMonth MonthJuly]}),
              ( "BYYEARDAY=1;BYSETPOS=+007",
                yearly
                  { recurrenceRuleByYearDay = [ByYearDay 1],
                    recurrenceRuleBySetPos = [BySetPos 7]
                  }
              )
            ]
      forM_ inGrammar $ \(input, expected) ->
        it (unwords ["parses", T.unpack input, "strictly"]) $
          shouldConform (parseRecurrenceRule (T.concat ["FREQ=YEARLY;", input]))
            `shouldReturn` expected
      let outsideGrammar :: [(Text, Text, RecurrenceRule)]
          outsideGrammar =
            [ ("COUNT=", "0X7", yearly {recurrenceRuleUntilCount = Just (Right (Count 7))}),
              ("COUNT=", "+7", yearly {recurrenceRuleUntilCount = Just (Right (Count 7))}),
              ("INTERVAL=", " 7", yearly {recurrenceRuleInterval = Interval 7}),
              ("INTERVAL=", "+7", yearly {recurrenceRuleInterval = Interval 7}),
              ("BYSECOND=", "007", yearly {recurrenceRuleBySecond = [BySecond 7]}),
              ("BYSECOND=", "+7", yearly {recurrenceRuleBySecond = [BySecond 7]}),
              ("BYMINUTE=", "007", yearly {recurrenceRuleByMinute = [ByMinute 7]}),
              ("BYMINUTE=", "+7", yearly {recurrenceRuleByMinute = [ByMinute 7]}),
              ("BYHOUR=", "007", yearly {recurrenceRuleByHour = [ByHour 7]}),
              ("BYHOUR=", "+7", yearly {recurrenceRuleByHour = [ByHour 7]}),
              ("BYMONTHDAY=", "+007", yearly {recurrenceRuleByMonthDay = [ByMonthDay 7]}),
              ("BYYEARDAY=", "-0007", yearly {recurrenceRuleByYearDay = [ByYearDay (-7)]}),
              ("BYWEEKNO=", "007", yearly {recurrenceRuleByWeekNo = [ByWeekNo 7]}),
              ("BYMONTH=", "007", yearly {recurrenceRuleByMonth = [ByMonth MonthJuly]}),
              ("BYMONTH=", "+7", yearly {recurrenceRuleByMonth = [ByMonth MonthJuly]}),
              ( "BYYEARDAY=1;BYSETPOS=",
                "0007",
                yearly
                  { recurrenceRuleByYearDay = [ByYearDay 1],
                    recurrenceRuleBySetPos = [BySetPos 7]
                  }
              )
            ]
      forM_ outsideGrammar $ \(name, number, expected) ->
        it (unwords ["reads", T.unpack (T.concat [name, number]), "with a fixable error"]) $
          runConformLenient (parseRecurrenceRule (T.concat ["FREQ=YEARLY;", name, number]))
            `shouldBe` Right
              ( expected,
                Notes
                  { notesFixableErrors = [PropertyTypeFixableErrorIntegerNotInGrammar number],
                    notesWarnings = []
                  }
              )
      it "reads a BYDAY with too many digits with a fixable error" $
        runConformLenient (parseRecurrenceRule "FREQ=YEARLY;BYDAY=-007MO")
          `shouldBe` Right
            ( yearly {recurrenceRuleByDay = [ByDaySpecific (-7) Monday]},
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorIntegerNotInGrammar "-007"],
                  notesWarnings = []
                }
            )

    describe "unknown rule parts" $ do
      let daily = makeRecurrenceRule FrequencyDaily
      -- [RFC 7529 section 4](https://datatracker.ietf.org/doc/html/rfc7529#section-4)
      --
      -- @
      -- recur-rule-part =/   ("RSCALE" "=" rscale)
      --                    / ("SKIP" "=" skip)
      -- @
      describe "that change the dates" $ do
        -- [check:tag PropertyTypeParseErrorRecurrenceRulePartUnsupported] Make sure that this still reaches the error.
        propertyTypeRefusesSpec @RecurrenceRule
          (mkSimpleContentLineValue "RSCALE=CHINESE;FREQ=YEARLY")
          (PropertyTypeParseErrorRecurrenceRulePartUnsupported "RSCALE" "CHINESE")
        propertyTypeRefusesSpec @RecurrenceRule
          (mkSimpleContentLineValue "RSCALE=GREGORIAN;FREQ=MONTHLY;SKIP=FORWARD")
          (PropertyTypeParseErrorRecurrenceRulePartUnsupported "SKIP" "FORWARD")
        propertyTypeRefusesSpec @RecurrenceRule
          (mkSimpleContentLineValue "rscale=chinese;FREQ=YEARLY")
          (PropertyTypeParseErrorRecurrenceRulePartUnsupported "rscale" "chinese")
      describe "that do not change the dates" $ do
        let ignored :: [(Text, [(Text, Text)])]
            ignored =
              [ ("FREQ=DAILY;X-A=b", [("X-A", "b")]),
                ("FREQ=DAILY;X-A", [("X-A", "")]),
                ("FREQ=DAILY;", [("", "")]),
                -- [RFC 7529 section 4.1](https://datatracker.ietf.org/doc/html/rfc7529#section-4.1)
                --
                -- @
                --    "SKIP=OMIT": this is the default option and corresponds to the
                --    existing iCalendar behavior of simply ignoring the invalid date.
                -- @
                ("RSCALE=GREGORIAN;FREQ=DAILY;SKIP=OMIT", [("RSCALE", "GREGORIAN"), ("SKIP", "OMIT")]),
                ("rscale=gregorian;FREQ=DAILY;skip=omit", [("rscale", "gregorian"), ("skip", "omit")])
              ]
        forM_ ignored $ \(input, unknowns) ->
          it (unwords ["reports the unknown parts of", show @Text input]) $
            case runConformLenient (parseRecurrenceRule input) of
              Left err -> expectationFailure $ displayException err
              Right (rule, Notes fixes _) -> do
                rule `shouldBe` daily
                fixes `shouldBe` map (uncurry PropertyTypeFixableErrorRecurrenceRulePartUnknown) unknowns

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Individual rule parts MUST
    -- only be specified once.
    -- @
    describe "repeated rule parts" $ do
      let repeated :: [(Text, Text, PropertyTypeFixableError)]
          repeated =
            [ ( "FREQ=DAILY;FREQ=WEEKLY",
                "FREQ=WEEKLY",
                PropertyTypeFixableErrorRecurrenceRulePartRepeated "FREQ" ("DAILY" :| ["WEEKLY"])
              ),
              ( "FREQ=DAILY;UNTIL=20200102;UNTIL=20200101",
                "FREQ=DAILY;UNTIL=20200101",
                PropertyTypeFixableErrorRecurrenceRulePartRepeated "UNTIL" ("20200102" :| ["20200101"])
              ),
              ( "FREQ=DAILY;COUNT=3;COUNT=5",
                "FREQ=DAILY;COUNT=5",
                PropertyTypeFixableErrorRecurrenceRulePartRepeated "COUNT" ("3" :| ["5"])
              ),
              ( "FREQ=DAILY;COUNT=5;COUNT=3",
                "FREQ=DAILY;COUNT=3",
                PropertyTypeFixableErrorRecurrenceRulePartRepeated "COUNT" ("5" :| ["3"])
              ),
              ( "FREQ=DAILY;COUNT=3;COUNT=5;COUNT=4",
                "FREQ=DAILY;COUNT=4",
                PropertyTypeFixableErrorRecurrenceRulePartRepeated "COUNT" ("3" :| ["5", "4"])
              ),
              ( "FREQ=DAILY;COUNT=3;count=5",
                "FREQ=DAILY;COUNT=5",
                PropertyTypeFixableErrorRecurrenceRulePartRepeated "COUNT" ("3" :| ["5"])
              ),
              ( "FREQ=DAILY;INTERVAL=2;INTERVAL=3",
                "FREQ=DAILY;INTERVAL=3",
                PropertyTypeFixableErrorRecurrenceRulePartRepeated "INTERVAL" ("2" :| ["3"])
              ),
              ( "FREQ=WEEKLY;WKST=MO;WKST=SU",
                "FREQ=WEEKLY;WKST=SU",
                PropertyTypeFixableErrorRecurrenceRulePartRepeated "WKST" ("MO" :| ["SU"])
              ),
              ( "FREQ=DAILY;BYSECOND=1;BYSECOND=2",
                "FREQ=DAILY;BYSECOND=1,2",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYSECOND" ("1" :| ["2"])
              ),
              ( "FREQ=DAILY;BYMINUTE=1;BYMINUTE=2",
                "FREQ=DAILY;BYMINUTE=1,2",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYMINUTE" ("1" :| ["2"])
              ),
              ( "FREQ=DAILY;BYHOUR=1;BYHOUR=2",
                "FREQ=DAILY;BYHOUR=1,2",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYHOUR" ("1" :| ["2"])
              ),
              ( "FREQ=WEEKLY;BYDAY=MO;BYDAY=TU",
                "FREQ=WEEKLY;BYDAY=MO,TU",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYDAY" ("MO" :| ["TU"])
              ),
              ( "FREQ=WEEKLY;BYDAY=MO,TU;BYDAY=TU,WE;byday=fr",
                "FREQ=WEEKLY;BYDAY=MO,TU,WE,FR",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYDAY" ("MO,TU" :| ["TU,WE", "fr"])
              ),
              ( "FREQ=WEEKLY;BYDAY=MO;BYDAY=MO",
                "FREQ=WEEKLY;BYDAY=MO",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYDAY" ("MO" :| ["MO"])
              ),
              ( "FREQ=MONTHLY;BYMONTHDAY=1;BYMONTHDAY=2",
                "FREQ=MONTHLY;BYMONTHDAY=1,2",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYMONTHDAY" ("1" :| ["2"])
              ),
              ( "FREQ=YEARLY;BYYEARDAY=1;BYYEARDAY=2",
                "FREQ=YEARLY;BYYEARDAY=1,2",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYYEARDAY" ("1" :| ["2"])
              ),
              ( "FREQ=YEARLY;BYWEEKNO=1;BYWEEKNO=2",
                "FREQ=YEARLY;BYWEEKNO=1,2",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYWEEKNO" ("1" :| ["2"])
              ),
              ( "FREQ=YEARLY;BYMONTH=1;BYMONTH=2",
                "FREQ=YEARLY;BYMONTH=1,2",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYMONTH" ("1" :| ["2"])
              ),
              ( "FREQ=MONTHLY;BYDAY=MO;BYSETPOS=1;BYSETPOS=2",
                "FREQ=MONTHLY;BYDAY=MO;BYSETPOS=1,2",
                PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYSETPOS" ("1" :| ["2"])
              )
            ]
      forM_ repeated $ \(input, fixed, fixableError) -> do
        it (unwords ["refuses", T.unpack input, "strictly"]) $
          case runConformStrict (parseRecurrenceRule input) of
            Left _ -> pure ()
            Right rule -> expectationFailure $ unwords ["Should have failed but parsed:", show @RecurrenceRule rule]
        it (unwords ["reads", T.unpack input, "leniently as", T.unpack fixed]) $ do
          expected <- shouldConformStrict $ parseRecurrenceRule fixed
          runConformLenient (parseRecurrenceRule input)
            `shouldBe` Right
              ( expected,
                Notes
                  { notesFixableErrors = [fixableError],
                    notesWarnings = []
                  }
              )
      it "reads a rule of which every part is repeated as that rule" $
        forAllValid $ \rule -> do
          let rendered = renderRecurrenceRule rule
          case runConformLenient (parseRecurrenceRule (T.intercalate ";" [rendered, rendered])) of
            Left err -> expectationFailure $ displayException err
            Right (actual, _) -> actual `shouldBe` rule

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- byhrlist    = ( hour *("," hour) )
    -- @
    describe "rule parts without values" $ do
      let withoutValues = PropertyTypeFixableErrorRecurrenceRulePartWithoutValues
      let leftOut :: [(Text, Text, [PropertyTypeFixableError])]
          leftOut =
            [ ("FREQ=YEARLY;BYSECOND=", "FREQ=YEARLY", [withoutValues "BYSECOND"]),
              ("FREQ=YEARLY;BYMINUTE=", "FREQ=YEARLY", [withoutValues "BYMINUTE"]),
              ("FREQ=YEARLY;BYHOUR=", "FREQ=YEARLY", [withoutValues "BYHOUR"]),
              ("FREQ=YEARLY;BYDAY=", "FREQ=YEARLY", [withoutValues "BYDAY"]),
              ("FREQ=YEARLY;BYMONTHDAY=", "FREQ=YEARLY", [withoutValues "BYMONTHDAY"]),
              ("FREQ=YEARLY;BYYEARDAY=", "FREQ=YEARLY", [withoutValues "BYYEARDAY"]),
              ("FREQ=YEARLY;BYWEEKNO=", "FREQ=YEARLY", [withoutValues "BYWEEKNO"]),
              ("FREQ=YEARLY;BYMONTH=", "FREQ=YEARLY", [withoutValues "BYMONTH"]),
              ("FREQ=YEARLY;BYSETPOS=", "FREQ=YEARLY", [withoutValues "BYSETPOS"]),
              ("FREQ=DAILY;BYHOUR", "FREQ=DAILY", [withoutValues "BYHOUR"]),
              ("FREQ=DAILY;byhour=", "FREQ=DAILY", [withoutValues "BYHOUR"]),
              ("FREQ=WEEKLY;BYMONTHDAY=", "FREQ=WEEKLY", [withoutValues "BYMONTHDAY"]),
              ("FREQ=YEARLY;BYWEEKNO=;BYDAY=1MO", "FREQ=YEARLY;BYDAY=1MO", [withoutValues "BYWEEKNO"]),
              ("FREQ=WEEKLY;BYDAY=;BYDAY=MO", "FREQ=WEEKLY;BYDAY=MO", [withoutValues "BYDAY"]),
              ("FREQ=WEEKLY;BYDAY=;BYDAY=", "FREQ=WEEKLY", [withoutValues "BYDAY", withoutValues "BYDAY"]),
              ( "FREQ=WEEKLY;BYDAY=;BYSETPOS=1",
                "FREQ=WEEKLY",
                [withoutValues "BYDAY", PropertyTypeFixableErrorRecurrenceRuleLoneBySetPosIgnored "1"]
              )
            ]
      forM_ leftOut $ \(input, fixed, fixableErrors) -> do
        it (unwords ["refuses", T.unpack input, "strictly"]) $
          case runConformStrict (parseRecurrenceRule input) of
            Left _ -> pure ()
            Right rule -> expectationFailure $ unwords ["Should have failed but parsed:", show @RecurrenceRule rule]
        it (unwords ["reads", T.unpack input, "leniently as", T.unpack fixed]) $ do
          expected <- shouldConformStrict $ parseRecurrenceRule fixed
          runConformLenient (parseRecurrenceRule input)
            `shouldBe` Right
              ( expected,
                Notes
                  { notesFixableErrors = fixableErrors,
                    notesWarnings = []
                  }
              )
      propertyTypeRefusesSpec @RecurrenceRule
        (mkSimpleContentLineValue "FREQ=WEEKLY;BYDAY=;BYSETPOS=2")
        (PropertyTypeParseErrorRecurrenceRuleLoneBySetPos "2")
      propertyTypeRefusesSpec @RecurrenceRule
        (mkSimpleContentLineValue "FREQ=DAILY;BYHOUR=,")
        (PropertyTypeParseErrorUnReadableByHour "")
      propertyTypeRefusesSpec @RecurrenceRule
        (mkSimpleContentLineValue "FREQ=WEEKLY;BYDAY=MO,")
        (PropertyTypeParseErrorUnReadableByDay "")
      propertyTypeRefusesSpec @RecurrenceRule
        (mkSimpleContentLineValue "FREQ=DAILY;INTERVAL=")
        (PropertyTypeParseErrorUnReadableInterval "")

    describe "forbidden combinations of rule parts" $ do
      let refused :: [(Text, PropertyTypeParseError)]
          refused =
            [ ( "FREQ=WEEKLY;BYMONTHDAY=3",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "WEEKLY" "BYMONTHDAY" "3"
              ),
              ( "FREQ=DAILY;BYYEARDAY=3",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "DAILY" "BYYEARDAY" "3"
              ),
              ( "FREQ=WEEKLY;BYYEARDAY=3",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "WEEKLY" "BYYEARDAY" "3"
              ),
              ( "FREQ=MONTHLY;BYYEARDAY=3",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "MONTHLY" "BYYEARDAY" "3"
              ),
              ( "FREQ=SECONDLY;BYWEEKNO=1",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "SECONDLY" "BYWEEKNO" "1"
              ),
              ( "FREQ=MINUTELY;BYWEEKNO=1",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "MINUTELY" "BYWEEKNO" "1"
              ),
              ( "FREQ=HOURLY;BYWEEKNO=1",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "HOURLY" "BYWEEKNO" "1"
              ),
              ( "FREQ=DAILY;BYWEEKNO=1",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "DAILY" "BYWEEKNO" "1"
              ),
              ( "FREQ=WEEKLY;BYWEEKNO=1",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "WEEKLY" "BYWEEKNO" "1"
              ),
              ( "FREQ=MONTHLY;BYWEEKNO=1",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "MONTHLY" "BYWEEKNO" "1"
              ),
              ( "FREQ=MONTHLY;FREQ=WEEKLY;BYMONTHDAY=1",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "WEEKLY" "BYMONTHDAY" "1"
              ),
              ( "FREQ=WEEKLY;BYMONTHDAY=3;BYYEARDAY=4",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "WEEKLY" "BYMONTHDAY" "3"
              ),
              ( "FREQ=DAILY;BYDAY=1MO;BYWEEKNO=1",
                PropertyTypeParseErrorRecurrenceRulePartForbidden "DAILY" "BYWEEKNO" "1"
              ),
              ( "FREQ=WEEKLY;BYSETPOS=2",
                PropertyTypeParseErrorRecurrenceRuleLoneBySetPos "2"
              ),
              ( "FREQ=MONTHLY;BYSETPOS=-2,3",
                PropertyTypeParseErrorRecurrenceRuleLoneBySetPos "-2,3"
              )
            ]
      -- [check:tag PropertyTypeParseErrorRecurrenceRulePartForbidden] Make sure that this still reaches the error.
      -- [check:tag PropertyTypeParseErrorRecurrenceRuleLoneBySetPos] Make sure that this still reaches the error.
      forM_ refused $ \(input, parseError) ->
        propertyTypeRefusesSpec @RecurrenceRule (mkSimpleContentLineValue input) parseError
      let repaired :: [(Text, Text, [PropertyTypeFixableError])]
          repaired =
            [ ( "FREQ=SECONDLY;BYDAY=1MO",
                "FREQ=SECONDLY;BYDAY=MO",
                [ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "1MO"
                ]
              ),
              ( "FREQ=MINUTELY;BYDAY=1MO",
                "FREQ=MINUTELY;BYDAY=MO",
                [ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "1MO"
                ]
              ),
              ( "FREQ=HOURLY;BYDAY=1MO",
                "FREQ=HOURLY;BYDAY=MO",
                [ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "1MO"
                ]
              ),
              ( "FREQ=DAILY;BYDAY=1MO",
                "FREQ=DAILY;BYDAY=MO",
                [ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "1MO"
                ]
              ),
              ( "FREQ=WEEKLY;BYDAY=1MO",
                "FREQ=WEEKLY;BYDAY=MO",
                [ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "1MO"
                ]
              ),
              ( "FREQ=WEEKLY;BYDAY=2TU",
                "FREQ=WEEKLY;BYDAY=TU",
                [ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "2TU"
                ]
              ),
              ( "FREQ=WEEKLY;BYDAY=TU,1MO,-1MO",
                "FREQ=WEEKLY;BYDAY=MO,TU",
                [ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "TU,-1MO,1MO"
                ]
              ),
              ( "FREQ=YEARLY;BYWEEKNO=1;BYDAY=1MO",
                "FREQ=YEARLY;BYWEEKNO=1;BYDAY=MO",
                [ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "1MO"
                ]
              ),
              ( "FREQ=YEARLY;BYWEEKNO=1;BYDAY=MO;BYDAY=1MO",
                "FREQ=YEARLY;BYWEEKNO=1;BYDAY=MO",
                [ PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYDAY" ("MO" :| ["1MO"]),
                  PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored "MO,1MO"
                ]
              ),
              ( "FREQ=WEEKLY;BYSETPOS=1",
                "FREQ=WEEKLY",
                [ PropertyTypeFixableErrorRecurrenceRuleLoneBySetPosIgnored "1"
                ]
              ),
              ( "FREQ=WEEKLY;BYSETPOS=-1",
                "FREQ=WEEKLY",
                [ PropertyTypeFixableErrorRecurrenceRuleLoneBySetPosIgnored "-1"
                ]
              ),
              ( "FREQ=WEEKLY;BYSETPOS=1,-1",
                "FREQ=WEEKLY",
                [ PropertyTypeFixableErrorRecurrenceRuleLoneBySetPosIgnored "-1,1"
                ]
              ),
              ( "FREQ=MONTHLY;BYSETPOS=1,2",
                "FREQ=MONTHLY",
                [ PropertyTypeFixableErrorRecurrenceRuleLoneBySetPosIgnored "1,2"
                ]
              )
            ]
      forM_ repaired $ \(input, fixed, fixableErrors) -> do
        it (unwords ["refuses", T.unpack input, "strictly"]) $
          case runConformStrict (parseRecurrenceRule input) of
            Left _ -> pure ()
            Right rule -> expectationFailure $ unwords ["Should have failed but parsed:", show @RecurrenceRule rule]
        it (unwords ["reads", T.unpack input, "leniently as", T.unpack fixed]) $ do
          expected <- shouldConformStrict $ parseRecurrenceRule fixed
          runConformLenient (parseRecurrenceRule input)
            `shouldBe` Right
              ( expected,
                Notes
                  { notesFixableErrors = fixableErrors,
                    notesWarnings = []
                  }
              )
      describe "in any rule with another frequency and other days" $ do
        it "parses strictly exactly when the rule is valid" $
          forAllValid $ \rule ->
            forAllValid $ \frequency ->
              forAllValid $ \byDay -> do
                let combined =
                      rule
                        { recurrenceRuleFrequency = frequency,
                          recurrenceRuleByDay = byDay
                        }
                case runConformStrict (parseRecurrenceRule (renderRecurrenceRule combined)) of
                  Left _ -> isValid combined `shouldBe` False
                  Right actual -> do
                    shouldBeValid combined
                    actual `shouldBe` combined
        it "parses leniently only into valid rules" $
          forAllValid $ \rule ->
            forAllValid $ \frequency ->
              forAllValid $ \byDay -> do
                let combined =
                      rule
                        { recurrenceRuleFrequency = frequency,
                          recurrenceRuleByDay = byDay
                        }
                case runConformLenient (parseRecurrenceRule (renderRecurrenceRule combined)) of
                  Left _ -> pure ()
                  Right (actual, _) -> shouldBeValid actual

  describe "makeRecurrenceRule" $
    it "leaves out every optional rule part" $
      forAllValid $ \frequency ->
        makeRecurrenceRule frequency
          `shouldBe` RecurrenceRule
            { recurrenceRuleFrequency = frequency,
              recurrenceRuleInterval = Interval 1,
              recurrenceRuleUntilCount = Nothing,
              recurrenceRuleBySecond = [],
              recurrenceRuleByMinute = [],
              recurrenceRuleByHour = [],
              recurrenceRuleByDay = [],
              recurrenceRuleByMonthDay = [],
              recurrenceRuleByYearDay = [],
              recurrenceRuleByWeekNo = [],
              recurrenceRuleByMonth = [],
              recurrenceRuleWeekStart = WeekStart Monday,
              recurrenceRuleBySetPos = []
            }
