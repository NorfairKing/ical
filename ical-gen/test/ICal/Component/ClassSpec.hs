{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.ClassSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad (forM_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import Data.Time (fromGregorian, utc)
import Data.Void (absurd)
import ICal.Component (Event (..), makeEvent)
import ICal.Component.Class
import ICal.ContentLine
import ICal.Parameter
import ICal.Property
import ICal.PropertyType
import ICal.PropertyType.Gen ()
import ICal.PropertyType.RecurrenceRule.Gen ()
import ICal.WholeTime
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "knownPropertyNames" $
    it "has the same names as before" $
      pureGoldenStringFile "test_resources/known-property-names.txt" $
        unlines $
          map (show @ContentLineName) $
            S.toList knownPropertyNames

  -- The .txt file is what to compare with the grammars in the RFCs.
  describe "parametersAtMostOnce" $
    it "limits the same parameters of each property as before" $
      pureGoldenStringFile "test_resources/parameters-at-most-once.txt" $
        unlines $
          concat
            [ map
                (\name -> unwords (show (unContentLineName name) : map (show . unParamName) (S.toList (parametersAtMostOnce name))))
                (S.toList knownPropertyNames),
              [ unwords (show (unContentLineName name) : "with a BINARY value:" : map (show . unParamName) (S.toList binaryLimits))
              | name <- S.toList knownPropertyNames,
                let binaryLimits = parametersAtMostOnceWithBinary name,
                not (S.null binaryLimits)
              ]
            ]

  describe "parseGeneralComponent" $
    -- [check:tag CalendarParseErrorGeneralComponent] Make sure that this still reaches the error.
    -- [check:tag ComponentParseErrorMissingBegin] Make sure that this still reaches the error.
    it "refuses no content lines" $
      runConformLenient (parseGeneralComponent [])
        `shouldBe` Left (CalendarParseErrorGeneralComponent ComponentParseErrorMissingBegin)

  describe "optionalPropertyP" $
    -- [check:tag CalendarParseFixableErrorUnparsablePropertyOmitted] Make sure that this still reaches the error.
    it "says why it omits a property that does not parse" $ do
      let value = mkSimpleContentLineValue "a"
      runConformLenient (optionalPropertyP @GeographicPosition (M.singleton "GEO" (value :| [])))
        `shouldBe` Right
          ( Nothing,
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorUnparsablePropertyOmitted (ContentLine "GEO" value) (Left (PropertyParseErrorUnReadableGeographicPosition "a"))],
                notesWarnings = []
              }
          )
  describe "listOfPropertiesP" $
    it "says why it omits a property that does not parse" $ do
      let value = mkSimpleContentLineValue "x.0;Success"
      runConformLenient (listOfPropertiesP @RequestStatus (M.singleton "REQUEST-STATUS" (value :| [])))
        `shouldBe` Right
          ( [],
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorUnparsablePropertyOmitted (ContentLine "REQUEST-STATUS" value) (Left (PropertyParseErrorUnReadableStatusCode "x.0;Success"))],
                notesWarnings = []
              }
          )
  describe "otherPropertiesP" $ do
    -- [check:tag PropertyTypeParseErrorTimeStr] Make sure that this still reaches the error.
    it "says why it omits a property whose value does not fit its value type" $ do
      let value =
            ContentLineValue
              { contentLineValueParams = M.singleton "VALUE" ((ParamValueUnquoted "DATE" :| []) :| []),
                contentLineValueRaw = "a"
              }
      runConformLenient (otherPropertiesP S.empty (M.singleton "X-A" (value :| [])))
        `shouldBe` Right
          ( M.empty,
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorUnparsablePropertyOmitted (ContentLine "X-A" value) (Left (PropertyParseErrorPropertyType (PropertyTypeParseErrorTimeStr "%0Y%m%d" "a")))],
                notesWarnings = []
              }
          )
    it "omits a property whose value parses but is not valid" $ do
      let value = mkSimpleContentLineValue "a\DELb"
      runConformLenient (otherPropertiesP S.empty (M.singleton "X-A" (value :| [])))
        `shouldBe` Right
          ( M.empty,
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorInvalidPropertyOmitted (ContentLine "X-A" value)],
                notesWarnings = []
              }
          )
  describe "recurrenceRulesBesideStartP" $ do
    let start = DateTimeStartDateTime (DateTimeZoned "A" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00)))
    let ruleUntil until_ = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
    let parseWith offsets lt =
          runConformLenient $
            recurrenceRulesBesideStartP
              (CalendarTimeZones [(TimeZoneIdentifier "A", offsets)])
              (Just start)
              [ruleUntil (UntilDateTimeFloating lt)]
    it "reads an UNTIL without a time zone as a time in UTC when the time zone has no offsets" $
      forAllValid $ \lt -> do
        let newUntil = UntilDateTimeUTC (wholeLocalTimeToUTC utc lt)
        parseWith [] lt
          `shouldBe` Right
            ( S.singleton (ruleUntil newUntil),
              Notes
                { notesFixableErrors = [CalendarParseFixableErrorUntilTypeGuess start (UntilDateTimeFloating lt) newUntil],
                  notesWarnings = []
                }
            )
    it "gives a valid time that is no earlier than with any other offset" $
      forAllValid $ \offsets ->
        forAllValid $ \lt -> do
          let candidates = filter isValid $ map (\offset -> utcOffsetLocalTimeToUTC offset lt) offsets
          case parseWith offsets lt of
            Right (rules, Notes [CalendarParseFixableErrorUntilInTimeZoneGuess _ offset _ newUntil] []) -> do
              newUntil `shouldBe` UntilDateTimeUTC (maximum candidates)
              newUntil `shouldBe` UntilDateTimeUTC (utcOffsetLocalTimeToUTC offset lt)
              rules `shouldBe` S.singleton (ruleUntil newUntil)
            _ -> candidates `shouldBe` []
    it "leaves out an offset that gives a year that four digits cannot write" $ do
      let lt = WholeLocalTime (fromGregorian 9999 12 31) (WholeTimeOfDay 19 30 00)
      let newUntil = UntilDateTimeUTC (WholeUTCTime (fromGregorian 9999 12 31) 84600)
      parseWith [UTCOffset (-18000), UTCOffset (-14400)] lt
        `shouldBe` Right
          ( S.singleton (ruleUntil newUntil),
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorUntilInTimeZoneGuess start (UTCOffset (-14400)) (UntilDateTimeFloating lt) newUntil],
                notesWarnings = []
              }
          )
    describe "beside a date" $ do
      let date = Date (fromGregorian 2020 01 01)
      let besideDate rule =
            runConformLenient $
              recurrenceRulesBesideStartP (CalendarTimeZones []) (Just (DateTimeStartDate date)) [rule]
      let ignored = CalendarParseFixableErrorRecurrenceRuleTimePartsIgnored date
      let lonePositionIgnored =
            CalendarParseFixableErrorProperty
              . PropertyFixableErrorPropertyType
              . PropertyTypeFixableErrorRecurrenceRuleLoneBySetPosIgnored
      let examples :: [(Text, [Text], RecurrenceRule -> [CalendarParseFixableError])]
          examples =
            [ ("FREQ=DAILY;BYDAY=MO;BYSETPOS=2", ["FREQ=DAILY;BYDAY=MO;BYSETPOS=2"], const []),
              ("FREQ=DAILY;BYSECOND=1", ["FREQ=DAILY"], \rule -> [ignored rule]),
              ("FREQ=DAILY;BYMINUTE=1", ["FREQ=DAILY"], \rule -> [ignored rule]),
              ("FREQ=DAILY;BYHOUR=1", ["FREQ=DAILY"], \rule -> [ignored rule]),
              ("FREQ=DAILY;BYHOUR=1;BYDAY=MO;BYSETPOS=2", ["FREQ=DAILY;BYDAY=MO;BYSETPOS=2"], \rule -> [ignored rule]),
              ("FREQ=DAILY;BYHOUR=1,2;BYSETPOS=1,2", ["FREQ=DAILY"], \rule -> [ignored rule, lonePositionIgnored "1,2"]),
              ("FREQ=DAILY;BYHOUR=1,2;BYSETPOS=-1", ["FREQ=DAILY"], \rule -> [ignored rule, lonePositionIgnored "-1"]),
              ( "FREQ=DAILY;BYHOUR=1,2;BYSETPOS=2",
                [],
                \rule ->
                  [ ignored rule,
                    CalendarParseFixableErrorRecurrenceRuleWithLoneBySetPosOmitted
                      (makeRecurrenceRule FrequencyDaily) {recurrenceRuleBySetPos = S.singleton (BySetPos 2)}
                  ]
              )
            ]
      forM_ examples $ \(input, outputs, fixableErrors) ->
        it (unwords ["turns", show @Text input, "into", show @[Text] outputs]) $ do
          rule <- shouldConformStrict $ parseRecurrenceRule input
          rules <- shouldConformStrict $ mapM parseRecurrenceRule outputs
          besideDate rule
            `shouldBe` Right
              ( S.fromList rules,
                Notes
                  { notesFixableErrors = fixableErrors rule,
                    notesWarnings = []
                  }
              )
      it "makes any rule valid beside the date" $ do
        let event = makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
        forAllValid $ \rule ->
          case besideDate rule of
            Left err -> absurd err
            Right (rules, _) ->
              shouldBeValid
                event
                  { eventDateTimeStart = Just (DateTimeStartDate date),
                    eventRecurrenceRules = rules
                  }
    it "keeps the parts for times beside a date-time" $
      forAllValid $ \bySecond ->
        forAllValid $ \byMinute ->
          forAllValid $ \byHour -> do
            let rule =
                  (makeRecurrenceRule FrequencyDaily)
                    { recurrenceRuleBySecond = bySecond,
                      recurrenceRuleByMinute = byMinute,
                      recurrenceRuleByHour = byHour
                    }
            runConformLenient (recurrenceRulesBesideStartP (CalendarTimeZones []) (Just start) [rule])
              `shouldBe` Right
                ( S.singleton rule,
                  Notes
                    { notesFixableErrors = [],
                      notesWarnings = []
                    }
                )
  describe "endIsLaterThanStart" $ do
    let day = fromGregorian 2020 01 02
    let earlier = WholeLocalTime day (WholeTimeOfDay 10 00 00)
    let later = WholeLocalTime day (WholeTimeOfDay 11 00 00)
    let inUTC = WholeUTCTime day
    let compareTo start = map (endIsLaterThanStart start)
    it "compares dates" $
      compareTo
        (DateTimeStartDate (Date day))
        [Left (Date (fromGregorian 2020 01 01)), Left (Date day), Left (Date (fromGregorian 2020 01 03))]
        `shouldBe` [False, False, True]
    it "compares floating date-times" $
      compareTo
        (DateTimeStartDateTime (DateTimeFloating later))
        [Right (DateTimeFloating earlier), Right (DateTimeFloating later)]
        `shouldBe` [False, False]
    it "compares UTC date-times" $
      compareTo
        (DateTimeStartDateTime (DateTimeUTC (inUTC 2)))
        [Right (DateTimeUTC (inUTC 1)), Right (DateTimeUTC (inUTC 2)), Right (DateTimeUTC (inUTC 3))]
        `shouldBe` [False, False, True]
    it "compares date-times in the same time zone" $
      compareTo
        (DateTimeStartDateTime (DateTimeZoned "One" earlier))
        [Right (DateTimeZoned "One" earlier), Right (DateTimeZoned "One" later)]
        `shouldBe` [False, True]
    it "compares date-times in the same time zone whatever the case or the quotes of the TZID" $
      compareTo
        (DateTimeStartDateTime (DateTimeZoned (TimeZoneIdentifierParam (ParamValueUnquoted "One")) later))
        [ Right (DateTimeZoned (TimeZoneIdentifierParam (ParamValueUnquoted "ONE")) earlier),
          Right (DateTimeZoned (TimeZoneIdentifierParam (ParamValueQuoted "One")) earlier),
          Right (DateTimeZoned (TimeZoneIdentifierParam (ParamValueQuoted "ONE")) earlier)
        ]
        `shouldBe` [False, False, False]
    it "does not compare date-times in two time zones that only quotes tell apart" $
      compareTo
        (DateTimeStartDateTime (DateTimeZoned (TimeZoneIdentifierParam (ParamValueQuoted "One")) later))
        [ Right (DateTimeZoned (TimeZoneIdentifierParam (ParamValueQuoted "One")) earlier),
          Right (DateTimeZoned (TimeZoneIdentifierParam (ParamValueQuoted "ONE")) earlier)
        ]
        `shouldBe` [False, True]
    it "accepts date-times that take a time zone to compare" $ do
      compareTo
        (DateTimeStartDateTime (DateTimeZoned "One" later))
        [Right (DateTimeZoned "Two" earlier), Right (DateTimeFloating earlier), Right (DateTimeUTC (inUTC 0))]
        `shouldBe` [True, True, True]
      endIsLaterThanStart (DateTimeStartDateTime (DateTimeFloating later)) (Right (DateTimeUTC (inUTC 0)))
        `shouldBe` True
      endIsLaterThanStart (DateTimeStartDateTime (DateTimeUTC (inUTC 86399))) (Right (DateTimeFloating earlier))
        `shouldBe` True
    it "leaves an end of another value type to the check of value types" $ do
      endIsLaterThanStart (DateTimeStartDate (Date day)) (Right (DateTimeUTC (WholeUTCTime (fromGregorian 2019 01 01) 0)))
        `shouldBe` True
      endIsLaterThanStart (DateTimeStartDateTime (DateTimeFloating later)) (Left (Date (fromGregorian 2019 01 01)))
        `shouldBe` True
  describe "endIsLaterThanStartInCalendar" $ do
    let day = fromGregorian 2020 01 02
    let earlier = WholeLocalTime day (WholeTimeOfDay 10 00 00)
    let later = WholeLocalTime day (WholeTimeOfDay 11 00 00)
    let compareTo start = map (endIsLaterThanStartInCalendar (CalendarTimeZones [(TimeZoneIdentifier "Known", [])]) start)
    it "compares the local times when neither has a time zone in the calendar" $ do
      compareTo
        (DateTimeStartDateTime (DateTimeZoned "One" earlier))
        [Right (DateTimeZoned "Two" earlier), Right (DateTimeZoned "Two" later), Right (DateTimeFloating earlier), Right (DateTimeFloating later)]
        `shouldBe` [False, True, False, True]
      compareTo
        (DateTimeStartDateTime (DateTimeFloating earlier))
        [Right (DateTimeZoned "Two" earlier), Right (DateTimeZoned "Two" later), Right (DateTimeFloating earlier), Right (DateTimeFloating later)]
        `shouldBe` [False, True, False, True]
    it "compares what can be compared otherwise" $ do
      compareTo
        (DateTimeStartDateTime (DateTimeZoned "Known" earlier))
        [Right (DateTimeZoned "Known" earlier), Right (DateTimeZoned "Known" later), Right (DateTimeZoned "Two" earlier)]
        `shouldBe` [False, True, True]
      compareTo
        (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime day 2)))
        [Right (DateTimeUTC (WholeUTCTime day 2)), Right (DateTimeUTC (WholeUTCTime day 3))]
        `shouldBe` [False, True]
      compareTo
        (DateTimeStartDate (Date day))
        [Left (Date day), Left (Date (fromGregorian 2020 01 03))]
        `shouldBe` [False, True]
    it "leaves an end of another value type to the check of value types" $
      compareTo
        (DateTimeStartDateTime (DateTimeFloating later))
        [Left (Date (fromGregorian 2019 01 01))]
        `shouldBe` [True]
  describe "dateTimeEndBesideStartP" $
    it "cannot give a date to an end during the last day that four digits can write" $ do
      let start = DateTimeStartDate (Date (fromGregorian 9999 12 30))
      let end = DateTimeFloating (WholeLocalTime (fromGregorian 9999 12 31) (WholeTimeOfDay 12 0 0))
      runConformLenient (dateTimeEndBesideStartP (CalendarTimeZones []) (Just start) (DateTimeEndDateTime end))
        `shouldBe` Left (CalendarParseErrorEndValueTypeUnfixable "DTEND" start (Right end))
