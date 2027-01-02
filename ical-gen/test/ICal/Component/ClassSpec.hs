{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.ClassSpec (spec) where

import Conformance
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Time (addDays, fromGregorian, utc)
import ICal.Component.Alarm
import ICal.Component.Class
import ICal.Component.Event
import ICal.Component.Gen ()
import ICal.Component.TimeZone
import ICal.Component.Todo
import ICal.ContentLine
import ICal.ContentLine.Gen ()
import ICal.Parameter
import ICal.Property
import ICal.Property.Gen ()
import ICal.PropertyType
import ICal.PropertyType.Gen ()
import ICal.WholeTime
import System.Mem (getAllocationCounter)
import Test.QuickCheck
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

  describe "parseGeneralComponent" $ do
    -- [check:tag CalendarParseErrorGeneralComponent] Make sure that this still reaches the error.
    -- [check:tag ComponentParseErrorMissingBegin] Make sure that this still reaches the error.
    it "refuses no content lines" $
      runConformLenient (parseGeneralComponent [])
        `shouldBe` Left (CalendarParseErrorGeneralComponent ComponentParseErrorMissingBegin)

    it "keeps the order of the values of a property" $
      forAllValid $ \values -> do
        let contentLines =
              concat
                [ [ContentLine "BEGIN" (mkSimpleContentLineValue "X-A")],
                  map (ContentLine "X-B") (NE.toList values),
                  [ContentLine "END" (mkSimpleContentLineValue "X-A")]
                ]
        runConformStrict (parseGeneralComponent contentLines)
          `shouldBe` Right
            ( ComponentName "X-A",
              Component
                { componentProperties = M.singleton "X-B" values,
                  componentSubcomponents = M.empty
                }
            )

    it "keeps the order of the components with the same name" $
      forAllValid $ \values -> do
        let contentLines =
              concat
                [ [ContentLine "BEGIN" (mkSimpleContentLineValue "X-A")],
                  concat
                    [ [ ContentLine "BEGIN" (mkSimpleContentLineValue "X-B"),
                        ContentLine "X-C" value,
                        ContentLine "END" (mkSimpleContentLineValue "X-B")
                      ]
                    | value <- NE.toList values
                    ],
                  [ContentLine "END" (mkSimpleContentLineValue "X-A")]
                ]
        let subComponent value =
              Component
                { componentProperties = M.singleton "X-C" (value :| []),
                  componentSubcomponents = M.empty
                }
        runConformStrict (parseGeneralComponent contentLines)
          `shouldBe` Right
            ( ComponentName "X-A",
              Component
                { componentProperties = M.empty,
                  componentSubcomponents = M.singleton (ComponentName "X-B") (NE.map subComponent values)
                }
            )

    it "keeps the order of the values of a property with another property in between" $
      forAllValid $ \value1 ->
        forAllValid $ \value2 ->
          forAllValid $ \value3 ->
            runConformStrict
              ( parseGeneralComponent
                  [ ContentLine "BEGIN" (mkSimpleContentLineValue "X-A"),
                    ContentLine "X-B" value1,
                    ContentLine "X-C" value2,
                    ContentLine "X-B" value3,
                    ContentLine "END" (mkSimpleContentLineValue "X-A")
                  ]
              )
              `shouldBe` Right
                ( ComponentName "X-A",
                  Component
                    { componentProperties = M.fromList [("X-B", value1 :| [value3]), ("X-C", value2 :| [])],
                      componentSubcomponents = M.empty
                    }
                )

    it "keeps the order of the values of a property in a nested component" $
      forAllValid $ \values -> do
        let contentLines =
              concat
                [ [ ContentLine "BEGIN" (mkSimpleContentLineValue "X-A"),
                    ContentLine "BEGIN" (mkSimpleContentLineValue "X-B")
                  ],
                  map (ContentLine "X-C") (NE.toList values),
                  [ ContentLine "END" (mkSimpleContentLineValue "X-B"),
                    ContentLine "END" (mkSimpleContentLineValue "X-A")
                  ]
                ]
        let nested =
              Component
                { componentProperties = M.singleton "X-C" values,
                  componentSubcomponents = M.empty
                }
        runConformStrict (parseGeneralComponent contentLines)
          `shouldBe` Right
            ( ComponentName "X-A",
              Component
                { componentProperties = M.empty,
                  componentSubcomponents = M.singleton (ComponentName "X-B") (nested :| [])
                }
            )

  describe "listOfPropertiesB" $
    it "keeps the order of the properties" $
      forAllValid $ \comments ->
        listOfPropertiesB (NE.toList comments)
          `shouldBe` M.singleton "COMMENT" (NE.map (propertyB @Comment) comments)

  describe "subComponentsB" $
    it "keeps the order of the components" $
      forAllValid $ \stamp ->
        forAllValid $ \uids -> do
          let events = NE.map (`makeEvent` stamp) uids
          subComponentsB (NE.toList events)
            `shouldBe` M.singleton (ComponentName "VEVENT") (NE.map componentB events)

  -- Appending each value to the ones before it takes quadratic time.
  -- Allocation shows that without depending on how busy the machine is.
  describe "repeated properties and components" $ do
    let start = DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0)
    let uid = UID "a"
    let value = mkSimpleContentLineValue "a"
    let alarmsOf n = replicate n (makeAudioAlarm (TriggerDateTime (WholeUTCTime (fromGregorian 2020 01 01) 0)))
    let observanceOn day = makeObservance (WholeLocalTime day (WholeTimeOfDay 0 0 0)) (TimeZoneOffsetFrom (UTCOffset 0)) (TimeZoneOffsetTo (UTCOffset 3600))
    let observancesOf n = S.fromList [TimeZoneObservanceStandard (Standard (observanceOn (addDays (toInteger i) (fromGregorian 2020 01 01)))) | i <- [1 .. n]]
    -- Counting evaluates the lists and not what is in them, which would hide how
    -- much work the lists are.
    let countValues component = sum (M.map length (componentProperties component)) + sum (M.map length (componentSubcomponents component))
    let parseLines contentLines =
          either (const 0) (countValues . snd) $
            runConformStrict $
              parseGeneralComponent $
                concat [[ContentLine "BEGIN" value], contentLines, [ContentLine "END" value]]
    let allocatedBy :: (Int -> Int) -> Int -> IO Int64
        allocatedBy work size = do
          -- This counter counts down.
          counterAtStart <- getAllocationCounter
          _ <- evaluate (work size)
          counterAtEnd <- getAllocationCounter
          pure (counterAtStart - counterAtEnd)
    forM_
      [ ("parsing properties", \n -> parseLines (replicate n (ContentLine "X-A" value))),
        ("parsing components", \n -> parseLines (concat (replicate n [ContentLine "BEGIN" value, ContentLine "END" value]))),
        ("rendering properties", \n -> sum (M.map length (listOfPropertiesB (replicate n (Comment "a" Nothing Nothing))))),
        ("rendering the alarms of an event", \n -> countValues (componentB ((makeEvent uid start) {eventAlarms = alarmsOf n}))),
        ("rendering the alarms of a to-do", \n -> countValues (componentB ((makeTodo uid start) {todoAlarms = alarmsOf n}))),
        ("rendering the observances of a time zone", countValues . componentB . makeTimeZone (TimeZoneIdentifier "A") . observancesOf)
      ]
      $ \(name, work) ->
        modifyMaxSuccess (`div` 10) $
          it (unwords ["takes linear work for", name]) $
            -- With a constant size, GHC could share the work between runs of this
            -- test, and then the later ones allocate nothing.
            forAll (choose (200, 300)) $ \size -> do
              few <- allocatedBy work size
              many <- allocatedBy work (4 * size)
              -- Linear work allocates 4 times as much, and quadratic work 16 times.
              many `shouldSatisfy` (< 8 * few)
              work size `shouldSatisfy` (>= size)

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
  describe "otherPropertiesP" $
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
