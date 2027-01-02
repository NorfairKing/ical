{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.ClassSpec (spec) where

import Conformance
import Control.Exception (displayException)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Proxy
import qualified Data.Set as S
import Data.Time (fromGregorian, utc)
import ICal.Component (Calendar)
import ICal.Component.Alarm (Alarm)
import ICal.Component.Class
import ICal.Component.Event (Event)
import ICal.Component.FreeBusy (FreeBusy)
import ICal.Component.Journal (Journal)
import ICal.Component.TimeZone (Daylight, Standard, TimeZone)
import ICal.Component.Todo (Todo)
import ICal.ContentLine
import ICal.Parameter
import ICal.Property
import ICal.PropertyType
import ICal.PropertyType.Gen ()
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

  describe "knownComponentNames" $
    it "has the name of every type of component" $
      knownComponentNames
        `shouldBe` S.fromList
          [ componentName (Proxy @Calendar),
            componentName (Proxy @Event),
            componentName (Proxy @Todo),
            componentName (Proxy @Journal),
            componentName (Proxy @FreeBusy),
            componentName (Proxy @TimeZone),
            componentName (Proxy @Standard),
            componentName (Proxy @Daylight),
            componentName (Proxy @Alarm)
          ]

  describe "parseGeneralComponent" $ do
    -- [check:tag CalendarParseErrorGeneralComponent] Make sure that this still reaches the error.
    -- [check:tag ComponentParseErrorMissingBegin] Make sure that this still reaches the error.
    it "refuses no content lines" $
      runConformLenient (parseGeneralComponent [])
        `shouldBe` Left (CalendarParseErrorGeneralComponent ComponentParseErrorMissingBegin)
    -- [check:tag ComponentParseErrorNameNotToken] Make sure that this still reaches the error.
    it "refuses a name that is not a token" $
      runConformLenient (parseGeneralComponent ["BEGIN:VFREEBU\383Y", "END:VFREEBU\383Y"])
        `shouldBe` Left (CalendarParseErrorGeneralComponent (ComponentParseErrorNameNotToken (ComponentName "VFREEBU\383Y")))
    it "says which name is not a token" $
      displayException (ComponentParseErrorNameNotToken (ComponentName "NOT A TOKEN!"))
        `shouldBe` "The name of a component is not a token: \"NOT A TOKEN!\""

  describe "parseGeneralComponents" $
    it "omits only the component whose name is not a token" $
      runConformLenient (parseGeneralComponents ["BEGIN:VFREEBU\383Y", "END:VFREEBU\383Y", "BEGIN:X-A", "END:X-A"])
        `shouldBe` Right
          ( M.singleton
              (ComponentName "X-A")
              ( Component
                  { componentProperties = M.empty,
                    componentSubcomponents = M.empty
                  }
                  :| []
              ),
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorComponentNameNotTokenOmitted (ComponentName "VFREEBU\383Y")],
                notesWarnings = []
              }
          )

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
  describe "otherComponentsP" $ do
    let component =
          Component
            { componentProperties = M.singleton "X-A" (mkSimpleContentLineValue "a" :| []),
              componentSubcomponents = M.empty
            }
    let emptyComponent =
          Component
            { componentProperties = M.empty,
              componentSubcomponents = M.empty
            }
    let nesting =
          Component
            { componentProperties = M.empty,
              componentSubcomponents = M.singleton (ComponentName "X-B") (emptyComponent :| [])
            }
    it "keeps the components without a field that are allowed" $ do
      let allowed = M.singleton (ComponentName "X-A") (component :| [nesting])
      runConformStrict (otherComponentsP OtherComponentsAllowedUnknown (S.singleton (ComponentName "VEVENT")) (M.insert (ComponentName "VEVENT") (component :| []) allowed))
        `shouldBe` Right allowed
    -- [check:tag CalendarParseFixableErrorComponentNotInComponent] Make sure that this still reaches the error.
    it "reports every component that is not allowed" $
      runConformLenient (otherComponentsP OtherComponentsAllowedUnknown S.empty (M.singleton (ComponentName "VEVENT") (component :| [emptyComponent])))
        `shouldBe` Right
          ( M.empty,
            Notes
              { notesFixableErrors =
                  [ CalendarParseFixableErrorComponentNotInComponent (ComponentName "VEVENT") component,
                    CalendarParseFixableErrorComponentNotInComponent (ComponentName "VEVENT") emptyComponent
                  ],
                notesWarnings = []
              }
          )
    -- [check:tag CalendarParseFixableErrorComponentWithoutContentLinesOmitted] Make sure that this still reaches the error.
    it "omits only the components without content lines" $
      runConformLenient (otherComponentsP OtherComponentsAllowedUnknown S.empty (M.fromList [(ComponentName "X-A", component :| [emptyComponent]), (ComponentName "X-B", emptyComponent :| [])]))
        `shouldBe` Right
          ( M.singleton (ComponentName "X-A") (component :| []),
            Notes
              { notesFixableErrors =
                  [ CalendarParseFixableErrorComponentWithoutContentLinesOmitted (ComponentName "X-A"),
                    CalendarParseFixableErrorComponentWithoutContentLinesOmitted (ComponentName "X-B")
                  ],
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
