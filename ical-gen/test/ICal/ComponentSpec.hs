{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.ComponentSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Exception (displayException)
import qualified Data.DList as DList
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time (fromGregorian)
import ICal.Component
import ICal.Component.Gen
import ICal.ContentLine (ParamValue (..))
import ICal.ContentLine.Gen
import ICal.Parameter (TimeZoneIdentifierParam (..))
import ICal.Property (DateTimeStart (..), TimeZoneIdentifier (..), timeZoneIdentifierParamRefersTo)
import ICal.PropertyType (DateTime (..))
import ICal.WholeTime (WholeLocalTime (..), wholeMidnight)
import Test.QuickCheck (checkCoverage, cover, forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "ComponentName" $
    genValidSpec @ComponentName
  describe "Component" $ do
    genValidSpec @Component
    it "roundtrips through content lines" $
      forAllValid $ \name ->
        forAllValid $ \component -> do
          let rendered = DList.toList $ renderGeneralComponent name component
          context (T.unpack (renderContentLines rendered)) $ do
            parsed <- shouldConform $ parseGeneralComponent rendered
            parsed `shouldBe` (name, component)

  describe "Calendar" $ do
    genValidSpec @Calendar
    componentSpec @Calendar

  describe "genReferringVariant" $ do
    it "gives a valid TZID parameter value that refers to the VTIMEZONE" $
      forAllValid $ \identifier ->
        forAll (genReferringVariant identifier) $ \param -> do
          shouldBeValid param
          timeZoneIdentifierParamRefersTo param identifier `shouldBe` True
    it "changes the case or adds quotes" $
      checkCoverage $
        forAll (genReferringVariant (TimeZoneIdentifier "Europe/Zurich")) $ \param ->
          cover 10 (show param == show (TimeZoneIdentifierParam (ParamValueUnquoted "EUROPE/ZURICH"))) "another case" $
            cover 10 (show param == show (TimeZoneIdentifierParam (ParamValueQuoted "Europe/Zurich"))) "quoted" $
              timeZoneIdentifierParamRefersTo param (TimeZoneIdentifier "Europe/Zurich") `shouldBe` True

  describe "timeZoneIdentifierParamRefersTo" $ do
    it "ignores case without quotes" $ do
      timeZoneIdentifierParamRefersTo "a" (TimeZoneIdentifier "A") `shouldBe` True
      timeZoneIdentifierParamRefersTo "a" (TimeZoneIdentifier "B") `shouldBe` False
    it "respects case with quotes" $ do
      timeZoneIdentifierParamRefersTo (TimeZoneIdentifierParam (ParamValueQuoted "A")) (TimeZoneIdentifier "A") `shouldBe` True
      timeZoneIdentifierParamRefersTo (TimeZoneIdentifierParam (ParamValueQuoted "a")) (TimeZoneIdentifier "A") `shouldBe` False

  describe "calendarTimeZoneMap" $
    it "finds the time zone of every date-time in a calendar" $
      forAllValid $ \calendar ->
        forAllValid $ \event ->
          forAllValid $ \observances -> do
            let timeZones = [makeTimeZone (TimeZoneIdentifier "A") observances, makeTimeZone (TimeZoneIdentifier "B") observances]
            let zonedEvent tzid =
                  (makeEvent (eventUID event) (eventDateTimeStamp event))
                    { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeZoned tzid (WholeLocalTime (fromGregorian 2020 1 1) wholeMidnight)))
                    }
            calendarTimeZoneMap
              (makeCalendar (calendarProductIdentifier calendar))
                { calendarEvents = [zonedEvent "a", zonedEvent "B"],
                  calendarTimeZones = timeZones
                }
              `shouldBe` M.fromList (zip ["a", "B"] timeZones)

  describe "namedComponentP" $
    it "refuses a component with another name" $
      forAllValid $ \component ->
        runConformLenient (namedComponentP (ComponentName "VEVENT") component :: Conform CalendarParseError CalendarParseFixableError CalendarParseWarning Alarm)
          `shouldBe` Left (CalendarParseErrorComponentIncorrectName (ComponentName "VEVENT") (ComponentName "VALARM"))

  describe "displayException" $ do
    it "renders a component with the wrong name the same way as before" $
      pureGoldenStringFile "test_resources/error/calendar-parse-error.txt" $
        displayException (CalendarParseErrorComponentIncorrectName (ComponentName "VEVENT") (ComponentName "VALARM"))
    it "renders trailing content lines the same way as before" $
      pureGoldenStringFile "test_resources/error/calendar-parse-fixable-error.txt" $
        displayException (CalendarParseFixableErrorTrailingContentLinesOmitted (pure "SUMMARY:after the end"))
