{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.EventSpec (spec) where

import Conformance
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time (LocalTime (..), TimeOfDay (..), fromGregorian)
import ICal
import ICal.Component.Gen
import Path
import Test.QuickCheck (checkCoverage, cover)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Event" $ do
    genValidSpec @Event
    it "generates events without unknown properties" $
      checkCoverage $
        forAllValid $ \event ->
          cover 20 (M.null (eventOtherProperties event)) "no unknown properties" True
    componentSpec @Event
    it "refuses an end that cannot get the value type of its start, when parsing leniently" $ do
      let rendered =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART;VALUE=DATE:99991230\r\n",
                "DTEND:99991231T120000\r\n",
                "UID:end@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      let start = DateTimeStartDate (Date (fromGregorian 9999 12 30))
      let end = Right (DateTimeFloating (LocalTime (fromGregorian 9999 12 31) (TimeOfDay 12 0 0)))
      case runConformLenient (parseComponentFromText @Event rendered) of
        Left err -> err `shouldBe` ICalParseErrorCalendar (CalendarParseErrorEndValueTypeUnfixable (ContentLineName "DTEND") start end)
        Right event -> expectationFailure $ show event

  componentScenarioDir @Event [reldir|test_resources/event|]
