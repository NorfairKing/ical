{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.EventSpec (spec) where

import Conformance
import Conformance.TestUtils
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Time (fromGregorian)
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

    -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
    --
    -- @
    -- Purpose:  This property specifies a positive duration of time.
    -- @
    it "refuses exactly the DURATIONs that are not positive, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \duration -> do
            let event = (makeEvent uid stamp) {eventDateTimeEndDuration = Just (Right duration)}
            case runConformStrict (parseComponentFromText @Event (renderComponentText event)) of
              Left _ -> shouldBeInvalid event
              Right parsed -> do
                shouldBeValid parsed
                parsed `shouldBe` event

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The value of the UNTIL rule part MUST have the same
    -- value type as the "DTSTART" property.
    -- @
    it "refuses exactly the UNTILs that do not match the DTSTART, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \until_ -> do
              let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = Just start,
                        eventRecurrenceRules = S.singleton rule
                      }
              case runConformStrict (parseComponentFromText @Event (renderComponentText event)) of
                Left _ -> shouldBeInvalid event
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` event
    it "makes the UNTIL match the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \until_ -> do
              let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
              let event =
                    (makeEvent uid stamp)
                      { eventDateTimeStart = Just start,
                        eventRecurrenceRules = S.singleton rule
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Event $ renderComponentText event
              shouldBeValid parsed
              reparsed <- shouldConformStrict $ parseComponentFromText @Event $ renderComponentText parsed
              reparsed `shouldBe` parsed
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Furthermore, if the "DTSTART" property is specified as a date with local
    -- time, then the UNTIL rule part MUST also be specified as a date with
    -- local time.
    -- @
    it "refuses a UTC UNTIL with a floating DTSTART, when parsing strictly" $ do
      let rendered =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART:19970902T090000\r\n",
                "RRULE:FREQ=DAILY;UNTIL=19971224T000000Z\r\n",
                "UID:until@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      case runConformStrict (parseComponentFromText @Event rendered) of
        Left _ -> pure ()
        Right event -> expectationFailure $ show event
    it "reads a UTC UNTIL with a floating DTSTART as floating, when parsing leniently" $ do
      expected <-
        shouldConformStrict $
          parseComponentFromText @Event $
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART:19970902T090000\r\n",
                "RRULE:FREQ=DAILY;UNTIL=19971224T000000\r\n",
                "UID:until@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      event <-
        shouldConformLenient $
          parseComponentFromText @Event $
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DTSTART:19970902T090000\r\n",
                "RRULE:FREQ=DAILY;UNTIL=19971224T000000Z\r\n",
                "UID:until@example.com\r\n",
                "END:VEVENT\r\n"
              ]
      event `shouldBe` expected
    -- [check:tag CalendarParseErrorEndValueTypeUnfixable] Make sure that this still reaches the error.
    -- [check:tag ICalParseErrorCalendar] Make sure that this still reaches the error.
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
      let end = Right (DateTimeFloating (WholeLocalTime (fromGregorian 9999 12 31) (WholeTimeOfDay 12 0 0)))
      case runConformLenient (parseComponentFromText @Event rendered) of
        Left err -> err `shouldBe` ICalParseErrorCalendar (CalendarParseErrorEndValueTypeUnfixable (ContentLineName "DTEND") start end)
        Right event -> expectationFailure $ show event

  componentScenarioDir @Event [reldir|test_resources/event|]
