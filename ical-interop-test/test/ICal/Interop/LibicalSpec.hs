{-# LANGUAGE OverloadedStrings #-}

module ICal.Interop.LibicalSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.ByteString.Char8 as SB8
import qualified Data.Set as S
import qualified Data.Time as Time
import ICal
import ICal.Interop
import ICal.Interop.Exclusion
import ICal.Interop.Libical
import Test.Syd

spec :: Spec
spec = do
  describe "libicalImplementation" $
    -- libical only strips the whitespace of ASCII.
    it "leaves a time zone identifier of other whitespace alone" $ do
      let start = WholeLocalTime (Time.fromGregorian 2020 1 1) (WholeTimeOfDay 0 0 0)
      let calendar =
            (makeCalendar (ProductIdentifier "x"))
              { calendarTimeZones =
                  [ makeTimeZone
                      (TimeZoneIdentifier "\8239")
                      (S.singleton (TimeZoneObservanceStandard (Standard (makeObservance start (TimeZoneOffsetFrom (UTCOffset 0)) (TimeZoneOffsetTo (UTCOffset 0))))))
                  ],
                calendarEvents =
                  [ (makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (Time.fromGregorian 2020 1 1) 0)))
                      { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeZoned (TimeZoneIdentifierParam (ParamValueUnquoted "\8239")) start))
                      }
                  ]
              }
      avoidAll (implementationExclusions libicalImplementation) calendar `shouldBe` calendar

  describe "libical-echo" $
    it "survives more errors than it has space for" $
      withEcho (implementationEchoProgram libicalImplementation) $ \echo -> do
        -- libical stops parsing after too many errors, so these are long ones.
        let badProperties = concat (replicate 100 (concat ["DTSTART:", replicate 2000 'a', "\r\n"]))
        response <- echoCalendar echo (SB8.pack (concat ["BEGIN:VCALENDAR\r\nBEGIN:VEVENT\r\n", badProperties, "END:VEVENT\r\nEND:VCALENDAR\r\n"]))
        case response of
          EchoResponseRendered _ -> expectationFailure "Expected errors."
          EchoResponseRejected errors -> SB.length errors `shouldBe` 65535
          EchoResponseTimedOut -> expectationFailure "Expected errors, got a timeout."
          EchoResponseCrashed how -> expectationFailure $ unwords ["Expected errors, got a crash:", how]
