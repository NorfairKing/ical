{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module ICal.Interop.BiweeklySpec (spec) where

import qualified Data.ByteString as SB
import ICal.Interop
import Path
import Test.Syd

spec :: Spec
spec =
  describe "biweekly-echo" $
    it "keeps a floating date-time that the time zone of the machine skips" $
      withEcho [relfile|test_resources/biweekly-echo-in-new-york|] $ \echo -> do
        response <-
          echoCalendar echo $
            SB.intercalate
              "\r\n"
              [ "BEGIN:VCALENDAR",
                "PRODID:x",
                "VERSION:2.0",
                "BEGIN:VEVENT",
                "UID:0",
                "DTSTAMP:19960704T120000Z",
                "DTSTART:20200308T023000",
                "END:VEVENT",
                "END:VCALENDAR",
                ""
              ]
        response
          `shouldBe` EchoResponseRendered
            ( SB.intercalate
                "\r\n"
                [ "BEGIN:VCALENDAR",
                  "VERSION:2.0",
                  "PRODID:x",
                  "BEGIN:VEVENT",
                  "UID:0",
                  "DTSTAMP:19960704T120000Z",
                  "DTSTART:20200308T023000",
                  "END:VEVENT",
                  "END:VCALENDAR",
                  ""
                ]
            )
