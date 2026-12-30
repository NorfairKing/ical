{-# LANGUAGE OverloadedStrings #-}

module ICal.Interop.ExampleCalendarsSpec (spec) where

import ICal.Interop.ExampleCalendars
import Test.Syd

spec :: Spec
spec =
  describe "withCRLFLineEndings" $ do
    it "converts line feeds" $
      withCRLFLineEndings "BEGIN:VCALENDAR\nEND:VCALENDAR\n" `shouldBe` "BEGIN:VCALENDAR\r\nEND:VCALENDAR\r\n"
    it "does not end a last line without a line feed" $
      withCRLFLineEndings "BEGIN:VCALENDAR\nEND:VCALENDAR" `shouldBe` "BEGIN:VCALENDAR\r\nEND:VCALENDAR"
    it "leaves contents with any carriage return alone" $
      withCRLFLineEndings "BEGIN:VCALENDAR\r\nEND:VCALENDAR\n" `shouldBe` "BEGIN:VCALENDAR\r\nEND:VCALENDAR\n"
