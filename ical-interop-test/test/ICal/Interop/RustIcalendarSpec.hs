{-# LANGUAGE OverloadedStrings #-}

module ICal.Interop.RustIcalendarSpec (spec) where

import ICal.Interop.RustIcalendar
import Test.Syd

spec :: Spec
spec = describe "withoutAddedIdentifiers" $ do
  it "removes the DTSTAMP and UID of an alarm" $
    withoutAddedIdentifiers "BEGIN:VALARM\r\nACTION:AUDIO\r\nDTSTAMP:20261227T154357Z\r\nUID:a\r\n b\r\nEND:VALARM\r\n"
      `shouldBe` "BEGIN:VALARM\r\nACTION:AUDIO\r\nEND:VALARM\r\n"
  it "removes the DTSTAMP and UID of a time zone and its observances" $
    withoutAddedIdentifiers "BEGIN:VTIMEZONE\r\nTZID:z\r\nUID:a\r\nBEGIN:STANDARD\r\nDTSTAMP:20261227T154357Z\r\nUID:b\r\nEND:STANDARD\r\nBEGIN:DAYLIGHT\r\nUID:c\r\nEND:DAYLIGHT\r\nDTSTAMP:20261227T154357Z\r\nEND:VTIMEZONE\r\n"
      `shouldBe` "BEGIN:VTIMEZONE\r\nTZID:z\r\nBEGIN:STANDARD\r\nEND:STANDARD\r\nBEGIN:DAYLIGHT\r\nEND:DAYLIGHT\r\nEND:VTIMEZONE\r\n"
  it "removes the DTSTAMP and UID of an unknown component and the components in it" $
    withoutAddedIdentifiers "BEGIN:X-COMP\r\nDTSTAMP:20261227T154357Z\r\nX-A:b\r\nUID:a\r\nBEGIN:X-IN\r\nUID:b\r\nEND:X-IN\r\nEND:X-COMP\r\n"
      `shouldBe` "BEGIN:X-COMP\r\nX-A:b\r\nBEGIN:X-IN\r\nEND:X-IN\r\nEND:X-COMP\r\n"
  it "leaves the DTSTAMP and UID of an event alone" $
    withoutAddedIdentifiers "BEGIN:VEVENT\r\nDTSTAMP:20261227T154357Z\r\nUID:a\r\nBEGIN:VALARM\r\nUID:b\r\nEND:VALARM\r\nEND:VEVENT\r\n"
      `shouldBe` "BEGIN:VEVENT\r\nDTSTAMP:20261227T154357Z\r\nUID:a\r\nBEGIN:VALARM\r\nEND:VALARM\r\nEND:VEVENT\r\n"
  it "leaves line endings alone" $
    withoutAddedIdentifiers "BEGIN:VEVENT\nUID:a\r\nEND:VEVENT"
      `shouldBe` "BEGIN:VEVENT\nUID:a\r\nEND:VEVENT"
