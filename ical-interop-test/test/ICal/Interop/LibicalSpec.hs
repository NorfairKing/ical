{-# LANGUAGE OverloadedStrings #-}

module ICal.Interop.LibicalSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.ByteString.Char8 as SB8
import ICal.Interop
import ICal.Interop.Libical
import Test.Syd

spec :: Spec
spec = do
  describe "withoutCRLFSplitByFolding" $
    it "joins a CRLF that a fold split" $
      withoutCRLFSplitByFolding "SUMMARY:a\r\r\n \nEND:VEVENT\r\n"
        `shouldBe` "SUMMARY:a\r\nEND:VEVENT\r\n"

  describe "withSortedByDay" $ do
    it "sorts the BYDAY entries of an RRULE" $
      withSortedByDay "RRULE:FREQ=YEARLY;BYDAY=32SA,28SA;COUNT=2\r\n"
        `shouldBe` "RRULE:FREQ=YEARLY;BYDAY=28SA,32SA;COUNT=2\r\n"
    it "sorts the BYDAY entries of a folded RRULE" $
      withSortedByDay "RRULE:FREQ=YEARLY;BYDAY=32S\r\n A,28SA\r\n"
        `shouldBe` "RRULE:FREQ=YEARLY;BYDAY=28SA,32SA\r\n"
    it "sorts the BYDAY entries of a RECUR value of a property that it does not know" $
      withSortedByDay "X-A;VALUE=RECUR:FREQ=YEARLY;BYDAY=SA,-18SA\r\n"
        `shouldBe` "X-A;VALUE=RECUR:FREQ=YEARLY;BYDAY=-18SA,SA\r\n"
    it "leaves other properties alone" $
      withSortedByDay "SUMMARY:BYDAY=b,a\r\n"
        `shouldBe` "SUMMARY:BYDAY=b,a\r\n"
    it "leaves line endings alone" $
      withSortedByDay "SUMMARY:a\nEND:VEVENT"
        `shouldBe` "SUMMARY:a\nEND:VEVENT"

  describe "libical-echo" $
    it "survives more errors than it has space for" $
      withEcho (implementationEchoProgram libicalImplementation) $ \echo -> do
        let badProperties = concat (replicate 5000 "DTSTART:not-a-date\r\n")
        response <- echoCalendar echo (SB8.pack (concat ["BEGIN:VCALENDAR\r\nBEGIN:VEVENT\r\n", badProperties, "END:VEVENT\r\nEND:VCALENDAR\r\n"]))
        case response of
          EchoResponseRendered _ -> expectationFailure "Expected errors."
          EchoResponseRejected errors -> SB.length errors `shouldBe` 65535
          EchoResponseTimedOut -> expectationFailure "Expected errors, got a timeout."
          EchoResponseCrashed -> expectationFailure "Expected errors, got a crash."
