{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module ICal.InteropSpec (spec) where

import Control.Exception (SomeException)
import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import ICal
import ICal.Interop
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path
import System.IO.Error (isUserError)
import System.Posix.Process (getProcessStatus)
import System.Timeout (timeout)
import Test.Syd

spec :: Spec
spec = do
  describe "ignoringAlreadyReaped" $ do
    -- Waiting for process 1, which is never a child of the test suite,
    -- fails with ECHILD like waiting for a child that was reaped already.
    it "ignores the failure to wait for a process that is not a child" $
      ignoringAlreadyReaped (void (getProcessStatus True False 1))
    it "rethrows other errors" $
      ignoringAlreadyReaped (ioError (userError "other")) `shouldThrow` isUserError

  describe "echoCalendar" $ do
    it "gives each request its own response after an interrupted request" $
      withEcho [relfile|test_resources/slow-echo|] $ \echo -> do
        interrupted <- timeout 100000 (echoCalendar echo "Ofirst")
        interrupted `shouldBe` Nothing
        response <- echoCalendar echo "Osecond"
        response `shouldBe` EchoResponseRendered "second"

    it "can be interrupted while it replaces the process of an interrupted request" $ do
      interrupted <-
        withEcho [relfile|test_resources/stubborn-echo|] $ \echo ->
          timeout 500000 (timeout 100000 (echoCalendar echo "Ofirst"))
      interrupted `shouldBe` Just Nothing

    it "reports how a program stopped" $
      withEcho [relfile|test_resources/crashing-echo|] $ \echo -> do
        response <- echoCalendar echo "Ofirst"
        response `shouldBe` EchoResponseCrashed "It ended its output, and stopped with ExitFailure 3."

  describe "exclusionExampleTest" $ do
    let withoutColor =
          exclusion
            "COLOR"
            (rejects (inEvent ["COLOR:red"]) :| [])
            (everywhere (const Nothing :: Maybe Color -> Maybe Color))
    let implementation =
          Implementation
            { implementationEchoProgram = [relfile|test_resources/picky-echo|],
              implementationExclusions = [withoutColor],
              implementationRepairOutput = id
            }
    let testExample = exclusionExampleTest implementation []

    it "passes for an example with the symptom that it states" $
      testExample (rejects (inEvent ["COLOR:red"]))

    it "fails for an example with another symptom than it states" $
      testExample (changes (inEvent ["COLOR:red"])) `shouldThrow` (const True :: SomeException -> Bool)

    it "fails for an example that needs no exclusion" $
      testExample (rejects (inEvent ["SUMMARY:red"])) `shouldThrow` (const True :: SomeException -> Bool)
