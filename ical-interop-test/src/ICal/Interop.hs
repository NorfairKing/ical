{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Interop
  ( Implementation (..),
    interoperabilitySpec,
    exclusionExampleTest,
    withEcho,
    echoRoundTripOf,
    RoundTrip (..),
    failureSymptom,
    echoCalendar,
    EchoResponse (..),
    Echo,
    echoRendered,
    NoOutput (..),
    noOutputSymptom,
    failForNoOutput,
    ignoringAlreadyReaped,
  )
where

import Conformance (HaltReason)
import Control.Concurrent.MVar
import Control.Exception (IOException, bracket, catch, mask, onException, throwIO, try)
import Control.Monad (forM_, when)
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import ICal
import ICal.Component.Gen (withTimeZonesFor)
import ICal.Interop.Dropped
import ICal.Interop.Exclusion
import ICal.Interop.Normalise
import Path
import System.IO
import System.IO.Error (isDoesNotExistError)
import System.Process.Typed
import System.Timeout
import Test.QuickCheck (Gen, forAll, forAllShrink)
import Test.Syd
import Test.Syd.Validity

-- | An external implementation of iCalendar, and what it takes to test it.
data Implementation = Implementation
  { -- | Looked up on the PATH; it implements the [ref:EchoProtocol].
    implementationEchoProgram :: !(Path Rel File),
    -- | Change the generated calendars to stay clear of the bugs we know
    -- the implementation has, the last one first.
    implementationExclusions :: ![Exclusion],
    -- | Repairs what the implementation renders, for the bugs we know it has
    -- that no change to its input avoids.
    implementationRepairOutput :: !(SB.ByteString -> SB.ByteString)
  }

-- | Test that an external implementation parses every calendar we render,
-- and that what it renders back means the calendar we started with.
--
-- [tag:EchoProtocol]
-- The program reads iCalendar streams from stdin, each one terminated by a
-- NUL byte, which cannot occur in an iCalendar stream.
-- For each, it writes a response to stdout, also terminated by a NUL byte:
--
-- * @O@ followed by the calendars it parsed, rendered again;
-- * @E@ followed by an error message if it could not parse the stream.
--
-- Keeping one process alive for all inputs makes shrinking feasible for
-- implementations in languages with a slow start-up.
interoperabilitySpec :: Implementation -> Spec
interoperabilitySpec implementation@Implementation {..} = do
  -- An 'aroundAll' per test lets the tests run in parallel, each with its
  -- own process.
  -- 'around' would start a process per example and turn off shrinking.
  let roundTrips :: (Show a, GenValid a) => String -> Gen a -> (a -> Calendar) -> Spec
      roundTrips description generator toCalendar =
        -- How long this takes is up to the implementation, and the slowest one
        -- needs most of the default timeout even on an idle machine.
        withTimeout (5 * 60 * 1000000) $
          aroundAll (withEcho implementationEchoProgram) $
            itWithOuter (unwords ["round-trips", description, "through", fromRelFile implementationEchoProgram]) $ \echo ->
              forAllShrink generator shrinkValid $ \generated ->
                -- A component on its own may refer to time zones that only
                -- a calendar defines.
                forAll (withTimeZonesFor (toCalendar generated)) $ \calendar ->
                  do
                    let avoided = avoidAll implementationExclusions calendar
                    -- An exclusion that breaks validity would otherwise show up as
                    -- a bug in the external implementation.
                    shouldBeValid avoided
                    echoRoundTrip echo implementationRepairOutput avoided >>= shouldBeFaithful
  -- One component at a time keeps the counterexamples small enough to shrink.
  -- A calendar needs a component, and the smallest is an event with only
  -- its required properties, which include a start if there is no METHOD.
  -- The components that this replaces would otherwise be shrunk for nothing.
  let genWithoutComponents :: Gen Calendar
      genWithoutComponents =
        ( \(calendar, uid, dateTimeStamp) ->
            calendar
              { calendarEvents =
                  [ (makeEvent uid dateTimeStamp)
                      { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (unDateTimeStamp dateTimeStamp)))
                      }
                  ],
                calendarTodos = [],
                calendarJournals = [],
                calendarFreeBusys = [],
                calendarTimeZones = []
              }
        )
          <$> genValid
  roundTrips "calendar properties" genWithoutComponents id
  roundTrips "events" genValid $ \(productIdentifier, event) ->
    (makeCalendar productIdentifier)
      { -- An event without a start needs a METHOD.
        calendarMethod = case eventDateTimeStart event of
          Nothing -> Just (Method "PUBLISH")
          Just _ -> Nothing,
        calendarEvents = [event]
      }
  roundTrips "to-dos" genValid $ \(productIdentifier, todo) ->
    (makeCalendar productIdentifier) {calendarTodos = [todo]}
  roundTrips "journals" genValid $ \(productIdentifier, journal) ->
    (makeCalendar productIdentifier) {calendarJournals = [journal]}
  roundTrips "free/busy components" genValid $ \(productIdentifier, freeBusy) ->
    (makeCalendar productIdentifier) {calendarFreeBusys = [freeBusy]}
  roundTrips "time zones" genValid $ \(productIdentifier, timeZone) ->
    (makeCalendar productIdentifier) {calendarTimeZones = [timeZone]}
  roundTrips "whole calendars" genValid id
  describe (unwords ["the exclusions for", fromRelFile implementationEchoProgram]) $
    forM_ (eachWithoutIt implementationExclusions) $ \(this, others) ->
      describe (exclusionName this) $
        forM_ (zip [1 :: Int ..] (NE.toList (exclusionExamples this))) $ \(number, example) ->
          it (unwords ["needs the exclusion for example", show @Int number]) $
            exclusionExampleTest implementation others example

-- | Test that the implementation has the symptom of an example of an
-- exclusion without that exclusion, and round-trips the example with it.
--
-- The other exclusions apply to the example either way, because an exclusion
-- is only needed for what the others leave.
exclusionExampleTest ::
  Implementation ->
  -- | The other exclusions
  [Exclusion] ->
  ExclusionExample ->
  IO ()
exclusionExampleTest Implementation {..} others ExclusionExample {..} =
  context (unlines ["example:", T.unpack exclusionExampleCalendar]) $ do
    calendar <- case runConform (parseICalendar exclusionExampleCalendar) of
      Right (calendar :| [], _) -> pure calendar
      Right (calendars, _) -> expectationFailure $ unwords ["Expected one calendar in the example, got", show @Int (length calendars)]
      Left err -> expectationFailure $ unlines ["Could not parse the example:", show @(HaltReason ICalParseError ICalParseFixableError) err]
    -- Implementations keep state between calendars, such as the time zones
    -- that they parsed, so each round trip gets its own process.
    let roundTripWith :: [Exclusion] -> IO RoundTrip
        roundTripWith exclusions =
          withEcho implementationEchoProgram $ \echo ->
            echoRoundTrip echo implementationRepairOutput (avoidAll exclusions calendar)
    withoutThis <- roundTripWith others
    case withoutThis of
      RoundTripFailed failure ->
        when (failureSymptom failure `notElem` observedAs exclusionExampleSymptom) $
          context (unwords ["without the exclusion, expected", show @Symptom exclusionExampleSymptom, "but got", show @Symptom (failureSymptom failure)]) $
            foldr context (failForReason (roundTripFailureReason failure)) (roundTripFailureContext failure)
      RoundTripFaithful ->
        expectationFailure $
          unlines
            [ "The implementation round-trips this without the exclusion:",
              T.unpack (renderVCalendar (avoidAll others calendar)),
              "If it no longer has the bug, remove the exclusion that avoids it."
            ]
    context "with the exclusion" $
      roundTripWith implementationExclusions >>= shouldBeFaithful

-- | What became of a calendar that an implementation parsed and rendered.
data RoundTrip
  = RoundTripFaithful
  | RoundTripFailed !RoundTripFailure

data RoundTripFailure = RoundTripFailure
  { -- | The input, and the output if there was any, for a test failure.
    roundTripFailureContext :: ![String],
    roundTripFailureReason :: !RoundTripFailureReason
  }

data RoundTripFailureReason
  = -- | The implementation gave no output for the input.
    RoundTripFailureReasonNoOutput !NoOutput
  | -- | We could not parse the output.
    RoundTripFailureReasonInvalid !String
  | -- | The output means something else than the input.
    RoundTripFailureReasonDifference
      -- | What the output means
      !ICalendar
      -- | What the input means
      !ICalendar
  | -- | The implementation gave no output for its own output.
    RoundTripFailureReasonNoOutputAgain !NoOutput
  | -- | The implementation renders its own output in another way.
    RoundTripFailureReasonUnstable
      -- | What it rendered for its own output
      !T.Text
      -- | Its own output
      !T.Text

-- | Why an implementation gave no output.
data NoOutput
  = NoOutputTimedOut
  | -- | With how it did
    NoOutputCrashed !String
  | -- | With its error message
    NoOutputRejected !String

failureSymptom :: RoundTripFailure -> Symptom
failureSymptom failure = case roundTripFailureReason failure of
  RoundTripFailureReasonNoOutput noOutput -> noOutputSymptom noOutput
  RoundTripFailureReasonInvalid _ -> SymptomRendersInvalid
  RoundTripFailureReasonDifference _ _ -> SymptomChanges
  RoundTripFailureReasonNoOutputAgain _ -> SymptomRendersUnstably
  RoundTripFailureReasonUnstable _ _ -> SymptomRendersUnstably

noOutputSymptom :: NoOutput -> Symptom
noOutputSymptom = \case
  NoOutputTimedOut -> SymptomTimesOut
  NoOutputCrashed _ -> SymptomCrashes
  NoOutputRejected _ -> SymptomRejects

shouldBeFaithful :: RoundTrip -> IO ()
shouldBeFaithful = \case
  RoundTripFaithful -> pure ()
  RoundTripFailed failure ->
    foldr context (failForReason (roundTripFailureReason failure)) (roundTripFailureContext failure)

failForReason :: RoundTripFailureReason -> IO ()
failForReason = \case
  RoundTripFailureReasonNoOutput noOutput -> failForNoOutput "the input" noOutput
  RoundTripFailureReasonInvalid message -> expectationFailure $ unlines ["Could not parse the output:", message]
  RoundTripFailureReasonDifference actual expected -> do
    -- The rendered text gives a more readable diff.
    renderICalendar actual `textShouldBe` renderICalendar expected
    actual `shouldBe` expected
  RoundTripFailureReasonNoOutputAgain noOutput -> failForNoOutput "its own output" noOutput
  RoundTripFailureReasonUnstable outputAgain output -> outputAgain `textShouldBe` output

failForNoOutput :: String -> NoOutput -> IO ()
failForNoOutput request = \case
  NoOutputTimedOut -> expectationFailure $ unwords ["The implementation timed out on", request]
  NoOutputCrashed how -> expectationFailure $ unlines [unwords ["The implementation crashed or broke the protocol on", request], how]
  NoOutputRejected message -> expectationFailure $ unlines [unwords ["The implementation could not parse or render", request], message]

echoRoundTrip :: Echo -> (SB.ByteString -> SB.ByteString) -> Calendar -> IO RoundTrip
echoRoundTrip echo repairOutput calendar =
  echoRoundTripOf echo repairOutput (renderICalendarByteString (NE.singleton calendar)) (NE.singleton calendar)

echoRoundTripOf ::
  Echo ->
  -- | Repairs the output
  (SB.ByteString -> SB.ByteString) ->
  -- | The input
  SB.ByteString ->
  -- | What the input means
  ICalendar ->
  IO RoundTrip
echoRoundTripOf echo repairOutput input calendars = do
  let inputContext = unlines ["input:", decodeLeniently input]
  let failed contexts reason =
        RoundTripFailed
          RoundTripFailure
            { roundTripFailureContext = inputContext : contexts,
              roundTripFailureReason = reason
            }
  echoed <- echoRendered echo input
  case repairOutput <$> echoed of
    Left noOutput -> pure $ failed [] $ RoundTripFailureReasonNoOutput noOutput
    Right output -> do
      let failedWithOutput = failed [unlines ["output:", decodeLeniently output]]
      -- Warnings are about what the calendar means, such as multiple RRULEs,
      -- which the input may already have.
      case runConform (parseICalendarByteString output) of
        Left err -> pure $ failedWithOutput $ RoundTripFailureReasonInvalid $ show @(HaltReason ICalParseError ICalParseFixableError) err
        Right (rendered, _) -> do
          let actual = NE.map normalise rendered
          -- RFC 5545 lets an implementation drop the properties that it does
          -- not know.
          --
          -- [RFC 5545 section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
          --
          -- @
          -- Description:  This specification allows other properties registered
          --    with IANA to be specified in any calendar components.  Compliant
          --    applications are expected to be able to parse these other IANA-
          --    registered properties but can ignore them.
          -- @
          let expected = NE.map (normalise . withoutDroppedOtherProperties actual . normalise) calendars
          if actual /= expected
            then pure $ failedWithOutput $ RoundTripFailureReasonDifference actual expected
            else do
              -- What the implementation renders, it should render the same way
              -- when it parses it again.
              -- This needs no normalisation, and does not involve our parser.
              echoedAgain <- echoRendered echo output
              pure $ case repairOutput <$> echoedAgain of
                Left noOutput -> failedWithOutput $ RoundTripFailureReasonNoOutputAgain noOutput
                Right outputAgain -> do
                  -- The order of properties and components carries no meaning.
                  let ordered = normaliseContentOrder . decodeText
                  if ordered outputAgain == ordered output
                    then RoundTripFaithful
                    else failedWithOutput (RoundTripFailureReasonUnstable (ordered outputAgain) (ordered output))

-- | What the external implementation responds with, or why there is nothing.
echoRendered :: Echo -> SB.ByteString -> IO (Either NoOutput SB.ByteString)
echoRendered echo input = do
  response <- echoCalendar echo input
  pure $ case response of
    EchoResponseTimedOut -> Left NoOutputTimedOut
    EchoResponseCrashed how -> Left $ NoOutputCrashed how
    EchoResponseRejected message -> Left $ NoOutputRejected $ decodeLeniently message
    EchoResponseRendered output -> Right output

data Echo = Echo
  { -- | Looked up on the PATH.
    echoProgram :: !(Path Rel File),
    -- | Only one test uses it, so the lock is never contended.
    echoState :: !(MVar EchoState)
  }

data EchoState
  = -- | Waits for the next request.
    EchoStateReady !EchoProcess
  | -- | May still be busy with a request that we gave up on, so its next
    -- response could belong to that one.
    -- It may also have stopped already.
    EchoStateStale !EchoProcess

type EchoProcess = Process Handle Handle ()

withEcho :: Path Rel File -> (Echo -> IO a) -> IO a
withEcho program =
  bracket
    (startEchoProcess program >>= fmap (Echo program) . newMVar . EchoStateReady)
    (\Echo {..} -> readMVar echoState >>= stopEchoProcess . echoStateProcess)

echoStateProcess :: EchoState -> EchoProcess
echoStateProcess = \case
  EchoStateReady process -> process
  EchoStateStale process -> process

-- | Stops a process that we no longer need.
--
-- When the process exits just as typed-process stops it, the thread that
-- waits for it can reap it and be cancelled before it records the exit code.
-- typed-process then waits for the process a second time, which fails with
-- ECHILD: https://github.com/fpco/typed-process/issues/69
stopEchoProcess :: EchoProcess -> IO ()
stopEchoProcess = ignoringAlreadyReaped . stopProcess

-- | Ignores the failure to wait for a process that is no longer a child, such
-- as one that was reaped already.
ignoringAlreadyReaped :: IO () -> IO ()
ignoringAlreadyReaped action =
  action `catch` \e ->
    if isDoesNotExistError e
      then pure ()
      else throwIO e

startEchoProcess :: Path Rel File -> IO EchoProcess
startEchoProcess program =
  startProcess $
    setStdin createPipe $
      setStdout createPipe $
        proc (fromRelFile program) []

data EchoResponse
  = EchoResponseRendered !SB.ByteString
  | EchoResponseRejected !SB.ByteString
  | EchoResponseTimedOut
  | -- | With how it did
    EchoResponseCrashed !String
  deriving (Show, Eq)

-- | The response to one request.
--
-- This can be interrupted at any point, such as by the timeout of a test.
-- Putting the state back is therefore all that the exception handlers do,
-- because anything that blocks, like stopping a process, can be interrupted
-- too, which would leave no state for the next request or for 'withEcho'.
echoCalendar :: Echo -> SB.ByteString -> IO EchoResponse
echoCalendar Echo {..} input = mask $ \restore -> do
  state <- takeMVar echoState
  process <- case state of
    EchoStateReady process -> pure process
    EchoStateStale process ->
      (restore (stopEchoProcess process) >> startEchoProcess echoProgram)
        `onException` putMVar echoState state
  result <-
    restore
      ( try $ timeout echoTimeoutMicroseconds $ do
          SB.hPut (getStdin process) (SB.snoc input 0)
          hFlush (getStdin process)
          response <- readResponse (getStdout process)
          case response of
            Just parsed -> pure parsed
            Nothing -> crashedResponse process "It ended its output"
      )
      `onException` putMVar echoState (EchoStateStale process)
  let (state', response) = case result of
        Right (Just parsed) -> (stateAfter process parsed, parsed)
        Right Nothing -> (EchoStateStale process, EchoResponseTimedOut)
        Left e -> (EchoStateStale process, EchoResponseCrashed (show @IOException e))
  putMVar echoState state'
  pure response

-- | A process that broke the protocol cannot get another request.
stateAfter :: EchoProcess -> EchoResponse -> EchoState
stateAfter process = \case
  EchoResponseRendered _ -> EchoStateReady process
  EchoResponseRejected _ -> EchoStateReady process
  EchoResponseTimedOut -> EchoStateStale process
  EchoResponseCrashed _ -> EchoStateStale process

crashedResponse :: EchoProcess -> String -> IO EchoResponse
crashedResponse process how = do
  -- A process can end its output before it stops.
  exitCode <- timeout 1000000 (waitExitCode process)
  pure $
    EchoResponseCrashed $
      concat
        [ how,
          case exitCode of
            Just code -> concat [", and stopped with ", show @ExitCode code, "."]
            Nothing -> ", but kept running."
        ]

-- | Read one response of the [ref:EchoProtocol].
--
-- Nothing follows a response until we send the next input, so the response
-- ends at the end of a chunk.
readResponse :: Handle -> IO (Maybe EchoResponse)
readResponse h = do
  let go :: [SB.ByteString] -> IO (Maybe EchoResponse)
      go chunks = do
        chunk <- SB.hGetSome h 65536
        case SB.unsnoc chunk of
          Nothing -> pure Nothing
          Just (rest, 0) -> pure $ Just $ parseResponse $ SB.concat $ reverse $ rest : chunks
          Just _ -> go (chunk : chunks)
  go []

parseResponse :: SB.ByteString -> EchoResponse
parseResponse response = case SB.uncons response of
  Just (0x4f, rendered) -> EchoResponseRendered rendered
  Just (0x45, message) -> EchoResponseRejected message
  _ -> EchoResponseCrashed $ unwords ["Its response starts with neither O nor E:", decodeLeniently response]

-- | Long enough for a slow implementation on a loaded machine.
echoTimeoutMicroseconds :: Int
echoTimeoutMicroseconds = 10 * 1000 * 1000

decodeLeniently :: SB.ByteString -> String
decodeLeniently = T.unpack . decodeText

decodeText :: SB.ByteString -> T.Text
decodeText = TE.decodeUtf8With TE.lenientDecode
