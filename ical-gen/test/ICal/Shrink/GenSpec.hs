{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Shrink.GenSpec (spec) where

import Control.Exception (evaluate)
import Data.Maybe (isJust)
import Data.Typeable
import ICal
import ICal.Gen ()
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let shrinksInTimeSpec :: forall a. (Show a, Typeable a, GenValid a) => Spec
      shrinksInTimeSpec =
        it (unwords ["finds smaller values of", show (typeRep (Proxy @a)), "in time"]) $
          -- Without shrinking, because that is what may not finish.
          forAll genValid $ \(a :: a) -> do
            candidates <- timeout 5000000 (evaluate (length (take 10 (shrinkValid a))))
            candidates `shouldSatisfy` isJust

  -- A counterexample is only useful if the test gets to report it.
  modifyMaxSuccess (`div` 10) $
    describe "shrinkValid" $ do
      shrinksInTimeSpec @RecurrenceRule
      shrinksInTimeSpec @Attendee
      shrinksInTimeSpec @EventAttendee
      shrinksInTimeSpec @TodoAttendee
      shrinksInTimeSpec @JournalAttendee
      shrinksInTimeSpec @BareAttendee
      shrinksInTimeSpec @Alarm
      shrinksInTimeSpec @Event
      shrinksInTimeSpec @Todo
      shrinksInTimeSpec @Journal
      shrinksInTimeSpec @FreeBusy
      shrinksInTimeSpec @TimeZone
      shrinksInTimeSpec @Calendar
