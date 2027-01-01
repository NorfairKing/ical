module ICal.Interop.Recurrence.GenSpec (spec) where

import ICal.Interop.Recurrence.Gen
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec =
  describe "genRecurringCalendar" $
    it "generates a valid calendar with a rule that fits the start" $
      forAllShrink genRecurringCalendar shrinkRecurringCalendar $ \calendar -> do
        shouldBeValid calendar
        filter (not . uncurry fitsStart) (recurringStarts calendar) `shouldBe` []
