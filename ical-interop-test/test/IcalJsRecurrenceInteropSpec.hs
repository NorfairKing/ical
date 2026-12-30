module IcalJsRecurrenceInteropSpec (spec) where

import ICal.Interop.Recurrence
import ICal.Interop.Recurrence.IcalJs
import Test.Syd

spec :: Spec
spec = recurrenceInteroperabilitySpec icalJsExpander
