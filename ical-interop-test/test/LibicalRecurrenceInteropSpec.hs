module LibicalRecurrenceInteropSpec (spec) where

import ICal.Interop.Recurrence
import ICal.Interop.Recurrence.Libical
import Test.Syd

spec :: Spec
spec = recurrenceInteroperabilitySpec libicalExpander
