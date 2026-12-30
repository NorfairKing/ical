module Ical4jRecurrenceInteropSpec (spec) where

import ICal.Interop.Recurrence
import ICal.Interop.Recurrence.Ical4j
import Test.Syd

spec :: Spec
spec = recurrenceInteroperabilitySpec ical4jExpander
