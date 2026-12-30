module PythonDateutilRecurrenceInteropSpec (spec) where

import ICal.Interop.Recurrence
import ICal.Interop.Recurrence.PythonDateutil
import Test.Syd

spec :: Spec
spec = recurrenceInteroperabilitySpec pythonDateutilExpander
