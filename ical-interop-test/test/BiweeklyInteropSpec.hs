module BiweeklyInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.Biweekly
import Test.Syd

spec :: Spec
spec = interoperabilitySpec biweeklyImplementation
