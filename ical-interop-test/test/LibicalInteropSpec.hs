module LibicalInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.Libical
import Test.Syd

spec :: Spec
spec = interoperabilitySpec libicalImplementation
