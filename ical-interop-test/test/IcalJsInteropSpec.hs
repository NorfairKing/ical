module IcalJsInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.IcalJs
import Test.Syd

spec :: Spec
spec = interoperabilitySpec icalJsImplementation
