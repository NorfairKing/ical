module IcalNetInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.IcalNet
import Test.Syd

spec :: Spec
spec = interoperabilitySpec icalNetImplementation
