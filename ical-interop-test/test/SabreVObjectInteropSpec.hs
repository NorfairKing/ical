module SabreVObjectInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.SabreVObject
import Test.Syd

spec :: Spec
spec = interoperabilitySpec sabreVObjectImplementation
