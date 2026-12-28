module GolangIcalInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.GolangIcal
import Test.Syd

spec :: Spec
spec = interoperabilitySpec golangIcalImplementation
