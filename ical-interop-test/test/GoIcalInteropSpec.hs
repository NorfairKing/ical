module GoIcalInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.GoIcal
import Test.Syd

spec :: Spec
spec = echoSpec goIcalImplementation
