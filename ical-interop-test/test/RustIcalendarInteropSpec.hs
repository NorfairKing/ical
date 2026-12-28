module RustIcalendarInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.RustIcalendar
import Test.Syd

spec :: Spec
spec = interoperabilitySpec rustIcalendarImplementation
