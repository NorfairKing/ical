module RubyIcalendarInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.RubyIcalendar
import Test.Syd

spec :: Spec
spec = interoperabilitySpec rubyIcalendarImplementation
