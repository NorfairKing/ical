module Ical4jInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.Ical4j
import Test.Syd

spec :: Spec
spec = interoperabilitySpec ical4jImplementation
