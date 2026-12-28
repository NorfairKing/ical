module Ical4jInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.Ical4j
import Test.Syd

spec :: Spec
spec = echoSpec ical4jImplementation
