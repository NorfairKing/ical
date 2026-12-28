module PythonVobjectInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.PythonVobject
import Test.Syd

spec :: Spec
spec = interoperabilitySpec pythonVobjectImplementation
