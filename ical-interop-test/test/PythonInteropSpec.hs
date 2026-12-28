module PythonInteropSpec (spec) where

import ICal.Interop
import ICal.Interop.Python
import Test.Syd

spec :: Spec
spec = interoperabilitySpec pythonImplementation
