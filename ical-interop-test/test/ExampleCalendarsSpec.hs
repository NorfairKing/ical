module ExampleCalendarsSpec (spec) where

import ICal.Interop.Biweekly
import ICal.Interop.ExampleCalendars
import ICal.Interop.GoIcal
import ICal.Interop.GolangIcal
import ICal.Interop.Ical4j
import ICal.Interop.IcalJs
import ICal.Interop.IcalNet
import ICal.Interop.Libical
import ICal.Interop.Python
import ICal.Interop.PythonVobject
import ICal.Interop.RubyIcalendar
import ICal.Interop.RustIcalendar
import ICal.Interop.SabreVObject
import Test.Syd

spec :: Spec
spec =
  exampleCalendarsSpec
    [ biweeklyImplementation,
      goIcalImplementation,
      golangIcalImplementation,
      ical4jImplementation,
      icalJsImplementation,
      icalNetImplementation,
      libicalImplementation,
      pythonImplementation,
      pythonVobjectImplementation,
      rubyIcalendarImplementation,
      rustIcalendarImplementation,
      sabreVObjectImplementation
    ]
