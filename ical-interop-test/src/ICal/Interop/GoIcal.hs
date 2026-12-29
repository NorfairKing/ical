{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The Go library go-ical.
module ICal.Interop.GoIcal
  ( goIcalImplementation,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path

goIcalImplementation :: Implementation
goIcalImplementation =
  Implementation
    { implementationEchoProgram = [relfile|go-ical-echo|],
      implementationExclusions = goIcalExclusions,
      implementationRepairOutput = id
    }

goIcalExclusions :: [Exclusion]
goIcalExclusions =
  [ -- go-ical refuses to render a VEVENT with more than one RRULE, but
    -- RFC 5545 section 3.6.1 only says that RRULE SHOULD NOT occur more than
    -- once.
    --
    -- [RFC 5545 section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- ; The following is OPTIONAL,
    -- ; but SHOULD NOT occur more than once.
    -- ;
    -- rrule /
    -- @
    exclusion
      "more than one RRULE"
      (rejects (inEvent ["RRULE:FREQ=DAILY", "RRULE:FREQ=WEEKLY"]) :| [])
      (everywhere (\event -> event {eventRecurrenceRules = S.take 1 (eventRecurrenceRules event)}))
  ]
