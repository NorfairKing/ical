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
import ICal.Interop.Avoid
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
  [ -- go-ical renders a repeated LINKREL as one with a list of values, which the
    -- grammar does not allow.
    --
    -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- 1*(";" linkrelparam)
    -- @
    exclusion
      "more than one LINKREL"
      (rendersInvalid (inEvent ["LINK;LINKREL=\"https://example.com/a\";LINKREL=\"https://example.com/b\";VALUE=URI:https://example.com/c"]) :| [])
      withOneLinkRelation,
    -- go-ical refuses to render a VEVENT with more than one RRULE, but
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
      (everywhere (\event -> event {eventRecurrenceRules = S.take 1 (eventRecurrenceRules event)})),
    -- go-ical refuses to render a VTODO with a DURATION but no DTSTART.
    --
    -- [RFC 10051 section 11.1](https://datatracker.ietf.org/doc/html/rfc10051#section-11.1)
    --
    -- @
    -- Note: This allows a "VTODO" calendar component to only have a
    -- "DURATION" property.
    -- @
    exclusion
      "a DURATION without a DTSTART in a VTODO"
      (rejects (inTodo ["DURATION:PT1H"]) :| [])
      ( everywhere
          ( \todo -> case (todoDateTimeStart todo, todoDateTimeDueDuration todo) of
              (Nothing, Just (Right _)) -> todo {todoDateTimeDueDuration = Nothing}
              _ -> todo
          )
      )
  ]
