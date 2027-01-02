{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The Go library go-ical.
module ICal.Interop.GoIcal
  ( goIcalImplementation,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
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
  [ -- go-ical refuses to render any component other than a VALARM in a VEVENT
    -- or a VTODO, and any component at all in a VJOURNAL or a VFREEBUSY.
    --
    -- [RFC 9073 section 4](https://datatracker.ietf.org/doc/html/rfc9073#section-4)
    --
    -- @
    -- eventc     = "BEGIN" ":" "VEVENT" CRLF
    --              eventprop *alarmc *participantc *locationc *resourcec
    --              "END" ":" "VEVENT" CRLF
    -- @
    exclusion
      "components in a VEVENT, VTODO, VJOURNAL or VFREEBUSY"
      ( rejects (inEvent ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"])
          :| [ rejects (inTodo ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"]),
               rejects (inJournal ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"]),
               rejects (inFreeBusy ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"])
             ]
      )
      (mapExtensionComponents (const M.empty)),
    -- go-ical renders a repeated LINKREL as one with a list of values, which the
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
    -- go-ical renders a repeated parameter as one with a list of values,
    -- but the two are not the same.
    --
    -- [RFC 5545 section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
    --
    -- @
    -- x-prop = x-name *(";" icalparameter) ":" value CRLF
    -- @
    exclusion
      "repeated parameters of unknown properties"
      (changes (inEvent ["X-A;X-P=a;X-P=b:c"]) :| [])
      withOneOccurrencePerOtherParameter,
    -- go-ical merges the occurrences of a repeated EMAIL into a list,
    -- but each has one value.
    --
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- emailparam = "EMAIL" "=" param-value
    -- @
    exclusion
      "more than one EMAIL"
      (rendersInvalid (inEvent ["ATTENDEE;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"]) :| [rendersInvalid (inEvent ["ORGANIZER;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"])])
      withOneEmailPerCalendarUser,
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
