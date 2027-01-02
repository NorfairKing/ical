{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The Go module github.com/arran4/golang-ical.
module ICal.Interop.GolangIcal
  ( golangIcalImplementation,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Text as T
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path

golangIcalImplementation :: Implementation
golangIcalImplementation =
  Implementation
    { implementationEchoProgram = [relfile|golang-ical-echo|],
      implementationExclusions = golangIcalExclusions,
      implementationRepairOutput = id
    }

golangIcalExclusions :: [Exclusion]
golangIcalExclusions =
  [ -- The module escapes the semicolon between two versions, as if it were in a
    -- TEXT.
    exclusion
      "two versions"
      (rendersInvalid (T.replace "VERSION:2.0" "VERSION:1.0;2.0" (inEvent [])) :| [])
      withoutMinimumVersion,
    -- The module renders a repeated LINKREL as one with a list of values, which the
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
    -- The module renders a repeated parameter as one with a list of values,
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
    -- golang-ical merges the occurrences of a repeated EMAIL into a list,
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
    -- The module escapes the semicolons that separate the parts of a
    -- REQUEST-STATUS.
    exclusion
      "REQUEST-STATUS"
      (rendersInvalid (inEvent ["REQUEST-STATUS:2.0;Success"]) :| [])
      (everywhere (const S.empty :: Set RequestStatus -> Set RequestStatus))
  ]
