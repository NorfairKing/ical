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
  [ -- The module renders a repeated LINKREL as one with a list of values, which the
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
    -- The module escapes the semicolons that separate the parts of a
    -- REQUEST-STATUS.
    exclusion
      "REQUEST-STATUS"
      (rendersInvalid (inEvent ["REQUEST-STATUS:2.0;Success"]) :| [])
      (everywhere (const S.empty :: Set RequestStatus -> Set RequestStatus))
  ]
