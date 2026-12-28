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
  [ -- The module escapes the semicolons that separate the parts of a
    -- REQUEST-STATUS.
    exclusion
      "REQUEST-STATUS"
      (rendersInvalid (inEvent ["REQUEST-STATUS:2.0;Success"]) :| [])
      (everywhere (const S.empty :: Set RequestStatus -> Set RequestStatus))
  ]
