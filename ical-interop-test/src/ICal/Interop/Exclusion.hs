{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The bugs of an implementation, and how the generated calendars avoid them.
module ICal.Interop.Exclusion
  ( Exclusion (..),
    exclusion,
    ExclusionExample (..),
    Symptom (..),
    observedAs,
    changes,
    rejects,
    crashes,
    timesOut,
    runsAway,
    rendersInvalid,
    rendersUnstably,
    avoidAll,
    eachWithoutIt,
    inCalendar,
    inEvent,
    inTodo,
    inJournal,
    inFreeBusy,
    inAlarm,
    inTimeZone,
    inObservance,
    withTimeZone,
  )
where

import Data.Functor.Identity (runIdentity)
import Data.List (inits, tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import ICal
import ICal.Component.Gen (withDistinctLanguages, withFittingAlarms)
import ICal.Interop.Everywhere
import qualified Network.URI as Network

-- | A bug that an implementation has, or a limit, and what keeps the
-- generated calendars clear of it.
data Exclusion = Exclusion
  { exclusionName :: !String,
    -- | Calendars that the implementation does not round-trip because of the
    -- bug, so that the tests notice when a new version of it no longer has
    -- the bug.
    exclusionExamples :: !(NonEmpty ExclusionExample),
    exclusionAvoid :: !(Calendar -> Calendar)
  }

exclusion :: String -> NonEmpty ExclusionExample -> (Calendar -> Calendar) -> Exclusion
exclusion = Exclusion

-- | A calendar that triggers a bug.
--
-- The symptom tells the bug from any other failure, such as a timeout on a
-- busy machine, which would hide that a new version no longer has the bug.
data ExclusionExample = ExclusionExample
  { exclusionExampleSymptom :: !Symptom,
    exclusionExampleCalendar :: !Text
  }

-- | What an implementation does with a calendar that it does not round-trip.
data Symptom
  = -- | It renders a calendar that means something else.
    SymptomChanges
  | -- | It reports that it cannot parse or render the calendar.
    SymptomRejects
  | -- | It stops without a response.
    SymptomCrashes
  | -- | It takes too long to respond.
    SymptomTimesOut
  | -- | It keeps using more memory without an end.
    -- Whether it runs out of memory or out of time first depends on how busy
    -- the machine is.
    SymptomRunsAway
  | -- | It renders something that we cannot parse.
    SymptomRendersInvalid
  | -- | It fails on what it rendered, or renders that in another way.
    SymptomRendersUnstably
  deriving (Show, Eq)

-- | What a single run can show of a symptom.
observedAs :: Symptom -> NonEmpty Symptom
observedAs = \case
  SymptomChanges -> SymptomChanges :| []
  SymptomRejects -> SymptomRejects :| []
  SymptomCrashes -> SymptomCrashes :| []
  SymptomTimesOut -> SymptomTimesOut :| []
  SymptomRunsAway -> SymptomCrashes :| [SymptomTimesOut]
  SymptomRendersInvalid -> SymptomRendersInvalid :| []
  SymptomRendersUnstably -> SymptomRendersUnstably :| []

changes :: Text -> ExclusionExample
changes = ExclusionExample SymptomChanges

rejects :: Text -> ExclusionExample
rejects = ExclusionExample SymptomRejects

crashes :: Text -> ExclusionExample
crashes = ExclusionExample SymptomCrashes

timesOut :: Text -> ExclusionExample
timesOut = ExclusionExample SymptomTimesOut

runsAway :: Text -> ExclusionExample
runsAway = ExclusionExample SymptomRunsAway

rendersInvalid :: Text -> ExclusionExample
rendersInvalid = ExclusionExample SymptomRendersInvalid

rendersUnstably :: Text -> ExclusionExample
rendersUnstably = ExclusionExample SymptomRendersUnstably

-- | Applies the last exclusion first.
--
-- An exclusion that changes parameter values can give two names or
-- descriptions the same language, which only one of them can keep.
-- One that changes URIs can take away the anchor of an XML-REFERENCE, which is
-- not valid without one.
-- One that changes date-times can move an end to its start, which is not valid
-- either.
-- Without that end, an alarm that is relative to it does not fit any more.
avoidAll :: [Exclusion] -> Calendar -> Calendar
avoidAll exclusions = endsAfterStarts . everywhere withAnchor . withDistinctLanguages . foldr ((.) . exclusionAvoid) id exclusions

endsAfterStarts :: Calendar -> Calendar
endsAfterStarts = withFittingAlarms . runIdentity . omitCalendarEndsNotLater (const (pure ()))

withAnchor :: XMLReference -> XMLReference
withAnchor (XMLReference uri) =
  XMLReference (if hasAnchor uri then uri else URI ((unURI uri) {Network.uriFragment = "#a"}))

-- | Each exclusion with all of the others.
eachWithoutIt :: [Exclusion] -> [(Exclusion, [Exclusion])]
eachWithoutIt exclusions =
  [ (this, concat [before, after])
  | (before, this : after) <- zip (inits exclusions) (tails exclusions)
  ]

-- | A calendar with these properties, and an event because a calendar needs a
-- component.
inCalendar :: [Text] -> Text
inCalendar properties = calendarWith (concat [properties, event []])

inEvent :: [Text] -> Text
inEvent = calendarWith . event

inTodo :: [Text] -> Text
inTodo properties = calendarWith (component "VTODO" (concat [requiredProperties, properties]))

inJournal :: [Text] -> Text
inJournal properties = calendarWith (component "VJOURNAL" (concat [requiredProperties, properties]))

inFreeBusy :: [Text] -> Text
inFreeBusy properties = calendarWith (component "VFREEBUSY" (concat [requiredProperties, properties]))

inAlarm :: [Text] -> Text
inAlarm = inEvent . component "VALARM"

-- | A time zone with these properties or components, and an observance.
inTimeZone :: [Text] -> Text
inTimeZone contents =
  withTimeZone
    (concat [contents, observance []])
    ["DTSTART;TZID=Test:20200101T120000"]

-- | A time zone with an observance with these properties, and an event in it.
inObservance :: [Text] -> Text
inObservance properties =
  withTimeZone
    (observance properties)
    ["DTSTART;TZID=Test:20200101T120000"]

-- | An event with the second properties, and a time zone with the first.
withTimeZone :: [Text] -> [Text] -> Text
withTimeZone timeZone properties =
  calendarWith
    ( concat
        [ component "VTIMEZONE" (withDefault "TZID" ":Test" timeZone),
          event properties
        ]
    )

event :: [Text] -> [Text]
event properties =
  component "VEVENT" (concat [requiredProperties, withDefault "DTSTART" ":19960918T143000Z" properties])

observance :: [Text] -> [Text]
observance =
  component "STANDARD"
    . withDefault "DTSTART" ":19671029T020000"
    . withDefault "TZOFFSETFROM" ":-0400"
    . withDefault "TZOFFSETTO" ":-0500"

requiredProperties :: [Text]
requiredProperties = ["UID:0", "DTSTAMP:19960704T120000Z"]

withDefault :: Text -> Text -> [Text] -> [Text]
withDefault name value properties =
  if any (T.isPrefixOf name) properties
    then properties
    else T.concat [name, value] : properties

component :: Text -> [Text] -> [Text]
component name contents =
  concat [[T.concat ["BEGIN:", name]], contents, [T.concat ["END:", name]]]

calendarWith :: [Text] -> Text
calendarWith contents =
  T.concat
    ( map
        (`T.append` "\r\n")
        (component "VCALENDAR" (concat [["PRODID:-//Example//Example//EN", "VERSION:2.0"], contents]))
    )
