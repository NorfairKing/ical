{-# LANGUAGE OverloadedStrings #-}

-- | The bugs of an implementation, and how the generated calendars avoid them.
module ICal.Interop.Exclusion
  ( Exclusion (..),
    exclusion,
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

import Data.List (inits, tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import ICal

-- | A bug that an implementation has, or a limit, and what keeps the
-- generated calendars clear of it.
data Exclusion = Exclusion
  { exclusionName :: !String,
    -- | Calendars that the implementation does not round-trip because of the
    -- bug, so that the tests notice when a new version of it no longer has
    -- the bug.
    exclusionExamples :: !(NonEmpty Text),
    exclusionAvoid :: !(Calendar -> Calendar)
  }

exclusion :: String -> NonEmpty Text -> (Calendar -> Calendar) -> Exclusion
exclusion = Exclusion

-- | Applies the last exclusion first.
avoidAll :: [Exclusion] -> Calendar -> Calendar
avoidAll = foldr ((.) . exclusionAvoid) id

-- | Each exclusion with all of the others.
eachWithoutIt :: [Exclusion] -> [(Exclusion, [Exclusion])]
eachWithoutIt exclusions =
  [ (this, concat [before, after])
  | (before, this : after) <- zip (inits exclusions) (tails exclusions)
  ]

-- | A calendar with these properties, and an event because a calendar needs a
-- component.
inCalendar :: [Text] -> Text
inCalendar properties = calendarWith (concat [properties, component "VEVENT" requiredProperties])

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
