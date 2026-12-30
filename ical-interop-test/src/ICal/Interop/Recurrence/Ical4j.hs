{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The Java library ical4j.
module ICal.Interop.Recurrence.Ical4j
  ( ical4jExpander,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import ICal
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import ICal.Interop.Recurrence (Expander (..))
import ICal.Interop.Recurrence.Avoid
import ICal.Interop.Recurrence.ZonedAvoid
import Path

ical4jExpander :: Expander
ical4jExpander =
  Expander
    { expanderProgram = [relfile|ical4j-expand|],
      expanderExclusions = ical4jExclusions
    }

ical4jExclusions :: [Exclusion]
ical4jExclusions =
  [ exclusion
      "a COUNT of zero"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=DAILY;COUNT=0"]) :| [])
      (everywhere (\(Count c) -> Count (max 1 c))),
    -- ical4j takes every month.
    --
    -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Similarly, if the BYMINUTE, BYHOUR, BYDAY,
    -- BYMONTHDAY, or BYMONTH rule part were missing, the appropriate
    -- minute, hour, day, or month would have been retrieved from the
    -- "DTSTART" property.
    -- @
    exclusion
      "days of the month without months"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYMONTHDAY=1"]) :| [])
      (everywhere withMonthsOfMonthDays),
    exclusion
      "days of the year in days of the month"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYMONTHDAY=1;BYYEARDAY=1,338"]) :| [])
      ( everywhere
          ( \rule ->
              if S.null (recurrenceRuleByYearDay rule)
                then rule
                else rule {recurrenceRuleByMonthDay = S.empty}
          )
      ),
    exclusion
      "an INTERVAL of years with weeks"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;INTERVAL=2;BYDAY=MO,TU,WE,TH,FR,SA,SU;BYWEEKNO=1;WKST=TU"]) :| [])
      ( everywhere
          ( \rule ->
              if S.null (recurrenceRuleByWeekNo rule)
                then rule
                else rule {recurrenceRuleInterval = Interval 1}
          )
      ),
    exclusion
      "weeks with other limits"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYDAY=MO,TU,WE,TH,FR,SA,SU;BYMONTHDAY=1;BYWEEKNO=2"]) :| [])
      (everywhere withoutLimitsOnWeekNumbers),
    exclusion
      "days from the end of the year in rules of less than a day"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=HOURLY;INTERVAL=24;BYYEARDAY=-324"]) :| [])
      ( everywhere
          ( \rule ->
              if recurrenceRuleFrequency rule == FrequencyYearly
                then rule
                else rule {recurrenceRuleByYearDay = S.map (ByYearDay . abs . unByYearDay) (recurrenceRuleByYearDay rule)}
          )
      ),
    exclusion
      "leap seconds"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=DAILY;BYSECOND=0,60"]) :| [])
      (everywhere (\(BySecond s) -> BySecond (min 59 s))),
    -- ical4j lists the onsets until about the current date, and does not apply
    -- the rules between then and the change.
    exclusion
      "time zones whose rules will change"
      ( changes
          ( withTimeZone
              [ "BEGIN:DAYLIGHT",
                "DTSTART:19700405T020000",
                "RRULE:FREQ=YEARLY;UNTIL=20900402T070000Z;BYMONTH=4;BYDAY=1SU",
                "TZOFFSETFROM:-0500",
                "TZOFFSETTO:-0400",
                "END:DAYLIGHT",
                "BEGIN:DAYLIGHT",
                "DTSTART:20910311T020000",
                "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU",
                "TZOFFSETFROM:-0500",
                "TZOFFSETTO:-0400",
                "END:DAYLIGHT",
                "BEGIN:STANDARD",
                "DTSTART:19701025T020000",
                "RRULE:FREQ=YEARLY;UNTIL=20901029T060000Z;BYMONTH=10;BYDAY=-1SU",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:STANDARD",
                "BEGIN:STANDARD",
                "DTSTART:20911104T020000",
                "RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=Test:20890701T120000", "RRULE:FREQ=DAILY"]
          )
          :| []
      )
      (withoutChangeOfRulesAfter 2025),
    gapStartExclusion
  ]
