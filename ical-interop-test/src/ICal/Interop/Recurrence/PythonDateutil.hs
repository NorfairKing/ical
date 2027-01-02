{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Python's dateutil, which Python's icalendar and vobject use.
module ICal.Interop.Recurrence.PythonDateutil
  ( pythonDateutilExpander,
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

pythonDateutilExpander :: Expander
pythonDateutilExpander =
  Expander
    { expanderProgram = [relfile|python-dateutil-expand|],
      expanderExclusions = pythonDateutilExclusions
    }

pythonDateutilExclusions :: [Exclusion]
pythonDateutilExclusions =
  [ -- dateutil takes the whole week.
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
      "weeks without days"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYWEEKNO=20"]) :| [])
      (everywhere withDaysOfWeekNumbers),
    -- dateutil looks for the 32nd Friday of a month beyond the end of its
    -- table of days.
    -- The grammar allows numbers up to 53 whatever the frequency.
    --
    -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    --     ordwk       = 1*2DIGIT       ;1 to 53
    -- @
    --
    -- This has to come before the exclusion that writes out the months, because
    -- the last exclusion applies first, and with months a number counts within
    -- a month.
    exclusion
      "days with a number that no month has"
      ( rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;BYDAY=1MO,32FR"])
          :| [ rejects (inEvent ["DTSTART;VALUE=DATE:19531104", "RRULE:FREQ=YEARLY;BYDAY=44WE;BYMONTHDAY=4"]),
               rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYDAY=1MO,39WE;BYMONTHDAY=1;BYMONTH=1,2,3,4,5,6,7,8,9,10,11,12"])
             ]
      )
      (everywhere withByDayNumbersInMonth),
    -- dateutil takes every month.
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
    -- dateutil takes the days of a week by the calendar year that they are in,
    -- also when most of the week is in another year.
    -- So with an INTERVAL or a BYSETPOS, it takes the days around New Year with
    -- another year than the one that the week is numbered in.
    -- It also computes the number of the last week of the previous year with
    -- the length of this year, and does not recognise the first week of the
    -- next year by its negative number.
    exclusion
      "weeks around New Year"
      ( changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYWEEKNO=53"])
          :| [ changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYWEEKNO=-52"]),
               changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;INTERVAL=2;BYWEEKNO=-1"]),
               changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYWEEKNO=-1;BYSETPOS=1"])
             ]
      )
      (everywhere withoutWeeksAroundNewYear),
    -- dateutil gives only the instances that both the days with a number and
    -- the days without one select, but the days are a list of alternatives.
    --
    -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYDAY rule part specifies a COMMA-separated list of days of
    -- the week;
    -- @
    exclusion
      "days with and without a number"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;BYDAY=MO,-1MO"]) :| [])
      ( everywhere
          ( \rule ->
              let withoutNumber = S.filter (not . isNumericByDay) (recurrenceRuleByDay rule)
               in if S.null withoutNumber
                    then rule
                    else rule {recurrenceRuleByDay = withoutNumber}
          )
      ),
    -- dateutil starts the first week of a weekly rule at the DTSTART, so it
    -- counts the positions from there.
    --
    -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- A set of recurrence instances starts at the beginning of the
    -- interval defined by the FREQ rule part.
    -- @
    exclusion
      "positions from the start of a week"
      (changes (inEvent ["DTSTART:20010102T000000Z", "RRULE:FREQ=WEEKLY;BYDAY=MO,TU,WE;BYSETPOS=2"]) :| [])
      ( everywhere
          ( \rule ->
              if recurrenceRuleFrequency rule == FrequencyWeekly
                then rule {recurrenceRuleBySetPos = S.map (BySetPos . negate . abs . unBySetPos) (recurrenceRuleBySetPos rule)}
                else rule
          )
      ),
    -- dateutil rejects the second 60, but the grammar allows it.
    --
    -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    --     seconds     = 1*2DIGIT       ;0 to 60
    -- @
    exclusion
      "leap seconds"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=DAILY;BYSECOND=0,60"]) :| [])
      (everywhere (\(BySecond s) -> BySecond (min 59 s))),
    gapExclusion,
    -- dateutil compares the UNTIL, in UTC, to the local times of the onsets.
    exclusion
      "the UNTIL of an observance"
      ( changes
          ( withTimeZone
              [ "BEGIN:STANDARD",
                "DTSTART:20000101T030000",
                "TZOFFSETFROM:+0200",
                "TZOFFSETTO:+0100",
                "END:STANDARD",
                "BEGIN:DAYLIGHT",
                "DTSTART:20010401T020000",
                "RRULE:FREQ=YEARLY;UNTIL=20020401T010000Z;BYMONTH=4;BYMONTHDAY=1",
                "TZOFFSETFROM:+0100",
                "TZOFFSETTO:+0200",
                "END:DAYLIGHT",
                "BEGIN:STANDARD",
                "DTSTART:20011001T030000",
                "RRULE:FREQ=YEARLY;UNTIL=20021001T010000Z;BYMONTH=10;BYMONTHDAY=1",
                "TZOFFSETFROM:+0200",
                "TZOFFSETTO:+0100",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=Test:20020701T120000", "RRULE:FREQ=DAILY"]
          )
          :| []
      )
      withLaterUntilOfObservances
  ]
