{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The Java library biweekly.
module ICal.Interop.Biweekly
  ( biweeklyImplementation,
  )
where

import qualified Data.CaseInsensitive as CI
import qualified Data.Char as Char
import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Time as Time
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import ICal.Interop.Repair
import Path

biweeklyImplementation :: Implementation
biweeklyImplementation =
  Implementation
    { implementationEchoProgram = [relfile|biweekly-echo|],
      implementationExclusions = biweeklyExclusions,
      -- biweekly drops the VALUE that RFC 7986 requires on these.
      --
      -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
      --
      -- @
      -- To avoid this problem, this specification recommends that all
      -- properties not defined in [RFC5545] always include a "VALUE"
      -- parameter if the type is other than "TEXT".
      -- @
      implementationRepairOutput = withDroppedValueParameters [("REFRESH-INTERVAL", "DURATION"), ("SOURCE", "URI"), ("CONFERENCE", "URI")]
    }

biweeklyExclusions :: [Exclusion]
biweeklyExclusions =
  [ -- biweekly renders a repeated LINKREL as one with a list of values, which the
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
    -- biweekly renders a repeated parameter as one with a list of values,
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
    -- biweekly merges the occurrences of a repeated EMAIL into a list,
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
    -- biweekly holds the numbers of a duration as an int, and keeps a
    -- REFRESH-INTERVAL that it cannot hold as it was given, with the VALUE
    -- parameter that it drops from any other.
    exclusion
      "large numbers in a REFRESH-INTERVAL"
      (rendersInvalid (inCalendar ["REFRESH-INTERVAL;VALUE=DURATION:P2147483648D"]) :| [])
      (everywhere (\(RefreshInterval duration) -> RefreshInterval (withDurationNumbersAtMost int32Max int32Max duration))),
    -- biweekly drops the VALUE parameter of a RELATED-TO, which makes its
    -- value a UID.
    exclusion
      "RELATED-TO with a URI or a TEXT"
      ( changes (inEvent ["RELATED-TO;RELTYPE=CONCEPT;VALUE=URI:https://example.com/a"])
          :| [ changes (inEvent ["RELATED-TO;RELTYPE=REFID;VALUE=TEXT:a"])
             ]
      )
      ( withoutRelatives $ \case
          RelativeUID _ -> False
          RelativeURI _ -> True
          RelativeText _ -> True
      ),
    -- biweekly decodes the RFC 6868 escapes ^n, ^' and ^^ in parameter values
    -- when it parses, but does not encode them when it renders by default, so
    -- it refuses to render a parameter value with a newline or a double quote,
    -- and renders a caret as itself, which can start an escape.
    --
    -- [RFC 6868 section 3](https://datatracker.ietf.org/doc/html/rfc6868#section-3)
    --
    -- @
    -- o  formatted text line breaks are encoded into ^n (U+005E, U+006E)
    --
    -- o  the ^ character (U+005E) is encoded into ^^ (U+005E, U+005E)
    --
    -- o  the " character (U+0022) is encoded into ^' (U+005E, U+0027)
    -- @
    exclusion
      "characters that RFC 6868 escapes"
      ( changes (inEvent ["X-A;X-P=a^^nb:c"])
          :| [ rejects (inEvent ["ATTENDEE;CN=a^'b:mailto:a@example.com"]),
               rejects (inEvent ["ATTENDEE;CN=a^nb:mailto:a@example.com"]),
               rendersInvalid (inEvent ["ATTACH;FMTTYPE=a/b^^n:https://example.com/a"])
             ]
      )
      ( everywhere withoutCaretEscapedCharacters
          . everywhere (\(RegName name) -> RegName (CI.map (T.map withoutCaretEscape) name))
      ),
    -- biweekly converts a date-time whose TZID is empty, or names no VTIMEZONE
    -- case-sensitively, to UTC as if it were in the time zone of the machine
    -- it runs on, and keeps the TZID.
    -- RFC 5545 makes parameter values case-insensitive.
    --
    -- [RFC 5545 section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values and property parameter values are case-insensitive.  However,
    -- all other property values are case-sensitive, unless otherwise
    -- stated.
    -- @
    exclusion
      "time zone identifiers that are empty or differ in case"
      ( rendersInvalid
          ( withTimeZone
              [ "TZID:",
                "BEGIN:STANDARD",
                "DTSTART:19671029T020000",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=:20200101T120000"]
          )
          :| [ rendersInvalid
                 ( withTimeZone
                     [ "BEGIN:STANDARD",
                       "DTSTART:19671029T020000",
                       "TZOFFSETFROM:-0400",
                       "TZOFFSETTO:-0500",
                       "END:STANDARD"
                     ]
                     ["DTSTART;TZID=TEST:20200101T120000"]
                 )
             ]
      )
      ( withExactTimeZoneIdentifierParams
          . withPlainTimeZoneIdentifiers (\identifier -> not (T.null identifier || T.any isCaretEscaped identifier))
      ),
    -- biweekly renders GEO numbers with at most six decimals, and groups the
    -- digits of numbers from 1000 on with commas.
    exclusion
      "GEO numbers with more than six decimals or from 1000 on"
      ( changes (inEvent ["GEO:1.12345678;2.0"])
          :| [ rendersInvalid (inEvent ["GEO:1;1000.5"])
             ]
      )
      (everywhere (\(GeographicPosition latitude longitude) -> GeographicPosition (geographicNumber latitude) (geographicNumber longitude))),
    -- biweekly renders a REQUEST-STATUS without exception data with an empty
    -- one.
    exclusion
      "a REQUEST-STATUS without exception data"
      (changes (inEvent ["REQUEST-STATUS:2.0;Success"]) :| [])
      (everywhere (\requestStatus -> requestStatus {requestStatusExceptionData = Just (fromMaybe T.empty (requestStatusExceptionData requestStatus))})),
    -- biweekly drops an INTERVAL or a COUNT that does not fit in a signed
    -- 32-bit integer.
    exclusion
      "large COUNTs and INTERVALs"
      ( changes (inEvent ["RRULE:FREQ=DAILY;COUNT=2147483648"])
          :| [ changes (inEvent ["RRULE:FREQ=DAILY;INTERVAL=2147483648"])
             ]
      )
      (withIntervalsAndCountsAtMost int32Max int32Max),
    -- biweekly drops the seconds of a UTC offset.
    exclusion
      "the seconds of UTC offsets"
      (changes (inObservance ["TZOFFSETFROM:-040030"]) :| [])
      (everywhere (\(UTCOffset offset) -> UTCOffset (offset - offset `rem` 60))),
    -- biweekly drops the VALUE=URI that RFC 7986 requires on an IMAGE with a
    -- URI.
    --
    -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
    --
    -- @
    -- To avoid this problem, this specification recommends that all
    -- properties not defined in [RFC5545] always include a "VALUE"
    -- parameter if the type is other than "TEXT".
    -- @
    exclusion
      "IMAGEs with a URI"
      (rendersInvalid (inEvent ["IMAGE;VALUE=URI:https://example.com/a.png"]) :| [])
      (everywhere (filter (isRight . imageContents) :: [Image] -> [Image])),
    -- biweekly escapes semicolons and commas in the URI of a URL, SOURCE or
    -- TZURL as if it were text.
    exclusion
      "separators in URIs"
      ( rendersInvalid (inEvent ["URL:https://example.com/a,b"])
          :| [ rendersInvalid (inCalendar ["SOURCE;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inTimeZone ["TZURL:https://example.com/a,b"])
             ]
      )
      ( everywhere (\(URL uri) -> URL (withoutTextSpecials uri))
          . everywhere (\(Source uri) -> Source (withoutTextSpecials uri))
          . everywhere (\(TimeZoneURL uri) -> TimeZoneURL (withoutTextSpecials uri))
          . everywhere (\c -> c {conferenceURI = withoutTextSpecials (conferenceURI c)})
      ),
    -- biweekly iterates over the onsets of every observance, from its start up
    -- to the present and to each date-time in that time zone, when it parses a
    -- calendar.
    -- It keeps all of them, so it runs out of memory on a rule that recurs
    -- often enough.
    -- It steps through a rule more frequent than daily at least day by day,
    -- whatever its INTERVAL, which takes longer than the timeout for a time
    -- zone with a few dozen of those.
    exclusion
      "observance rules more frequent than daily"
      (runsAway (inObservance ["RRULE:FREQ=SECONDLY"]) :| [])
      (mapObservanceRules atMostDaily),
    -- biweekly fails an assertion when the year overflows while it iterates
    -- over the onsets of an observance, which an INTERVAL of more than about
    -- 10^8 makes it do.
    exclusion
      "large INTERVALs in observances"
      (crashes (inObservance ["RRULE:FREQ=MONTHLY;INTERVAL=2147483647"]) :| [])
      (mapObservanceRules (everywhere (\(Interval i) -> Interval (min 100000000 i)))),
    -- biweekly runs out of memory on a VTIMEZONE with some observances that
    -- repeat weekly at a BYSETPOS among several times of day, such as
    -- FREQ=WEEKLY;BYHOUR=1,23;BYSETPOS=-1.
    exclusion
      "weekly observance rules with BYSETPOS"
      (runsAway (inObservance ["RRULE:FREQ=WEEKLY;BYHOUR=1,23;BYSETPOS=-1"]) :| [])
      (mapObservanceRules withoutWeeklySetPositions),
    -- biweekly renders a date-time in some of the hours after a transition
    -- between standard and daylight time an hour earlier, even when both have
    -- the same offset.
    exclusion
      "transitions between standard and daylight time"
      ( changes
          ( withTimeZone
              [ "BEGIN:STANDARD",
                "DTSTART:20000101T000000",
                "TZOFFSETFROM:-0500",
                "TZOFFSETTO:-0500",
                "END:STANDARD",
                "BEGIN:DAYLIGHT",
                "DTSTART:20100601T053342",
                "TZOFFSETFROM:-0500",
                "TZOFFSETTO:-0500",
                "END:DAYLIGHT"
              ]
              ["DTSTART;TZID=Test:20100601T131500"]
          )
          :| []
      )
      (mapReferencedTimeZones withoutDaylightTime),
    -- biweekly drops the TZID of an EXDATE in a time zone observance, and
    -- renders a DATE in one as a DATE-TIME.
    exclusion
      "time zone identifiers and dates in an EXDATE in an observance"
      ( changes (inObservance ["EXDATE;TZID=Test:19671029T020000"])
          :| [ rendersInvalid (inObservance ["EXDATE;VALUE=DATE:19671029"])
             ]
      )
      ( mapObservanceExceptions $ \case
          ExceptionDateTimesDates _ -> []
          ExceptionDateTimes dateTimes -> [withFloatingObservanceException (ExceptionDateTimes dateTimes)]
      ),
    -- biweekly renders a date-time at a leap second as the second after it.
    exclusion
      "leap seconds"
      (changes (inEvent ["DTEND:19970630T235960Z"]) :| [])
      withoutLeapSeconds,
    -- biweekly renders the year of a DTSTART or an RDATE in an observance
    -- without leading zeros.
    exclusion
      "observances before the year 1000"
      ( rendersInvalid (inObservance ["DTSTART:04450101T020000"])
          :| [ rendersInvalid (inObservance ["RDATE:04450101T020000"])
             ]
      )
      (\calendar -> calendar {calendarTimeZones = withDays (max (Time.fromGregorian 1000 1 1)) (calendarTimeZones calendar)}),
    -- biweekly holds date-times as a java.util.Date, by way of a calendar that
    -- is Julian before the cutover to the Gregorian one, and that has no year
    -- 0, so it changes the days that these do not have.
    exclusion
      "the year 0 and the days that the Gregorian cutover skipped"
      ( changes (inEvent ["DTSTART:15821010T000000Z"])
          :| [ changes (inEvent ["DTSTART:00000101T000000Z"])
             ]
      )
      ( withoutGregorianCutover
          . withoutYearZero
      ),
    -- biweekly renders all values of an RDATE or EXDATE as floating if one of
    -- them is.
    --
    -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
    -- @
    --
    -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
    --
    -- @
    -- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
    -- @
    exclusion
      "floating values and values in UTC in one RDATE or EXDATE"
      ( changes (inEvent ["RDATE;VALUE=PERIOD:20200102T100000/PT1H,20200103T100000Z/PT1H"])
          :| [ changes (inEvent ["RDATE:20200102T100000,20200103T100000Z"]),
               changes (inEvent ["EXDATE:20200102T100000,20200103T100000Z"])
             ]
      )
      ( everywhere withOneFormPerRDate
          . everywhere withOneFormPerExDate
      ),
    -- biweekly renders a VERSION that is no version number as a second one,
    -- after the VERSION that it supports.
    exclusion
      "versions that are no version numbers"
      (rendersInvalid (T.replace "VERSION:2.0" "VERSION:a;2.0" (inEvent [])) :| [])
      (\calendar -> if hasVersionNumbers (calendarVersion calendar) then calendar else calendar {calendarVersion = version20})
  ]

hasVersionNumbers :: Version -> Bool
hasVersionNumbers version =
  let isNumber t = not (T.null t) && T.all (\c -> Char.isDigit c || c == '.') t
   in versionMaximum version == versionMaximum version20
        && maybe True (isNumber . unVersionIdentifier) (versionMinimum version)

withoutCaretEscapedCharacters :: ParamValue -> ParamValue
withoutCaretEscapedCharacters = \case
  ParamValueUnquoted ci -> ParamValueUnquoted (CI.map (T.map withoutCaretEscape) ci)
  ParamValueQuoted t -> ParamValueQuoted (T.map withoutCaretEscape t)

isCaretEscaped :: Char -> Bool
isCaretEscaped c = c == '\n' || c == '"' || c == '^'

geographicNumber :: Double -> Double
geographicNumber d =
  if abs d < 1000
    then roundToMicro d
    else 0

withoutTextSpecials :: URI -> URI
withoutTextSpecials uri =
  if T.any (`elem` [';', ',']) (renderURI uri)
    then fromMaybe uri (parseURI "http://example.com")
    else uri

withoutCaretEscape :: Char -> Char
withoutCaretEscape c = if isCaretEscaped c then 'x' else c

-- | Makes every observance a standard one, in a time zone that has both kinds.
withoutDaylightTime :: TimeZone -> TimeZone
withoutDaylightTime timeZone =
  let isStandard :: TimeZoneObservance -> Bool
      isStandard = \case
        TimeZoneObservanceStandard _ -> True
        TimeZoneObservanceDaylight _ -> False
      asStandard :: TimeZoneObservance -> TimeZoneObservance
      asStandard = \case
        TimeZoneObservanceStandard standard -> TimeZoneObservanceStandard standard
        TimeZoneObservanceDaylight (Daylight observance) -> TimeZoneObservanceStandard (Standard observance)
   in if any isStandard (timeZoneObservances timeZone)
        then timeZone {timeZoneObservances = S.map asStandard (timeZoneObservances timeZone)}
        else timeZone

atMostDaily :: RecurrenceRule -> RecurrenceRule
atMostDaily rule = case recurrenceRuleFrequency rule of
  FrequencySecondly -> (withoutByParts rule) {recurrenceRuleFrequency = FrequencyDaily}
  FrequencyMinutely -> (withoutByParts rule) {recurrenceRuleFrequency = FrequencyDaily}
  FrequencyHourly -> (withoutByParts rule) {recurrenceRuleFrequency = FrequencyDaily}
  FrequencyDaily -> rule
  FrequencyWeekly -> rule
  FrequencyMonthly -> rule
  FrequencyYearly -> rule

withoutWeeklySetPositions :: RecurrenceRule -> RecurrenceRule
withoutWeeklySetPositions rule = case recurrenceRuleFrequency rule of
  FrequencyWeekly -> rule {recurrenceRuleBySetPos = S.empty}
  FrequencySecondly -> rule
  FrequencyMinutely -> rule
  FrequencyHourly -> rule
  FrequencyDaily -> rule
  FrequencyMonthly -> rule
  FrequencyYearly -> rule
