{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Python's icalendar library.
module ICal.Interop.Python
  ( pythonImplementation,
  )
where

import qualified Data.ByteString as SB
import qualified Data.CaseInsensitive as CI
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path

pythonImplementation :: Implementation
pythonImplementation =
  Implementation
    { implementationEchoProgram = [relfile|python-echo|],
      implementationExclusions = icalendarExclusions,
      implementationRepairOutput = id
    }

icalendarExclusions :: [Exclusion]
icalendarExclusions =
  [ -- icalendar escapes the semicolon between two versions, as if it were in a
    -- TEXT.
    exclusion
      "two versions"
      (rendersInvalid (T.replace "VERSION:2.0" "VERSION:1.0;2.0" (inEvent [])) :| [])
      withoutMinimumVersion,
    -- icalendar rejects a list of values in a property that it does not know.
    exclusion
      "more than one value of an unknown property"
      ( rejects (inEvent ["X-A;VALUE=DATE:20200101,20200102"])
          :| [ rejects (inEvent ["X-A;VALUE=DATE-TIME:20200101T000000Z,20200102T000000Z"]),
               rejects (inEvent ["X-A;VALUE=DURATION:PT1H,PT2H"]),
               rejects (inEvent ["X-A;VALUE=FLOAT:1.5,2.5"]),
               rejects (inEvent ["X-A;VALUE=INTEGER:1,2"]),
               rejects (inEvent ["X-A;VALUE=PERIOD:20200101T000000Z/PT1H,20200102T000000Z/PT1H"]),
               rejects (inEvent ["X-A;VALUE=TIME:100000,110000"])
             ]
      )
      (everywhere (withOneValuePerOtherProperty (const True))),
    -- icalendar keeps only the last LINKREL of a property, but the grammar allows more
    -- than one.
    --
    -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- 1*(";" linkrelparam)
    -- @
    exclusion
      "more than one LINKREL"
      (changes (inEvent ["LINK;LINKREL=\"https://example.com/a\";LINKREL=\"https://example.com/b\";VALUE=URI:https://example.com/c"]) :| [])
      withOneLinkRelation,
    -- icalendar keeps only the last occurrence of a parameter that is repeated,
    -- but the grammar allows more than one.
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
    -- icalendar keeps only the last occurrence of a repeated EMAIL, but no
    -- grammar limits how often it occurs.
    --
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- emailparam = "EMAIL" "=" param-value
    -- @
    exclusion
      "more than one EMAIL"
      (changes (inEvent ["ATTENDEE;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"]) :| [changes (inEvent ["ORGANIZER;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"])])
      withOneEmailPerCalendarUser,
    -- icalendar quotes every LINKREL, but the grammar only allows quotes around
    -- a URI.
    --
    -- [RFC 9253 section 6.1](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
    --
    -- @
    -- linkrelparam = "LINKREL" "="
    --                 (DQUOTE uri DQUOTE
    --                / iana-token)   ; Other IANA registered type
    -- @
    exclusion
      "a LINKREL that is not a URI"
      ( rendersInvalid (inEvent ["LINK;LINKREL=about;VALUE=URI:https://example.com/a"])
          :| [ rendersInvalid (inEvent ["X-A;LINKREL=about:a"])
             ]
      )
      ( everywhere
          ( \case
              LinkRelationURI uri -> LinkRelationURI uri
              LinkRelationToken _ -> LinkRelationURI "https://example.com/linkrel"
          )
          . everywhere (\p -> p {otherPropertyParameters = M.delete (parameterName (Proxy :: Proxy LinkRelation)) (otherPropertyParameters p)})
      ),
    -- dateutil, which icalendar uses for time zones, rejects a RELATED-TO,
    -- CONCEPT, LINK or REFID in a time zone or an observance.
    exclusion
      "relationships of time zones"
      ( rejects (inTimeZone ["RELATED-TO:a"])
          :| [ rejects (inTimeZone ["CONCEPT;VALUE=URI:https://example.com/a"]),
               rejects (inTimeZone ["LINK;LINKREL=\"https://example.com/r\";VALUE=URI:https://example.com/a"]),
               rejects (inTimeZone ["REFID:a"]),
               rejects (inObservance ["RELATED-TO:a"]),
               rejects (inObservance ["CONCEPT;VALUE=URI:https://example.com/a"]),
               rejects (inObservance ["LINK;LINKREL=\"https://example.com/r\";VALUE=URI:https://example.com/a"]),
               rejects (inObservance ["REFID:a"])
             ]
      )
      ( \calendar ->
          calendar
            { calendarTimeZones =
                ( everywhere (const S.empty :: Set RelatedTo -> Set RelatedTo)
                    . everywhere (const S.empty :: Set Concept -> Set Concept)
                    . everywhere (const S.empty :: Set Link -> Set Link)
                    . everywhere (const S.empty :: Set ReferenceIdentifier -> Set ReferenceIdentifier)
                )
                  (calendarTimeZones calendar)
            }
      ),
    -- icalendar escapes the semicolons that separate the parts of a
    -- REQUEST-STATUS.
    exclusion
      "REQUEST-STATUS"
      (rendersInvalid (inEvent ["REQUEST-STATUS:2.0;Success"]) :| [])
      (everywhere (const S.empty :: Set RequestStatus -> Set RequestStatus)),
    -- icalendar parses a property named N or ADR by the grammar that
    -- vCard gives it, in any component, but iCalendar defines no such
    -- property, so it is an iana-prop or x-prop whose value is TEXT by default.
    --
    -- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
    --
    -- @
    -- Value Type:  The default value type is TEXT.  The value type can be
    --    set to any value type.
    -- [...]
    -- iana-prop = iana-token *(";" icalparameter) ":" value CRLF
    -- @
    exclusion
      "properties named N and ADR"
      ( rejects (inEvent ["N:a"])
          :| [ rejects (inEvent ["ADR:a"])
             ]
      )
      (everywhere (\m -> M.withoutKeys m (S.fromList ["N", "ADR"]) :: Map ContentLineName (NonEmpty OtherProperty))),
    -- icalendar parses a value of the value type N, ADR or GEO by the grammar
    -- that vCard gives it, and rejects one that does not fit, but RFC 5545
    -- section 3.2.20 says to keep the value data of a value type that it
    -- does not define as it is.
    --
    -- [RFC 5545 section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- Applications MUST preserve the value data for x-name and iana-
    -- token values that they don't recognize without attempting to
    -- interpret or parse the value data.
    -- @
    exclusion
      "the value types N, ADR and GEO"
      ( rejects (inEvent ["X-A;VALUE=N:x"])
          :| [ rejects (inEvent ["X-A;VALUE=ADR:x"]),
               rejects (inEvent ["X-A;VALUE=GEO:x"])
             ]
      )
      (everywhere (withoutOtherPropertiesOfType (`elem` map (ValueDataTypeOther . ParamValueUnquoted) ["N", "ADR", "GEO"]))),
    -- icalendar renders a FLOAT or a GEO number of a magnitude from 1e16 on, or
    -- below 1e-4, with an exponent, which their grammars do not allow.
    exclusion
      "numbers with an exponent"
      ( rendersInvalid (inEvent ["X-A;VALUE=FLOAT:0.00001"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=FLOAT:10000000000000000.0"]),
               rendersInvalid (inEvent ["GEO:1;0.00001"])
             ]
      )
      ( everywhere (withFloatsBetween 1e-4 1e16)
          . everywhere (withGeographicPositionsBetween 1e-4 1e16)
      ),
    -- icalendar computes the end of a period of a start and a duration.
    exclusion
      "periods that end after the year 9999"
      (rejects (inEvent ["RDATE;VALUE=PERIOD:19810214T051007Z/P3000000D"]) :| [])
      withPeriodsEndingBeforeYear10000,
    -- icalendar holds a duration as a Python timedelta, which is shorter than
    -- a billion days, but the grammar bounds no duration.
    --
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- dur-week   = 1*DIGIT "W"
    -- dur-hour   = 1*DIGIT "H" [dur-minute]
    -- dur-minute = 1*DIGIT "M" [dur-second]
    -- dur-second = 1*DIGIT "S"
    -- dur-day    = 1*DIGIT "D"
    -- @
    exclusion
      "durations of a billion days"
      (rejects (inEvent ["DURATION:P1000000000D"]) :| [])
      (everywhere (withDurationNumbersAtMost 100000000 100000000)),
    -- dateutil, which icalendar uses for time zones, rejects any
    -- parameter on TZNAME.
    exclusion
      "parameters on TZNAME"
      (rejects (inObservance ["TZNAME;LANGUAGE=en:EST"]) :| [])
      (everywhere (\name -> name {timeZoneNameLanguage = Nothing})),
    -- dateutil also rejects a property of a time zone or an observance that it
    -- does not know, unless its name starts with "X-".
    -- RFC 5545 expects an application to parse an IANA property that it
    -- does not know.
    --
    -- [RFC 5545 section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
    --
    -- @
    -- Description:  This specification allows other properties registered
    --    with IANA to be specified in any calendar components.  Compliant
    --    applications are expected to be able to parse these other IANA-
    --    registered properties but can ignore them.
    -- @
    exclusion
      "unknown properties in time zones"
      ( rejects (inObservance ["FOO:a"])
          :| [ rejects (inTimeZone ["FOO:a"])
             ]
      )
      (\c -> c {calendarTimeZones = map (everywhere xNamedOtherProperties) (calendarTimeZones c)}),
    -- icalendar bounds COUNT and INTERVAL by the INTEGER range, but the
    -- grammar bounds neither.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- / ( "COUNT" "=" 1*DIGIT )
    -- / ( "INTERVAL" "=" 1*DIGIT )
    -- @
    exclusion
      "large COUNTs and INTERVALs"
      ( rejects (inEvent ["RRULE:FREQ=DAILY;COUNT=2147483648"])
          :| [ rejects (inEvent ["RRULE:FREQ=DAILY;INTERVAL=2147483648"])
             ]
      )
      (withIntervalsAndCountsAtMost int32Max int32Max),
    -- icalendar strips the whitespace around parameter values.
    exclusion
      "whitespace around parameter values"
      (changes (inEvent ["ATTENDEE;CN= a :mailto:a@example.com"]) :| [])
      (everywhere (mapParamValue T.strip)),
    -- icalendar joins the values of RESOURCES into one value.
    exclusion
      "more than one value in RESOURCES"
      (changes (inEvent ["RESOURCES:a,b"]) :| [])
      (everywhere (\r -> r {resources = NE.head (resources r) :| []})),
    -- dateutil, which icalendar uses for time zones, rejects RRULEs whose
    -- BYxxx parts select no dates.
    exclusion
      "observance rules that select no dates"
      ( rejects
          ( withTimeZone
              [ "BEGIN:STANDARD",
                "DTSTART:19671029T020000",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "RRULE:FREQ=HOURLY;INTERVAL=24;BYHOUR=5",
                "END:STANDARD",
                "BEGIN:STANDARD",
                "DTSTART:19800101T000000",
                "TZOFFSETFROM:-0500",
                "TZOFFSETTO:-0400",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=Test:20200101T120000"]
          )
          :| []
      )
      (mapObservanceRules withoutByParts),
    -- icalendar trades 24 exact hours for a nominal day in durations.
    exclusion
      "24 hours in a duration"
      (changes (inEvent ["DURATION:PT24H"]) :| [])
      (everywhere withoutWholeDaysOfHours),
    -- icalendar takes a backslash before a colon or a semicolon in a
    -- parameter value as an escape, and renders a quoted value that ends in a
    -- backslash without quotes, but paramtext allows a backslash.
    exclusion
      "backslashes in parameter values"
      (changes (inEvent ["ATTENDEE;CN=a\\;ROLE=CHAIR:mailto:a@example.com"]) :| [])
      (everywhere withoutBackslashes),
    -- icalendar drops a U+FEFF, the byte order mark, at the start of a text
    -- value.
    exclusion
      "a leading byte order mark"
      (changes (inEvent ["SUMMARY:\xfeff\&a"]) :| [])
      (everywhere (T.dropWhile (== '\xFEFF'))),
    -- icalendar hands the text of a VTIMEZONE to dateutil, which splits it
    -- into lines wherever Python sees a line break, and that includes the
    -- characters U+0085, U+2028 and U+2029 that TEXT allows.
    exclusion
      "Unicode line breaks in time zones"
      ( rejects (inObservance ["TZNAME:a\x2029\&b"])
          :| [ rejects (inObservance ["COMMENT:a\x85\&b"])
             ]
      )
      (everywhere (everywhere withoutUnicodeLineBreaks :: TimeZone -> TimeZone)),
    -- Python's datetime has no leap seconds, and starts at the year 1.
    exclusion
      "leap seconds and the year 0"
      ( rejects (inEvent ["DTEND:19970630T235960Z"])
          :| [ rejects (inEvent ["DTSTART:00000101T000000Z"])
             ]
      )
      ( withoutLeapSeconds
          . withoutYearZero
      ),
    -- icalendar cannot parse a VTIMEZONE with an empty TZID.
    -- It looks up a TZID whose VTIMEZONE comes later in the calendar as a
    -- file name in tzdata, which crashes when the TZID is too long to be a
    -- file name.
    -- Plain identifiers also keep the stripping of parameter values from
    -- breaking the link between TZIDs and VTIMEZONEs.
    exclusion
      "time zone identifiers that cannot be file names"
      ( rejects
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
          :| [ rejects
                 ( withTimeZone
                     [ T.append "TZID:" (T.replicate 300 "a"),
                       "BEGIN:STANDARD",
                       "DTSTART:19671029T020000",
                       "TZOFFSETFROM:-0400",
                       "TZOFFSETTO:-0500",
                       "END:STANDARD"
                     ]
                     [T.concat ["DTSTART;TZID=", T.replicate 300 "a", ":20200101T120000"]]
                 )
             ]
      )
      ( withPlainTimeZoneIdentifiers
          ( \t ->
              not (T.null t)
                && SB.length (TE.encodeUtf8 t) <= 200
                && T.strip t == t
                && not (T.isPrefixOf "\xFEFF" t)
                && T.all (`notElem` ['\\', '\x85', '\x2028', '\x2029']) t
          )
      )
  ]

mapParamValue :: (Text -> Text) -> ParamValue -> ParamValue
mapParamValue f = \case
  ParamValueUnquoted ci -> ParamValueUnquoted (CI.map f ci)
  ParamValueQuoted t -> ParamValueQuoted (f t)
