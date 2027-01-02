{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- | The Ruby gem icalendar.
module ICal.Interop.RubyIcalendar
  ( rubyIcalendarImplementation,
  )
where

import qualified Data.CaseInsensitive as CI
import qualified Data.Char as Char
import Data.Either (isRight)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Time as Time
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import ICal.Interop.Normalise (normaliseExceptionDateTimes, normaliseRecurrenceDateTimes)
import ICal.Interop.Repair
import qualified Network.URI as Network
import Path

rubyIcalendarImplementation :: Implementation
rubyIcalendarImplementation =
  Implementation
    { implementationEchoProgram = [relfile|ruby-icalendar-echo|],
      implementationExclusions = rubyIcalendarExclusions,
      -- The gem drops the VALUE parameter that RFC 7986 requires on these.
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

rubyIcalendarExclusions :: [Exclusion]
rubyIcalendarExclusions =
  [ -- The gem fails on a component that it does not know unless its name starts
    -- with "X-", but an application is to ignore it.
    --
    -- [RFC 5545 section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    -- Applications MUST ignore
    -- x-comp and iana-comp values they don't recognize.
    -- @
    exclusion
      "names of unknown components without X-"
      ( rejects (inCalendar ["BEGIN:COMP", "X-A:b", "END:COMP"])
          :| [ rejects (inAlarm ["ACTION:AUDIO", "TRIGGER:-PT1H", "BEGIN:VLOCATION", "X-A:b", "END:VLOCATION"]),
               rejects (inEvent ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"]),
               rejects (inTodo ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"]),
               rejects (inJournal ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"]),
               rejects (inFreeBusy ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"])
             ]
      )
      ( everywhere (xNamedOtherComponents S.empty)
          -- Only the known names are allowed in these.
          . mapExtensionComponents (const M.empty)
      ),
    -- The gem renders an empty line for the properties of a component without
    -- any.
    exclusion
      "unknown components without properties"
      (rendersInvalid (inCalendar ["BEGIN:X-COMP", "BEGIN:X-IN", "X-A:b", "END:X-IN", "END:X-COMP"]) :| [])
      (everywhere withoutComponentsWithoutProperties),
    -- The gem renders a repeated LINKREL as one with a list of values, which the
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
    -- The gem renders a repeated parameter as one with a list of values,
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
    -- The Ruby gem merges the occurrences of a repeated EMAIL into a list,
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
    -- The gem drops a VALUE of UID or XML-REFERENCE, and the VALUE of a
    -- RELATED-TO with a TEXT, which makes its value a UID.
    exclusion
      "the value types of RFC 9253"
      ( rendersInvalid (inEvent ["LINK;LINKREL=about;VALUE=UID:a"])
          :| [ rendersInvalid (inEvent ["LINK;LINKREL=about;VALUE=XML-REFERENCE:https://example.com/a#b"]),
               changes (inEvent ["RELATED-TO;RELTYPE=REFID;VALUE=TEXT:a"]),
               changes (inEvent ["X-A;VALUE=UID:a"]),
               changes (inEvent ["X-A;VALUE=XML-REFERENCE:https://example.com/a#b"])
             ]
      )
      ( withoutLinkTargets
          ( \case
              LinkTargetURI _ -> False
              LinkTargetUID _ -> True
              LinkTargetXMLReference _ -> True
          )
          . withoutRelatives
            ( \case
                RelativeUID _ -> False
                RelativeURI _ -> False
                RelativeText _ -> True
            )
          . everywhere (withoutOtherPropertiesOfType (`elem` [ValueDataTypeUID, ValueDataTypeXMLReference]))
      ),
    -- The gem drops the empty values from the values of a parameter that it
    -- does not know.
    exclusion
      "empty values of an unknown parameter"
      (changes (inEvent ["X-A;X-P=a,,b:c"]) :| [])
      (everywhere withoutEmptyValuesInLists),
    -- The gem adds a TZID=UTC parameter to an EXDATE or RDATE that lists more
    -- than one UTC date-time.
    exclusion
      "more than one UTC date-time in EXDATE and RDATE"
      ( rendersInvalid (inEvent ["EXDATE:20070914T221958Z,20390201T080040Z"])
          :| [ rendersInvalid (inEvent ["RDATE:20070914T221958Z,20390201T080040Z"])
             ]
      )
      ( everywhere normaliseExceptionDateTimes
          . everywhere normaliseRecurrenceDateTimes
      ),
    -- The gem renders a zero duration as "P".
    exclusion
      "zero durations"
      (rendersInvalid (inAlarm ["ACTION:AUDIO", "TRIGGER:PT0S"]) :| [])
      (everywhere withoutZeroDuration),
    -- The gem drops leap seconds.
    exclusion
      "leap seconds"
      (changes (inEvent ["DTEND:19970630T235960Z"]) :| [])
      withoutLeapSeconds,
    -- The gem holds dates as a Ruby Date, which uses the Julian calendar until
    -- the cutover to the Gregorian one, so it rejects the days in between.
    exclusion
      "the days that the Gregorian cutover skipped"
      (rejects (inEvent ["DTSTART:15821010T000000Z"]) :| [])
      withoutGregorianCutover,
    -- The gem reads the recurrence rules of time zone observances with
    -- ice_cube, which rejects BYWEEKNO and BYDAY occurrences beyond five.
    exclusion
      "BYxxx parts in observances"
      ( rejects (inObservance ["RRULE:FREQ=YEARLY;BYWEEKNO=1"])
          :| [ rejects (inObservance ["RRULE:FREQ=YEARLY;BYDAY=6SU"])
             ]
      )
      (mapObservanceRules withoutByParts),
    -- ice_cube steps through every occurrence of an observance from its start
    -- to find the offset of a date-time, which takes longer than the timeout
    -- for a rule more frequent than yearly over decades.
    exclusion
      "observance rules more frequent than yearly"
      (timesOut (inObservance ["RRULE:FREQ=MINUTELY"]) :| [])
      (mapObservanceRules (\rule -> rule {recurrenceRuleFrequency = FrequencyYearly})),
    -- Even for a yearly rule, the thousands of years up to the last date-times
    -- that RFC 5545 allows take about a second each time.
    --
    -- [RFC 5545 section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
    --
    -- @
    -- date-fullyear      = 4DIGIT
    -- @
    exclusion
      "zoned date-times far in the future"
      ( timesOut (withTimeZone yearlyObservances ["DTSTART;TZID=Test:99990101T120000"])
          :| [ timesOut (withTimeZone yearlyObservances ["DTSTART:19960918T143000Z", "RDATE;TZID=Test:99990101T120000"])
             ]
      )
      (everywhere zonedDateTimeBefore2100),
    -- The gem renders a duration of hours and seconds without minutes.
    exclusion
      "hours and seconds without minutes"
      (rendersInvalid (inEvent ["DURATION:PT1H0M1S"]) :| [])
      (everywhere withoutHoursAndSecondsOnly),
    -- The gem drops the VALUE=URI parameter of an IMAGE, which has no default
    -- value type.
    exclusion
      "IMAGEs with a URI"
      (rendersInvalid (inEvent ["IMAGE;VALUE=URI;DISPLAY=BADGE:https://example.com/a.png"]) :| [])
      (everywhere (filter (isRight . imageContents))),
    -- The gem drops the semicolon before an empty REQUEST-STATUS
    -- description.
    exclusion
      "an empty description in REQUEST-STATUS"
      (rendersInvalid (inEvent ["REQUEST-STATUS:2.0;"]) :| [])
      (everywhere (\rs -> rs {requestStatusDescription = nonEmptyDescription (requestStatusDescription rs)})),
    -- The gem drops the empty exception data of a REQUEST-STATUS.
    exclusion
      "empty exception data in REQUEST-STATUS"
      (changes (inEvent ["REQUEST-STATUS:2.0;Success;"]) :| [])
      (everywhere (\rs -> rs {requestStatusExceptionData = nonEmptyDescription <$> requestStatusExceptionData rs})),
    -- The gem drops an empty CATEGORIES or RESOURCES value, and crashes on
    -- more than one.
    exclusion
      "empty CATEGORIES and RESOURCES"
      ( changes (inEvent ["CATEGORIES:a,"])
          :| [ changes (inEvent ["RESOURCES:a,"])
             ]
      )
      ( everywhere (\c -> c {categories = nonEmptyDescription <$> categories c})
          . everywhere (\r -> r {resources = nonEmptyDescription <$> resources r})
      ),
    -- The gem takes an escaped backslash at the end of a value in a list,
    -- followed by the comma that separates it from the next one, as a
    -- backslash and an escaped comma.
    -- It does the same with the semicolon after the description of a
    -- REQUEST-STATUS.
    -- This can leave a text empty, which the changes above then replace.
    exclusion
      "escaped backslashes before separators"
      ( changes (inEvent ["CATEGORIES:a\\\\,b"])
          :| [ changes (inEvent ["RESOURCES:a\\\\,b"]),
               changes (inEvent ["REQUEST-STATUS:2.0;a\\\\;b"])
             ]
      )
      withoutBackslashesBeforeSeparators,
    -- The gem parses the URI of a property with Ruby's URI library, which
    -- rewrites some: it drops empty user info, default ports and leading
    -- zeros of ports, percent-encodes an apostrophe in a query, and has
    -- rewrites of its own for file, ftp and mailto URIs.
    -- The gem also splits a URI at its commas and semicolons, parses the parts
    -- as URIs, and joins them with only one of the two.
    -- The URIs in parameters stay as they are.
    exclusion
      "URIs that Ruby rewrites"
      ( changes (inEvent ["URL:http://example.com:080/"])
          :| [ changes (inEvent ["URL:http://example.com:80/"]),
               changes (inEvent ["URL:http://@example.com/"]),
               changes (inEvent ["URL:http://example.com/?a'b"]),
               changes (inEvent ["URL:http://example.com/a,b;c"]),
               changes (inEvent ["URL:http://example.com/a;"]),
               changes (inEvent ["URL:http://example.com/a;////b"]),
               changes (inEvent ["URL:http://example.com/;A:b"]),
               changes (inEvent ["URL:mailto:/a?b"]),
               changes (inEvent ["URL:file:/a"]),
               changes (inEvent ["URL:ftp:?a"]),
               changes (inEvent ["URL:ftp://example.com//a"]),
               changes (inTimeZone ["TZURL:http://example.com:080/"]),
               changes (inCalendar ["SOURCE;VALUE=URI:http://example.com:080/"]),
               changes (inEvent ["CONFERENCE;VALUE=URI:http://example.com:080/"]),
               changes (inEvent ["CONCEPT;VALUE=URI:http://example.com:080/"]),
               changes (inEvent ["LINK;LINKREL=about;VALUE=URI:http://example.com:080/"]),
               changes (inEvent ["RELATED-TO;RELTYPE=CONCEPT;VALUE=URI:http://example.com:080/"]),
               changes (inEvent ["ATTACH:http://example.com:080/"]),
               changes (inEvent ["ATTENDEE:http://example.com:080/"]),
               changes (inEvent ["ORGANIZER:http://example.com:080/"]),
               changes (inEvent ["X-A;VALUE=URI:http://example.com:080/"]),
               changes (inEvent ["X-A;VALUE=CAL-ADDRESS:http://example.com:080/"])
             ]
      )
      ( everywhere (\(URI u) -> URI (rubyStableURI u))
          . everywhere (\(CalAddress u) -> CalAddress (rubyStableURI u))
      ),
    -- The gem drops a VALUE of a value type that it does not know, which makes
    -- the value TEXT.
    exclusion
      "unknown value types"
      (rendersInvalid (inEvent ["X-A;VALUE=X-FOO:a;b"]) :| [])
      (everywhere (withoutOtherPropertiesOfType isValueDataTypeOther)),
    -- ice_cube steps through the years of a rule in an observance, and fails
    -- when it lands on a day that the Gregorian cutover skipped.
    exclusion
      "observances before the Gregorian cutover"
      ( rejects
          ( withTimeZone
              [ "BEGIN:STANDARD",
                "DTSTART:13671002T175427",
                "RRULE:FREQ=YEARLY",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=Test:20200101T120000"]
          )
          :| []
      )
      (everywhere (\o -> o {observanceDateTimeStart = withDays (max (Time.fromGregorian 1583 1 1)) (observanceDateTimeStart o)})),
    -- The gem renders a FLOAT or a GEO number of a magnitude from 1e15 on, or
    -- below 1e-4, with an exponent, which their grammars do not allow.
    exclusion
      "numbers with an exponent"
      ( rendersInvalid (inEvent ["X-A;VALUE=FLOAT:0.00001"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=FLOAT:1000000000000000.0"]),
               rendersInvalid (inEvent ["GEO:1;0.00001"])
             ]
      )
      ( everywhere (withFloatsBetween 1e-4 1e15)
          . everywhere (withGeographicPositionsBetween 1e-4 1e15)
      )
  ]

-- | Many observances, for examples of how slow ice_cube is.
yearlyObservances :: [Text]
yearlyObservances =
  concat
    [ [ "BEGIN:STANDARD",
        T.pack (concat ["DTSTART:", show @Int year, "1029T020000"]),
        "TZOFFSETFROM:-0400",
        "TZOFFSETTO:-0500",
        "RRULE:FREQ=YEARLY",
        "END:STANDARD"
      ]
    | year <- [1870 .. 1989]
    ]

zonedDateTimeBefore2100 :: DateTime -> DateTime
zonedDateTimeBefore2100 = \case
  DateTimeZoned tzid localTime -> DateTimeZoned tzid (withDays (min lastDayBefore2100) localTime)
  DateTimeFloating localTime -> DateTimeFloating localTime
  DateTimeUTC utcTime -> DateTimeUTC utcTime

lastDayBefore2100 :: Time.Day
lastDayBefore2100 = Time.fromGregorian 2099 12 31

withoutZeroDuration :: Duration -> Duration
withoutZeroDuration d =
  if durationNominalDiffTime d == 0
    then
      DurationTime
        DurTime
          { durTimeSign = SignPositive,
            durTimeHour = 0,
            durTimeMinute = 0,
            durTimeSecond = 1
          }
    else d

nonEmptyDescription :: Text -> Text
nonEmptyDescription t = if T.null t then "empty" else t

-- | Replaces a URI that the gem or Ruby's URI library rewrites.
rubyStableURI :: Network.URI -> Network.URI
rubyStableURI u =
  if rubyRewritesURI u
    then
      Network.nullURI
        { Network.uriScheme = "mailto:",
          Network.uriPath = "ruby@example.com"
        }
    else u

rubyRewritesURI :: Network.URI -> Bool
rubyRewritesURI u =
  let uri = Network.uriToString id u ""
      parts = T.split (`elem` [',', ';']) (T.pack uri)
      afterFirst = drop 1 parts
      parsePart :: Text -> Maybe Network.URI
      parsePart = Network.parseURIReference . T.unpack
   in or
        [ all (`elem` uri) [',', ';'],
          -- Ruby's split leaves out the empty parts at the end.
          any T.null (take 1 (reverse afterFirst)),
          any (T.isPrefixOf "//") afterFirst,
          -- The scheme of the whole URI may change case, but what looks like a
          -- scheme after a separator may not.
          any (any Char.isUpper . Network.uriScheme) (mapMaybe parsePart afterFirst),
          any rubyRewritesURIPart (u : mapMaybe parsePart parts)
        ]

rubyRewritesURIPart :: Network.URI -> Bool
rubyRewritesURIPart u =
  let scheme = map Char.toLower (Network.uriScheme u)
      path = Network.uriPath u
      query = Network.uriQuery u
      hasAuthority = isJust (Network.uriAuthority u)
      userInfo = maybe "" Network.uriUserInfo (Network.uriAuthority u)
      port = maybe "" Network.uriPort (Network.uriAuthority u)
      isDefaultPort =
        (scheme, port)
          `elem` [ ("ftp:", ":21"),
                   ("http:", ":80"),
                   ("ws:", ":80"),
                   ("https:", ":443"),
                   ("wss:", ":443"),
                   ("ldap:", ":389"),
                   ("ldaps:", ":636")
                 ]
   in or
        [ '\'' `elem` query,
          any (`L.isPrefixOf` userInfo) ["@", ":"],
          port == ":",
          ":0" `L.isPrefixOf` port,
          isDefaultPort,
          scheme == "file:" && (not hasAuthority || not (null userInfo) || not (null port)),
          scheme == "mailto:" && not (null query),
          scheme == "ftp:" && (not hasAuthority || null path || "//" `L.isPrefixOf` path)
        ]

withoutEmptyValuesInLists :: Map ParamName (NonEmpty (NonEmpty ParamValue)) -> Map ParamName (NonEmpty (NonEmpty ParamValue))
withoutEmptyValuesInLists =
  M.map . NE.map $ \values -> case values of
    _ :| [] -> values
    _ ->
      fromMaybe (NE.head values :| []) $
        NE.nonEmpty (NE.filter (not . T.null . CI.original . paramValueCI) values)

withoutComponentsWithoutProperties :: Map ComponentName (NonEmpty Component) -> Map ComponentName (NonEmpty Component)
withoutComponentsWithoutProperties =
  M.mapMaybe (NE.nonEmpty . NE.filter (not . M.null . componentProperties))
