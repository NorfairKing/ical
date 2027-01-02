{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The Java library ical4j.
module ICal.Interop.Ical4j
  ( ical4jImplementation,
  )
where

import qualified Data.CaseInsensitive as CI
import Data.Int (Int32)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import Data.Proxy (Proxy (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Typeable (Typeable)
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import qualified Network.URI as Network
import Path

ical4jImplementation :: Implementation
ical4jImplementation =
  Implementation
    { implementationEchoProgram = [relfile|ical4j-echo|],
      implementationExclusions = ical4jExclusions,
      implementationRepairOutput = id
    }

ical4jExclusions :: [Exclusion]
ical4jExclusions =
  [ -- ical4j rejects these components directly in a VCALENDAR, but the grammar
    -- allows an iana-comp there.
    --
    -- [RFC 5545 section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    -- component  = 1*(eventc / todoc / journalc / freebusyc /
    --              timezonec / iana-comp / x-comp)
    --
    -- iana-comp  = "BEGIN" ":" iana-token CRLF
    --              1*contentline
    --              "END" ":" iana-token CRLF
    -- @
    exclusion
      "PARTICIPANT, VLOCATION and VRESOURCE in a VCALENDAR"
      ( rejects (inCalendar ["BEGIN:PARTICIPANT", "X-A:b", "END:PARTICIPANT"])
          :| [ rejects (inCalendar ["BEGIN:VLOCATION", "X-A:b", "END:VLOCATION"]),
               rejects (inCalendar ["BEGIN:VRESOURCE", "X-A:b", "END:VRESOURCE"])
             ]
      )
      (\calendar -> calendar {calendarOtherComponents = M.withoutKeys (calendarOtherComponents calendar) (S.fromList (map ComponentName ["PARTICIPANT", "VLOCATION", "VRESOURCE"]))}),
    -- ical4j keeps a component that it does not know, without the components
    -- in it.
    exclusion
      "components in unknown components"
      ( changes (inCalendar ["BEGIN:X-COMP", "X-A:b", "BEGIN:X-IN", "X-A:c", "END:X-IN", "END:X-COMP"])
          :| [ changes (inEvent ["BEGIN:VLOCATION", "X-A:b", "BEGIN:X-IN", "X-A:c", "END:X-IN", "END:VLOCATION"]),
               rendersInvalid (inEvent ["BEGIN:VLOCATION", "BEGIN:X-IN", "X-A:c", "END:X-IN", "END:VLOCATION"])
             ]
      )
      (everywhere withoutNestedComponents),
    -- ical4j quotes some TZID parameter values that need no quotes, such as
    -- one with a character outside of ASCII, which makes them case-sensitive,
    -- so one that differs in case from the TZID of its VTIMEZONE no longer
    -- refers to it.
    exclusion
      "time zone identifiers outside of ASCII that differ in case"
      ( rendersInvalid
          ( withTimeZone
              [ "TZID:\xa7bb",
                "BEGIN:STANDARD",
                "DTSTART:19671029T020000",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=\xa7ba:19960918T143000"]
          )
          :| []
      )
      withExactTimeZoneIdentifierParams,
    -- ical4j takes the values of a parameter that it does not know as one
    -- value, quoting the quotes in it, if they are quoted or one of them is
    -- empty.
    exclusion
      "more than one value of an unknown parameter"
      ( changes (inEvent ["X-A;X-P=\"a\",\"b\":c"])
          :| [ changes (inEvent ["X-A;X-P=a,,b:c"])
             ]
      )
      withOneValuePerOtherParameter,
    -- ical4j parses a GAP on a property that it does not know as a duration too,
    -- and renders it in another form, such as PT1H30M for PT90M.
    exclusion
      "GAP on unknown properties"
      (changes (inEvent ["X-A;GAP=PT90M:x"]) :| [])
      (everywhere (\p -> p {otherPropertyParameters = M.delete (parameterName (Proxy :: Proxy Gap)) (otherPropertyParameters p)})),
    -- ical4j drops the TZID parameter of every property in an observance,
    -- which makes a date-time or time in a property that it does not know
    -- floating.
    exclusion
      "TZID on the properties of an observance"
      (changes (inObservance ["X-A;VALUE=TIME;TZID=Test:010203"]) :| [])
      (everywhere withoutTimeZonesInOtherProperties),
    -- ical4j rejects the iana-token values of DISPLAY and FEATURE that it does
    -- not know, and the x-names that start with a lower-case "x-", which
    -- RFC 7986 allows.
    --
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- x-name /      ; Experimental type
    -- iana-token)   ; Other IANA-registered type
    -- @
    --
    -- [RFC 7986 section 6.3](https://datatracker.ietf.org/doc/html/rfc7986#section-6.3)
    --
    -- @
    -- x-name /      ; Experimental type
    -- iana-token)   ; Other IANA-registered type
    -- @
    exclusion
      "unknown values of DISPLAY and FEATURE"
      ( rejects (inEvent ["IMAGE;VALUE=URI;DISPLAY=FOO:https://example.com/a.png"])
          :| [ rejects (inEvent ["CONFERENCE;VALUE=URI;FEATURE=x-foo:https://example.com/a"])
             ]
      )
      ( everywhere ical4jDisplay
          . everywhere ical4jFeature
      ),
    -- ical4j parses URIs with java.net.URI, which follows RFC 2396 instead
    -- of RFC 3986, and rejects some URIs that RFC 3986 allows.
    --
    -- [RFC 2396 section 3](https://datatracker.ietf.org/doc/html/rfc2396#section-3)
    --
    -- @
    -- absoluteURI   = scheme ":" ( hier_part | opaque_part )
    -- @
    --
    -- [RFC 3986 section 3](https://datatracker.ietf.org/doc/html/rfc3986#section-3)
    --
    -- @
    -- URI         = scheme ":" hier-part [ "?" query ] [ "#" fragment ]
    --
    -- hier-part   = "//" authority path-abempty
    --             / path-absolute
    --             / path-rootless
    --             / path-empty
    -- @
    exclusion
      "URIs that RFC 2396 does not allow"
      ( rejects (inEvent ["URL:http://[v1.a]/"])
          :| [ rejects (inEvent ["URL:a:"]),
               rejects (inEvent ["ORGANIZER:a:"])
             ]
      )
      javaAcceptedURIs,
    -- ical4j parses these parameters on the properties that it does not know
    -- too, unless their name starts with "X-".
    exclusion
      "the known parameters of unknown properties"
      ( rejects (inEvent ["FOO;DISPLAY=a:x"])
          :| [ rejects (inEvent ["FOO;FEATURE=a:x"]),
               rejects (inEvent ["FOO;ALTREP=\"http://[v6.3]\":x"]),
               rejects (inEvent ["FOO;DIR=\"http://[v6.3]\":x"]),
               rejects (inEvent ["FOO;SENT-BY=\"mailto:\":x"]),
               rejects (inEvent ["FOO;DELEGATED-FROM=\"http://[v6.3]\":x"]),
               rejects (inEvent ["FOO;DELEGATED-TO=\"http://[v6.3]\":x"]),
               rejects (inEvent ["FOO;MEMBER=\"http://[v6.3]\":x"])
             ]
      )
      ( everywhere (overOtherPropertyParameter (Proxy :: Proxy Display) (NE.map ical4jDisplay))
          . everywhere (overOtherPropertyParameter (Proxy :: Proxy Feature) (NE.map ical4jFeature))
          . everywhere (overOtherPropertyParameter (Proxy :: Proxy AlternateTextRepresentation) (NE.map javaAcceptedURIs))
          . everywhere (overOtherPropertyParameter (Proxy :: Proxy DirectoryEntryReference) (NE.map javaAcceptedURIs))
          . everywhere (overOtherPropertyParameter (Proxy :: Proxy SentBy) (NE.map javaAcceptedURIs))
          . everywhere (overOtherPropertyParameter (Proxy :: Proxy Delegator) (NE.map javaAcceptedURIs))
          . everywhere (overOtherPropertyParameter (Proxy :: Proxy Delegatee) (NE.map javaAcceptedURIs))
          . everywhere (overOtherPropertyParameter (Proxy :: Proxy Membership) (NE.map javaAcceptedURIs))
      ),
    -- ical4j renders a GEO number of a magnitude below 1e-6 with an exponent,
    -- which the grammar of GEO does not allow.
    --
    -- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
    --
    -- @
    -- geovalue   = float ";" float
    -- @
    --
    -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
    --
    -- @
    -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
    -- @
    exclusion
      "small GEO numbers"
      (rendersInvalid (inEvent ["GEO:1;0.0000001"]) :| [])
      (everywhere (withGeographicPositionsBetween 1e-6 (1 / 0))),
    -- ical4j renders a period of a start and a duration as a start and an end,
    -- with as many digits for the year of its end as it needs.
    exclusion
      "periods that end after the year 9999"
      (rendersInvalid (inFreeBusy ["FREEBUSY:19810214T051007Z/P3000000D"]) :| [])
      withPeriodsEndingBeforeYear10000,
    -- ical4j builds the zone rules of a VTIMEZONE by stepping through the
    -- occurrences of its observances, with the year in an int, which one step
    -- of a large INTERVAL overflows, but the grammar bounds no INTERVAL.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- / ( "INTERVAL" "=" 1*DIGIT )
    -- @
    exclusion
      "large INTERVALs in observances"
      (rejects (inObservance ["RRULE:FREQ=YEARLY;INTERVAL=2147483647"]) :| [])
      (mapObservanceRules (everywhere (\(Interval i) -> Interval (min 100000000 i)))),
    -- ical4j holds the number of days of a duration as an int, and so its
    -- number of weeks times seven, and its other numbers in a long of seconds,
    -- but the grammar bounds none of them.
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
      "large numbers in durations"
      ( rejects (inEvent ["DURATION:P2147483648D"])
          :| [ rejects (inEvent ["DURATION:P306783379W"])
             ]
      )
      (everywhere (withDurationNumbersAtMost (int32Max `div` 7) int32Max)),
    -- ical4j holds COUNT and INTERVAL as an int, but the grammar bounds
    -- neither.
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
    -- ical4j moves a local time in the gap of a time zone transition to after
    -- the gap, which keeps the instant but changes the value, and with it the
    -- local times that a recurrence rule of that value recurs at.
    exclusion
      "date-times in the gap of a transition"
      ( changes
          ( withTimeZone
              [ "BEGIN:STANDARD",
                "DTSTART:19701025T030000",
                "TZOFFSETFROM:+0200",
                "TZOFFSETTO:+0100",
                "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU",
                "END:STANDARD",
                "BEGIN:DAYLIGHT",
                "DTSTART:19700329T020000",
                "TZOFFSETFROM:+0100",
                "TZOFFSETTO:+0200",
                "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU",
                "END:DAYLIGHT"
              ]
              ["DTSTART;TZID=Test:20210328T023000"]
          )
          :| []
      )
      (mapReferencedTimeZones withoutTransitions),
    -- ical4j holds UTC offsets as java.time.ZoneOffset, which is bounded by
    -- 18 hours, but RFC 5545 allows up to 23:59:59.
    --
    -- [RFC 5545 section 3.3.14](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.14)
    --
    -- @
    -- time-numzone = ("+" / "-") time-hour time-minute [time-second]
    -- @
    exclusion
      "UTC offsets beyond 18 hours"
      (rejects (inObservance ["TZOFFSETTO:+1900"]) :| [])
      (everywhere (\(UTCOffset o) -> UTCOffset (max (-zoneOffsetMax) (min zoneOffsetMax o)))),
    -- ical4j drops the TZID of an EXDATE in a time zone observance.
    exclusion
      "time zone identifiers of an EXDATE in an observance"
      (changes (inObservance ["EXDATE;TZID=Test:19671029T020000"]) :| [])
      (mapObservanceExceptions (pure . withFloatingObservanceException)),
    -- ical4j holds times as java.time values, which have no leap seconds.
    exclusion
      "leap seconds"
      (rejects (inEvent ["DTEND:19970630T235960Z"]) :| [])
      withoutLeapSeconds,
    -- ical4j parses the year as a year of an era, which starts at 1.
    exclusion
      "the year 0"
      (rejects (inEvent ["DTSTART:00000101T000000Z"]) :| [])
      withoutYearZero,
    -- ical4j renders a duration of hours and seconds without minutes.
    exclusion
      "hours and seconds without minutes"
      (rendersInvalid (inEvent ["DURATION:PT1H0M1S"]) :| [])
      (everywhere withoutHoursAndSecondsOnly),
    -- ical4j trades 24 exact hours for a nominal day in durations.
    exclusion
      "24 hours in a duration"
      (changes (inEvent ["DURATION:PT24H"]) :| [])
      (everywhere withoutWholeDaysOfHours),
    -- ical4j quotes a parameter with multiple values as one value.
    exclusion
      "more than one value of a parameter"
      ( rendersInvalid (inEvent ["IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL:https://example.com/a.png"])
          :| [ rendersInvalid (inEvent ["CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://example.com/a"])
             ]
      )
      withOneDisplayAndFeature,
    -- ical4j strips the spaces and tabs around the value of a CATEGORIES,
    -- RESOURCES or VERSION.
    exclusion
      "whitespace around CATEGORIES, RESOURCES and VERSION"
      ( changes (inEvent ["CATEGORIES:\ta"])
          :| [ changes (inEvent ["RESOURCES:\ta"]),
               changes (T.replace "VERSION:2.0" "VERSION:2.0;a\t" (inEvent []))
             ]
      )
      ( everywhere (\c -> c {categories = withoutOuterWhitespace (categories c)})
          . everywhere (\r -> r {resources = withoutOuterWhitespace (resources r)})
          . everywhere (\(VersionIdentifier t) -> VersionIdentifier (nonEmptyText (withoutSurroundingWhitespace t)))
      ),
    -- ical4j drops a CATEGORIES or RESOURCES with an empty value, and
    -- changes other whitespace-only values.
    exclusion
      "empty and whitespace-only text"
      ( changes (inEvent ["CATEGORIES:a,"])
          :| [ changes (inEvent ["SUMMARY:\t"])
             ]
      )
      ( everywhere nonEmptyText
          . withPlainTimeZoneIdentifiers (not . T.null . T.strip)
      )
  ]

withoutTimeZonesInOtherProperties :: Observance -> Observance
withoutTimeZonesInOtherProperties observance =
  let floatingDateTime :: DateTime -> DateTime
      floatingDateTime = \case
        DateTimeFloating lt -> DateTimeFloating lt
        DateTimeUTC ut -> DateTimeUTC ut
        DateTimeZoned _ lt -> DateTimeFloating lt
      floatingTime :: Time -> Time
      floatingTime = \case
        TimeFloating tod -> TimeFloating tod
        TimeUTC tod -> TimeUTC tod
        TimeZoned _ tod -> TimeFloating tod
      floatingPeriod :: Period -> Period
      floatingPeriod = \case
        PeriodFloating period -> PeriodFloating period
        PeriodUTC period -> PeriodUTC period
        PeriodZoned _ period -> PeriodFloating period
   in observance
        { observanceOtherProperties =
            everywhere floatingDateTime $ everywhere floatingTime $ everywhere floatingPeriod $ observanceOtherProperties observance
        }

upperCaseXName :: ParamValue -> Bool
upperCaseXName = \case
  ParamValueUnquoted v -> T.isPrefixOf "X-" (CI.original v)
  ParamValueQuoted v -> T.isPrefixOf "X-" v

-- | Strips the whitespace at the start and the end of a list of values, but not
-- around the separators in it.
withoutOuterWhitespace :: NonEmpty Text -> NonEmpty Text
withoutOuterWhitespace values =
  let isWhitespace :: Char -> Bool
      isWhitespace = (`elem` [' ', '\t'])
      firstValue :| others = values
      lastValue :| before = NE.reverse (T.dropWhile isWhitespace firstValue :| others)
   in NE.reverse (T.dropWhileEnd isWhitespace lastValue :| before)

nonEmptyText :: Text -> Text
nonEmptyText t = if T.null (T.strip t) then "empty" else t

ical4jDisplay :: Display -> Display
ical4jDisplay = \case
  DisplayOther v | upperCaseXName v -> DisplayOther v
  DisplayOther _ -> DisplayBadge
  DisplayBadge -> DisplayBadge
  DisplayGraphic -> DisplayGraphic
  DisplayFullSize -> DisplayFullSize
  DisplayThumbnail -> DisplayThumbnail

ical4jFeature :: Feature -> Feature
ical4jFeature = \case
  FeatureOther v | upperCaseXName v -> FeatureOther v
  FeatureOther _ -> FeatureAudio
  FeatureAudio -> FeatureAudio
  FeatureChat -> FeatureChat
  FeatureFeed -> FeatureFeed
  FeatureModerator -> FeatureModerator
  FeaturePhone -> FeaturePhone
  FeatureScreen -> FeatureScreen
  FeatureVideo -> FeatureVideo

javaAcceptedURIs :: (Typeable a, Everywhere a) => a -> a
javaAcceptedURIs =
  everywhere (\(URI u) -> URI (javaAcceptedURI u))
    . everywhere (\(CalAddress u) -> CalAddress (javaAcceptedURI u))

-- | Gives a single offset to a time zone.
withoutTransitions :: TimeZone -> TimeZone
withoutTransitions timeZone =
  let observance :: TimeZoneObservance -> Observance
      observance = \case
        TimeZoneObservanceStandard (Standard o) -> o
        TimeZoneObservanceDaylight (Daylight o) -> o
   in case S.lookupMin (timeZoneObservances timeZone) of
        Nothing -> timeZone
        Just first ->
          let offset :: UTCOffset
              offset = unTimeZoneOffsetTo (observanceTimeZoneOffsetTo (observance first))
              withOffset :: Observance -> Observance
              withOffset o =
                o
                  { observanceTimeZoneOffsetTo = TimeZoneOffsetTo offset,
                    observanceTimeZoneOffsetFrom = TimeZoneOffsetFrom offset
                  }
           in timeZone
                { timeZoneObservances =
                    S.map
                      ( \case
                          TimeZoneObservanceStandard (Standard o) -> TimeZoneObservanceStandard (Standard (withOffset o))
                          TimeZoneObservanceDaylight (Daylight o) -> TimeZoneObservanceDaylight (Daylight (withOffset o))
                      )
                      (timeZoneObservances timeZone)
                }

zoneOffsetMax :: Int32
zoneOffsetMax = 18 * 60 * 60

-- | Replaces a URI that java.net.URI rejects.
javaAcceptedURI :: Network.URI -> Network.URI
javaAcceptedURI u =
  let emptyAuthority = maybe False (null . Network.uriRegName) (Network.uriAuthority u)
      ipvFuture = maybe False (L.isPrefixOf "[v" . Network.uriRegName) (Network.uriAuthority u)
      -- java.net.URI holds the port as an int.
      largePort = maybe False ((> 10) . length . Network.uriPort) (Network.uriAuthority u)
      emptySchemeSpecificPart =
        isNothing (Network.uriAuthority u)
          && null (Network.uriPath u)
          && null (Network.uriQuery u)
   in if emptyAuthority || ipvFuture || largePort || emptySchemeSpecificPart
        then
          Network.nullURI
            { Network.uriScheme = "mailto:",
              Network.uriPath = "ical4j@example.com",
              Network.uriFragment = replacementFragment u
            }
        else u

-- | Changes the values of a parameter that ical has a type for, on
-- a property that ical has no field for, as values of its type.
overOtherPropertyParameter ::
  forall param.
  (IsParameter param) =>
  Proxy param ->
  (NonEmpty param -> NonEmpty param) ->
  OtherProperty ->
  OtherProperty
overOtherPropertyParameter proxy change otherProperty =
  let changeValues values =
        case runConformStrict (traverse parameterP values) of
          Left _ -> values
          Right parameters -> NE.map parameterB (change (parameters :: NonEmpty param))
   in otherProperty {otherPropertyParameters = M.adjust (NE.map changeValues) (parameterName proxy) (otherPropertyParameters otherProperty)}

withoutNestedComponents :: Map ComponentName (NonEmpty Component) -> Map ComponentName (NonEmpty Component)
withoutNestedComponents =
  M.mapMaybe $ \components ->
    NE.nonEmpty
      [ component {componentSubcomponents = M.empty}
      | component <- NE.toList components,
        not (M.null (componentProperties component))
      ]
