{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Python's vobject library.
module ICal.Interop.PythonVobject
  ( pythonVobjectImplementation,
  )
where

import Control.Monad (mfilter)
import qualified Data.CaseInsensitive as CI
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Text as T
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path

pythonVobjectImplementation :: Implementation
pythonVobjectImplementation =
  Implementation
    { implementationEchoProgram = [relfile|python-vobject-echo|],
      implementationExclusions = vobjectExclusions,
      implementationRepairOutput = id
    }

vobjectExclusions :: [Exclusion]
vobjectExclusions =
  [ -- vobject renders a repeated LINKREL as one with a list of values, which the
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
    -- vobject renders a repeated parameter as one with a list of values,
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
    -- vobject merges the occurrences of a repeated EMAIL into a list,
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
    -- vobject drops a parameter whose value is empty, and renders an empty
    -- quoted value without quotes, but param-value allows an empty value.
    exclusion
      "empty parameter values"
      (changes (inEvent ["ATTENDEE;CN=:mailto:a@example.com"]) :| [])
      (everywhere withoutEmptyParamValue),
    -- vobject reads every property that it does not know, including those
    -- of RFC 7986, CONCEPT and LINK, as TEXT, and a RELATED-TO with a URI too.
    -- It escapes the semicolons and backslashes in a value of another type and
    -- keeps only what comes before its first comma.
    --
    -- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
    --
    -- @
    -- To avoid this problem, this specification recommends that all
    -- properties not defined in [RFC5545] always include a "VALUE"
    -- parameter if the type is other than "TEXT".
    -- @
    exclusion
      "unknown properties that are not TEXT"
      ( changes (inEvent ["X-A;VALUE=URI:https://example.com/a,b"])
          :| [ changes (inEvent ["X-A;VALUE=DATE:20200101,20200102"]),
               rendersInvalid (inEvent ["IMAGE;VALUE=URI:https://example.com/a;b"]),
               changes (inEvent ["CONFERENCE;VALUE=URI:https://example.com/a,b"]),
               changes (inEvent ["CONCEPT;VALUE=URI:https://example.com/a,b"]),
               changes (inEvent ["LINK;LINKREL=about;VALUE=URI:https://example.com/a,b"]),
               changes (inEvent ["LINK;LINKREL=about;VALUE=XML-REFERENCE:https://example.com/a#b,c"]),
               changes (inEvent ["RELATED-TO;RELTYPE=CONCEPT;VALUE=URI:https://example.com/a,b"])
             ]
      )
      ( everywhere withoutOtherPropertiesNotReadAsText
          . everywhere (filter (hasNoTextSpecials . contentLineValueRaw . propertyB) :: [Image] -> [Image])
          . everywhere (filter (hasNoTextSpecials . contentLineValueRaw . propertyB) :: [Conference] -> [Conference])
          . everywhere (S.filter (hasNoTextSpecials . renderURI . unConcept) :: Set Concept -> Set Concept)
          . withoutLinkTargets
            ( \case
                LinkTargetUID _ -> False
                LinkTargetURI uri -> not (hasNoTextSpecials (renderURI uri))
                LinkTargetXMLReference (XMLReference uri) -> not (hasNoTextSpecials (renderURI uri))
            )
          . withoutRelatives
            ( \case
                RelativeUID _ -> False
                RelativeText _ -> False
                RelativeURI uri -> not (hasNoTextSpecials (renderURI uri))
            )
      ),
    -- vobject also reads an ATTACH of an alarm as TEXT, and crashes when it
    -- renders a binary one.
    exclusion
      "attachments of alarms"
      (rejects (inAlarm ["ACTION:AUDIO", "TRIGGER:-PT5M", "ATTACH;ENCODING=BASE64;VALUE=BINARY:AA=="]) :| [])
      (everywhere (\alarm -> alarm {alarmAttachments = S.filter isReadAsTextAttachment (alarmAttachments alarm)})),
    -- vobject requires a VTIMEZONE for a TZID parameter on any property,
    -- also on a property that it does not know, whose value the parameter
    -- does not apply to.
    -- It also decodes the value of any property with ENCODING=BASE64, and
    -- crashes when it renders it again.
    exclusion
      "TZID and ENCODING on unknown properties"
      ( rejects (inEvent ["X-A;TZID=Foo:x"])
          :| [ rejects (inEvent ["X-A;ENCODING=BASE64:YQ=="])
             ]
      )
      (everywhere (\p -> p {otherPropertyParameters = M.withoutKeys (otherPropertyParameters p) (S.fromList ["TZID", "ENCODING"])})),
    -- vobject keeps only the first value of the CATEGORIES of a calendar.
    exclusion
      "more than one value in the CATEGORIES of a calendar"
      (changes (inCalendar ["CATEGORIES:a,b"]) :| [])
      (\calendar -> calendar {calendarCategories = S.map (\c -> c {categories = NE.head (categories c) :| []}) (calendarCategories calendar)}),
    -- vobject rejects a VJOURNAL with more than one DESCRIPTION, which RFC
    -- 5545 allows.
    --
    -- [RFC 5545 section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; and MAY occur more than once.
    -- ;
    -- attach / attendee / categories / comment /
    -- contact / description / exdate / related / rdate /
    -- rstatus / x-prop / iana-prop
    -- @
    exclusion
      "more than one DESCRIPTION in a VJOURNAL"
      (rejects (inJournal ["DESCRIPTION:a", "DESCRIPTION:b"]) :| [])
      (everywhere (\journal -> journal {journalDescriptions = S.take 1 (journalDescriptions journal)})),
    -- vobject drops an empty value at the end of a list of CATEGORIES or
    -- RESOURCES.
    exclusion
      "empty values at the end of a list"
      ( changes (inEvent ["CATEGORIES:a,"])
          :| [ changes (inEvent ["RESOURCES:a,"])
             ]
      )
      ( everywhere (\c -> c {categories = withoutTrailingEmptyTexts (categories c)})
          . everywhere (\r -> r {resources = withoutTrailingEmptyTexts (resources r)})
      ),
    -- vobject drops empty exception data from a REQUEST-STATUS, and an
    -- empty description when there is no exception data, which leaves a
    -- REQUEST-STATUS without the description that it needs.
    exclusion
      "empty parts of a REQUEST-STATUS"
      ( rendersInvalid (inEvent ["REQUEST-STATUS:2.0;"])
          :| [ changes (inEvent ["REQUEST-STATUS:2.0;a;"])
             ]
      )
      ( everywhere (\r -> r {requestStatusDescription = if T.null (requestStatusDescription r) then "x" else requestStatusDescription r})
          . everywhere (\requestStatus -> requestStatus {requestStatusExceptionData = mfilter (not . T.null) (requestStatusExceptionData requestStatus)})
      ),
    -- vobject crashes when it renders a BINARY value of a property that it
    -- does not know.
    exclusion
      "BINARY values of unknown properties"
      ( rejects (inEvent ["X-A;VALUE=BINARY;ENCODING=BASE64:AA=="])
          :| [ rejects (inEvent ["IMAGE;VALUE=BINARY;ENCODING=BASE64:AA=="])
             ]
      )
      ( everywhere (withoutOtherPropertiesOfType (== ValueDataTypeBinary))
          . everywhere
            ( filter
                ( \image -> case imageContents image of
                    Left _ -> True
                    Right _ -> False
                ) ::
                [Image] -> [Image]
            )
      ),
    -- vobject rejects an observance with more than one RRULE, which RFC 5545
    -- only says SHOULD NOT occur more than once.
    --
    -- [RFC 5545 section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- ; The following is OPTIONAL,
    -- ; but SHOULD NOT occur more than once.
    -- ;
    -- rrule /
    -- @
    exclusion
      "more than one RRULE in an observance"
      (rejects (inObservance ["RRULE:FREQ=YEARLY", "RRULE:FREQ=YEARLY;INTERVAL=2"]) :| [])
      (everywhere (\o -> o {observanceRecurrenceRules = S.take 1 (observanceRecurrenceRules o)})),
    -- vobject keeps only the first date-time of an RDATE in a time zone
    -- observance.
    exclusion
      "more than one date-time in the RDATE of an observance"
      (changes (inObservance ["RDATE:19700101T000000,19710101T000000"]) :| [])
      (everywhere (\o -> o {observanceRecurrenceDateTimes = S.fromList (concatMap oneDateTimePerRDate (S.toList (observanceRecurrenceDateTimes o)))})),
    -- vobject keeps only the first value of an EXDATE in a time zone
    -- observance too.
    exclusion
      "more than one value in the EXDATE of an observance"
      (changes (inObservance ["EXDATE:19700101T000000,19710101T000000"]) :| [])
      (mapObservanceExceptions oneValuePerExDate),
    -- dateutil, which vobject uses to read date-times, rejects a second of
    -- 60, which RFC 5545 allows for a leap second.
    -- vobject then reads the value as a DATE instead.
    --
    -- [RFC 5545 section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- time-second  = 2DIGIT        ;00-60
    -- ;The "60" value is used to account for positive "leap" seconds.
    -- @
    exclusion
      "leap seconds"
      (rendersInvalid (inEvent ["DTEND:19970630T235960Z"]) :| [])
      withoutLeapSeconds,
    -- vobject holds dates and date-times as Python's date and datetime, which
    -- start at the year 1.
    -- It rejects a DATE in the year 0, and reads a DATE-TIME in it as one in
    -- the year 2000.
    exclusion
      "the year 0"
      ( changes (inEvent ["DTSTART:00000101T000000Z"])
          :| [ rejects (inEvent ["DTSTART;VALUE=DATE:00000101"])
             ]
      )
      withoutYearZero,
    -- dateutil also rejects RRULEs in time zones whose BYxxx parts select no
    -- dates.
    exclusion
      "observance rules that select no dates"
      ( rejects
          ( withTimeZone
              [ "BEGIN:DAYLIGHT",
                "DTSTART:19821211T090658",
                "RRULE:FREQ=YEARLY;UNTIL=20030424T200646Z;BYDAY=35MO;BYMONTH=6",
                "TZOFFSETFROM:+0500",
                "TZOFFSETTO:+0600",
                "END:DAYLIGHT",
                "BEGIN:STANDARD",
                "DTSTART:20640505T210546",
                "TZOFFSETFROM:+0600",
                "TZOFFSETTO:+0500",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=Test:20200101T120000"]
          )
          :| []
      )
      (mapObservanceRules withoutByParts),
    -- vobject also reads the URL and SOURCE of a calendar, and the ATTENDEEs
    -- of an alarm, as TEXT.
    -- An EMAIL alarm needs its attendees, so this drops the whole alarm.
    exclusion
      "commas in the URIs of calendars and the attendees of alarms"
      ( changes (inCalendar ["URL:https://example.com/a,b"])
          :| [ changes (inCalendar ["SOURCE;VALUE=URI:https://example.com/a,b"]),
               changes (inAlarm ["ACTION:EMAIL", "TRIGGER:-PT5M", "DESCRIPTION:a", "SUMMARY:a", "ATTENDEE:mailto:a,b@example.com"])
             ]
      )
      ( (\calendar -> calendar {calendarURL = mfilter (hasNoTextSpecials . contentLineValueRaw . propertyB) (calendarURL calendar)})
          . (\calendar -> calendar {calendarSource = mfilter (hasNoTextSpecials . contentLineValueRaw . propertyB) (calendarSource calendar)})
          . everywhere (filter (all (hasNoTextSpecials . contentLineValueRaw . propertyB) . alarmAttendees) :: [Alarm] -> [Alarm])
      ),
    -- dateutil steps through every occurrence of an observance from its start
    -- to find the offset of a date-time in a time zone with more than one
    -- observance, which takes longer than the timeout for a rule more
    -- frequent than yearly over centuries.
    exclusion
      "observance rules more frequent than yearly"
      ( timesOut
          ( withTimeZone
              [ "BEGIN:STANDARD",
                "DTSTART:19671029T020000",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "RRULE:FREQ=SECONDLY",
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
      (mapObservanceRules (\rule -> rule {recurrenceRuleFrequency = FrequencyYearly})),
    -- dateutil also crashes on a time zone with more than one DAYLIGHT and
    -- no STANDARD, for a date-time before any of them, such as those with
    -- which vobject compares the time zone to UTC.
    exclusion
      "two DAYLIGHTs without a STANDARD"
      ( rejects
          ( withTimeZone
              [ "BEGIN:DAYLIGHT",
                "DTSTART:20321015T155554",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:DAYLIGHT",
                "BEGIN:DAYLIGHT",
                "DTSTART:20351016T230825",
                "TZOFFSETFROM:-0500",
                "TZOFFSETTO:-0400",
                "END:DAYLIGHT"
              ]
              ["DTSTART;TZID=Test:20200101T120000"]
          )
          :| []
      )
      (everywhere (\timeZone -> timeZone {timeZoneObservances = withAtMostOneDaylightWithoutStandard (timeZoneObservances timeZone)})),
    -- vobject hands the names and the identifier of a time zone to dateutil,
    -- which splits them into lines wherever Python sees a line break, and
    -- that includes the characters U+0085, U+2028 and U+2029 that TEXT
    -- allows.
    exclusion
      "Unicode line breaks in TZNAME"
      (rejects (inObservance ["TZNAME:a\x2029\&b"]) :| [])
      (everywhere (everywhere withoutUnicodeLineBreaks :: TimeZoneName -> TimeZoneName)),
    -- vobject rejects any parameter on TZNAME.
    exclusion
      "parameters on TZNAME"
      (rejects (inObservance ["TZNAME;LANGUAGE=en:EST"]) :| [])
      (everywhere (\name -> name {timeZoneNameLanguage = Nothing})),
    -- vobject trades 24 exact hours for a nominal day in the durations of
    -- the properties that it parses as durations, and renders hours and
    -- seconds without minutes, which the grammar does not allow.
    --
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- dur-time   = "T" (dur-hour / dur-minute / dur-second)
    -- dur-week   = 1*DIGIT "W"
    -- dur-hour   = 1*DIGIT "H" [dur-minute]
    -- dur-minute = 1*DIGIT "M" [dur-second]
    -- dur-second = 1*DIGIT "S"
    -- @
    exclusion
      "24 hours in a duration, and hours and seconds without minutes"
      ( changes (inEvent ["DURATION:PT24H"])
          :| [ rendersInvalid (inEvent ["DURATION:PT1H0M1S"]),
               changes (inTodo ["DTSTART:19960918T143000Z", "DURATION:PT24H"]),
               changes (inAlarm ["ACTION:AUDIO", "TRIGGER:-PT24H"]),
               changes (inAlarm ["ACTION:AUDIO", "TRIGGER:-PT5M", "REPEAT:1", "DURATION:PT24H"]),
               rendersInvalid (inFreeBusy ["FREEBUSY:19970308T160000Z/PT1H0M1S"])
             ]
      )
      ( everywhere (fmap durationThatVobjectKeeps :: Either DateTimeEnd Duration -> Either DateTimeEnd Duration)
          . everywhere (fmap durationThatVobjectKeeps :: Either DateTimeDue Duration -> Either DateTimeDue Duration)
          . everywhere (fmap durationThatVobjectKeeps :: (Repeat, Duration) -> (Repeat, Duration))
          . everywhere
            ( \case
                TriggerDuration relationship duration -> TriggerDuration relationship (durationThatVobjectKeeps duration)
                TriggerDateTime u -> TriggerDateTime u
            )
          . everywhere
            ( \case
                UTCPeriodStartDuration start duration -> UTCPeriodStartDuration start (durationThatVobjectKeeps duration)
                UTCPeriodStartEnd start end -> UTCPeriodStartEnd start end
            )
          . everywhere
            ( \case
                LocalPeriodStartDuration start duration -> LocalPeriodStartDuration start (durationThatVobjectKeeps duration)
                LocalPeriodStartEnd start end -> LocalPeriodStartEnd start end
            )
      ),
    -- vobject holds a duration as a Python timedelta, which is shorter than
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
      "long durations"
      (rejects (inEvent ["DURATION:P1000000000D"]) :| [])
      (everywhere (withDurationNumbersAtMost 100000000 100000000)),
    -- vobject crashes when it renders an RDATE of periods.
    exclusion
      "an RDATE of periods"
      (rejects (inEvent ["RDATE;VALUE=PERIOD:19970101T180000Z/PT1H"]) :| [])
      ( everywhere
          ( S.filter
              ( \case
                  RecurrenceDateTimesPeriods _ -> False
                  RecurrenceDateTimes _ -> True
                  RecurrenceDateTimesDates _ -> True
              )
          )
      ),
    -- vobject matches a TZID parameter to its VTIMEZONE case-sensitively,
    -- but an unquoted parameter value is case-insensitive.
    exclusion
      "a TZID that differs in case from its VTIMEZONE"
      ( rejects
          ( withTimeZone
              [ "BEGIN:STANDARD",
                "DTSTART:19671029T020000",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:STANDARD"
              ]
              ["X-A;VALUE=TIME;TZID=TEST:010203"]
          )
          :| []
      )
      withExactTimeZoneIdentifierParams,
    -- vobject also compares the TZID parameter of an RDATE, an EXDATE or a
    -- property that it does not know to the TZID of its VTIMEZONE without
    -- unescaping either of them, but one is escaped as a parameter value and
    -- the other as TEXT.
    -- An identifier that only a DTSTART refers to comes back unchanged, but
    -- this replaces those too, because that is simpler.
    --
    -- [RFC 6868 section 3](https://datatracker.ietf.org/doc/html/rfc6868#section-3)
    --
    -- @
    -- o  formatted text line breaks are encoded into ^n (U+005E, U+006E)
    -- @
    let -- A time zone with this identifier, escaped as TEXT, and an event with
        -- this TZID parameter, escaped as a parameter value.
        withTimeZoneNamed :: T.Text -> T.Text -> T.Text
        withTimeZoneNamed identifier param =
          withTimeZone
            (T.concat ["TZID:", identifier] : observanceWith [])
            [T.concat ["RDATE;TZID=", param, ":20200101T120000"]]
     in exclusion
          "time zone identifiers with escaped characters"
          ( rejects (withTimeZoneNamed "\\n" "^n")
              :| [ rejects (withTimeZoneNamed "a\\,b" "\"a,b\""),
                   rejects (withTimeZoneNamed "a\\;b" "\"a;b\""),
                   rejects (withTimeZoneNamed "a\\\\b" "a\\b"),
                   rejects (withTimeZoneNamed "a\"b" "a^'b"),
                   rejects (withTimeZoneNamed "a^b" "a^^b")
                 ]
          )
          (withPlainTimeZoneIdentifiers (T.all (`notElem` ['\n', ',', ';', '\\', '"', '^']))),
    -- An empty TZID parameter would otherwise get a placeholder value that
    -- refers to no VTIMEZONE.
    exclusion
      "empty time zone identifiers and Unicode line breaks in them"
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
                     [ "TZID:a\x2029\&b",
                       "BEGIN:STANDARD",
                       "DTSTART:19671029T020000",
                       "TZOFFSETFROM:-0400",
                       "TZOFFSETTO:-0500",
                       "END:STANDARD"
                     ]
                     ["DTSTART;TZID=a\x2029\&b:20200101T120000"]
                 )
             ]
      )
      (withPlainTimeZoneIdentifiers (\t -> not (T.null t) && withoutUnicodeLineBreaks t == t))
  ]

durationThatVobjectKeeps :: Duration -> Duration
durationThatVobjectKeeps = withoutHoursAndSecondsOnly . withoutWholeDaysOfHours

oneDateTimePerRDate :: RecurrenceDateTimes -> [RecurrenceDateTimes]
oneDateTimePerRDate = \case
  RecurrenceDateTimes dateTimes -> map RecurrenceDateTimes (oneDateTimeEach dateTimes)
  RecurrenceDateTimesDates ds -> map (RecurrenceDateTimesDates . NES.singleton) (NE.toList (NES.toList ds))
  RecurrenceDateTimesPeriods ps -> map (RecurrenceDateTimesPeriods . NES.singleton) (NE.toList (NES.toList ps))

oneValuePerExDate :: ExceptionDateTimes -> [ExceptionDateTimes]
oneValuePerExDate = \case
  ExceptionDateTimes dateTimes -> map ExceptionDateTimes (oneDateTimeEach dateTimes)
  ExceptionDateTimesDates ds -> map (ExceptionDateTimesDates . NES.singleton) (NE.toList (NES.toList ds))

oneDateTimeEach :: DateTimes -> [DateTimes]
oneDateTimeEach = map (DateTimes . NES.singleton) . NE.toList . NES.toList . unDateTimes

isReadAsTextAttachment :: Attachment -> Bool
isReadAsTextAttachment attachment = case attachment of
  AttachmentURI _ _ -> hasNoTextSpecials (contentLineValueRaw (propertyB attachment))
  AttachmentBinary _ _ -> False

withoutTrailingEmptyTexts :: NonEmpty Text -> NonEmpty Text
withoutTrailingEmptyTexts texts =
  fromMaybe (NE.head texts :| []) (NE.nonEmpty (reverse (dropWhile T.null (reverse (NE.toList texts)))))

withAtMostOneDaylightWithoutStandard :: Set TimeZoneObservance -> Set TimeZoneObservance
withAtMostOneDaylightWithoutStandard observances =
  let isStandard :: TimeZoneObservance -> Bool
      isStandard = \case
        TimeZoneObservanceStandard _ -> True
        TimeZoneObservanceDaylight _ -> False
   in if any isStandard observances then observances else S.take 1 observances

withoutOtherPropertiesNotReadAsText ::
  Map ContentLineName (NonEmpty OtherProperty) ->
  Map ContentLineName (NonEmpty OtherProperty)
withoutOtherPropertiesNotReadAsText =
  let isReadAsText :: OtherProperty -> Bool
      isReadAsText otherProperty =
        otherPropertyValueType (otherPropertyValue otherProperty) == ValueDataTypeText
          || hasNoTextSpecials (contentLineValueRaw (otherPropertyB otherProperty))
   in M.mapMaybe (NE.nonEmpty . NE.filter isReadAsText)

hasNoTextSpecials :: Text -> Bool
hasNoTextSpecials = not . T.any (`elem` [',', ';', '\\'])

withoutEmptyParamValue :: ParamValue -> ParamValue
withoutEmptyParamValue = \case
  ParamValueQuoted t -> if T.null t then ParamValueUnquoted "x" else ParamValueQuoted t
  ParamValueUnquoted ci -> if T.null (CI.original ci) then ParamValueUnquoted "x" else ParamValueUnquoted ci
