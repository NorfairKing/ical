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
  [ -- vobject drops a parameter whose value is empty, and renders an empty
    -- quoted value without quotes, but param-value allows an empty value.
    exclusion
      "empty parameter values"
      (inEvent ["ATTENDEE;CN=:mailto:a@example.com"] :| [])
      (everywhere withoutEmptyParamValue),
    -- vobject reads every property that it does not know, including those
    -- of RFC 7986, as TEXT: it escapes the semicolons and backslashes in a
    -- value of another type and keeps only what comes before its first comma.
    exclusion
      "unknown properties that are not TEXT"
      ( inEvent ["X-A;VALUE=URI:https://example.com/a,b"]
          :| [ inEvent ["IMAGE;VALUE=URI:https://example.com/a;b"],
               inEvent ["CONFERENCE;VALUE=URI:https://example.com/a,b"]
             ]
      )
      ( everywhere (M.mapMaybe (NE.nonEmpty . NE.filter isReadAsText) :: Map ContentLineName (NonEmpty OtherProperty) -> Map ContentLineName (NonEmpty OtherProperty))
          . everywhere (filter (hasNoTextSpecials . contentLineValueRaw . propertyB) :: [Image] -> [Image])
          . everywhere (filter (hasNoTextSpecials . contentLineValueRaw . propertyB) :: [Conference] -> [Conference])
      ),
    -- vobject also reads an ATTACH of an alarm as TEXT, and crashes when it
    -- renders a binary one.
    exclusion
      "attachments of alarms"
      (inAlarm ["ACTION:AUDIO", "TRIGGER:-PT5M", "ATTACH;ENCODING=BASE64;VALUE=BINARY:AA=="] :| [])
      (everywhere (\alarm -> alarm {alarmAttachments = S.filter isReadAsTextAttachment (alarmAttachments alarm)})),
    -- vobject requires a VTIMEZONE for a TZID parameter on any property,
    -- also on a property that it does not know, whose value the parameter
    -- does not apply to.
    -- It also decodes the value of any property with ENCODING=BASE64, and
    -- crashes when it renders it again.
    exclusion
      "TZID and ENCODING on unknown properties"
      ( inEvent ["X-A;TZID=Foo:x"]
          :| [ inEvent ["X-A;ENCODING=BASE64:YQ=="]
             ]
      )
      (everywhere (\otherProperty -> otherProperty {otherPropertyParameters = M.withoutKeys (otherPropertyParameters otherProperty) (S.fromList ["TZID", "ENCODING"])})),
    -- vobject keeps only the first value of the CATEGORIES of a calendar.
    exclusion
      "more than one value in the CATEGORIES of a calendar"
      (inCalendar ["CATEGORIES:a,b"] :| [])
      (\calendar -> calendar {calendarCategories = S.map (\c -> c {categories = NE.head (categories c) :| []}) (calendarCategories calendar)}),
    -- vobject rejects a VJOURNAL with more than one DESCRIPTION, which RFC
    -- 5545 allows.
    exclusion
      "more than one DESCRIPTION in a VJOURNAL"
      (inJournal ["DESCRIPTION:a", "DESCRIPTION:b"] :| [])
      (everywhere (\journal -> journal {journalDescriptions = S.take 1 (journalDescriptions journal)})),
    -- vobject drops an empty value at the end of a list of CATEGORIES or
    -- RESOURCES.
    exclusion
      "empty values at the end of a list"
      ( inEvent ["CATEGORIES:a,"]
          :| [ inEvent ["RESOURCES:a,"]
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
      ( inEvent ["REQUEST-STATUS:2.0;"]
          :| [ inEvent ["REQUEST-STATUS:2.0;a;"]
             ]
      )
      ( everywhere (\requestStatus -> requestStatus {requestStatusDescription = if T.null (requestStatusDescription requestStatus) then "x" else requestStatusDescription requestStatus})
          . everywhere (\requestStatus -> requestStatus {requestStatusExceptionData = mfilter (not . T.null) (requestStatusExceptionData requestStatus)})
      ),
    -- vobject crashes when it renders a BINARY value of a property that it
    -- does not know.
    exclusion
      "BINARY values of unknown properties"
      ( inEvent ["X-A;VALUE=BINARY;ENCODING=BASE64:AA=="]
          :| [ inEvent ["IMAGE;VALUE=BINARY;ENCODING=BASE64:AA=="]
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
    exclusion
      "more than one RRULE in an observance"
      (inObservance ["RRULE:FREQ=YEARLY", "RRULE:FREQ=YEARLY;INTERVAL=2"] :| [])
      (everywhere (\o -> o {observanceRecurrenceRules = S.take 1 (observanceRecurrenceRules o)})),
    -- vobject keeps only the first date-time of an RDATE in a time zone
    -- observance.
    exclusion
      "more than one date-time in the RDATE of an observance"
      (inObservance ["RDATE:19700101T000000,19710101T000000"] :| [])
      (everywhere (\o -> o {observanceRecurrenceDateTimes = S.fromList (concatMap oneDateTimePerRDate (S.toList (observanceRecurrenceDateTimes o)))})),
    -- dateutil, which vobject uses to read date-times, rejects a second of
    -- 60, which RFC 5545 allows for a leap second.
    exclusion
      "leap seconds"
      (inEvent ["DTEND:19970630T235960Z"] :| [])
      withoutLeapSeconds,
    -- vobject holds dates and date-times as Python's date and datetime, which
    -- start at the year 1.
    -- It rejects a DATE in the year 0, and reads a DATE-TIME in it as one in
    -- the year 2000.
    exclusion
      "the year 0"
      ( inEvent ["DTEND:00000101T000000Z"]
          :| [ inEvent ["DTSTART;VALUE=DATE:19960918", "DTEND;VALUE=DATE:00000101"]
             ]
      )
      withoutYearZero,
    -- dateutil also rejects RRULEs in time zones whose BYxxx parts select no
    -- dates.
    exclusion
      "observance rules that select no dates"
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
          :| []
      )
      (everywhere (\o -> o {observanceRecurrenceRules = S.map withoutByParts (observanceRecurrenceRules o)})),
    -- vobject also reads the URL and SOURCE of a calendar, and the ATTENDEEs
    -- of an alarm, as TEXT.
    -- An EMAIL alarm needs its attendees, so this drops the whole alarm.
    exclusion
      "commas in the URIs of calendars and the attendees of alarms"
      ( inCalendar ["URL:https://example.com/a,b"]
          :| [ inCalendar ["SOURCE;VALUE=URI:https://example.com/a,b"],
               inAlarm ["ACTION:EMAIL", "TRIGGER:-PT5M", "DESCRIPTION:a", "SUMMARY:a", "ATTENDEE:mailto:a,b@example.com"]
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
          :| []
      )
      (everywhere (\o -> o {observanceRecurrenceRules = S.map (\rule -> rule {recurrenceRuleFrequency = max FrequencyYearly (recurrenceRuleFrequency rule)}) (observanceRecurrenceRules o)})),
    -- dateutil also crashes on a time zone with more than one DAYLIGHT and
    -- no STANDARD, for a date-time before any of them, such as those with
    -- which vobject compares the time zone to UTC.
    exclusion
      "two DAYLIGHTs without a STANDARD"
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
          :| []
      )
      (everywhere (\timeZone -> timeZone {timeZoneObservances = withAtMostOneDaylightWithoutStandard (timeZoneObservances timeZone)})),
    -- vobject hands the names and the identifier of a time zone to dateutil,
    -- which splits them into lines wherever Python sees a line break, and
    -- that includes the characters U+0085, U+2028 and U+2029 that TEXT
    -- allows.
    exclusion
      "Unicode line breaks in TZNAME"
      (inObservance ["TZNAME:a\x2029\&b"] :| [])
      (everywhere (everywhere withoutUnicodeLineBreaks :: TimeZoneName -> TimeZoneName)),
    -- vobject rejects any parameter on TZNAME.
    exclusion
      "parameters on TZNAME"
      (inObservance ["TZNAME;LANGUAGE=en:EST"] :| [])
      (everywhere (\name -> name {timeZoneNameLanguage = Nothing})),
    -- vobject trades 24 exact hours for a nominal day in the durations of
    -- the properties that it parses as durations, and renders hours and
    -- seconds without minutes, which the grammar does not allow.
    exclusion
      "24 hours in a duration, and hours and seconds without minutes"
      ( inEvent ["DURATION:PT24H"]
          :| [ inEvent ["DURATION:PT1H0M1S"],
               inTodo ["DTSTART:19960918T143000Z", "DURATION:PT24H"],
               inAlarm ["ACTION:AUDIO", "TRIGGER:-PT24H"],
               inAlarm ["ACTION:AUDIO", "TRIGGER:-PT5M", "REPEAT:1", "DURATION:PT24H"],
               inFreeBusy ["FREEBUSY:19970308T160000Z/PT1H0M1S"]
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
                PeriodStartDuration start duration -> PeriodStartDuration start (durationThatVobjectKeeps duration)
                PeriodStartEnd start end -> PeriodStartEnd start end
            )
      ),
    -- vobject holds a duration as a Python timedelta, which is shorter than
    -- a billion days, but the grammar bounds no duration.
    exclusion
      "long durations"
      (inEvent ["DURATION:P1000000000D"] :| [])
      (everywhere (withDurationNumbersAtMost 100000000 100000000)),
    -- vobject crashes when it renders an RDATE of periods.
    exclusion
      "an RDATE of periods"
      (inEvent ["RDATE;VALUE=PERIOD:19970101T180000Z/PT1H"] :| [])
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
      ( withTimeZone
          [ "BEGIN:STANDARD",
            "DTSTART:19671029T020000",
            "TZOFFSETFROM:-0400",
            "TZOFFSETTO:-0500",
            "END:STANDARD"
          ]
          ["X-A;VALUE=TIME;TZID=TEST:010203"]
          :| []
      )
      withExactTimeZoneIdentifierParams,
    -- An empty TZID parameter would otherwise get a placeholder value that
    -- refers to no VTIMEZONE.
    exclusion
      "empty time zone identifiers and Unicode line breaks in them"
      ( withTimeZone
          [ "TZID:",
            "BEGIN:STANDARD",
            "DTSTART:19671029T020000",
            "TZOFFSETFROM:-0400",
            "TZOFFSETTO:-0500",
            "END:STANDARD"
          ]
          ["DTSTART;TZID=:20200101T120000"]
          :| [ withTimeZone
                 [ "TZID:a\x2029\&b",
                   "BEGIN:STANDARD",
                   "DTSTART:19671029T020000",
                   "TZOFFSETFROM:-0400",
                   "TZOFFSETTO:-0500",
                   "END:STANDARD"
                 ]
                 ["DTSTART;TZID=a\x2029\&b:20200101T120000"]
             ]
      )
      (withPlainTimeZoneIdentifiers (\t -> not (T.null t) && withoutUnicodeLineBreaks t == t))
  ]

durationThatVobjectKeeps :: Duration -> Duration
durationThatVobjectKeeps = withoutHoursAndSecondsOnly . withoutWholeDaysOfHours

oneDateTimePerRDate :: RecurrenceDateTimes -> [RecurrenceDateTimes]
oneDateTimePerRDate = \case
  RecurrenceDateTimes dateTimes -> case dateTimes of
    DateTimesFloating lts -> map (RecurrenceDateTimes . DateTimesFloating . NES.singleton) (NE.toList (NES.toList lts))
    DateTimesUTC us -> map (RecurrenceDateTimes . DateTimesUTC . NES.singleton) (NE.toList (NES.toList us))
    DateTimesZoned tzid lts -> map (RecurrenceDateTimes . DateTimesZoned tzid . NES.singleton) (NE.toList (NES.toList lts))
  RecurrenceDateTimesDates ds -> map (RecurrenceDateTimesDates . NES.singleton) (NE.toList (NES.toList ds))
  RecurrenceDateTimesPeriods ps -> map (RecurrenceDateTimesPeriods . NES.singleton) (NE.toList (NES.toList ps))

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

isReadAsText :: OtherProperty -> Bool
isReadAsText otherProperty =
  otherPropertyValueType (otherPropertyValue otherProperty) == ValueDataTypeText
    || hasNoTextSpecials (contentLineValueRaw (otherPropertyB otherProperty))

hasNoTextSpecials :: Text -> Bool
hasNoTextSpecials = not . T.any (`elem` [',', ';', '\\'])

withoutEmptyParamValue :: ParamValue -> ParamValue
withoutEmptyParamValue = \case
  ParamValueQuoted t -> if T.null t then ParamValueUnquoted "x" else ParamValueQuoted t
  ParamValueUnquoted ci -> if T.null (CI.original ci) then ParamValueUnquoted "x" else ParamValueUnquoted ci
