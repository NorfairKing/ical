# Changelog

## ical 0.4.0.0

* Times are whole numbers of seconds: `Time`, `DateTime`, `DateTimes`,
  `Period`, `Until`, `Trigger`, `Observance`, `Created`, `LastModified`,
  `DateTimeStamp` and `DateTimeCompleted` hold a `WholeTimeOfDay`,
  `WholeLocalTime` or `WholeUTCTime` instead of the types in `Data.Time`, which
  could hold a fraction of a second that iCalendar cannot represent.
  `floorUTCTime` and `toUTCTime`, and their counterparts for the other types,
  convert from and to the types in `Data.Time`.
  This makes `validateImpreciseUTCTime`, `validateImpreciseLocalTime` and
  `validateImpreciseTimeOfDay` unnecessary, so they are gone.
* `utcOffsetLocalTimeToUTC` and `utcOffsetUTCToLocalTime` replace
  `utcOffsetNominalDiffTime`.
  They also replace `utcOffsetTimeZone`, which is gone, because a `TimeZone`
  from `Data.Time` cannot hold the seconds of an offset.
  They keep a leap second when the offset is a whole number of minutes.
* A second 60 in UTC is only valid at 23:59:60, where UTC has its leap seconds.
  A time such as `20200101T120060Z` used to become `20200101T120100Z` silently.
  Strict parsing refuses it, and lenient parsing reads it as the second 59, as
  RFC 5545 section 3.3.5 recommends, reporting
  `PropertyTypeFixableErrorNotLeapSecond`.
  This is a breaking change: a `TimeUTC` with any other second 60 is not valid,
  and `wholeLocalTimeToUTC` and `utcOffsetLocalTimeToUTC` give the second 59
  instead of the next minute.
  `validateUTCTimeOfDay` checks a time of day in UTC.
* `durationSeconds` computes the length of a `Duration` as an `Integer`.
  `durDateSeconds`, `durTimeSeconds` and `durWeekSeconds` replace the functions
  that computed a `NominalDiffTime`.
* `durationDays` counts the days in a `Duration`, without its hours, minutes and
  seconds.

* An integer that does not fit, such as `INTERVAL=-1` or an `INTEGER` past the
  32-bit range, is a parse error instead of wrapping around into another number.
  A `PERCENT-COMPLETE` above 100 is a parse error too.
* The new module `ICal.Number` has the number conversions that the other modules
  use, which clamp a number that does not fit.
* `ICal.UnfoldedLine` exports `splitAtOctets` and `ICal.PropertyType.Class`
  exports `propertyTypeParameterP`.
* `anySingleParamB` is gone, use `ciToParamValue`.
* A `SentBy` that is not a mailto URI is no longer valid, as RFC 5545 section
  3.2.18 requires. This is a breaking change.
  `isMailtoCalAddress` checks the grammar of RFC 2368, except that it does not
  check that the part before the headers is a list of mailboxes, and it accepts a
  fragment.
  Strict parsing refuses such a `SENT-BY`, and lenient parsing omits only the
  parameter, reporting `ParameterParseFixableErrorNotMailtoURIOmitted`.
* Versions of `base64` before 1.0 are not supported any more.
  The dependency on `time-compat` is gone.

* The UNTIL of a recurrence rule follows RFC 5545 section 3.3.10 more closely.
  With a floating DTSTART, a UTC UNTIL is no longer valid, and lenient parsing
  reads its UTC clock time as floating, which is a guess.
  In a STANDARD or DAYLIGHT observance, the UNTIL must be in UTC, and lenient
  parsing converts a local UNTIL by TZOFFSETFROM, reporting
  `CalendarParseFixableErrorObservanceUntilNotUTC`.
  If that leaves the years 0 to 9999, parsing fails with
  `CalendarParseErrorObservanceUntilUnfixable`.
  With a DTSTART that is a date, in UTC or with a TZID, strict parsing refuses
  every UNTIL that does not match it, and lenient parsing repairs each of them.
  With a TZID, lenient parsing reads the UNTIL as a time in that time zone, and
  converts it by the offset in the VTIMEZONE that gives the latest time in UTC,
  reporting `CalendarParseFixableErrorUntilInTimeZoneGuess`.
  That keeps the last instance, but can also keep instances shortly after the
  UNTIL. Before, it read a date UNTIL as a time in UTC, which could drop the last
  instance.
  When a DTSTART becomes floating because its VTIMEZONE is missing, its UNTIL
  becomes floating too.
  Lenient parsing then reads a UTC UNTIL as a time in the time zone that is the
  furthest ahead of UTC, to keep the last instance, reporting
  `CalendarParseFixableErrorUntilWithoutTimeZoneGuess`.
* Dates and date-times are valid only in years that four digits can write,
  0 to 9999, as the `date-fullyear = 4DIGIT` grammar requires, and years before
  1000 render with leading zeros. `validateDay` checks the year.
  Parsing reads exactly four digits of year.
  An end during 9999-12-31 cannot get the date value type of its start, because
  the next day cannot be written, so parsing such an end fails with
  `CalendarParseErrorEndValueTypeUnfixable`.
* Strict parsing refuses a parameter on the `BEGIN` or the `END` of a calendar or a
  component, as in `BEGIN;X-A=b:VCALENDAR`, because the grammar in RFC 5545 sections
  3.4 and 3.6 has none.
  Lenient parsing omits it, reporting
  `PropertyFixableErrorDelimiterParameterOmitted`. Before, it did not report it.
  Lenient parsing used to fail on a `VALUE` other than `TEXT`, as in
  `END;VALUE=DATE:VEVENT`, and now omits that too.
* A `Calendar` is valid only with at least one component, as RFC 5545
  section 3.6 requires. Parsing a `VCALENDAR` without one fails with
  `CalendarParseErrorCalendarWithoutComponents`.
* An `ICalendar` is a `NonEmpty Calendar`, as `icalstream = 1*icalobject` in RFC
  5545 section 3.4 requires. Parsing a stream without one fails with
  `CalendarParseErrorStreamWithoutCalendars`, and components outside of a
  calendar are the fixable error
  `CalendarParseFixableErrorComponentOutsideCalendarOmitted`.
* A `Todo` may have a `DURATION` without a `DTSTART`, because RFC 10051
  section 11.1 drops the requirement of RFC 5545 section 3.6.2.
  No type shows this, so look for code that assumes a `todoDateTimeStart` beside
  the duration in `todoDateTimeDueDuration`.
* A `Calendar` is valid only when no two components of the same kind have the same
  `UID`, unless they have a `RECURRENCE-ID`, because RFC 5545 section 3.8.4.7
  requires unique ones.
  Strict parsing refuses other ones. Lenient parsing omits an exact copy, reporting
  `CalendarParseFixableErrorCopyOmitted`, and gives any other later component a new
  `UID`, reporting `CalendarParseFixableErrorDuplicateUIDReplaced`.
* A `Calendar` is valid only when each `RECURRENCE-ID` has the same form as the
  `DTSTART` of its series, as RFC 5545 section 3.8.4.4 requires, for events,
  to-dos and journals.
  Strict parsing refuses other ones, and lenient parsing converts them, reporting
  `CalendarParseFixableErrorRecurrenceIdentifierGuess`.
  This replaces the check that the `RECURRENCE-ID` of an event has the value type
  of the `DTSTART` of that same event, because a timed instance may be moved to a
  whole day. `validateMRecurrenceIdentifierMDateTimeStart` and
  `validateRecurrenceIdentifierDateTimeStart` are gone.
* Parsing omits an `RRULE` without a `DTSTART` as the fixable error
  `CalendarParseFixableErrorRecurrenceRuleOmittedWithoutStart`, because RFC 5545
  section 3.8.2.4 requires the `DTSTART`. Such a component was already not valid,
  but parsed anyway.
* A `Calendar` without a `METHOD` is valid only when each of its events has a
  `DTSTART`, as RFC 5545 section 3.6.1 requires.
  Strict parsing refuses other ones. Lenient parsing omits each event without a
  `DTSTART`, reporting `CalendarParseFixableErrorEventWithoutStartOmitted`.
  This includes an event whose `DTSTART` is omitted because it does not parse.
  It also includes an event with a `RECURRENCE-ID`, so the instance that it
  overrides stays as its series describes it.
  Parsing a calendar with nothing but such events fails with
  `CalendarParseErrorCalendarWithoutComponents`.
* Lenient parsing reads a date in a `DTSTART`, `DTEND`, `DUE`, `RECURRENCE-ID`,
  `EXDATE` or `RDATE` as a `DATE` when no `VALUE` parameter says that it is one, as
  in `DTSTART:20081006`, as the fixable error
  `PropertyFixableErrorDateWithoutValueDataType`.
  It omits a `TZID` on such a date, because RFC 5545 section 3.2.19 does not allow
  one, as the fixable error `PropertyTypeFixableErrorParameterOmitted`.
  Before, it omitted the property. Strict parsing still refuses it.
  `wrapDateTimeOrDateP` parses such a property, and `wrapDateTimesOrDatesP` one
  with a list of values.
* A `RELATED` parameter on a `TRIGGER` with a date-time is a fixable error,
  because RFC 5545 section 3.8.6.3 allows it only on a duration.
  Strict parsing refuses it, and lenient parsing omits it, reporting
  `PropertyTypeFixableErrorParameterOmitted`. Before, parsing ignored it.
* A `TZID` parameter on a `DATE` or on a time in UTC, as in
  `DTSTART;VALUE=DATE;TZID=America/New_York:20200101`, is a fixable error in
  every property, because RFC 5545 section 3.2.19 does not allow it.
  Strict parsing refuses it, and lenient parsing omits the `TZID`, reporting
  `PropertyTypeFixableErrorParameterOmitted`. Before, most parsers ignored it.
  A date-time or time that ends in `Z` but has a `TZID`, as in
  `DTSTART;TZID=America/New_York:20200101T000000Z`, now parses leniently, in UTC.
  Before, lenient parsing omitted the property, or failed when that was the
  required `DTSTAMP`.
  An `OtherProperty` with a `DATE` is not valid with a `TZID` parameter.
  `withoutTimeZoneIdentifierP` omits the `TZID` of such a value.
  `endsInUTCDesignator` tells whether a value is in UTC.
* Strict parsing of a date-time in UTC with a second 60 that is not a leap second,
  as in `DTSTART:20200102T120060Z`, gives that as the reason,
  `PropertyTypeFixableErrorNotLeapSecond`, and no longer that it could not parse
  the time. So does strict parsing of an `UNTIL`, and an `UNTIL` that is not a
  date or a date-time gives the error of the form that it looks like.
* `Version` follows the `vervalue` grammar: an optional minimum and a maximum
  `VersionIdentifier`. Parsing an empty `VERSION`, or one with more than two
  versions, fails with `PropertyParseErrorUnReadableVersion`.
  An escaped semicolon between the two, as in `VERSION:1.0\;2.0`, is not in that
  grammar. Strict parsing refuses it, and lenient parsing reads it as the
  separator, reporting `PropertyFixableErrorVersionEscapedSemicolon`.
  This is a breaking change.
* Every component keeps the properties that it has no field for, such as
  `X-` properties, as RFC 5545 section 3.6 allows `x-prop` and `iana-prop` in
  every component.
  The new fields are `calendarOtherProperties`, `eventOtherProperties`,
  `todoOtherProperties`, `journalOtherProperties`,
  `freebusyOtherProperties`, `timeZoneOtherProperties`,
  `observanceOtherProperties` and `alarmOtherProperties`.
  Each such property is an `OtherProperty`, whose `OtherPropertyValue` has
  the value type that its `VALUE` parameter gives, TEXT by default.
  It holds a `NonEmpty` list of values for DATE, DATE-TIME, DURATION, FLOAT,
  INTEGER, PERIOD and TIME, as in `X-A;VALUE=DATE:20200101,20200102`, because RFC
  5545 section 3.3 describes a list of values for those.
  RFC 5545 describes one for TEXT too, but a TEXT is always one value, because
  many programs forget to escape a comma in it.
  The date-times, times or periods in a list must all have the same `TZID`, or
  none.
  Lenient parsing omits the times in UTC from a list of times with a `TZID`, as
  `PropertyTypeFixableErrorUTCValueOmitted`.
  Parsing leaves out a property without any value that fits its value type,
  as the fixable error `CalendarParseFixableErrorUnparsablePropertyOmitted`,
  which says why.
  Such a property must not have the name of a property that ical knows,
  which `knownPropertyNames` lists, because RFC 5545 gives each of those the
  components that it may occur in. Parsing leaves out such a property in a
  component that does not allow it, as the fixable error
  `CalendarParseFixableErrorPropertyNotInComponent`.
  The `TZID` of a date-time or time in such a property needs a `VTIMEZONE`
  too. `alarmTimeZoneIdentifierParams` and `timeZoneTimeZoneIdentifierParams`
  collect those.
  The value data of a value type that ical does not know must be made of
  `VALUE-CHAR`s.
  The parameters of such a property must not include those that parsing its
  value type reads, which `valueTypeParameterNames` lists, such as the `TZID`
  of a floating date-time.
  Parsing omits such a parameter as the fixable error
  `PropertyTypeFixableErrorParameterOmitted`.
  A parameter that RFC 5545, RFC 7986 or RFC 9253 defines, such as `RSVP`, must have
  values that its grammar allows, whatever property it is on.
  Parsing fixes what the parser of that parameter can fix, such as a quoted
  `PARTSTAT`, and refuses the property otherwise.
  `Time` and `FloatingPoint` have `Ord` instances.
* A parameter can occur more than once where its property allows that, such as
  `X-FOO;X-A=1;X-A=2:hi`, which is not the same as `X-FOO;X-A=1,2:hi`.
  Strict parsing used to refuse it, and lenient parsing only kept the last
  occurrence.
  This is a breaking change: `contentLineValueParams` and
  `otherPropertyParameters` are a
  `Map ParamName (NonEmpty (NonEmpty ParamValue))`, with the values of each
  occurrence, and so are the arguments of `lookupParam`, `optionalParam` and
  `listParam`.
  `paramMap` groups a list of parameters into such a map, `paramList` does the
  opposite, and `insertParamOccurrences` inserts a parameter that is repeated.
  `insertParamRepeatedly` does so for a parameter with one value per occurrence.
  - On a property that ical knows, `parametersAtMostOnce` lists the parameters
    that its grammar allows at most once. Repeating one is the fixable error
    `PropertyFixableErrorDuplicateParameter`, which replaces
    `ContentLineFixableErrorDuplicateParameter`.
    Its last occurrence is kept, except for a parameter with a list of values:
    `DELEGATED-FROM`, `DELEGATED-TO`, `DISPLAY`, `FEATURE` and `MEMBER`.
    The lists of those are combined, as the fixable error
    `PropertyFixableErrorListParameterRepeated`.
    `parametersAtMostOnceWithBinary` has those that the grammar only limits with
    a `BINARY` value.
  - On any other property, every parameter can occur more than once, also one
    that ical knows, such as `LANGUAGE`.
  - Where ical needs a single value, such as the `VALUE` of any property,
    occurrences that agree are read as one.
    Reading the last one when they do not agree is the fixable error
    `ParameterParseFixableErrorConflictingOccurrences`.
    `paramValuesEquivalent` compares them.
  - When an occurrence of a repeated parameter does not parse, but another one
    does, lenient parsing omits only that occurrence, as the fixable error
    `ParameterParseFixableErrorUnparsableOccurrenceOmitted`.
    On a property that ical knows, this is for the parameters that it allows at
    most once, and comes before keeping the last one or combining the lists.

* A `Calendar` is valid only with a `VTIMEZONE` for every `TZID` parameter
  value in it, as RFC 5545 requires. Parsing a date-time whose `TZID` has no
  `VTIMEZONE` makes it floating, as a fixable error.
  The fixable error is `CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone`.
* An unquoted `TZID` parameter value refers to a `VTIMEZONE` whose `TZID`
  differs from it only in case, because RFC 5545 section 3.2 makes unquoted
  parameter values case-insensitive, and parsing keeps the case it is written
  in. A quoted one refers only to a
  `VTIMEZONE` with exactly its `TZID`, as erratum 5505 allows quoting it, and
  parsing keeps its quotes.
  `calendarTimeZoneMap` now maps each `TZID` parameter value in a calendar to
  the `VTIMEZONE` it refers to, instead of each `VTIMEZONE` to its own `TZID`.
  `timeZoneIdentifierParamRefersTo` decides which `VTIMEZONE` a `TZID`
  refers to.
* `calendarTimeZoneIdentifierParams` collects the `TZID` parameter values of a
  calendar.
  `eventTimeZoneIdentifierParams`, `todoTimeZoneIdentifierParams`,
  `journalTimeZoneIdentifierParams` and `freeBusyTimeZoneIdentifierParams`
  collect those of a component, and the other `...TimeZoneIdentifierParams`
  functions those of a property or a value.
* A `Calendar` is valid only if no two of its `VTIMEZONE`s have `TZID`s that
  the same `TZID` parameter value would refer to, as RFC 5545 section 3.8.3.1
  says that the `TZID` identifies the `VTIMEZONE`.
  Because unquoted parameter values are case-insensitive, this includes
  `TZID`s that differ in case only.
  Parsing omits all but the first such `VTIMEZONE`, as the fixable error
  `CalendarParseFixableErrorDuplicateTimeZoneOmitted`.

* A `FormatType` holds a `formatTypeName` and a `formatTypeSubtypeName`,
  each a `RegName`, as `type-name "/" subtype-name` requires. A `RegName` has
  at most 127 `reg-name-chars` and compares case-insensitively, as media types
  do. `FormatType` no longer has an `IsString` instance.
* The `Other` constructors of `EventParticipationStatus`,
  `TodoParticipationStatus`, `JournalParticipationStatus`, `ParticipationRole`,
  `Display`, `Feature` and `ValueDataType` hold an unquoted `x-name` or
  `iana-token` that no other constructor represents, as their grammars
  require. Parsing a property with any other value of these parameters omits
  it as a fixable error.
  `validParameterP` parses a parameter that must be valid, and fails with
  `ParameterParseErrorInvalidValue` otherwise.
  `knownValueDataTypes` lists the value types that RFC 5545 and RFC 9253 define.
* `CalendarUserType`, `FreeBusyTimeType` and `RelationshipType` have `Other`
  constructors too, so an unknown `CUTYPE`, `FBTYPE` or `RELTYPE` value is
  kept as written. Parsing used to replace it with `UNKNOWN`, `BUSY` or
  `PARENT`, which RFC 5545 says to treat it as, and did the same to a quoted
  known value.
* Parsing a quoted value of `VALUE`, `PARTSTAT`, `ROLE`, `DISPLAY`, `FEATURE`,
  `FMTTYPE`, `CUTYPE`, `FBTYPE`, `RELTYPE`, `ENCODING`, `RANGE`, `RELATED` or
  `RSVP`, whose grammars have no quotes, unquotes it as the fixable
  error `ParameterParseFixableErrorQuotedValue`, which names the parameter.
  So `ROLE="CHAIR"` parses leniently as `ParticipationRoleChair`.
  `validUnquotedParameterP` and `unquotedParameterValueP` parse such values.

* An `Observance` is valid only with `RDATE`s of local date-times, as RFC 5545
  requires. Parsing any other `RDATE` in an observance omits it as a fixable
  error.
  `isObservanceRecurrenceDateTimes` tells whether `RDATE`s are valid in an
  observance.

* `DateTimeStamp` and `DateTimeCompleted` hold a UTC time, because `DTSTAMP`
  and `COMPLETED` must be in UTC. Parsing one that is not reads it as if it
  were in UTC, as the fixable error `PropertyFixableErrorDateTimeNotUTC`.
  `utcDateTimeP` parses such a date-time.
* `CREATED`, `LAST-MODIFIED`, `COMPLETED`, `DTSTAMP` and `REQUEST-STATUS` with a
  `VALUE` parameter that gives another value type, as in
  `CREATED;VALUE=TEXT:20200101T000000Z`, no longer parse strictly.
  Lenient parsing ignores the parameter, as the fixable error
  `PropertyFixableErrorWrongValueDataType`, if the value parses without it.
  Otherwise it omits the property, or fails when that is the required `DTSTAMP`.
  The `VALUE` of these properties was not looked at before, so one in quotes, as
  in `CREATED;VALUE="DATE-TIME":20200101T000000Z`, is now a fixable error too.

* A `GEO` latitude of -90, the South Pole, is valid.
* `GEO` renders its floats without an exponent, as the `float` grammar
  requires: `0.05` instead of `5.0e-2`.
* `GEO` and `FLOAT` values parse with a leading `+`, as the grammar allows.
  `parseFloat` and `renderFloat` parse and render them.
  Parsing a float outside the grammar, such as `1e1`, `.5` or `5.`, reads it
  as Haskell reads a number, with a missing whole part or fraction read as
  zero, as the fixable error
  `PropertyTypeFixableErrorFloatNotInGrammar`, which `parseFloat` reports.
* `GEO` is a pair of `FLOAT`s instead of a `TEXT`, so `GEO;VALUE=FLOAT` parses and
  `GEO;VALUE=TEXT` does not. Escapes in it, as in `GEO:12.3\;45.6`, are the
  fixable error `PropertyFixableErrorGeographicPositionTextEncoded`.
* A backslash in a `TEXT` that does not start one of the escapes that RFC 5545
  section 3.3.11 defines, such as `\"`, is the fixable error
  `PropertyTypeFixableErrorUndefinedEscape`. Lenient parsing keeps it as before,
  except in front of a double quote or a colon, where it is now omitted.
* A comma or a semicolon in a `TEXT` without a backslash, as in `SUMMARY:a,b`, is
  the fixable error `PropertyTypeFixableErrorUnescapedSeparator`. Lenient parsing
  keeps it, as before.
* A `VersionIdentifier` cannot hold a backslash.
* A `BOOLEAN` value parses in any case, as in `X-A;VALUE=BOOLEAN:true`, because
  RFC 5545 section 3.3.2 makes these values case-insensitive, and renders in upper
  case.
  Before, strict parsing refused such a value, and lenient parsing left out its
  property.
  `ICal.PropertyType.Class` exports `asciiToUpper`.

* `TodoStatus` has the statuses `COMPLETED` and `IN-PROCESS` of a to-do, which
  RFC 5545 section 3.8.1.11 defines, as `TodoStatusCompleted` and
  `TodoStatusInProcess`.
  Parsing used to refuse both.
  `TodoStatusInProcess` replaces `StatusInProgress`, which parsed and rendered
  as `IN-PROGRESS`, a status that does not exist.
  `STATUS:IN-PROGRESS`, which older versions of ical rendered, no longer parses.
  Strict parsing refuses it, and lenient parsing leaves it out, as for any other
  unknown status.
* `TodoStatus` has the statuses `PENDING` and `FAILED` of a to-do, which RFC
  10051 section 11.2 adds, as `TodoStatusPending` and `TodoStatusFailed`.
  Parsing used to refuse both.
* `EventStatus`, `TodoStatus` and `JournalStatus` replace `Status`, because RFC
  5545 section 3.8.1.11 gives each component its own statuses.
  Before, an event could have a `STATUS:DRAFT`, which only a journal entry can
  have. Now strict parsing refuses it, and lenient parsing leaves it out, as for
  any other unknown status.
  This is a breaking change: `StatusCancelled` is now `EventStatusCancelled`,
  `TodoStatusCancelled` or `JournalStatusCancelled`, and the other constructors
  get the prefix of their component, such as `EventStatusConfirmed`.
* `EventParticipationStatus`, `TodoParticipationStatus` and
  `JournalParticipationStatus` replace `ParticipationStatus`, because RFC 5545
  section 3.2.12 gives each component its own values for `PARTSTAT`.
  Before, an attendee of an event could have `PARTSTAT=COMPLETED`, which only an
  attendee of a to-do can have. Now strict parsing refuses it, and lenient
  parsing leaves it out, which means `NEEDS-ACTION`, as the fixable error
  `ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted`.

  This is a breaking change: `eventAttendees`, `todoAttendees` and
  `journalAttendees` hold an `EventAttendee`, a `TodoAttendee` and a
  `JournalAttendee`, which each have the participation status next to an
  `Attendee` with everything else.
  Build one with `makeEventAttendee (makeAttendee address)`, and likewise
  `makeTodoAttendee` or `makeJournalAttendee`.
* The values of `CALSCALE`, `CLASS`, `STATUS`, `TRANSP` and `ACTION` parse in any
  case, because RFC 5545 section 2 makes enumerated property values
  case-insensitive, and render in upper case.
  Before, strict parsing refused `STATUS:cancelled` and `TRANSP:transparent`, and
  lenient parsing left them out.
  An alarm with `ACTION:display` must now have a `DESCRIPTION`, like any other
  `DISPLAY` alarm, and one with `ACTION:email` a `DESCRIPTION`, a `SUMMARY` and
  an `ATTENDEE`.
  This is a breaking change: a `ClassificationOther` or `ActionOther` with a known
  value in any case, such as `ClassificationOther "public"`, is no longer valid.

* `requestStatusCode` is a `RequestStatusCode`, which holds the levels of
  `1*DIGIT 1*2("." 1*DIGIT)`, each a `RequestStatusLevel` of the digits as
  written, so `2.01` renders as `2.01`. Parsing a `REQUEST-STATUS` with any
  other code omits it as a fixable error.
* `requestStatusExceptions :: [Text]` is now
  `requestStatusExceptionData :: Maybe Text`, because the grammar allows at
  most one `extdata`. Parsing unescaped semicolons in it keeps them, as the
  fixable error `PropertyFixableErrorRequestStatusUnescapedSemicolon`.
* `makeRequestStatus` takes only the required code and description.

* **Breaking:** a `Period` can also be in local time, either floating or with a
  `TZID`, as RFC 5545 section 3.3.9 and its erratum 7332 describe.
  It is now a `PeriodFloating`, a `PeriodUTC` or a `PeriodZoned`, which hold a
  `UTCPeriod` or a `LocalPeriod`.
  `UTCPeriodStartEnd` and `UTCPeriodStartDuration` replace `PeriodStartEnd` and
  `PeriodStartDuration`, and `LocalPeriodStartEnd` and
  `LocalPeriodStartDuration` are the same for local time.
  `freeBusyIntervals` and `makeFreeBusyIntervals` use `UTCPeriod`, because
  `FREEBUSY` must be in UTC.
  The periods of one `RDATE` share their `TZID`. If that has no `VTIMEZONE`,
  they become floating, as the fixable error that date-times have.
  A `TZID` on an `RDATE` of periods in UTC is a fixable error, which omits the
  `TZID`. It used to be dropped silently.
* A `UTCPeriodStartDuration` has a positive duration, as the grammar requires:
  a zero duration is not valid. Parsing a period that is not valid, including
  one whose start is not before its end, omits its property as a fixable
  error.

* A `URI` or `CalAddress` has a scheme, as RFC 3986 section 3 requires of a
  URI. Parsing a property with a relative reference omits it as a fixable
  error.
* Parsing a property that can occur more than once, such as `ATTENDEE` or
  `RDATE`, omits it as a fixable error when it cannot be parsed, as it
  already did for properties that can occur at most once.
  Parsing either kind omits a property that does not parse as the fixable
  error `CalendarParseFixableErrorUnparsablePropertyOmitted`, which says why.
  A property that can occur at most once and parses but is not valid is still
  omitted as `CalendarParseFixableErrorInvalidPropertyOmitted`.

* An `Image` with a `FormatType` is valid only when that is an image, such as
  `image/png`, as RFC 7986 section 5.10 requires.
  Strict parsing refuses an `IMAGE` with any other `FMTTYPE`, and lenient parsing
  omits it as a fixable error, from `PropertyParseErrorImageFormatTypeNotImage`.
  This is a breaking change.

* A `Method` is an `iana-token`, as the grammar requires. Parsing a `METHOD`
  with any other value omits it as a fixable error.

* `CATEGORIES` and `RESOURCES` hold at least one text, as the grammar requires:
  `categories` and `resources` are `NonEmpty`s, and `makeCategories` and
  `makeResources` take a `NonEmpty Text`. A text may be empty, so
  `CATEGORIES:` holds one empty category.
* `RESOURCES` keeps its `ALTREP` parameter, which RFC 5545 section 3.8.1.10 allows.
  Parsing used to drop it without reporting that.
  A `RESOURCES` with an `ALTREP` that does not parse is now omitted as a fixable
  error.
  The new field is `resourcesAlternateTextRepresentation`, which breaks code that
  constructs a `Resources` without `makeResources`.

* A `UTCOffset` is less than a day, as the grammar requires an hour of at most
  23. Parsing an offset with an hour above 23, or a minute or second above 59,
  fails.
  Parsing an offset without a sign reads it as ahead of UTC, as the fixable
  error `PropertyTypeFixableErrorUTCOffsetWithoutSign`. Parsing `-0000` or
  `-000000`, which RFC 5545 does not allow, reads it as no offset, as the
  fixable error `PropertyTypeFixableErrorUTCOffsetNegativeZero`.
  `parseUTCOffset` is a `Conform` parser that reports these.

* `RDATE`, `EXDATE` and `FREEBUSY` hold at least one value, as the grammar
  requires: `DateTimes`, `RecurrenceDateTimes` and `ExceptionDateTimes` hold
  `NESet`s, `freeBusyIntervals` is a `NonEmpty`, and `DateTimesEmpty` is gone.
  Parsing one of these properties without a value omits it as a fixable error,
  from `PropertyTypeParseErrorEmptyList`.
  `makeFreeBusyIntervals` takes a `NonEmpty UTCPeriod`.
  `valueListP`, `propertyTypeNonEmptyB`, `propertyTypeNESetP` and
  `propertyTypeNESetB` parse and render these lists.
  `textListP` and `viaTextListP` parse a list of TEXT.
  `NESet` has a `Validity` instance, and `NESet Date` has an `IsPropertyType`
  instance.
* Lenient parsing keeps the good values of a list with a bad one, as in
  `EXDATE;VALUE=DATE:20200102,a`, where it used to omit the whole property, so
  that a cancelled instance came back.
  This is for `EXDATE`, `RDATE`, `FREEBUSY` and the lists in an
  `OtherPropertyValue`.
  It reports each value that does not parse as
  `PropertyTypeFixableErrorUnparseableValueOmitted`, and omits the property only
  if no value is left.
  In a list of date-times or periods with a `TZID` and only some values in UTC,
  those are the bad ones, because RFC 5545 section 3.2.19 says that a `TZID` must
  not apply to them. It reports them as `PropertyTypeFixableErrorUTCValueOmitted`.
  It reads an escaped comma in such a list, as in `20200102\,20200103`, as a
  separator, because no such value can have a comma in it, and reports
  `PropertyTypeFixableErrorEscapedListSeparator`.
  In a list without a `VALUE`, as in `EXDATE:20200102,a`, it keeps the dates if
  at least one value is a date exactly and none is a date-time.
  Strict parsing still refuses such a list.
* **Breaking:** an `RDATE` or `EXDATE` can have both floating date-times and
  date-times in UTC, as in `RDATE:19970714T123000Z,19970715T083000`, because
  RFC 5545 sections 3.8.5.1 and 3.8.5.2 do not forbid it.
  Before, strict parsing refused it, and lenient parsing omitted the property.
  `DateTimes` now holds an `NESet DateTime`, which is valid only if its
  date-times have the same `TZID`, or all have none.
  `unDateTimes` replaces `toSet` in `ICal.PropertyType.DateTimes`, which is
  gone.
  `dateTimeTimeZone` gives the `TZID` of a `DateTime`.
  `parseTimesListText` and `parseTimesSetText` are gone, because nothing used
  them any more.

* The `FREEBUSY` properties of a `VFREEBUSY` render in ascending order of start
  time and then end time, as RFC 5545 section 3.8.2.6 recommends.
  Before, every period with an end came before every period with a duration.
  A property with several periods is placed by its earliest one, and the periods
  within a property keep their order.

* The `EMAIL` parameter of RFC 7986 is supported on `ATTENDEE` and `ORGANIZER`,
  as `attendeeEmails` and `organizerEmails`.
  Those are lists, because no grammar limits how often it can occur.
  Parsing reads a comma-separated list in one `EMAIL` as several, as the fixable
  error `ParameterParseFixableErrorListInsteadOfOccurrences`.
* **Breaking:** `alarmAttendees` and `freebusyAttendees` hold a `BareAttendee`
  instead of an `Attendee`, and `makeEmailAlarm` takes one.
  It has only an address, a `LANGUAGE` and any number of `EMAIL`s, as
  `bareAttendeeEmails`, because RFC 5545 section 3.8.4.1 does not allow `CN`,
  `ROLE`, `PARTSTAT`, `RSVP`, `CUTYPE`, `MEMBER`, `DELEGATED-TO`,
  `DELEGATED-FROM`, `SENT-BY` and `DIR` on an `ATTENDEE` in a `VALARM` or a
  `VFREEBUSY`.
  Strict parsing refuses them there. Lenient parsing omits them and keeps the
  `ATTENDEE`, reporting `PropertyFixableErrorParticipationParameterOmitted` for
  each of them.
  This includes the examples of a `VFREEBUSY` in RFC 5546 section 4.3.2 and RFC
  6638 appendix B.5.

* The `FEATURE` and `LABEL` parameters of RFC 7986 are supported, as `Feature`
  and `Label`.

* The `NAME` property of RFC 7986 is supported on `VCALENDAR`, as
  `calendarNames`.

* A `Calendar` is valid only if each `NAME`, and each `DESCRIPTION`, is in a
  different language, as RFC 7986 sections 5.1 and 5.2 require.
  Language tags compare case-insensitively, whether they are quoted or not, and
  at most one of each may have no `LANGUAGE`.
  `languageTag` gives what they compare by.
  Parsing omits all but the first in each language, as the fixable error
  `CalendarParseFixableErrorDuplicateLanguageOmitted`.

* `CATEGORIES` is supported on `VCALENDAR`, as `calendarCategories`, as RFC
  7986 allows.

* The `REFRESH-INTERVAL` and `SOURCE` properties of RFC 7986 are supported on
  `VCALENDAR`, as `calendarRefreshInterval` and `calendarSource`. A
  `REFRESH-INTERVAL` that is not positive is invalid.

* Parsing a `REFRESH-INTERVAL`, `SOURCE` or `CONFERENCE` without the `VALUE`
  parameter that RFC 7986 requires assumes the only value type that it can have,
  as the fixable error `PropertyFixableErrorMissingValueDataType`.
  `wrapPropertyTypeWithoutDefaultP` parses such a property.

* The `CONFERENCE` property of RFC 7986 is supported on `VEVENT` and `VTODO`, as
  `eventConferences` and `todoConferences`.

* The `COLOR` property of RFC 7986 is supported on `VCALENDAR`, `VEVENT`,
  `VTODO` and `VJOURNAL`. Its value must be a CSS3 color name, in any case,
  and is stored in lower case.

* RFC 9253, Support for iCalendar Relationships, is supported:
  - The `CONCEPT`, `LINK` and `REFID` properties, as `Concept`, `Link` and
    `ReferenceIdentifier`, on every component, such as `eventConcepts`,
    `eventLinks` and `eventReferenceIdentifiers`.
    They used to be other properties.
    Parsing leaves them out of a `VCALENDAR` itself, as the fixable error
    `CalendarParseFixableErrorPropertyNotInComponent`.
  - `RELATED-TO` on every component, so on `VALARM`, `VFREEBUSY`, `VTIMEZONE`,
    `STANDARD` and `DAYLIGHT` too.
  - `relatedToRelative` is a `Relative`, which is a UID, a URI or a text,
    and `makeRelatedTo` takes a `UID`.
    A `PARENT`, `CHILD` or `SIBLING` relationship must have a UID. Parsing reads
    a text as a UID, as the fixable error
    `PropertyFixableErrorHierarchicalRelationshipWithText`, and leaves out a
    `RELATED-TO` with a URI.
    `isHierarchicalRelationshipType` tells which types these are.
  - The `GAP` parameter, as `relatedToGap`, and the `LINKREL` parameter, as
    `linkRelations`.
    A `LINK` can have more than one `LINKREL`. Parsing reads a comma-separated
    list in one `LINKREL` as several, as the fixable error
    `ParameterParseFixableErrorListInsteadOfOccurrences`.
  - The relationship types `FINISHTOSTART`, `FINISHTOFINISH`, `STARTTOFINISH`,
    `STARTTOSTART`, `FIRST`, `NEXT`, `DEPENDS-ON`, `REFID` and `CONCEPT`.
  - The value types `UID` and `XML-REFERENCE`, the latter as `XMLReference`, a
    `URI` with an anchor. Parsing percent-encodes square brackets in that
    anchor, which a URI does not allow, as the fixable error
    `PropertyTypeFixableErrorXMLReferenceUnencodedBrackets`.

* Every constructor and record field is named after its type, so a name says
  which type it belongs to. For example, `TypeDate` is now `ValueDataTypeDate`,
  `Daily` is `FrequencyDaily`, `January` is `MonthJanuary`, `QuotedParam` is
  `ParamValueQuoted` and `CalendarParseError` the constructor of
  `ICalParseError` is `ICalParseErrorCalendar`. `ComponentName` is a newtype.

* More violations of RFC 5545 are fixable errors: strict parsing rejects them
  and lenient parsing repairs them.
  - Control characters in a content line are removed.
  - A property or parameter with a name outside of ASCII is omitted.
  - A parameter given more than once keeps its last occurrence.
  - A `DTEND` or `DUE` of another value type than `DTSTART` takes the value
    type of `DTSTART`.
  - A `DURATION` beside a `DTEND` or `DUE` is omitted.
  - A `REPEAT` without a `DURATION` in an alarm, or the other way around, is
    omitted. Strict parsing used to drop it silently.
  - Content lines after the end of a component, such as a second calendar
    given to `parseVCalendar`, are omitted. Strict parsing used to drop them
    silently.
  - All but the first `ATTACH` of an `AUDIO` alarm are omitted, exact copies too.
    An `Alarm` with more than one is no longer valid, which is a breaking change.

* A `PERCENT-COMPLETE` that does not fit its representation is refused with
  `PropertyParseErrorIntegerOutOfRange`. `PERCENT-COMPLETE:300` used to read
  as 44.

* `SequenceNumber` holds an `Int32`, the whole range of INTEGER, instead of a
  `Word16`. `SEQUENCE:70000` used to read as 4464.

* A `PRIORITY` outside of 0 to 9 is invalid, and parsing it is a fixable error
  that clamps it to the nearest bound. `PRIORITY:300` used to read as 44.

* Content lines are folded by octets instead of characters.
* `parseICalendarByteString` reads a line that is folded in the middle of a UTF-8
  character, as RFC 5545 section 3.1 asks, as the new fixable error
  `UnfoldingFixableErrorFoldedInsideCharacter`. It used to be an unfixable
  `ICalParseErrorTextDecoding`. `ICal.UnfoldedLine` exports `decodeFoldedText`,
  which does this.

* `VALARM` subcomponents of a `VTODO` and `IMAGE` properties of a `VTODO` or
  `VJOURNAL` are kept.

* An `UnfoldedLine` with a line break in it is invalid. Parsing reads an LF that is not
  part of a CRLF as a line break, and removes a CR that is not part of one,
  both as fixable errors.

* An `Observance` has its `EXDATE`s in `observanceExceptionDateTimes`, as
  RFC 5545 section 3.8.5.1 and erratum 8398 allow.
  Strict parsing used to refuse them and lenient parsing used to omit them.
* A `DTEND` or `DUE` must be later than the `DTSTART`, as RFC 5545 sections
  3.8.2.2 and 3.8.2.3 and erratum 4626 require.
  Parsing omits any other one, as the fixable error
  `CalendarParseFixableErrorEndNotLaterOmitted`.
  Two date-times in different time zones are not compared.
  Two `TZID`s that differ only in case are the same time zone in this comparison,
  unless both are quoted, as `timeZoneIdentifierParamsReferToSame` tells.
* **Breaking:** A `DTEND` or `DUE` of an `Event` or `Todo` must be floating
  exactly when the `DTSTART` is, as RFC 5545 sections 3.8.2.2 and 3.8.2.3
  require.
  UTC beside a time zone stays valid.
  Strict parsing refuses any other combination, and lenient parsing makes the
  end fit the start.
  Date-times whose `TZID` has no `VTIMEZONE` still become floating as the
  fixable error `CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone`,
  which can be all that an end beside a floating start needs.
  The new fixable errors are:
  - `CalendarParseFixableErrorEndUTCReadAsFloating`: the start is floating, so
    the `Z` of the end is ignored.
  - `CalendarParseFixableErrorEndTimeZoneDropped`: the start is floating, or
    becomes floating because its `TZID` has no `VTIMEZONE`, so the end becomes
    floating too.
  - `CalendarParseFixableErrorEndFloatingReadLikeStart`: the floating end is
    read in UTC or in the time zone of the start.
  - `CalendarParseFixableErrorEndReadInTimeZoneOfStart`: the `TZID` of the end
    has no `VTIMEZONE`, so the end is read in the time zone of the start.
  - `CalendarParseFixableErrorEndWithoutTimeZoneOmitted`: one of the two is in
    UTC and the other has a `TZID` without a `VTIMEZONE`, so the end is omitted.
* **Breaking:** The `DTSTART` and `DTEND` of a `VFREEBUSY` must be in UTC, as RFC
  5545 sections 3.8.2.4 and 3.8.2.2 require, so `freebusyDateTimeStart` and
  `freebusyDateTimeEnd` hold a `WholeUTCTime`.
  Strict parsing refuses any other one, and lenient parsing converts it.
  If both are in the same time zone, an end that is not later than the start in
  local time is omitted first, as above.
  The new fixable errors are:
  - `CalendarParseFixableErrorFreeBusyTimeNotUTC`: a floating time, a time with a
    `TZID` that has no `VTIMEZONE`, or midnight of a date is read as if it were in
    UTC, unless it is read in the time zone of the other, as below.
  - `CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess`: a time with a `TZID`
    that has a `VTIMEZONE` is converted by the offset that makes the time window
    the widest.
    The window then contains the one that was meant, but can be longer.
  - `CalendarParseFixableErrorFreeBusyFloatingTimeInTimeZoneGuess`: only one of
    the two has such a `TZID` and the other is floating, so that one is read in
    the same time zone.
  - `CalendarParseFixableErrorFreeBusyUnknownTimeZoneInTimeZoneGuess`: only one of
    the two has such a `TZID` and the other has a `TZID` without a `VTIMEZONE`, so
    that one is read in the same time zone.
  - `CalendarParseFixableErrorFreeBusyTimeOutsideWritableYears`: the time is
    outside the years 0 to 9999 once it is in UTC, so it is moved to the closest
    time that is not.
* **Breaking:** Only lenient parsing repairs anything, so no pure function does
  that anymore, and `ICal` no longer exports the functions that do.
  - `unEscapeText` is gone, use `parseText`, which reports what it repairs,
    and has `Void` as its error because it cannot fail.
  - `fixEndValueType` is gone.
  - `fixUntil`, `fixDateTimeEnd` and `fixDateTimeDue` are gone from `ICal`.
    `ICal.Component.Class` has `recurrenceRulesBesideStartP`,
    `dateTimeEndBesideStartP` and `dateTimeDueBesideStartP`, for the parsers of
    components.
  - `ICal.Repair` has `infallible`, which runs a repair that cannot fail or warn
    in a parser that may.
  - `ICal.Component` has an export list now, without the functions that only its
    own parser uses.
* **Breaking:** An `Event`, `Todo` or `Alarm` is valid only if its `DURATION` is
  positive, as RFC 5545 section 3.8.2.5 requires.
  Strict parsing refuses any other one as the new
  `PropertyParseErrorDurationNotPositive`, and lenient parsing omits it as a
  fixable error, along with the `REPEAT` that an alarm cannot have without it.
  A `TRIGGER` and a `GAP` can still be zero or negative.
* **Breaking:** An `Event` or `Todo` is valid only when it has the start or the
  end that the `TRIGGER`s of its alarms are relative to, as RFC 5545 section
  3.8.6.3 requires.
  Strict parsing refuses other ones. Lenient parsing makes a `TRIGGER` with
  `RELATED=END` in an event with only a `DTSTART` relative to the start, reporting
  `CalendarParseFixableErrorTriggerWithoutEndRelatedToStart`.
  When that `DTSTART` is a date, it adds the day that the event lasts.
  It makes a `TRIGGER` relative to the start of a to-do with a `DUE` but no
  `DTSTART` relative to the end, which is a guess, reporting
  `CalendarParseFixableErrorTriggerWithoutStartRelatedToDueGuess`.
  It omits any other such alarm, reporting
  `CalendarParseFixableErrorAlarmWithoutAnchorOmitted`.
* **Breaking:** An `Event` or `Todo` with a `DTSTART` that is a date is valid only
  if its `DURATION` is in whole days or weeks, as RFC 5545 section 3.8.2.5
  requires.
  Strict parsing refuses any other one, including `P1DT0H`, and lenient parsing
  rounds it up to whole days, reporting
  `CalendarParseFixableErrorDurationTimeWithDateStart`.
  So `PT1H` becomes `P1D`, and `P1DT1H` becomes `P2D`.
* A `RecurrenceRule` with a `BYWEEKNO` is valid only if its `BYDAY` has no
  numbers, as RFC 5545 section 3.3.10 requires.
* Parsing and rendering no longer take quadratic time in how often a property or
  a component is repeated.
  `namedComponentMapB` is gone, use `subComponentsB` instead.
* Names of components are case-insensitive, as in the grammar of RFC 5545, so
  `BEGIN:vCalendar` starts a calendar instead of being ignored.
  `ComponentName` holds a `CI Text`.
* The parts of a recurrence rule are case-insensitive, as in the grammar of RFC
  5545, so `Count=3` limits a rule instead of being ignored.
* A part of a recurrence rule that RFC 5545 does not have is no longer ignored
  without a word.
  `RSCALE` and `SKIP` from RFC 7529 change the dates of a rule, so a rule with
  them does not parse: `PropertyTypeParseErrorRecurrenceRulePartUnsupported`.
  Lenient parsing omits such an `RRULE`.
  Any other unknown part is ignored, as the fixable error
  `PropertyTypeFixableErrorRecurrenceRulePartUnknown`, and so are
  `RSCALE=GREGORIAN` and `SKIP=OMIT`, which do not change the dates.
* A recurrence rule with a repeated part, such as `COUNT=3;COUNT=5`, is no
  longer valid input, as RFC 5545 section 3.3.10 requires.
  Strict parsing refuses it.
  Lenient parsing gives other dates than before, when it kept the first part
  without a word.
  It now combines the values of a repeated `BY...` part, so `BYDAY=MO;BYDAY=TU`
  becomes `BYDAY=MO,TU`, as the fixable error
  `PropertyTypeFixableErrorRecurrenceRuleListPartRepeated`.
  Of any other repeated part it keeps the last, so `COUNT=3;COUNT=5` becomes
  `COUNT=5`, as the fixable error
  `PropertyTypeFixableErrorRecurrenceRulePartRepeated`.
  A rule of which a repeated part does not parse is omitted.
* An integer outside the grammar, such as `SEQUENCE:0x10`, `COUNT=+1` or
  `BYHOUR=007`, is now a fixable error,
  `PropertyTypeFixableErrorIntegerNotInGrammar`, instead of being accepted.
* `BYMONTHDAY`, `BYYEARDAY`, `BYWEEKNO` and `BYSETPOS` values parse with a
  leading `+`, as the grammar allows.
* A duration followed by anything else no longer parses.
  Before, `P1W2D` was one week and `P1D1H` one day.
* A number in a duration that does not fit no longer wraps around into another
  one.
* Durations parse in any case, as in the grammar of RFC 5545.
* Whitespace around a date, time, date-time, period or duration is now a fixable
  error, `PropertyTypeFixableErrorWhitespaceAroundValue`, and a date with a
  sign, such as `-20200101`, no longer parses.

## ical-recurrence 0.4.0.0

* Recurring every second, minute or hour skips the days that the rule leaves out,
  instead of looking at every step in them.
  Finding an instance allocates about half of what it did.
* A `RECURRENCE-ID` names an instance at the same moment, also when it is written
  in UTC or in another time zone than the `DTSTART` of the series. Before, such an
  instance stayed in the recurrence set beside its override, and the calendar was
  reported with `RecurrenceFixableErrorIdentifierUnmatched`.
* An override whose `RECURRENCE-ID` names an instance after the limit is no longer
  reported with `RecurrenceFixableErrorIdentifierUnmatched`, because the series is
  not expanded that far. Before, recurring a valid calendar strictly could fail,
  depending on the limit.
* A date-time after the limit resolves with the UTC offset that its time zone has
  then, because time zones are expanded as far as a date-time needs, instead of
  only up to the limit. Before, it got the last offset from before the limit. An
  override whose `RECURRENCE-ID` is in another time zone could then miss its
  instance, an `EXDATE` could miss an `RDATE`, and an end after a transition could
  be wrong.
* `unresolveUTCTime` uses the right UTC offset when it changes on the next day in
  local time.
* Breaking: the context of `R` holds a `TimeZoneTransitions` for each time zone,
  instead of a pair of a `ResolutionCtx` and an `UnresolutionCtx`.
  `requireTimeZoneTransitions` replaces `requireTimeZoneCtx`,
  `requireResolutionCtx` and `requireUnresolutionCtx`. Use `resolutionCtxFor` and
  `unresolutionCtxFor` to get the transitions for a date-time.
* An `RDATE` in UTC or in another time zone that repeats an instance of the series
  no longer gives that instance twice, and a `RANGE=THISANDFUTURE` override also
  reschedules such an `RDATE` when it is later.
* An `RDATE` with a `PERIOD` sets the duration of its instance, as RFC 5545 section
  5 requires, also if a plain `RDATE` has the same start. Before, the instance
  could get the duration of the component.
* **Breaking:** `recurRecurrenceDateTimes` leaves out the periods of an `RDATE`.
  `recurRecurrencePeriods` gives the instances of those.
* An `RDATE` with a date gives a component at a time with a `DURATION` in hours an
  instance of whole days, rounded up, as it already did with a `DTEND` or `DUE`.
  Before, an hour became no days at all, and `P1DT1H` became one day.
* A recurring component may have a `DTSTART` with a `TZID` and an end in UTC, or the
  other way around, and a `RANGE=THISANDFUTURE` override may do so too. This used to
  fail with `RecurrenceErrorExactDurationMismatch`.
* A `RANGE=THISANDFUTURE` override that does not modify the duration of its instance
  leaves the durations of the later instances as they are, so an `RDATE` with a
  `PERIOD` keeps its own. Before, they all got the duration of the override.
* A `RANGE=THISANDFUTURE` override that moves a whole day to another one also
  reschedules the later instances that have a time, from an `RDATE`. They move by
  the same number of days and keep their time of day. Before, this failed with
  `RecurrenceErrorThisAndFutureMismatch`, also if such an instance was earlier
  than the override.
* A `RANGE=THISANDFUTURE` override in UTC or in a time zone covers a floating
  instance, from an `RDATE`, only if that is not before the instance that the
  override names. A floating override covers a later instance in UTC or in a time
  zone. The two are compared by day first, and by clock time within the day, where
  a local time that its time zone skips counts as the time that it is interpreted
  as. Before, all floating instances came on the same side of the override,
  whatever their day.
* An instance of a `VEVENT` with a `DTSTART` but without a `DTEND` or `DURATION` has
  the end that RFC 5545 section 3.6.1 gives it, instead of none: one day after a
  date, and the start itself for a date-time. An `RDATE` with a time in a series of
  whole days lasts a nominal day too. A `RANGE=THISANDFUTURE` override without an
  end gives the later instances that duration if it is another one than before.
  This changes `occurrenceEnd` and `resolvedEnd`, and `eventEndOrDuration` computes
  it. A `VTODO` or `VJOURNAL` still has no such end.
* A `RANGE=THISANDFUTURE` override that does not move its instance leaves the starts
  of the later instances as they are written. Before, a start that its time zone
  skips, such as 02:30, became 03:30, which is the same instant, and a floating
  second 60 became the next second.
* Breaking: `rescheduleThisAndFuture` also takes the instances that the override
  names, as they were before the override.
* The days and weeks of a duration are nominal when its start has a `TZID`, as RFC
  5545 section 3.3.6 requires. This goes for a `DURATION` and for a `PERIOD` in an
  `RDATE`. So an instance with `DURATION:P1D` ends at the local time that it starts
  at, also when the UTC offset changes in between. Before, it ended an hour off.
  `DURATION:PT24H` is still exactly 24 hours.
* A date-time after the year 9999, such as the end of a long `DURATION`, resolves
  with the UTC offset at the end of that year, instead of expanding its time zone
  that far, which could take forever. This goes for `resolveLocalTime` and
  `unresolveUTCTime` too.
* Breaking: `resolveEndDuration` takes the `DateTimeStart` of an instance instead
  of its `Timestamp`, which does not have the time zone.
* A rule with `COUNT=0` gives only the `DTSTART`, instead of recurring without a
  bound. RFC 5545 does not define this, so it is a tradeoff: giving no occurrences
  would make the event silently disappear.
* `BYSETPOS` counts an instance once when two values of a rule part select it, such
  as the 31st and the last day of a month.
* A yearly rule with only a `BYDAY` generates such days of the calendar year.
  It went by the numbered weeks of the year, so it left out days around New Year,
  and `INTERVAL` and `BYSETPOS` took such days with the wrong year.
* A `BYMONTHDAY` that selects no day of a short month, such as `-31` in February,
  no longer counts as no restriction in a yearly rule with a `BYMONTH`.
* A `BYYEARDAY` in a yearly rule with a `BYWEEKNO` counts in the year of the day,
  instead of the year that its week belongs to. Before, `BYWEEKNO=1;BYYEARDAY=-1`
  missed 2019-12-31, which is in week 1 of 2020, and could give a wrong day, such
  as 2024-12-30 instead of 2024-12-31.
* `BYWEEKNO=-53` selects nothing in a year of 52 weeks, instead of the last week of
  the year before.
* A yearly rule with a `BYWEEKNO` counts its years by the year that the week of
  the `DTSTART` belongs to, which can be the year before or after its calendar
  year. Before, such a rule missed instances around New Year, and with an
  `INTERVAL` it could recur in the wrong years.
* `Timestamp`, `RecurrenceError`, `ResolutionCtx` and `UnresolutionCtx` hold
  the `WholeLocalTime` and `WholeUTCTime` of ical 0.4.0.0.
* **Breaking:** A `Recurring` or `Occurrence` is valid only if its `Duration` is
  positive, as in the component or the period that it comes from.

* The last onset of a STANDARD or DAYLIGHT observance at a UTC UNTIL is no
  longer dropped in a time zone ahead of UTC: the UNTIL is compared with the
  onsets in their local time, relative to TZOFFSETFROM.
* Every constructor is named after its type, as in ical 0.4.0.0. For example,
  `StartEndMismatch` is now `RecurrenceErrorStartEndMismatch`.

* `BYHOUR`, `BYMINUTE` and `BYSECOND` are ignored when `DTSTART` is a `DATE`.

* A recurrence rule part that cannot be represented, such as a negative day of
  the year that reaches before the start of the year, is dropped instead of
  wrapped around.

* An instance of a recurrence rule at a local time that a time zone skips is
  interpreted with the UTC offset before the gap, as erratum 4271 to RFC 5545
  requires, so 02:30 becomes 03:30. Such instances used to be omitted.
  A `RECURRENCE-ID` or `EXDATE` can name one either way.
* Resolving any date-time at a skipped local time uses the UTC offset before the
  gap, as RFC 5545 section 3.3.5 requires, instead of the one after it.
* `BYSECOND=60` generates second 59, as RFC 5545 section 3.3.5 recommends,
  instead of nothing.
* An `EXDATE` in a time zone observance removes that onset.
* A `BYDAY` with a number in a yearly rule with a `BYWEEKNO` is the fixable error
  `RecurrenceFixableErrorByDayNumeric`. The number used to be ignored silently.
* A yearly rule with both a `BYMONTH` and a `BYYEARDAY` generates every such day in
  those months, instead of only those on the day of the month of `DTSTART`.
* `localTimeInterpretation` replaces `localTimeExists`, and
  `recurRecurrenceRuleDateTimeStarts` takes an interpretation of local times
  instead of a predicate.
* A yearly rule with a `BYMONTHDAY` but no `BYMONTH` recurs only in the month of
  `DTSTART`, instead of in every month, and one with a `BYWEEKNO` but no days only
  on the day of the week of `DTSTART`, instead of on every day of that week. RFC
  5545 section 3.3.10 takes what is missing from a rule from `DTSTART`.
* `displayException` gives a readable message for a `RecurrenceError` and a
  `RecurrenceFixableError`, instead of the result of `show`.
* Converting between local times and UTC, and computing when the offset of a time
  zone changes, no longer ignores the seconds of a UTC offset, such as
  `TZOFFSETTO:+001730`. Time zones have such offsets only for old dates.
* `resolveUTCTime` is gone, because it took a `TimeZone` from `Data.Time`, which
  cannot hold the seconds of an offset. Use `utcOffsetUTCToLocalTime`.
* **Breaking:** `ICal.Recurrence.RecurrenceRule.Util` no longer has
  `byEveryWeekDayWeek`, which ignored the number of a `BYDAY` without reporting
  it.
  `filterEvery` already does that and reports it, and is a `Conform` function
  instead of an `R` one.
* **Breaking:** `ICal.Recurrence.Types` exports `repairR`, which runs a repair
  that cannot fail, instead of `emitFixableErrorR`.

## ical-recurrence 0.3.0.0

* `RECURRENCE-ID` is handled: a component carrying one replaces the instance it
  names instead of appearing beside it. Google and Outlook write one for every
  "this event only" edit, so such a calendar previously produced that instance
  twice. `RANGE=THISANDFUTURE` reschedules every later instance by the same
  difference and applies the override's duration, leaving alone any instance
  that has an override of its own.

* Recurrence is computed over collections of components, because the
  occurrences of one depend on the others sharing its UID. Start from
  `recurCalendar`, with `runCalendarR` for the time zones. `recur` and
  `recurEvents` keep their names with incompatible types, so old call sites are
  compile errors rather than silent changes of meaning; the single-component
  expansion `recurEvents` used to do is now `expandRecurring`. `HasRecurrence`,
  `getRecurringEvent`, `makeOccurrence`, `RecurringEvent`, `EventOccurrence`,
  `ResolvedEvent` and `resolveEventOccurrence` give way to `Recurring`,
  `Occurrence`, `Resolved` and `resolveOccurrence`, parameterised over the
  component.

* `VTODO` and `VJOURNAL` recur, not only `VEVENT`. Only the end of an instance
  differs (`DTEND`, `DUE`, none), so `RecurrenceEnd` is that shared spelling.

## ical 0.3.0.0

* `COUNT` is no longer capped at 60. Its `Validity` instance carried the
  sentence that belongs to `BYSECOND` ("Valid values are 0 to 60"), three
  declarations further down the same RFC 5545 paragraph, and §3.3.10 bounds
  `COUNT` nowhere. `COUNT=100`, a weekly meeting for two years, was an invalid
  value, and the parser returned one for that ordinary input. `GenValid Count`
  was capped by the same bound, so no test had ever exercised a count above 60.

* `BYSETPOS` is now bounded. §3.3.10 gives "Valid values are 1 to 366 or -366 to
  -1"; the instance declared only that the position was not zero, so
  `BYSETPOS=400` passed as valid.

* A `BYDAY` ordinal may have two digits. `weekdaynum` is
  `[[plus / minus] ordwk] weekday` with `ordwk = 1*2DIGIT ;1 to 53`, but the
  parser read exactly one digit, so `BYDAY=10MO` read the `1` and then failed to
  make a day of week out of `"0MO"`. Every ordinal from 10 to 53 was
  unparseable, in both signs, as was a leading `+`. These are not exotic: for a
  `YEARLY` rule without `BYMONTH` the ordinal is an offset within the year, so
  `FREQ=YEARLY;BYDAY=20MO` means the twentieth Monday of the year.

* A `BYDAY` ordinal is bounded at ±53 rather than ±5. The tighter bound suits a
  `MONTHLY` rule, where a weekday recurs at most five times, but the type does
  not know the frequency and a restriction that depends on it belongs in
  `Validity RecurrenceRule`. Between this and the parser above, `BYDAY=6MO`
  through `9MO` parsed into values that failed their own `Validity`.

* A recurrence rule that specifies both `UNTIL` and `COUNT` is reported.
  §3.3.10 says they "MUST NOT occur in the same 'recur'", but such a rule
  parsed silently, so a conforming run could not tell the input was not
  conforming. It is now a fixable error: strict parsing refuses the rule and
  lenient parsing keeps the `COUNT`. Which of the two survives is arbitrary
  because the spec does not say; it was already the `COUNT` and still is.

* An out-of-range rule part value is refused instead of parsed. `INTERVAL=0`,
  `BYSECOND=61`, `BYMINUTE=60`, `BYHOUR=24`, `BYMONTHDAY=32`, `BYYEARDAY=367`,
  `BYWEEKNO=54`, `BYSETPOS=367`, `BYDAY=54MO` and the zero and negative
  counterparts all produced a `RecurrenceRule` that failed its own `Validity`,
  which breaks the invariant the rest of the library relies on. The range is not
  restated in the parser: each type already declares it in its `Validity`
  instance, and the parser asks that, so the two cannot drift apart. Refused
  rather than repaired, because dropping the value would empty the rule part,
  and for a part that limits rather than expands an empty part means no
  restriction at all — a forbidden value would widen the recurrence set.

* Note for anyone matching on them exhaustively:
  `PropertyTypeParseError` gains `RecurrenceRulePartOutOfRange` and
  `PropertyTypeFixableError` gains `RecurrenceRuleHasBothUntilAndCount`.

## ical-recurrence 0.2.0.0

* `FREQ=DAILY;BYDAY=2MO` matches Mondays rather than every day. A numeric
  `BYDAY` is forbidden at a frequency other than `MONTHLY` or `YEARLY` (RFC 5545
  §3.3.10), and the whole rule part used to be dropped, which emptied the day
  filter. An empty day filter is no restriction, so forbidden input widened the
  recurrence set instead of narrowing it. The number is now discarded and the
  week day kept, which is what the unnumbered form already means and what
  `byEveryWeekDayWeek` already did. `RecurrenceByDayNumeric` is still emitted,
  so only a lenient run gets the repair.

* An instance holding a leap second is ignored whatever `DTSTART`'s value type
  is. `BYSECOND=60` is legal and names a leap second, and the expansion put it
  into a wall-clock time unchanged. `localTimeExists` then judged only a zoned
  `DTSTART`, because the resolve-and-unresolve round trip it uses needs a time
  zone, so the same rule produced three instances from a floating `DTSTART` and
  two from a zoned one — one of those on a different day. Whether a leap second
  survives that round trip depends on the time of day and the offset, so the
  recurrence set came to depend on facts about neither the rule nor the
  calendar. The consequence is that `BYSECOND=60` now generates no instance at
  all, which is the honest outcome: real leap seconds are announced for
  particular dates and nothing here knows which.

## ical 0.2.0.0

* Parse and retain the non-standard `X-WR-TIMEZONE` calendar property (as
  `calendarTimeZoneIdentifier`). It is emitted by most real-world calendar
  producers (Google Calendar, Apple, ...) to declare the calendar's default
  display time zone, and was previously dropped. Note: this adds a field to the
  `Calendar` record.

## ical-recurrence 0.1.0.0

* Add `unresolveTimestampR`, to render a resolved `Timestamp` as a wall-clock
  time in a given display timezone, DST-correctly (via the `VTIMEZONE` rules).
  Displaying a UTC or zoned event time requires converting the resolved instant
  back into a display timezone; doing that by hand (keeping the UTC wall-clock)
  is wrong by the zone's offset.

## ical 0.1.0.0

* Normalize LF-only line endings to CRLF as a fixable error.
  Many iCal producers serve files with LF line endings instead of CRLF
  as required by RFC 5545. In lenient mode, these are now accepted.
