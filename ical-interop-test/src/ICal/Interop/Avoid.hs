{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

-- | Changes to generated calendars that avoid bugs which more than one
-- implementation has.
module ICal.Interop.Avoid
  ( int32Max,
    withoutMinimumVersion,
    withoutLeapSeconds,
    withoutYearZero,
    withoutGregorianCutover,
    withDays,
    withoutHoursAndSecondsOnly,
    withoutWholeDaysOfHours,
    withoutByParts,
    mapObservanceRules,
    mapObservanceExceptions,
    withFloatingObservanceException,
    withIntervalsAndCountsAtMost,
    withPlainTimeZoneIdentifiers,
    withExactTimeZoneIdentifierParams,
    withExactTimeZoneIdentifierParamsIf,
    withoutSurroundingWhitespace,
    withOneCalendarAddressPerParameter,
    withOneDisplayAndFeature,
    mapReferencedTimeZones,
    withoutUnicodeLineBreaks,
    roundToMicro,
    withoutBackslashes,
    withOneValuePerOtherParameter,
    withOneOccurrencePerOtherParameter,
    withOneEmailPerCalendarUser,
    withoutBackslashesBeforeSeparators,
    xNamedOtherProperties,
    xNamed,
    withoutOtherPropertiesOfType,
    withOneValuePerOtherProperty,
    mapOtherPropertyText,
    mapOtherPropertyUnknownValue,
    withFloatsBetween,
    withGeographicPositionsBetween,
    withDurationNumbersAtMost,
    withPeriodsEndingBeforeYear10000,
    withOneFormPerRDate,
    withOneFormPerExDate,
    replacedURICharacters,
    replacementFragment,
    withoutSeparatorsInXMLReference,
    withoutRelatives,
    withoutLinkTargets,
    withOneLinkRelation,
  )
where

import qualified Data.CaseInsensitive as CI
import Data.Either (fromRight)
import Data.List (find, partition)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Typeable (Typeable)
import ICal
import ICal.Interop.Everywhere
import ICal.Interop.Normalise (normaliseDuration)
import qualified Network.URI as Network
import Numeric (showFFloat)

-- | The largest value of a signed 32-bit integer, for implementations that
-- bound unbounded numbers by it.
int32Max :: Word
int32Max = 2 ^ (31 :: Int) - 1

-- | Leaves only the maximum version, for implementations that escape the
-- semicolon between two versions.
--
-- [RFC 5545 section 3.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.4)
--
-- @
-- vervalue   = "2.0"         ;This memo
--            / maxver
--            / (minver ";" maxver)
-- @
withoutMinimumVersion :: Calendar -> Calendar
withoutMinimumVersion calendar =
  calendar {calendarVersion = (calendarVersion calendar) {versionMinimum = Nothing}}

-- | Replaces the leap second, which RFC 5545 allows, by the second before it.
--
-- [RFC 5545 section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
--
-- @
-- time-second  = 2DIGIT        ;00-60
-- ;The "60" value is used to account for positive "leap" seconds.
-- @
withoutLeapSeconds :: Calendar -> Calendar
withoutLeapSeconds =
  everywhere (\tod -> tod {wholeTimeOfDaySecond = min 59 (wholeTimeOfDaySecond tod)})
    . everywhere (\lt -> lt {wholeLocalTimeTimeOfDay = (wholeLocalTimeTimeOfDay lt) {wholeTimeOfDaySecond = min 59 (wholeTimeOfDaySecond (wholeLocalTimeTimeOfDay lt))}})
    . everywhere (\u -> u {wholeUTCTimeSecondOfDay = min 86399 (wholeUTCTimeSecondOfDay u)})
    . everywhere (\(BySecond s) -> BySecond (min 59 s))

-- | Moves every day in the year 0, which RFC 5545 allows because it only asks
-- for four digits, to the first day of the year 1, for implementations whose
-- calendar starts there.
--
-- [RFC 5545 section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
--
-- @
-- date-fullyear      = 4DIGIT
-- @
withoutYearZero :: (Typeable a, Everywhere a) => a -> a
withoutYearZero = withDays (max (Time.fromGregorian 1 1 1))

-- | Moves the days that the switch from the Julian to the Gregorian calendar
-- skipped to the first day after it, for implementations that use the Julian
-- calendar before that switch.
-- A DATE is a date in the Gregorian calendar.
--
-- [RFC 5545 section 3.7.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.1)
--
-- @
-- Description:  This memo is based on the Gregorian calendar scale.
--    The Gregorian calendar scale is assumed if this property is not
--    specified in the iCalendar object.
-- @
withoutGregorianCutover :: (Typeable a, Everywhere a) => a -> a
withoutGregorianCutover =
  withDays $ \day ->
    if day >= Time.fromGregorian 1582 10 5 && day < Time.fromGregorian 1582 10 15
      then Time.fromGregorian 1582 10 15
      else day

-- | Changes every day, on its own or in a date-time.
--
-- A change that maps two days to the same day can leave an end that is not
-- after its start, which is not valid.
withDays :: (Typeable a, Everywhere a) => (Time.Day -> Time.Day) -> a -> a
withDays changeDay =
  everywhere changeDay
    . everywhere (\lt -> lt {wholeLocalTimeDay = changeDay (wholeLocalTimeDay lt)})
    . everywhere (\u -> u {wholeUTCTimeDay = changeDay (wholeUTCTimeDay u)})

-- | Adds a minute to a duration of hours and seconds without minutes, which
-- some implementations render as @PT1H1S@, which the grammar does not allow.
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
withoutHoursAndSecondsOnly :: Duration -> Duration
withoutHoursAndSecondsOnly = \case
  DurationDate d ->
    DurationDate $
      if durDateHour d /= 0 && durDateMinute d == 0 && durDateSecond d /= 0
        then d {durDateMinute = 1}
        else d
  DurationTime t ->
    DurationTime $
      if durTimeHour t /= 0 && durTimeMinute t == 0 && durTimeSecond t /= 0
        then t {durTimeMinute = 1}
        else t
  DurationWeek w -> DurationWeek w

-- | Drops whole days of hours from a duration, for implementations that
-- trade 24 exact hours for a nominal day, which is not always as long.
-- A duration of only whole days of hours becomes an hour instead of zero,
-- because the duration of a period must be positive.
withoutWholeDaysOfHours :: Duration -> Duration
withoutWholeDaysOfHours duration = case normaliseDuration duration of
  DurationDate durDate -> DurationDate durDate {durDateHour = durDateHour durDate `rem` 24}
  DurationTime durTime ->
    let withoutDays = durTime {durTimeHour = durTimeHour durTime `rem` 24}
     in DurationTime $
          if durationNominalDiffTime (DurationTime withoutDays) == 0 && durTimeHour durTime /= 0
            then withoutDays {durTimeHour = 1}
            else withoutDays
  DurationWeek durWeek -> DurationWeek durWeek

-- | Keeps only the frequency, interval, and end of a recurrence rule.
withoutByParts :: RecurrenceRule -> RecurrenceRule
withoutByParts rule =
  (makeRecurrenceRule (recurrenceRuleFrequency rule))
    { recurrenceRuleInterval = recurrenceRuleInterval rule,
      recurrenceRuleUntilCount = recurrenceRuleUntilCount rule
    }

-- | Changes the recurrence rules of time zones only.
mapObservanceRules :: (RecurrenceRule -> RecurrenceRule) -> Calendar -> Calendar
mapObservanceRules change =
  everywhere $ \observance ->
    observance {observanceRecurrenceRules = S.map change (observanceRecurrenceRules observance)}

-- | Changes the EXDATEs of time zones only.
mapObservanceExceptions :: (ExceptionDateTimes -> [ExceptionDateTimes]) -> Calendar -> Calendar
mapObservanceExceptions change =
  everywhere $ \observance ->
    observance {observanceExceptionDateTimes = S.fromList (concatMap change (S.toList (observanceExceptionDateTimes observance)))}

-- | For implementations that drop the TZID of an EXDATE in an observance.
withFloatingObservanceException :: ExceptionDateTimes -> ExceptionDateTimes
withFloatingObservanceException = \case
  ExceptionDateTimes dateTimes ->
    let withoutTimeZone :: DateTime -> DateTime
        withoutTimeZone = \case
          DateTimeZoned _ localTime -> DateTimeFloating localTime
          DateTimeFloating localTime -> DateTimeFloating localTime
          DateTimeUTC utcTime -> DateTimeUTC utcTime
     in ExceptionDateTimes (DateTimes (NES.map withoutTimeZone (unDateTimes dateTimes)))
  ExceptionDateTimesDates dates -> ExceptionDateTimesDates dates

-- | Bounds INTERVAL and COUNT, for implementations that hold them in a bounded
-- type.
withIntervalsAndCountsAtMost ::
  -- | The largest INTERVAL
  Word ->
  -- | The largest COUNT
  Word ->
  Calendar ->
  Calendar
withIntervalsAndCountsAtMost largestInterval largestCount =
  everywhere (\(Interval interval) -> Interval (min interval largestInterval))
    . everywhere (\(Count count) -> Count (min count largestCount))

-- | Replaces the time zone identifiers that an implementation cannot keep,
-- in VTIMEZONEs and TZID parameters alike, by plain ones, so that they keep
-- referring to each other.
-- A parameter can differ in case from the identifier that it refers to, so an
-- identifier is only kept if everything that refers to it can be kept too.
-- It has to come before the other changes to text, if those would change an
-- identifier that it keeps.
withPlainTimeZoneIdentifiers :: (Text -> Bool) -> Calendar -> Calendar
withPlainTimeZoneIdentifiers canKeep calendar =
  let identifiers = map timeZoneId (calendarTimeZones calendar)
      params = S.toList (calendarTimeZoneIdentifierParams calendar)
      isKept :: TimeZoneIdentifier -> Bool
      isKept identifier =
        all canKeep $
          unTimeZoneIdentifier identifier
            : [ CI.original (paramValueCI (unTimeZoneIdentifierParam param))
              | param <- params,
                timeZoneIdentifierParamRefersTo param identifier
              ]
      (kept, replaced) = partition isKept identifiers
      plainIdentifiers =
        filter
          (`notElem` map (CI.mk . unTimeZoneIdentifier) kept)
          [CI.mk (T.pack (concat ["tz", show @Int number])) | number <- [1 ..]]
      replacements = M.fromList (zip replaced (map (TimeZoneIdentifier . CI.original) plainIdentifiers))
      replaceParam :: TimeZoneIdentifierParam -> TimeZoneIdentifierParam
      replaceParam param =
        maybe param tzidParam $
          find (timeZoneIdentifierParamRefersTo param) identifiers >>= (`M.lookup` replacements)
   in everywhere (\identifier -> M.findWithDefault identifier identifier replacements) (everywhere replaceParam calendar)

-- | Writes each TZID parameter exactly like the TZID of the VTIMEZONE that it
-- refers to, for implementations that compare them case-sensitively.
withExactTimeZoneIdentifierParams :: Calendar -> Calendar
withExactTimeZoneIdentifierParams = withExactTimeZoneIdentifierParamsIf (const True)

-- | Like 'withExactTimeZoneIdentifierParams', but only for the parameters whose
-- value satisfies the predicate.
withExactTimeZoneIdentifierParamsIf :: (Text -> Bool) -> Calendar -> Calendar
withExactTimeZoneIdentifierParamsIf isChanged calendar =
  let identifiers = map timeZoneId (calendarTimeZones calendar)
      exact :: TimeZoneIdentifierParam -> TimeZoneIdentifierParam
      exact param =
        if isChanged (CI.original (paramValueCI (unTimeZoneIdentifierParam param)))
          then maybe param tzidParam (find (timeZoneIdentifierParamRefersTo param) identifiers)
          else param
   in everywhere exact calendar

-- | Changes only the time zones that a date-time refers to, so that an
-- implementation still gets the others as they are.
mapReferencedTimeZones :: (TimeZone -> TimeZone) -> Calendar -> Calendar
mapReferencedTimeZones change calendar =
  let referenced = calendarTimeZoneIdentifierParams calendar
      changeReferenced :: TimeZone -> TimeZone
      changeReferenced timeZone =
        if any (`timeZoneIdentifierParamRefersTo` timeZoneId timeZone) referenced
          then change timeZone
          else timeZone
   in calendar {calendarTimeZones = map changeReferenced (calendarTimeZones calendar)}

-- | Rounds to six decimals, for implementations that render no more.
roundToMicro :: Double -> Double
roundToMicro d = fromRight d (runConformStrict (parseFloat (T.pack (showFFloat (Just 6) d ""))))

-- | Replaces the line breaks that TEXT allows, for implementations that split
-- lines wherever Unicode has a line break.
withoutUnicodeLineBreaks :: Text -> Text
withoutUnicodeLineBreaks =
  T.map
    ( \c ->
        if c `elem` ['\x85', '\x2028', '\x2029']
          then ' '
          else c
    )

withoutBackslashes :: ParamValue -> ParamValue
withoutBackslashes = \case
  ParamValueUnquoted ci -> ParamValueUnquoted (CI.map (T.filter (/= '\\')) ci)
  ParamValueQuoted t -> ParamValueQuoted (T.filter (/= '\\') t)

-- | Keeps only the first value of each parameter of a property that ical has
-- no field for, for implementations that take its values as one.
withOneValuePerOtherParameter :: Calendar -> Calendar
withOneValuePerOtherParameter =
  everywhere (M.map (NE.map (\(value :| _) -> value :| [])) :: Map ParamName (NonEmpty (NonEmpty ParamValue)) -> Map ParamName (NonEmpty (NonEmpty ParamValue)))

-- | Keeps only the first occurrence of each parameter of a property that ical
-- has no field for, for implementations that do not keep a repeated parameter as
-- it is.
withOneOccurrencePerOtherParameter :: Calendar -> Calendar
withOneOccurrencePerOtherParameter =
  everywhere (M.map (\(occurrence :| _) -> occurrence :| []) :: Map ParamName (NonEmpty (NonEmpty ParamValue)) -> Map ParamName (NonEmpty (NonEmpty ParamValue)))

-- | Keeps only the first EMAIL of every ATTENDEE and ORGANIZER, for
-- implementations that drop or merge the occurrences of a repeated parameter.
withOneEmailPerCalendarUser :: Calendar -> Calendar
withOneEmailPerCalendarUser =
  everywhere (\attendee -> attendee {attendeeEmails = take 1 (attendeeEmails attendee)})
    . everywhere (\attendee -> attendee {bareAttendeeEmails = take 1 (bareAttendeeEmails attendee)})
    . everywhere (\organizer -> organizer {organizerEmails = take 1 (organizerEmails organizer)})

-- | Keeps only the first value of DELEGATED-FROM, DELEGATED-TO and MEMBER,
-- for implementations that break a list of quoted values.
withOneCalendarAddressPerParameter :: Attendee -> Attendee
withOneCalendarAddressPerParameter attendee =
  attendee
    { attendeeDelegators = take 1 (attendeeDelegators attendee),
      attendeeDelegatees = take 1 (attendeeDelegatees attendee),
      attendeeMemberships = take 1 (attendeeMemberships attendee)
    }

-- | Strips only the ASCII whitespace that a text can hold, which is what
-- C's @isspace@ and Java's @trim@ take for whitespace.
withoutSurroundingWhitespace :: Text -> Text
withoutSurroundingWhitespace = T.dropAround (`elem` [' ', '\t'])

-- | Keeps only the first value of DISPLAY and FEATURE, for implementations
-- that quote a list of values as one value.
withOneDisplayAndFeature :: Calendar -> Calendar
withOneDisplayAndFeature =
  everywhere (\i -> i {imageDisplay = NE.head (imageDisplay i) :| []})
    . everywhere (\c -> c {conferenceFeatures = take 1 (conferenceFeatures c)})

-- | Gives every property that ical has no field for an @X-@ name in upper
-- case, for implementations that reject other names.
xNamedOtherProperties :: Map ContentLineName (NonEmpty OtherProperty) -> Map ContentLineName (NonEmpty OtherProperty)
xNamedOtherProperties = M.mapKeysWith (<>) xNamed

xNamed :: ContentLineName -> ContentLineName
xNamed (ContentLineName name) =
  let original = CI.original name
   in ContentLineName $
        CI.mk $
          if T.toUpper (T.take 2 original) == T.pack "X-"
            then T.concat [T.pack "X-", T.drop 2 original]
            else T.concat [T.pack "X-", original]

-- | Removes the backslashes at the end of each value of a CATEGORIES or
-- RESOURCES but the last, and at the end of the description of a
-- REQUEST-STATUS, for implementations that take the escaped backslash and
-- the separator after it as a backslash and an escaped separator.
withoutBackslashesBeforeSeparators :: Calendar -> Calendar
withoutBackslashesBeforeSeparators =
  everywhere (\c -> c {categories = withoutBackslashBeforeComma (categories c)})
    . everywhere (\r -> r {resources = withoutBackslashBeforeComma (resources r)})
    . everywhere (\rs -> rs {requestStatusDescription = T.dropWhileEnd (== '\\') (requestStatusDescription rs)})

withoutBackslashBeforeComma :: NonEmpty Text -> NonEmpty Text
withoutBackslashBeforeComma values =
  let lastValue :| before = NE.reverse values
   in NE.prependList (reverse (map (T.dropWhileEnd (== '\\')) before)) (lastValue :| [])

-- | Leaves out the other properties whose value has a value type that an
-- implementation does not handle.
withoutOtherPropertiesOfType ::
  (ValueDataType -> Bool) ->
  Map ContentLineName (NonEmpty OtherProperty) ->
  Map ContentLineName (NonEmpty OtherProperty)
withoutOtherPropertiesOfType isAvoided =
  M.mapMaybe (NE.nonEmpty . NE.filter (not . isAvoided . otherPropertyValueType . otherPropertyValue))

-- | Keeps only the first of the values of an other property whose value type
-- is one that an implementation does not keep a list of.
withOneValuePerOtherProperty :: (ValueDataType -> Bool) -> OtherPropertyValue -> OtherPropertyValue
withOneValuePerOtherProperty isAvoided value =
  let onlyFirst :: NonEmpty a -> NonEmpty a
      onlyFirst = pure . NE.head
   in if isAvoided (otherPropertyValueType value)
        then case value of
          OtherPropertyValueDate vs -> OtherPropertyValueDate (onlyFirst vs)
          OtherPropertyValueDateTime vs -> OtherPropertyValueDateTime (onlyFirst vs)
          OtherPropertyValueDuration vs -> OtherPropertyValueDuration (onlyFirst vs)
          OtherPropertyValueFloat vs -> OtherPropertyValueFloat (onlyFirst vs)
          OtherPropertyValueInteger vs -> OtherPropertyValueInteger (onlyFirst vs)
          OtherPropertyValuePeriod vs -> OtherPropertyValuePeriod (onlyFirst vs)
          OtherPropertyValueTime vs -> OtherPropertyValueTime (onlyFirst vs)
          OtherPropertyValueBinary _ -> value
          OtherPropertyValueBoolean _ -> value
          OtherPropertyValueCalendarAddress _ -> value
          OtherPropertyValueRecur _ -> value
          OtherPropertyValueText _ -> value
          OtherPropertyValueURI _ -> value
          OtherPropertyValueUTCOffset _ -> value
          OtherPropertyValueUID _ -> value
          OtherPropertyValueXMLReference _ -> value
          OtherPropertyValueOther _ _ -> value
        else value

-- | Changes the text of an other property of value type TEXT.
mapOtherPropertyText :: (Text -> Text) -> OtherPropertyValue -> OtherPropertyValue
mapOtherPropertyText f = \case
  OtherPropertyValueText t -> OtherPropertyValueText (f t)
  v@(OtherPropertyValueBinary _) -> v
  v@(OtherPropertyValueBoolean _) -> v
  v@(OtherPropertyValueCalendarAddress _) -> v
  v@(OtherPropertyValueDate _) -> v
  v@(OtherPropertyValueDateTime _) -> v
  v@(OtherPropertyValueDuration _) -> v
  v@(OtherPropertyValueFloat _) -> v
  v@(OtherPropertyValueInteger _) -> v
  v@(OtherPropertyValuePeriod _) -> v
  v@(OtherPropertyValueRecur _) -> v
  v@(OtherPropertyValueTime _) -> v
  v@(OtherPropertyValueURI _) -> v
  v@(OtherPropertyValueUTCOffset _) -> v
  v@(OtherPropertyValueUID _) -> v
  v@(OtherPropertyValueXMLReference _) -> v
  v@(OtherPropertyValueOther _ _) -> v

-- | Changes the value data of an other property of a value type that ical
-- does not know.
mapOtherPropertyUnknownValue :: (Text -> Text) -> OtherPropertyValue -> OtherPropertyValue
mapOtherPropertyUnknownValue f = \case
  OtherPropertyValueOther valueType raw -> OtherPropertyValueOther valueType (f raw)
  v@(OtherPropertyValueText _) -> v
  v@(OtherPropertyValueBinary _) -> v
  v@(OtherPropertyValueBoolean _) -> v
  v@(OtherPropertyValueCalendarAddress _) -> v
  v@(OtherPropertyValueDate _) -> v
  v@(OtherPropertyValueDateTime _) -> v
  v@(OtherPropertyValueDuration _) -> v
  v@(OtherPropertyValueFloat _) -> v
  v@(OtherPropertyValueInteger _) -> v
  v@(OtherPropertyValuePeriod _) -> v
  v@(OtherPropertyValueRecur _) -> v
  v@(OtherPropertyValueTime _) -> v
  v@(OtherPropertyValueURI _) -> v
  v@(OtherPropertyValueUTCOffset _) -> v
  v@(OtherPropertyValueUID _) -> v
  v@(OtherPropertyValueXMLReference _) -> v

-- | Replaces a FLOAT outside of a range of magnitudes by zero, for
-- implementations that render those with an exponent, which the grammar of
-- FLOAT does not allow.
--
-- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
--
-- @
-- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
-- @
withFloatsBetween ::
  -- | The smallest magnitude that is rendered without an exponent
  Double ->
  -- | The magnitude from which on it is rendered with an exponent
  Double ->
  FloatingPoint ->
  FloatingPoint
withFloatsBetween smallest largest (FloatingPoint d) =
  FloatingPoint (magnitudeBetween smallest largest d)

-- | Replaces a latitude or longitude outside of a range of magnitudes by zero,
-- like 'withFloatsBetween', for the numbers of GEO.
withGeographicPositionsBetween ::
  -- | The smallest magnitude that is rendered without an exponent
  Double ->
  -- | The magnitude from which on it is rendered with an exponent
  Double ->
  GeographicPosition ->
  GeographicPosition
withGeographicPositionsBetween smallest largest (GeographicPosition latitude longitude) =
  GeographicPosition
    (magnitudeBetween smallest largest latitude)
    (magnitudeBetween smallest largest longitude)

magnitudeBetween :: Double -> Double -> Double -> Double
magnitudeBetween smallest largest d =
  if d == 0 || (abs d >= smallest && abs d < largest)
    then d
    else 0

-- | Bounds each number of a duration, for implementations that hold those
-- numbers in a bounded type, which RFC 5545 does not bound.
--
-- [RFC 5545 section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
--
-- dur-date   = dur-day [dur-time]
-- dur-time   = "T" (dur-hour / dur-minute / dur-second)
-- dur-week   = 1*DIGIT "W"
-- dur-hour   = 1*DIGIT "H" [dur-minute]
-- dur-minute = 1*DIGIT "M" [dur-second]
-- dur-second = 1*DIGIT "S"
-- dur-day    = 1*DIGIT "D"
-- @
withDurationNumbersAtMost ::
  -- | The largest number of weeks
  Word ->
  -- | The largest number of days, hours, minutes or seconds
  Word ->
  Duration ->
  Duration
withDurationNumbersAtMost weeks others = \case
  DurationDate d ->
    DurationDate
      d
        { durDateDay = min others (durDateDay d),
          durDateHour = min others (durDateHour d),
          durDateMinute = min others (durDateMinute d),
          durDateSecond = min others (durDateSecond d)
        }
  DurationTime t ->
    DurationTime
      t
        { durTimeHour = min others (durTimeHour t),
          durTimeMinute = min others (durTimeMinute t),
          durTimeSecond = min others (durTimeSecond t)
        }
  DurationWeek w -> DurationWeek w {durWeekWeek = min weeks (durWeekWeek w)}

-- | Ends a period of a start and a duration at the last second of the year
-- 9999 if it would end later, for implementations that compute that end as a
-- date-time, which has four digits for the year.
-- RFC 5545 bounds neither the duration of a period nor its end.
--
-- [RFC 5545 section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- period-start = date-time "/" dur-value
-- @
--
-- [RFC 5545 section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- dur-value  = (["+"] / "-") "P" (dur-date / dur-time / dur-week)
--
-- dur-date   = dur-day [dur-time]
-- dur-time   = "T" (dur-hour / dur-minute / dur-second)
-- dur-week   = 1*DIGIT "W"
-- dur-hour   = 1*DIGIT "H" [dur-minute]
-- dur-minute = 1*DIGIT "M" [dur-second]
-- dur-second = 1*DIGIT "S"
-- dur-day    = 1*DIGIT "D"
-- @
withPeriodsEndingBeforeYear10000 :: (Typeable a, Everywhere a) => a -> a
withPeriodsEndingBeforeYear10000 =
  everywhere withUTCPeriodEndingBeforeYear10000
    . everywhere withLocalPeriodEndingBeforeYear10000

withUTCPeriodEndingBeforeYear10000 :: UTCPeriod -> UTCPeriod
withUTCPeriodEndingBeforeYear10000 = \case
  UTCPeriodStartEnd start end -> UTCPeriodStartEnd start end
  UTCPeriodStartDuration start duration ->
    let lastSecond = WholeUTCTime (Time.fromGregorian 9999 12 31) 86399
     in if start >= lastSecond || addSecondsToUTCTime (durationSeconds duration) start <= lastSecond
          then UTCPeriodStartDuration start duration
          else UTCPeriodStartEnd start lastSecond

withLocalPeriodEndingBeforeYear10000 :: LocalPeriod -> LocalPeriod
withLocalPeriodEndingBeforeYear10000 = \case
  LocalPeriodStartEnd start end -> LocalPeriodStartEnd start end
  LocalPeriodStartDuration start duration ->
    let lastSecond = WholeLocalTime (Time.fromGregorian 9999 12 31) (WholeTimeOfDay 23 59 59)
     in if start >= lastSecond || addSecondsToLocalTime (durationSeconds duration) start <= lastSecond
          then LocalPeriodStartDuration start duration
          else LocalPeriodStartEnd start lastSecond

-- | Splits an RDATE that has both floating values and values in UTC, for
-- implementations that give all values of an RDATE the same time zone.
--
-- [RFC 5545 section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
--
-- @
-- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
-- @
withOneFormPerRDate :: Set RecurrenceDateTimes -> Set RecurrenceDateTimes
withOneFormPerRDate =
  let ofOneForm :: RecurrenceDateTimes -> [RecurrenceDateTimes]
      ofOneForm = \case
        RecurrenceDateTimes dateTimes -> map RecurrenceDateTimes (dateTimesOfOneForm dateTimes)
        RecurrenceDateTimesDates dates -> [RecurrenceDateTimesDates dates]
        RecurrenceDateTimesPeriods periods ->
          let (inUTC, inLocalTime) = S.partition isUTCPeriod (NES.toSet periods)
           in map RecurrenceDateTimesPeriods (mapMaybe NES.nonEmptySet [inUTC, inLocalTime])
   in S.fromList . concatMap ofOneForm . S.toList

-- | Splits an EXDATE that has both floating date-times and date-times in UTC,
-- for implementations that give all values of an EXDATE the same time zone.
--
-- [RFC 5545 section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
--
-- @
-- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
-- @
withOneFormPerExDate :: Set ExceptionDateTimes -> Set ExceptionDateTimes
withOneFormPerExDate =
  let ofOneForm :: ExceptionDateTimes -> [ExceptionDateTimes]
      ofOneForm = \case
        ExceptionDateTimes dateTimes -> map ExceptionDateTimes (dateTimesOfOneForm dateTimes)
        ExceptionDateTimesDates dates -> [ExceptionDateTimesDates dates]
   in S.fromList . concatMap ofOneForm . S.toList

dateTimesOfOneForm :: DateTimes -> [DateTimes]
dateTimesOfOneForm dateTimes =
  let isUTC :: DateTime -> Bool
      isUTC = \case
        DateTimeUTC _ -> True
        DateTimeFloating _ -> False
        DateTimeZoned _ _ -> False
      (inUTC, inLocalTime) = S.partition isUTC (NES.toSet (unDateTimes dateTimes))
   in map DateTimes (mapMaybe NES.nonEmptySet [inUTC, inLocalTime])

-- | The fragment of a URI that replaces this one, which has one if this one
-- does, because an XML reference needs an anchor.
replacementFragment :: Network.URI -> String
replacementFragment u = if null (Network.uriFragment u) then "" else "#a"

-- | Replaces characters of a URI by another sub-delimiter, which is allowed
-- wherever they are.
replacedURICharacters :: String -> Network.URI -> Network.URI
replacedURICharacters characters u =
  let replace :: Char -> Char
      replace c = if c `elem` characters then '!' else c
   in fromMaybe u (Network.parseURI (map replace (Network.uriToString id u "")))

-- | For implementations that escape an XML-REFERENCE as if it were TEXT.
withoutSeparatorsInXMLReference :: XMLReference -> XMLReference
withoutSeparatorsInXMLReference (XMLReference (URI u)) = XMLReference (URI (replacedURICharacters ",;" u))

-- | Leaves out the RELATED-TO properties whose value an implementation does
-- not handle.
withoutRelatives :: (Relative -> Bool) -> Calendar -> Calendar
withoutRelatives isAvoided =
  everywhere (S.filter (not . isAvoided . relatedToRelative) :: Set RelatedTo -> Set RelatedTo)

-- | Leaves out the LINK properties whose value an implementation does not
-- handle.
withoutLinkTargets :: (LinkTarget -> Bool) -> Calendar -> Calendar
withoutLinkTargets isAvoided =
  everywhere (S.filter (not . isAvoided . linkTarget) :: Set Link -> Set Link)

-- | For implementations that do not keep a repeated LINKREL as it is.
withOneLinkRelation :: Calendar -> Calendar
withOneLinkRelation =
  everywhere (\link -> link {linkRelations = pure (NE.head (linkRelations link))})
