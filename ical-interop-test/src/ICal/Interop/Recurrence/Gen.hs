{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Generators of calendars whose recurrence set the RFC defines.
--
-- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
--
-- @
-- The "DTSTART" property value SHOULD be synchronized
-- with the recurrence rule, if specified.  The recurrence set
-- generated with a "DTSTART" property value not synchronized with
-- the recurrence rule is undefined.
-- @
module ICal.Interop.Recurrence.Gen
  ( genRecurringCalendar,
    shrinkRecurringCalendar,
    expansionLimit,
    recurringStarts,
    fitsStart,
  )
where

import Data.Set (Set)
import qualified Data.Set as S
import Data.Time (Day, addDays, dayOfWeek, diffDays, fromGregorian, toGregorian, utc)
import Data.Time.Calendar.OrdinalDate (toOrdinalDate)
import ICal
import ICal.Component.Gen ()
import ICal.Interop.Recurrence.Avoid (isNumericByDay)
import Test.QuickCheck
import Test.Syd.Validity

-- | A calendar with one event, which recurs by one rule.
genRecurringCalendar :: Gen Calendar
genRecurringCalendar = do
  start <- genStart
  rule <- genRule start
  pure (recurringCalendar start rule)

shrinkRecurringCalendar :: Calendar -> [Calendar]
shrinkRecurringCalendar calendar =
  [ shrunk
  | (start, rule) <- recurringStarts calendar,
    (start', rule') <-
      concat
        [ [(start', rule) | start' <- shrinkStart start],
          [(start, rule') | rule' <- shrinkValid rule]
        ],
    fitsStart start' rule',
    let shrunk = recurringCalendar start' rule',
    isValid shrunk
  ]

recurringCalendar :: DateTimeStart -> RecurrenceRule -> Calendar
recurringCalendar start rule =
  let stamp = DateTimeStamp (WholeUTCTime (fromGregorian 2000 1 1) 0)
   in (makeCalendar (ProductIdentifier "-//Example//Example//EN"))
        { calendarEvents =
            [ (makeEvent (UID "0") stamp)
                { eventDateTimeStart = Just start,
                  eventRecurrenceRules = S.singleton rule
                }
            ]
        }

recurringStarts :: Calendar -> [(DateTimeStart, RecurrenceRule)]
recurringStarts calendar =
  [ (start, rule)
  | event <- calendarEvents calendar,
    Just start <- [eventDateTimeStart event],
    rule <- S.toList (eventRecurrenceRules event)
  ]

-- | How far to compare the recurrence sets of a calendar.
--
-- This goes further for rules that recur less often, so that there are
-- instances to compare, but not so many that expanding them takes long.
expansionLimit :: Calendar -> Maybe Day
expansionLimit calendar = case recurringStarts calendar of
  [] -> Nothing
  starts -> Just $ maximum [addDays (spanInDays rule) (startDay start) | (start, rule) <- starts]

spanInDays :: RecurrenceRule -> Integer
spanInDays rule =
  let interval = toInteger (unInterval (recurrenceRuleInterval rule))
   in case recurrenceRuleFrequency rule of
        FrequencySecondly -> interval `div` 60
        FrequencyMinutely -> 1 + interval `div` 4
        FrequencyHourly -> 10 * interval
        FrequencyDaily -> 100 * interval
        FrequencyWeekly -> 52 * 7 * interval
        FrequencyMonthly -> 36 * 31 * interval
        FrequencyYearly -> 12 * 366 * interval

genStart :: Gen DateTimeStart
genStart = do
  day <- genDay
  timeOfDay <- genTimeOfDay
  elements
    [ DateTimeStartDate (Date day),
      DateTimeStartDateTime (DateTimeFloating (WholeLocalTime day timeOfDay)),
      DateTimeStartDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime day timeOfDay)))
    ]

-- | The years around the ones that calendars are about, in which every
-- implementation has the same calendar.
genDay :: Gen Day
genDay = (`addDays` firstDay) <$> choose (0, diffDays lastDay firstDay)

firstDay :: Day
firstDay = fromGregorian 1901 1 1

lastDay :: Day
lastDay = fromGregorian 2099 12 31

shrinkStart :: DateTimeStart -> [DateTimeStart]
shrinkStart =
  filter ((\day -> firstDay <= day && day <= lastDay) . startDay) . \case
    DateTimeStartDate (Date day) -> DateTimeStartDate . Date <$> shrinkDay day
    DateTimeStartDateTime (DateTimeFloating localTime) ->
      DateTimeStartDateTime . DateTimeFloating <$> shrinkLocalTime localTime
    DateTimeStartDateTime (DateTimeUTC utcTime) ->
      DateTimeStartDateTime . DateTimeUTC . wholeLocalTimeToUTC utc <$> shrinkLocalTime (wholeUTCToLocalTime utc utcTime)
    DateTimeStartDateTime (DateTimeZoned tzid localTime) ->
      DateTimeStartDateTime . DateTimeZoned tzid <$> shrinkLocalTime localTime

shrinkLocalTime :: WholeLocalTime -> [WholeLocalTime]
shrinkLocalTime (WholeLocalTime day timeOfDay) =
  concat
    [ [WholeLocalTime day' timeOfDay | day' <- shrinkDay day],
      [WholeLocalTime day timeOfDay' | timeOfDay' <- shrinkValid timeOfDay]
    ]

-- | Towards the first of January 2001, a Monday.
shrinkDay :: Day -> [Day]
shrinkDay day =
  let origin = fromGregorian 2001 1 1
   in [addDays offset origin | offset <- shrinkIntegral (diffDays day origin)]

-- | Without a leap second, because only dates that nothing here knows have one.
genTimeOfDay :: Gen WholeTimeOfDay
genTimeOfDay = WholeTimeOfDay <$> choose (0, 23) <*> choose (0, 59) <*> choose (0, 59)

-- | A rule for which the RFC defines what it means for this start: each rule
-- part that selects something also selects the start.
--
-- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
--
-- @
-- The "DTSTART" property value SHOULD be synchronized
-- with the recurrence rule, if specified.  The recurrence set
-- generated with a "DTSTART" property value not synchronized with
-- the recurrence rule is undefined.
-- @
genRule :: DateTimeStart -> Gen RecurrenceRule
genRule start = do
  let WholeLocalTime day timeOfDay = startLocalTime start
  let (_, monthNumber, dayOfMonth) = toGregorian day
  let (_, dayOfYear) = toOrdinalDate day
  ruleFrequency <- genFrequency start
  interval <- genInterval ruleFrequency
  -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- The BYSECOND, BYMINUTE and BYHOUR rule parts MUST NOT be specified
  -- when the associated "DTSTART" property has a DATE value type.
  -- @
  (bySecond, byMinute, byHour) <- case start of
    DateTimeStartDate _ -> pure (S.empty, S.empty, S.empty)
    DateTimeStartDateTime _ ->
      (,,)
        <$> genByPartWith (BySecond (fromIntegral (wholeTimeOfDaySecond timeOfDay)))
        <*> genByPartWith (ByMinute (fromIntegral (wholeTimeOfDayMinute timeOfDay)))
        <*> genByPartWith (ByHour (fromIntegral (wholeTimeOfDayHour timeOfDay)))
  byMonth <- maybe (pure S.empty) (genByPartWith . ByMonth) (monthNoToMonth monthNumber)
  byMonthDay <-
    if ruleFrequency == FrequencyWeekly
      then pure S.empty
      else genByPartWith (ByMonthDay dayOfMonth)
  byYearDay <-
    if ruleFrequency `elem` [FrequencyDaily, FrequencyWeekly, FrequencyMonthly]
      then pure S.empty
      else genByPartWith (ByYearDay dayOfYear)
  byDay <- genByPart $ do
    others <- genFewByDay ruleFrequency
    pure (S.insert (byDayOf ruleFrequency byMonth others day) others)
  byWeekNo <-
    if ruleFrequency == FrequencyYearly && not (any isNumericByDay byDay)
      then genByPart genFew
      else pure S.empty
  let selectsNothing =
        and
          [ S.null bySecond,
            S.null byMinute,
            S.null byHour,
            S.null byDay,
            S.null byMonthDay,
            S.null byYearDay,
            S.null byWeekNo,
            S.null byMonth
          ]
  bySetPos <-
    if selectsNothing
      then pure S.empty
      else genByPart (genPositions ruleFrequency)
  let withoutEnd =
        (makeRecurrenceRule ruleFrequency)
          { recurrenceRuleInterval = interval,
            recurrenceRuleBySecond = bySecond,
            recurrenceRuleByMinute = byMinute,
            recurrenceRuleByHour = byHour,
            recurrenceRuleByDay = byDay,
            recurrenceRuleByMonthDay = byMonthDay,
            recurrenceRuleByYearDay = byYearDay,
            recurrenceRuleByWeekNo = byWeekNo,
            recurrenceRuleByMonth = byMonth,
            recurrenceRuleBySetPos = bySetPos
          }
  weekStart <- genValid
  -- A COUNT also counts a start that the other rule parts do not select, which
  -- is what positions and week numbers can lead to.
  let countIsDefined = S.null bySetPos && S.null byWeekNo
  untilCount <-
    oneof $
      concat
        [ [pure Nothing, Just . Left <$> genUntil start withoutEnd],
          [Just . Right . Count <$> choose (0, 20) | countIsDefined]
        ]
  pure
    withoutEnd
      { recurrenceRuleWeekStart = weekStart,
        recurrenceRuleUntilCount = untilCount
      }

-- | A frequency of less than a day makes no sense for a date.
genFrequency :: DateTimeStart -> Gen Frequency
genFrequency = \case
  DateTimeStartDate _ ->
    frequency
      [ (1, pure FrequencyDaily),
        (1, pure FrequencyWeekly),
        (1, pure FrequencyMonthly),
        (4, pure FrequencyYearly)
      ]
  DateTimeStartDateTime _ -> genValid

-- | Most rules have few BY parts.
genByPart :: Gen (Set a) -> Gen (Set a)
genByPart gen = frequency [(3, pure S.empty), (1, gen)]

-- | Nothing, or this and a few others
genByPartWith :: (Ord a, GenValid a) => a -> Gen (Set a)
genByPartWith value = genByPart (S.insert value <$> genFew)

genFew :: (Ord a, GenValid a) => Gen (Set a)
genFew = do
  size <- choose (1, 2)
  S.fromList <$> vectorOf size genValid

-- | Days of the week, with numbers only for the frequencies that allow those
genFewByDay :: Frequency -> Gen (Set ByDay)
genFewByDay ruleFrequency =
  let genEvery :: Gen (Set ByDay)
      genEvery = S.map ByDayEvery <$> genFew
   in case ruleFrequency of
        FrequencyMonthly -> genFew
        FrequencyYearly -> oneof [genFew, genEvery]
        FrequencySecondly -> genEvery
        FrequencyMinutely -> genEvery
        FrequencyHourly -> genEvery
        FrequencyDaily -> genEvery
        FrequencyWeekly -> genEvery

-- | Positions that select something, because implementations can take very long
-- to find out that a secondly rule selects nothing.
--
-- The set of instances of one second has only one position.
genPositions :: Frequency -> Gen (Set BySetPos)
genPositions ruleFrequency = do
  size <- choose (1, 2)
  positions <- S.fromList <$> vectorOf size (oneof [BySetPos <$> choose (1, 5), BySetPos <$> choose (-5, -1), genValid])
  pure $
    if ruleFrequency == FrequencySecondly
      then S.insert (BySetPos 1) positions
      else positions

-- | Larger intervals for the frequencies that would otherwise give too many
-- instances.
genInterval :: Frequency -> Gen Interval
genInterval =
  fmap Interval . \case
    FrequencySecondly -> oneof [choose (1, 100), choose (1, 100000)]
    FrequencyMinutely -> oneof [choose (1, 100), choose (1, 5000)]
    FrequencyHourly -> choose (1, 100)
    FrequencyDaily -> choose (1, 10)
    FrequencyWeekly -> choose (1, 5)
    FrequencyMonthly -> choose (1, 14)
    FrequencyYearly -> choose (1, 5)

-- | An UNTIL of the value type that the start needs, often at the time of day
-- of the start, because that is where an inclusive bound differs from an
-- exclusive one.
genUntil :: DateTimeStart -> RecurrenceRule -> Gen Until
genUntil start rule = do
  day <- (`addDays` startDay start) <$> choose (-1, spanInDays rule)
  timeOfDay <- genTimeOfDay
  let at :: WholeLocalTime -> Gen WholeLocalTime
      at localTime = WholeLocalTime day <$> elements [wholeLocalTimeTimeOfDay localTime, timeOfDay]
  case start of
    DateTimeStartDate _ -> pure (UntilDate (Date day))
    DateTimeStartDateTime (DateTimeFloating localTime) -> UntilDateTimeFloating <$> at localTime
    DateTimeStartDateTime (DateTimeUTC utcTime) -> UntilDateTimeUTC . wholeLocalTimeToUTC utc <$> at (wholeUTCToLocalTime utc utcTime)
    DateTimeStartDateTime (DateTimeZoned _ localTime) -> UntilDateTimeUTC . wholeLocalTimeToUTC utc <$> at localTime

-- | Whether the RFC defines what a rule means for this start: each rule part
-- that selects something also selects the start.
--
-- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
--
-- @
-- The "DTSTART" property value SHOULD be synchronized
-- with the recurrence rule, if specified.  The recurrence set
-- generated with a "DTSTART" property value not synchronized with
-- the recurrence rule is undefined.
-- @
--
-- This does not look at whether positions and week numbers select the start.
-- They only matter for a COUNT, which would also count a start that they do not
-- select.
fitsStart :: DateTimeStart -> RecurrenceRule -> Bool
fitsStart start rule =
  let WholeLocalTime day timeOfDay = startLocalTime start
      (_, monthNumber, dayOfMonth) = toGregorian day
      (_, dayOfYear) = toOrdinalDate day
      ruleFrequency = recurrenceRuleFrequency rule
      byDay = recurrenceRuleByDay rule
      selects :: (Ord a) => a -> Set a -> Bool
      selects value values = S.null values || S.member value values
      timeFits :: Bool
      timeFits = case start of
        -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
        --
        -- @
        -- The BYSECOND, BYMINUTE and BYHOUR rule parts MUST NOT be specified
        -- when the associated "DTSTART" property has a DATE value type.
        -- @
        --
        -- A frequency of less than a day makes no more sense for a date.
        DateTimeStartDate _ ->
          and
            [ ruleFrequency `notElem` [FrequencySecondly, FrequencyMinutely, FrequencyHourly],
              S.null (recurrenceRuleBySecond rule),
              S.null (recurrenceRuleByMinute rule),
              S.null (recurrenceRuleByHour rule)
            ]
        DateTimeStartDateTime _ ->
          selects (BySecond (fromIntegral (wholeTimeOfDaySecond timeOfDay))) (recurrenceRuleBySecond rule)
            && selects (ByMinute (fromIntegral (wholeTimeOfDayMinute timeOfDay))) (recurrenceRuleByMinute rule)
            && selects (ByHour (fromIntegral (wholeTimeOfDayHour timeOfDay))) (recurrenceRuleByHour rule)
      countIsDefined :: Bool
      countIsDefined = case recurrenceRuleUntilCount rule of
        Just (Right _) -> S.null (recurrenceRuleBySetPos rule) && S.null (recurrenceRuleByWeekNo rule)
        Just (Left _) -> True
        Nothing -> True
   in and
        [ timeFits,
          countIsDefined,
          S.null byDay || S.member (byDayOf ruleFrequency (recurrenceRuleByMonth rule) byDay day) byDay,
          selects (ByMonthDay dayOfMonth) (recurrenceRuleByMonthDay rule),
          selects (ByYearDay dayOfYear) (recurrenceRuleByYearDay rule),
          maybe True (\month -> selects (ByMonth month) (recurrenceRuleByMonth rule)) (monthNoToMonth monthNumber),
          -- Implementations can take very long to find out that a secondly rule
          -- selects nothing, and the set of instances of one second has only one
          -- position.
          ruleFrequency /= FrequencySecondly || selects (BySetPos 1) (recurrenceRuleBySetPos rule)
        ]

-- | The BYDAY that selects this day, with a number if all of the others have
-- one, because the number is what is interesting about those.
byDayOf :: Frequency -> Set ByMonth -> Set ByDay -> Day -> ByDay
byDayOf ruleFrequency byMonth others day =
  let (_, _, dayOfMonth) = toGregorian day
      (_, dayOfYear) = toOrdinalDate day
      dayInPeriod =
        if ruleFrequency == FrequencyMonthly || not (S.null byMonth)
          then dayOfMonth
          else dayOfYear
   in if all isNumericByDay others
        then ByDaySpecific ((dayInPeriod - 1) `div` 7 + 1) (dayOfWeek day)
        else ByDayEvery (dayOfWeek day)

startDay :: DateTimeStart -> Day
startDay = wholeLocalTimeDay . startLocalTime

startLocalTime :: DateTimeStart -> WholeLocalTime
startLocalTime = \case
  DateTimeStartDate (Date day) -> WholeLocalTime day wholeMidnight
  DateTimeStartDateTime (DateTimeFloating localTime) -> localTime
  DateTimeStartDateTime (DateTimeUTC utcTime) -> wholeUTCToLocalTime utc utcTime
  DateTimeStartDateTime (DateTimeZoned _ localTime) -> localTime
