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
    synchronise,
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
  [ recurringCalendar start' rule'
  | (start, rule) <- recurringStarts calendar,
    (start', rule') <-
      concat
        [ [(shrunk, fitToStart shrunk rule) | shrunk <- shrinkStart start],
          [(start, fitToStart start shrunk) | shrunk <- shrinkValid rule]
        ],
    (start', rule') /= (start, rule),
    isValid rule'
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

genRule :: DateTimeStart -> Gen RecurrenceRule
genRule start = do
  rule <- genValid
  interval <- genInterval (recurrenceRuleFrequency rule)
  bySecond <- genFew (recurrenceRuleBySecond rule)
  byMinute <- genFew (recurrenceRuleByMinute rule)
  byHour <- genFew (recurrenceRuleByHour rule)
  byDay <- genFew (recurrenceRuleByDay rule)
  byMonthDay <- genFew (recurrenceRuleByMonthDay rule)
  byYearDay <- genFew (recurrenceRuleByYearDay rule)
  byWeekNo <- genFew (recurrenceRuleByWeekNo rule)
  byMonth <- genFew (recurrenceRuleByMonth rule)
  bySetPos <-
    if S.null (recurrenceRuleBySetPos rule)
      then pure S.empty
      else do
        size <- choose (1, 2)
        S.fromList <$> vectorOf size (oneof [BySetPos <$> choose (1, 5), BySetPos <$> choose (-5, -1), genValid])
  let limited =
        rule
          { recurrenceRuleInterval = interval,
            recurrenceRuleUntilCount = Nothing,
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
  untilCount <-
    oneof
      [ pure Nothing,
        Just . Right . Count <$> choose (0, 20),
        Just . Left <$> genUntil start limited
      ]
  pure $ fitToStart start limited {recurrenceRuleUntilCount = untilCount}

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

genFew :: Set a -> Gen (Set a)
genFew set = do
  size <- choose (1, 2)
  offset <- choose (0, max 0 (S.size set - size))
  pure (S.take size (S.drop offset set))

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

-- | Make a rule one for which the RFC defines what it means for this start.
--
-- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
--
-- @
-- The "DTSTART" property value SHOULD be synchronized
-- with the recurrence rule, if specified.  The recurrence set
-- generated with a "DTSTART" property value not synchronized with
-- the recurrence rule is undefined.
-- @
fitToStart :: DateTimeStart -> RecurrenceRule -> RecurrenceRule
fitToStart start =
  synchronise (startLocalTime start) . withSecondlyPosition . withoutUnsynchronisedCount . case start of
    -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYSECOND, BYMINUTE and BYHOUR rule parts MUST NOT be specified
    -- when the associated "DTSTART" property has a DATE value type.
    -- @
    --
    -- A frequency of less than a day makes no more sense for a date.
    DateTimeStartDate _ -> \ruleForTimes ->
      let yearly =
            ruleForTimes
              { recurrenceRuleFrequency = FrequencyYearly,
                recurrenceRuleInterval = Interval 1
              }
          rule = case recurrenceRuleFrequency ruleForTimes of
            FrequencySecondly -> yearly
            FrequencyMinutely -> yearly
            FrequencyHourly -> yearly
            FrequencyDaily -> ruleForTimes
            FrequencyWeekly -> ruleForTimes
            FrequencyMonthly -> ruleForTimes
            FrequencyYearly -> ruleForTimes
       in rule
            { recurrenceRuleBySecond = S.empty,
              recurrenceRuleByMinute = S.empty,
              recurrenceRuleByHour = S.empty,
              recurrenceRuleBySetPos =
                if all
                  not
                  [ S.null (recurrenceRuleByDay rule),
                    S.null (recurrenceRuleByMonthDay rule),
                    S.null (recurrenceRuleByYearDay rule),
                    S.null (recurrenceRuleByWeekNo rule),
                    S.null (recurrenceRuleByMonth rule)
                  ]
                  then recurrenceRuleBySetPos rule
                  else S.empty
            }
    DateTimeStartDateTime _ -> id

-- | Positions that select something, because implementations can take very long
-- to find out that a secondly rule selects nothing.
--
-- The set of instances of one second has only one position.
withSecondlyPosition :: RecurrenceRule -> RecurrenceRule
withSecondlyPosition rule =
  if recurrenceRuleFrequency rule == FrequencySecondly && not (S.null (recurrenceRuleBySetPos rule))
    then rule {recurrenceRuleBySetPos = S.insert (BySetPos 1) (recurrenceRuleBySetPos rule)}
    else rule

-- | A COUNT also counts a DTSTART that the other rule parts do not match, but
-- the RFC does not define the recurrence set then, and 'synchronise' cannot
-- make BYSETPOS and BYWEEKNO match it.
--
-- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
--
-- @
-- The "DTSTART" property value SHOULD be synchronized
-- with the recurrence rule, if specified.  The recurrence set
-- generated with a "DTSTART" property value not synchronized with
-- the recurrence rule is undefined.
-- @
withoutUnsynchronisedCount :: RecurrenceRule -> RecurrenceRule
withoutUnsynchronisedCount rule =
  case recurrenceRuleUntilCount rule of
    Just (Right _) ->
      if S.null (recurrenceRuleBySetPos rule) && S.null (recurrenceRuleByWeekNo rule)
        then rule
        else rule {recurrenceRuleUntilCount = Nothing}
    Just (Left _) -> rule
    Nothing -> rule

-- | Add the start to each rule part that selects something, except BYSETPOS and
-- BYWEEKNO.
--
-- [RFC 5545 section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
--
-- @
-- The "DTSTART" property value SHOULD be synchronized
-- with the recurrence rule, if specified.  The recurrence set
-- generated with a "DTSTART" property value not synchronized with
-- the recurrence rule is undefined.
-- @
synchronise :: WholeLocalTime -> RecurrenceRule -> RecurrenceRule
synchronise (WholeLocalTime day timeOfDay) rule =
  let (_, month, dayOfMonth) = toGregorian day
      (_, dayOfYear) = toOrdinalDate day
      adding :: (Ord a) => a -> Set a -> Set a
      adding value values = if S.null values then values else S.insert value values
   in rule
        { recurrenceRuleBySecond = adding (BySecond (fromIntegral (wholeTimeOfDaySecond timeOfDay))) (recurrenceRuleBySecond rule),
          recurrenceRuleByMinute = adding (ByMinute (fromIntegral (wholeTimeOfDayMinute timeOfDay))) (recurrenceRuleByMinute rule),
          recurrenceRuleByHour = adding (ByHour (fromIntegral (wholeTimeOfDayHour timeOfDay))) (recurrenceRuleByHour rule),
          recurrenceRuleByDay = adding (byDayOf rule day) (recurrenceRuleByDay rule),
          recurrenceRuleByMonthDay = adding (ByMonthDay dayOfMonth) (recurrenceRuleByMonthDay rule),
          recurrenceRuleByYearDay = adding (ByYearDay dayOfYear) (recurrenceRuleByYearDay rule),
          recurrenceRuleByMonth = maybe id (adding . ByMonth) (monthNoToMonth month) (recurrenceRuleByMonth rule)
        }

-- | The BYDAY that selects this day, with a number if all of the others have
-- one, because the number is what is interesting about those.
byDayOf :: RecurrenceRule -> Day -> ByDay
byDayOf rule day =
  let (_, _, dayOfMonth) = toGregorian day
      (_, dayOfYear) = toOrdinalDate day
      dayInPeriod =
        if recurrenceRuleFrequency rule == FrequencyMonthly || not (S.null (recurrenceRuleByMonth rule))
          then dayOfMonth
          else dayOfYear
   in if all isNumericByDay (recurrenceRuleByDay rule)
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
