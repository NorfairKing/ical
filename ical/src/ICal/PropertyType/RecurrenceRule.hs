{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.RecurrenceRule
  ( RecurrenceRule (..),
    makeRecurrenceRule,
    parseRecurrenceRule,
    renderRecurrenceRule,
    recurrenceRuleP,
    recurrenceRuleB,
    Until (..),
    Count (..),
    Month (..),
    monthToMonthNo,
    monthNoToMonth,
    Frequency (..),
    Interval (..),
    BySecond (..),
    ByMinute (..),
    ByHour (..),
    ByDay (..),
    byDayDayOfWeek,
    ByWeekNo (..),
    ByMonth (..),
    ByMonthDay (..),
    ByYearDay (..),
    BySetPos (..),
    WeekStart (..),
    IsRecurrenceRulePart (..),
    allowsBySetPos,
    selectsOnlyInstance,
  )
where

import Conformance
import Control.Applicative ((<|>))
import Control.DeepSeq
import Control.Monad (forM, forM_, unless)
import Data.CaseInsensitive (CI (..))
import qualified Data.CaseInsensitive as CI
import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.PropertyType.Date
import ICal.PropertyType.DateTime
import ICal.Repair
import ICal.WholeTime

deriving instance Bounded Time.DayOfWeek -- Silly that this doesn't exist.

-- | Recurrence Rule
--
-- === [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- Value Name:  RECUR
--
-- Purpose:  This value type is used to identify properties that contain
--    a recurrence rule specification.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     recur           = recur-rule-part *( ";" recur-rule-part )
--                     ;
--                     ; The rule parts are not ordered in any
--                     ; particular sequence.
--                     ;
--                     ; The FREQ rule part is REQUIRED,
--                     ; but MUST NOT occur more than once.
--                     ;
--                     ; The UNTIL or COUNT rule parts are OPTIONAL,
--                     ; but they MUST NOT occur in the same 'recur'.
--                     ;
--
--                     ; The other rule parts are OPTIONAL,
--                     ; but MUST NOT occur more than once.
--
--     recur-rule-part = ( "FREQ" "=" freq )
--                     / ( "UNTIL" "=" enddate )
--                     / ( "COUNT" "=" 1*DIGIT )
--                     / ( "INTERVAL" "=" 1*DIGIT )
--                     / ( "BYSECOND" "=" byseclist )
--                     / ( "BYMINUTE" "=" byminlist )
--                     / ( "BYHOUR" "=" byhrlist )
--                     / ( "BYDAY" "=" bywdaylist )
--                     / ( "BYMONTHDAY" "=" bymodaylist )
--                     / ( "BYYEARDAY" "=" byyrdaylist )
--                     / ( "BYWEEKNO" "=" bywknolist )
--                     / ( "BYMONTH" "=" bymolist )
--                     / ( "BYSETPOS" "=" bysplist )
--                     / ( "WKST" "=" weekday )
--
--     freq        = "SECONDLY" / "MINUTELY" / "HOURLY" / "DAILY"
--                 / "WEEKLY" / "MONTHLY" / "YEARLY"
--
--     enddate     = date / date-time
--
--     byseclist   = ( seconds *("," seconds) )
--
--     seconds     = 1*2DIGIT       ;0 to 60
--
--     byminlist   = ( minutes *("," minutes) )
--
--     minutes     = 1*2DIGIT       ;0 to 59
--
--     byhrlist    = ( hour *("," hour) )
--
--     hour        = 1*2DIGIT       ;0 to 23
--
--     bywdaylist  = ( weekdaynum *("," weekdaynum) )
--
--     weekdaynum  = [[plus / minus] ordwk] weekday
--
--     plus        = "+"
--
--     minus       = "-"
--
--     ordwk       = 1*2DIGIT       ;1 to 53
--
--     weekday     = "SU" / "MO" / "TU" / "WE" / "TH" / "FR" / "SA"
--     ;Corresponding to SUNDAY, MONDAY, TUESDAY, WEDNESDAY, THURSDAY,
--     ;FRIDAY, and SATURDAY days of the week.
--
--     bymodaylist = ( monthdaynum *("," monthdaynum) )
--
--     monthdaynum = [plus / minus] ordmoday
--
--     ordmoday    = 1*2DIGIT       ;1 to 31
--
--     byyrdaylist = ( yeardaynum *("," yeardaynum) )
--
--     yeardaynum  = [plus / minus] ordyrday
--
--     ordyrday    = 1*3DIGIT      ;1 to 366
--
--     bywknolist  = ( weeknum *("," weeknum) )
--
--     weeknum     = [plus / minus] ordwk
--
--     bymolist    = ( monthnum *("," monthnum) )
--
--     monthnum    = 1*2DIGIT       ;1 to 12
--
--     bysplist    = ( setposday *("," setposday) )
--
--     setposday   = yeardaynum
--
-- Description:  This value type is a structured value consisting of a
--    list of one or more recurrence grammar parts.  Each rule part is
--    defined by a NAME=VALUE pair.  The rule parts are separated from
--    each other by the SEMICOLON character.  The rule parts are not
--    ordered in any particular sequence.  Individual rule parts MUST
--    only be specified once.  Compliant applications MUST accept rule
--    parts ordered in any sequence, but to ensure backward
--    compatibility with applications that pre-date this revision of
--    iCalendar the FREQ rule part MUST be the first rule part specified
--    in a RECUR value.
--
--    The FREQ rule part identifies the type of recurrence rule.  This
--    rule part MUST be specified in the recurrence rule.  Valid values
--    include SECONDLY, to specify repeating events based on an interval
--    of a second or more; MINUTELY, to specify repeating events based
--    on an interval of a minute or more; HOURLY, to specify repeating
--    events based on an interval of an hour or more; DAILY, to specify
--    repeating events based on an interval of a day or more; WEEKLY, to
--    specify repeating events based on an interval of a week or more;
--    MONTHLY, to specify repeating events based on an interval of a
--    month or more; and YEARLY, to specify repeating events based on an
--    interval of a year or more.
--
--    The INTERVAL rule part contains a positive integer representing at
--    which intervals the recurrence rule repeats.  The default value is
--    "1", meaning every second for a SECONDLY rule, every minute for a
--    MINUTELY rule, every hour for an HOURLY rule, every day for a
--    DAILY rule, every week for a WEEKLY rule, every month for a
--    MONTHLY rule, and every year for a YEARLY rule.  For example,
--    within a DAILY rule, a value of "8" means every eight days.
--
--    The UNTIL rule part defines a DATE or DATE-TIME value that bounds
--    the recurrence rule in an inclusive manner.  If the value
--    specified by UNTIL is synchronized with the specified recurrence,
--    this DATE or DATE-TIME becomes the last instance of the
--    recurrence.  The value of the UNTIL rule part MUST have the same
--    value type as the "DTSTART" property.  Furthermore, if the
--    "DTSTART" property is specified as a date with local time, then
--    the UNTIL rule part MUST also be specified as a date with local
--    time.  If the "DTSTART" property is specified as a date with UTC
--    time or a date with local time and time zone reference, then the
--    UNTIL rule part MUST be specified as a date with UTC time.  In the
--    case of the "STANDARD" and "DAYLIGHT" sub-components the UNTIL
--    rule part MUST always be specified as a date with UTC time.  If
--    specified as a DATE-TIME value, then it MUST be specified in a UTC
--    time format.  If not present, and the COUNT rule part is also not
--    present, the "RRULE" is considered to repeat forever.
--
--    The COUNT rule part defines the number of occurrences at which to
--    range-bound the recurrence.  The "DTSTART" property value always
--    counts as the first occurrence.
--
--    The BYSECOND rule part specifies a COMMA-separated list of seconds
--    within a minute.  Valid values are 0 to 60.  The BYMINUTE rule
--    part specifies a COMMA-separated list of minutes within an hour.
--    Valid values are 0 to 59.  The BYHOUR rule part specifies a COMMA-
--    separated list of hours of the day.  Valid values are 0 to 23.
--    The BYSECOND, BYMINUTE and BYHOUR rule parts MUST NOT be specified
--    when the associated "DTSTART" property has a DATE value type.
--    These rule parts MUST be ignored in RECUR value that violate the
--    above requirement (e.g., generated by applications that pre-date
--    this revision of iCalendar).
--
--    The BYDAY rule part specifies a COMMA-separated list of days of
--    the week; SU indicates Sunday; MO indicates Monday; TU indicates
--    Tuesday; WE indicates Wednesday; TH indicates Thursday; FR
--    indicates Friday; and SA indicates Saturday.
--
--    Each BYDAY value can also be preceded by a positive (+n) or
--    negative (-n) integer.  If present, this indicates the nth
--    occurrence of a specific day within the MONTHLY or YEARLY "RRULE".
--
--    For example, within a MONTHLY rule, +1MO (or simply 1MO)
--    represents the first Monday within the month, whereas -1MO
--    represents the last Monday of the month.  The numeric value in a
--    BYDAY rule part with the FREQ rule part set to YEARLY corresponds
--    to an offset within the month when the BYMONTH rule part is
--    present, and corresponds to an offset within the year when the
--    BYWEEKNO or BYMONTH rule parts are present.  If an integer
--    modifier is not present, it means all days of this type within the
--    specified frequency.  For example, within a MONTHLY rule, MO
--    represents all Mondays within the month.  The BYDAY rule part MUST
--    NOT be specified with a numeric value when the FREQ rule part is
--    not set to MONTHLY or YEARLY.  Furthermore, the BYDAY rule part
--    MUST NOT be specified with a numeric value with the FREQ rule part
--    set to YEARLY when the BYWEEKNO rule part is specified.
--
--    The BYMONTHDAY rule part specifies a COMMA-separated list of days
--    of the month.  Valid values are 1 to 31 or -31 to -1.  For
--    example, -10 represents the tenth to the last day of the month.
--    The BYMONTHDAY rule part MUST NOT be specified when the FREQ rule
--    part is set to WEEKLY.
--
--    The BYYEARDAY rule part specifies a COMMA-separated list of days
--    of the year.  Valid values are 1 to 366 or -366 to -1.  For
--    example, -1 represents the last day of the year (December 31st)
--    and -306 represents the 306th to the last day of the year (March
--    1st).  The BYYEARDAY rule part MUST NOT be specified when the FREQ
--    rule part is set to DAILY, WEEKLY, or MONTHLY.
--
--    The BYWEEKNO rule part specifies a COMMA-separated list of
--    ordinals specifying weeks of the year.  Valid values are 1 to 53
--    or -53 to -1.  This corresponds to weeks according to week
--    numbering as defined in [ISO.8601.2004].  A week is defined as a
--    seven day period, starting on the day of the week defined to be
--    the week start (see WKST).  Week number one of the calendar year
--    is the first week that contains at least four (4) days in that
--    calendar year.  This rule part MUST NOT be used when the FREQ rule
--    part is set to anything other than YEARLY.  For example, 3
--    represents the third week of the year.
--
--       Note: Assuming a Monday week start, week 53 can only occur when
--       Thursday is January 1 or if it is a leap year and Wednesday is
--       January 1.
--
--    The BYMONTH rule part specifies a COMMA-separated list of months
--    of the year.  Valid values are 1 to 12.
--
--    The WKST rule part specifies the day on which the workweek starts.
--    Valid values are MO, TU, WE, TH, FR, SA, and SU.  This is
--
--    significant when a WEEKLY "RRULE" has an interval greater than 1,
--    and a BYDAY rule part is specified.  This is also significant when
--    in a YEARLY "RRULE" when a BYWEEKNO rule part is specified.  The
--    default value is MO.
--
--    The BYSETPOS rule part specifies a COMMA-separated list of values
--    that corresponds to the nth occurrence within the set of
--    recurrence instances specified by the rule.  BYSETPOS operates on
--    a set of recurrence instances in one interval of the recurrence
--    rule.  For example, in a WEEKLY rule, the interval would be one
--    week A set of recurrence instances starts at the beginning of the
--    interval defined by the FREQ rule part.  Valid values are 1 to 366
--    or -366 to -1.  It MUST only be used in conjunction with another
--    BYxxx rule part.  For example "the last work day of the month"
--    could be represented as:
--
--     FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1
--
--    Each BYSETPOS value can include a positive (+n) or negative (-n)
--    integer.  If present, this indicates the nth occurrence of the
--    specific occurrence within the set of occurrences specified by the
--    rule.
--
--    Recurrence rules may generate recurrence instances with an invalid
--    date (e.g., February 30) or nonexistent local time (e.g., 1:30 AM
--    on a day where the local time is moved forward by an hour at 1:00
--    AM).  Such recurrence instances MUST be ignored and MUST NOT be
--    counted as part of the recurrence set.
--
--    Information, not contained in the rule, necessary to determine the
--    various recurrence instance start time and dates are derived from
--    the Start Time ("DTSTART") component attribute.  For example,
--    "FREQ=YEARLY;BYMONTH=1" doesn't specify a specific day within the
--    month or a time.  This information would be the same as what is
--    specified for "DTSTART".
--
--    BYxxx rule parts modify the recurrence in some manner.  BYxxx rule
--    parts for a period of time that is the same or greater than the
--    frequency generally reduce or limit the number of occurrences of
--    the recurrence generated.  For example, "FREQ=DAILY;BYMONTH=1"
--    reduces the number of recurrence instances from all days (if
--    BYMONTH rule part is not present) to all days in January.  BYxxx
--    rule parts for a period of time less than the frequency generally
--    increase or expand the number of occurrences of the recurrence.
--    For example, "FREQ=YEARLY;BYMONTH=1,2" increases the number of
--    days within the yearly recurrence set from 1 (if BYMONTH rule part
--    is not present) to 2.
--
--    If multiple BYxxx rule parts are specified, then after evaluating
--    the specified FREQ and INTERVAL rule parts, the BYxxx rule parts
--    are applied to the current set of evaluated occurrences in the
--    following order: BYMONTH, BYWEEKNO, BYYEARDAY, BYMONTHDAY, BYDAY,
--    BYHOUR, BYMINUTE, BYSECOND and BYSETPOS; then COUNT and UNTIL are
--    evaluated.
--
--    The table below summarizes the dependency of BYxxx rule part
--    expand or limit behavior on the FREQ rule part value.
--
--    The term "N/A" means that the corresponding BYxxx rule part MUST
--    NOT be used with the corresponding FREQ value.
--
--    BYDAY has some special behavior depending on the FREQ value and
--    this is described in separate notes below the table.
--
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |          |SECONDLY|MINUTELY|HOURLY |DAILY  |WEEKLY|MONTHLY|YEARLY|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYMONTH   |Limit   |Limit   |Limit  |Limit  |Limit |Limit  |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYWEEKNO  |N/A     |N/A     |N/A    |N/A    |N/A   |N/A    |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYYEARDAY |Limit   |Limit   |Limit  |N/A    |N/A   |N/A    |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYMONTHDAY|Limit   |Limit   |Limit  |Limit  |N/A   |Expand |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYDAY     |Limit   |Limit   |Limit  |Limit  |Expand|Note 1 |Note 2|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYHOUR    |Limit   |Limit   |Limit  |Expand |Expand|Expand |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYMINUTE  |Limit   |Limit   |Expand |Expand |Expand|Expand |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYSECOND  |Limit   |Expand  |Expand |Expand |Expand|Expand |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYSETPOS  |Limit   |Limit   |Limit  |Limit  |Limit |Limit  |Limit |
-- +----------+--------+--------+-------+-------+------+-------+------+
--
--    Note 1:  Limit if BYMONTHDAY is present; otherwise, special expand
--             for MONTHLY.
--
--    Note 2:  Limit if BYYEARDAY or BYMONTHDAY is present; otherwise,
--             special expand for WEEKLY if BYWEEKNO present; otherwise,
--             special expand for MONTHLY if BYMONTH present; otherwise,
--             special expand for YEARLY.
--
--    Here is an example of evaluating multiple BYxxx rule parts.
--
--     DTSTART;TZID=America/New_York:19970105T083000
--     RRULE:FREQ=YEARLY;INTERVAL=2;BYMONTH=1;BYDAY=SU;BYHOUR=8,9;
--      BYMINUTE=30
--
--    First, the "INTERVAL=2" would be applied to "FREQ=YEARLY" to
--    arrive at "every other year".  Then, "BYMONTH=1" would be applied
--    to arrive at "every January, every other year".  Then, "BYDAY=SU"
--    would be applied to arrive at "every Sunday in January, every
--    other year".  Then, "BYHOUR=8,9" would be applied to arrive at
--    "every Sunday in January at 8 AM and 9 AM, every other year".
--    Then, "BYMINUTE=30" would be applied to arrive at "every Sunday in
--    January at 8:30 AM and 9:30 AM, every other year".  Then, lacking
--    information from "RRULE", the second is derived from "DTSTART", to
--    end up in "every Sunday in January at 8:30:00 AM and 9:30:00 AM,
--    every other year".  Similarly, if the BYMINUTE, BYHOUR, BYDAY,
--    BYMONTHDAY, or BYMONTH rule part were missing, the appropriate
--    minute, hour, day, or month would have been retrieved from the
--    "DTSTART" property.
--
--    If the computed local start time of a recurrence instance does not
--    exist, or occurs more than once, for the specified time zone, the
--    time of the recurrence instance is interpreted in the same manner
--    as an explicit DATE-TIME value describing that date and time, as
--    specified in Section 3.3.5.
--
--    No additional content value encoding (i.e., BACKSLASH character
--    encoding, see Section 3.3.11) is defined for this value type.
--
-- Example:  The following is a rule that specifies 10 occurrences that
--    occur every other day:
--
--     FREQ=DAILY;COUNT=10;INTERVAL=2
--
--    There are other examples specified in Section 3.8.5.3.
-- @
--
-- [Erratum 1913](https://www.rfc-editor.org/errata/eid1913)
--
-- @
-- It should say:
--
-- represents the last Monday of the month.  The numeric value in a
-- BYDAY rule part with the FREQ rule part set to YEARLY corresponds
-- to an offset within the month when the BYMONTH rule part is
-- present, and corresponds to an offset within the year when the
-- BYWEEKNO or BYMONTH rule parts are not present.  If an integer
--                                    ^^^
-- @
--
-- [Erratum 3747](https://www.rfc-editor.org/errata/eid3747)
--
-- @
-- It should say:
--
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |          |SECONDLY|MINUTELY|HOURLY |DAILY  |WEEKLY|MONTHLY|YEARLY|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYMONTH   |Limit   |Limit   |Limit  |Limit  |Limit |Limit  |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYWEEKNO  |N/A     |N/A     |N/A    |N/A    |N/A   |N/A    |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYYEARDAY |Limit   |Limit   |Limit  |N/A    |N/A   |N/A    |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYMONTHDAY|Limit   |Limit   |Limit  |Limit  |N/A   |Expand |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYDAY     |Limit   |Limit   |Limit  |Limit  |Expand|Note 1 |Note 2|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYHOUR    |Limit   |Limit   |Limit  |Expand |Expand|Expand |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYMINUTE  |Limit   |Limit   |Expand |Expand |Expand|Expand |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYSECOND  |Limit   |Expand  |Expand |Expand |Expand|Expand |Expand|
-- +----------+--------+--------+-------+-------+------+-------+------+
-- |BYSETPOS  |Limit   |Limit   |Limit  |Limit  |Limit |Limit  |Limit |
-- +----------+--------+--------+-------+-------+------+-------+------+
--
--    Note 1:  Limit if BYMONTHDAY is present; otherwise, special expand
--             for MONTHLY.
--
--    Note 2:  Limit if BYYEARDAY or BYMONTHDAY is present; otherwise,
--             special expand for YEARLY.
-- @
--
-- [Erratum 3779](https://www.rfc-editor.org/errata/eid3779)
--
-- @
-- It should say:
--
-- represents the last Monday of the month.  The numeric value in a
-- BYDAY rule part with the FREQ rule part set to YEARLY corresponds
-- to an offset within the month when the BYMONTH rule part is
-- present, and corresponds to an offset within the year when the
-- BYMONTH rule part is not present.  If an integer
-- modifier is not present, it means all days of this type within the
-- specified frequency.  For example, within a MONTHLY rule, MO
-- represents all Mondays within the month.  The BYDAY rule part MUST
-- NOT be specified with a numeric value when the FREQ rule part is
-- not set to MONTHLY or YEARLY.  Furthermore, the BYDAY rule part
-- MUST NOT be specified with a numeric value with the FREQ rule part
-- set to YEARLY when the BYWEEKNO rule part is specified.
-- @
--
-- [Erratum 4271](https://www.rfc-editor.org/errata/eid4271)
--
-- @
-- It should say:
--
-- Recurrence rules may generate recurrence instances with an invalid
-- date (e.g., February 30). Such recurrence instances MUST be ignored
-- and MUST NOT be counted as part of the recurrence set.
--
-- Recurrence rules may generate recurrence instances with a nonexistent
-- local time ((e.g., 1:30 AM on a day where the local time is moved
-- forward by an hour at 1:00 AM).  Such recurrence instances are
-- handled as specified in Section 3.3.5.
-- @
--
-- [Erratum 4414](https://www.rfc-editor.org/errata/eid4414)
--
-- @
-- It should say:
--
-- The UNTIL rule part defines a DATE or DATE-TIME value that bounds
-- the recurrence rule in an inclusive manner.  If the value
-- specified by UNTIL is synchronized with the specified recurrence,
-- this DATE or DATE-TIME becomes the last instance of the
-- recurrence.  The value of the UNTIL rule part MUST have the same
-- value type as the "DTSTART" property.  Furthermore, if the
-- "DTSTART" property is specified as a date with local time, then
-- the UNTIL rule part MUST also be specified as a date with local
-- time.  If the "DTSTART" property is specified as a date with UTC
-- time or a date with local time and time zone reference, then the
-- UNTIL rule part MUST be specified as a date with UTC time.  In the
-- case of the "STANDARD" and "DAYLIGHT" sub-components the UNTIL
-- rule part MUST always be specified as a date with UTC time.
-- If not present, and the COUNT rule part is also not
-- present, the "RRULE" is considered to repeat forever.
-- @
data RecurrenceRule = RecurrenceRule
  { -- | The FREQ rule part identifies the type of recurrence rule.
    --
    -- See 'Frequency'
    recurrenceRuleFrequency :: !Frequency,
    -- | The INTERVAL rule part contains a positive integer representing at which intervals the recurrence rule repeats.
    --
    -- See 'Interval'
    recurrenceRuleInterval :: !Interval,
    -- | One field for both the UNTIL and the COUNT rule part, because at most
    -- one of them can occur.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    --                ; The UNTIL or COUNT rule parts are OPTIONAL,
    --                ; but they MUST NOT occur in the same 'recur'.
    -- @
    --
    -- See 'UntilCount'
    recurrenceRuleUntilCount :: !(Maybe (Either Until Count)),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYSECOND rule part specifies a COMMA-separated list of seconds
    -- within a minute.
    -- @
    --
    -- See 'BySecond'
    recurrenceRuleBySecond :: !(Set BySecond),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYMINUTE rule
    -- part specifies a COMMA-separated list of minutes within an hour.
    -- @
    --
    -- See 'ByMinute'
    recurrenceRuleByMinute :: !(Set ByMinute),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYHOUR rule part specifies a COMMA-
    -- separated list of hours of the day.  Valid values are 0 to 23.
    -- The BYSECOND, BYMINUTE and BYHOUR rule parts MUST NOT be specified
    -- when the associated "DTSTART" property has a DATE value type.
    -- These rule parts MUST be ignored in RECUR value that violate the
    -- above requirement (e.g., generated by applications that pre-date
    -- this revision of iCalendar).
    -- @
    --
    -- See 'ByHour'
    recurrenceRuleByHour :: !(Set ByHour),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYDAY rule part specifies a COMMA-separated list of days of
    -- the week; [...]
    -- The BYDAY rule part MUST
    -- NOT be specified with a numeric value when the FREQ rule part is
    -- not set to MONTHLY or YEARLY.  Furthermore, the BYDAY rule part
    -- MUST NOT be specified with a numeric value with the FREQ rule part
    -- set to YEARLY when the BYWEEKNO rule part is specified.
    -- @
    --
    -- See 'ByDay'
    recurrenceRuleByDay :: !(Set ByDay),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYMONTHDAY rule part specifies a COMMA-separated list of days
    -- of the month.  [...]
    -- The BYMONTHDAY rule part MUST NOT be specified when the FREQ rule
    -- part is set to WEEKLY.
    -- @
    --
    -- See 'ByMonthDay'
    recurrenceRuleByMonthDay :: !(Set ByMonthDay),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYYEARDAY rule part specifies a COMMA-separated list of days
    -- of the year.  [...]
    -- The BYYEARDAY rule part MUST NOT be specified when the FREQ
    -- rule part is set to DAILY, WEEKLY, or MONTHLY.
    -- @
    --
    -- See 'ByYearDay'
    recurrenceRuleByYearDay :: !(Set ByYearDay),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYWEEKNO rule part specifies a COMMA-separated list of
    -- ordinals specifying weeks of the year.  [...]
    -- This rule part MUST NOT be used when the FREQ rule
    -- part is set to anything other than YEARLY.
    -- @
    --
    -- See 'ByWeekNo'
    recurrenceRuleByWeekNo :: !(Set ByWeekNo),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYMONTH rule part specifies a COMMA-separated list of months
    -- of the year.
    -- @
    --
    -- See 'ByMonth'
    recurrenceRuleByMonth :: !(Set ByMonth),
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The WKST rule part specifies the day on which the workweek starts.
    -- Valid values are MO, TU, WE, TH, FR, SA, and SU.  This is
    -- significant when a WEEKLY "RRULE" has an interval greater than 1,
    -- and a BYDAY rule part is specified.  This is also significant when
    -- in a YEARLY "RRULE" when a BYWEEKNO rule part is specified.  The
    -- default value is MO.
    -- @
    --
    -- This is not a 'Maybe', because that would have two ways to represent
    -- the default value.
    recurrenceRuleWeekStart :: !WeekStart,
    -- | [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The BYSETPOS rule part specifies a COMMA-separated list of values
    -- that corresponds to the nth occurrence within the set of
    -- recurrence instances specified by the rule.  [...]
    -- It MUST only be used in conjunction with another
    -- BYxxx rule part.
    -- @
    --
    -- See 'BySetPos'
    recurrenceRuleBySetPos :: !(Set BySetPos)
  }
  deriving stock (Show, Eq, Ord, Generic)

instance Validity RecurrenceRule where
  validate = validateRecurrenceRule

{-# ANN validateRecurrenceRule ("DisableMutations" :: String) #-}
validateRecurrenceRule :: RecurrenceRule -> Validation
validateRecurrenceRule rule@RecurrenceRule {..} =
  mconcat
    [ genericValidate rule,
      declare "The BYDAY rule part MUST NOT be specified with a numeric value when the FREQ rule part is not set to MONTHLY or YEARLY, nor with the FREQ rule part set to YEARLY when the BYWEEKNO rule part is specified." $
        allowsByDayNumbers recurrenceRuleFrequency recurrenceRuleByWeekNo || not (any byDayHasNumber recurrenceRuleByDay),
      declare "The BYMONTHDAY rule part MUST NOT be specified when the FREQ rule part is set to WEEKLY" $
        allowsByMonthDay recurrenceRuleFrequency || S.null recurrenceRuleByMonthDay,
      declare "The BYYEARDAY rule part MUST NOT be specified when the FREQ rule part is set to DAILY, WEEKLY, or MONTHLY." $
        allowsByYearDay recurrenceRuleFrequency || S.null recurrenceRuleByYearDay,
      declare "The BYWEEKNO rule part MUST NOT be used when the FREQ rule part is set to anything other than YEARLY." $
        allowsByWeekNo recurrenceRuleFrequency || S.null recurrenceRuleByWeekNo,
      declare "the BYSETPOST rule part MUST only be used in conjunction with another BYxxx rule part." $
        allowsBySetPos rule || S.null recurrenceRuleBySetPos
    ]

-- | Whether a BYMONTHDAY may occur with this frequency
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The BYMONTHDAY rule part MUST NOT be specified when the FREQ rule
-- part is set to WEEKLY.
-- @
allowsByMonthDay :: Frequency -> Bool
allowsByMonthDay = \case
  FrequencySecondly -> True
  FrequencyMinutely -> True
  FrequencyHourly -> True
  FrequencyDaily -> True
  FrequencyWeekly -> False
  FrequencyMonthly -> True
  FrequencyYearly -> True

-- | Whether a BYYEARDAY may occur with this frequency
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The BYYEARDAY rule part MUST NOT be specified when the FREQ
-- rule part is set to DAILY, WEEKLY, or MONTHLY.
-- @
allowsByYearDay :: Frequency -> Bool
allowsByYearDay = \case
  FrequencySecondly -> True
  FrequencyMinutely -> True
  FrequencyHourly -> True
  FrequencyDaily -> False
  FrequencyWeekly -> False
  FrequencyMonthly -> False
  FrequencyYearly -> True

-- | Whether a BYWEEKNO may occur with this frequency
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- This rule part MUST NOT be used when the FREQ rule
-- part is set to anything other than YEARLY.
-- @
allowsByWeekNo :: Frequency -> Bool
allowsByWeekNo = \case
  FrequencySecondly -> False
  FrequencyMinutely -> False
  FrequencyHourly -> False
  FrequencyDaily -> False
  FrequencyWeekly -> False
  FrequencyMonthly -> False
  FrequencyYearly -> True

-- | Whether the days in a BYDAY may have numbers with this frequency and BYWEEKNO
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The BYDAY rule part MUST
-- NOT be specified with a numeric value when the FREQ rule part is
-- not set to MONTHLY or YEARLY.  Furthermore, the BYDAY rule part
-- MUST NOT be specified with a numeric value with the FREQ rule part
-- set to YEARLY when the BYWEEKNO rule part is specified.
-- @
allowsByDayNumbers :: Frequency -> Set ByWeekNo -> Bool
allowsByDayNumbers frequency byWeekNo = case frequency of
  FrequencySecondly -> False
  FrequencyMinutely -> False
  FrequencyHourly -> False
  FrequencyDaily -> False
  FrequencyWeekly -> False
  FrequencyMonthly -> True
  FrequencyYearly -> S.null byWeekNo

-- | Whether a BYSETPOS may occur beside the other parts of this rule
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- It MUST only be used in conjunction with another
-- BYxxx rule part.
-- @
allowsBySetPos :: RecurrenceRule -> Bool
allowsBySetPos RecurrenceRule {..} =
  any
    not
    [ S.null recurrenceRuleBySecond,
      S.null recurrenceRuleByMinute,
      S.null recurrenceRuleByHour,
      S.null recurrenceRuleByDay,
      S.null recurrenceRuleByMonthDay,
      S.null recurrenceRuleByYearDay,
      S.null recurrenceRuleByWeekNo,
      S.null recurrenceRuleByMonth
    ]

-- | Whether a BYSETPOS selects the instance of a set that has only one
--
-- That instance is both the first and the last, so there is no other position
-- that selects it.
selectsOnlyInstance :: Set BySetPos -> Bool
selectsOnlyInstance bySetPos = S.member (BySetPos 1) bySetPos || S.member (BySetPos (-1)) bySetPos

instance NFData RecurrenceRule

instance IsPropertyType RecurrenceRule where
  propertyTypeValueType Proxy = ValueDataTypeRecur
  propertyTypeP = recurrenceRuleP
  propertyTypeB = recurrenceRuleB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- recur           = recur-rule-part *( ";" recur-rule-part )
--                 ;
--                 ; The rule parts are not ordered in any
--                 ; particular sequence.
--                 ;
--                 ; The FREQ rule part is REQUIRED,
--                 ; but MUST NOT occur more than once.
--                 ;
--                 ; The UNTIL or COUNT rule parts are OPTIONAL,
--                 ; but they MUST NOT occur in the same 'recur'.
--                 ;
--
--                 ; The other rule parts are OPTIONAL,
--                 ; but MUST NOT occur more than once.
--
-- recur-rule-part = ( "FREQ" "=" freq )
--                 / ( "UNTIL" "=" enddate )
--                 / ( "COUNT" "=" 1*DIGIT )
--                 / ( "INTERVAL" "=" 1*DIGIT )
--                 / ( "BYSECOND" "=" byseclist )
--                 / ( "BYMINUTE" "=" byminlist )
--                 / ( "BYHOUR" "=" byhrlist )
--                 / ( "BYDAY" "=" bywdaylist )
--                 / ( "BYMONTHDAY" "=" bymodaylist )
--                 / ( "BYYEARDAY" "=" byyrdaylist )
--                 / ( "BYWEEKNO" "=" bywknolist )
--                 / ( "BYMONTH" "=" bymolist )
--                 / ( "BYSETPOS" "=" bysplist )
--                 / ( "WKST" "=" weekday )
-- @
recurrenceRuleP ::
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void RecurrenceRule
recurrenceRuleP = parseRecurrenceRule . contentLineValueRaw

-- [Appendix A.3](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.3)
--
-- @
-- 4.  The value type RECUR no longer allows multiple values to be
--     specified by a COMMA-separated list of values.
--
-- 5.  x-name rule parts can no longer be specified in properties of
--     RECUR value type (e.g., "RRULE"). x-param can be used on RECUR
--     value type properties instead.
-- @
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- recur           = recur-rule-part *( ";" recur-rule-part )
--                 ;
--                 ; The rule parts are not ordered in any
--                 ; particular sequence.
--                 ;
--                 ; The FREQ rule part is REQUIRED,
--                 ; but MUST NOT occur more than once.
--                 ;
--                 ; The UNTIL or COUNT rule parts are OPTIONAL,
--                 ; but they MUST NOT occur in the same 'recur'.
--                 ;
--
--                 ; The other rule parts are OPTIONAL,
--                 ; but MUST NOT occur more than once.
--
-- recur-rule-part = ( "FREQ" "=" freq )
--                 / ( "UNTIL" "=" enddate )
--                 / ( "COUNT" "=" 1*DIGIT )
--                 / ( "INTERVAL" "=" 1*DIGIT )
--                 / ( "BYSECOND" "=" byseclist )
--                 / ( "BYMINUTE" "=" byminlist )
--                 / ( "BYHOUR" "=" byhrlist )
--                 / ( "BYDAY" "=" bywdaylist )
--                 / ( "BYMONTHDAY" "=" bymodaylist )
--                 / ( "BYYEARDAY" "=" byyrdaylist )
--                 / ( "BYWEEKNO" "=" bywknolist )
--                 / ( "BYMONTH" "=" bymolist )
--                 / ( "BYSETPOS" "=" bysplist )
--                 / ( "WKST" "=" weekday )
-- @
parseRecurrenceRule ::
  Text ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void RecurrenceRule
parseRecurrenceRule t = do
  let parts = T.splitOn ";" t
  let writtenTups = map (fmap (T.drop 1) . T.breakOn "=") parts
  forM_ writtenTups $ \(name, value) ->
    unless (T.toUpper name `elem` knownRecurrenceRulePartNames) $
      unknownRecurrenceRulePart name value

  -- [RFC 5545 section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
  --
  -- @
  -- The notation used in this memo is the ABNF notation of [RFC5234].
  -- @
  --
  -- [RFC 5234 section 2.3](https://datatracker.ietf.org/doc/html/rfc5234#section-2.3)
  --
  -- @
  -- ABNF strings are case insensitive and the character set for these
  -- strings is US-ASCII.
  -- @
  let writtenValues :: Text -> [Text]
      writtenValues name = [value | (writtenName, value) <- writtenTups, T.toUpper writtenName == name]

  let parseMPart :: forall part. (IsRecurrenceRulePart part) => Conform PropertyTypeParseError PropertyTypeFixableError Void (Maybe part)
      parseMPart =
        let name = recurrenceRulePartName (Proxy :: Proxy part)
         in forM (NE.nonEmpty (writtenValues name)) $ \values -> do
              value <- infallible $ lastRepeatedPart name values
              recurrenceRulePartP (T.toUpper value)

  let parsePart :: forall part. (IsRecurrenceRulePart part) => Conform PropertyTypeParseError PropertyTypeFixableError Void part
      parsePart =
        let name = recurrenceRulePartName (Proxy :: Proxy part)
         in parseMPart >>= \case
              Nothing -> unfixableError $ PropertyTypeParseErrorRecurrenceRulePartNotFound name
              Just part -> pure part

  let parseDPart :: forall part. (IsRecurrenceRulePart part) => part -> Conform PropertyTypeParseError PropertyTypeFixableError Void part
      parseDPart defaultValue = fromMaybe defaultValue <$> parseMPart

  let parseSetPart :: forall part. (Ord part, IsRecurrenceRulePart (Set part)) => Conform PropertyTypeParseError PropertyTypeFixableError Void (Set part)
      parseSetPart = do
        let name = recurrenceRulePartName (Proxy :: Proxy (Set part))
        values <- infallible $ catMaybes <$> mapM (leaveOutPartWithoutValues name) (writtenValues name)
        infallible $ mapM_ (reportRepeatedListPart name) (NE.nonEmpty values)
        S.unions <$> mapM (recurrenceRulePartP . T.toUpper) values

  recurrenceRuleFrequency <- parsePart
  recurrenceRuleInterval <- parseDPart (Interval 1)
  mCount <- parseMPart
  mUntil <- parseMPart
  recurrenceRuleUntilCount <- infallible $ omitUntilBesideCount mUntil mCount

  recurrenceRuleBySecond <- parseSetPart
  recurrenceRuleByMinute <- parseSetPart
  recurrenceRuleByHour <- parseSetPart
  byDay <- parseSetPart
  recurrenceRuleByMonthDay <- parseSetPart
  recurrenceRuleByYearDay <- parseSetPart
  recurrenceRuleByWeekNo <- parseSetPart
  recurrenceRuleByMonth <- parseSetPart
  recurrenceRuleWeekStart <- parseDPart (WeekStart Time.Monday)
  bySetPos <- parseSetPart

  -- Combining repeated parts can make a combination that is forbidden, so those
  -- have to be combined before these checks.
  conformMapAll id absurd absurd $
    refuseForbiddenParts recurrenceRuleFrequency recurrenceRuleByMonthDay recurrenceRuleByYearDay recurrenceRuleByWeekNo
  recurrenceRuleByDay <- infallible $ ignoreForbiddenByDayNumbers recurrenceRuleFrequency recurrenceRuleByWeekNo byDay
  let ruleWithoutBySetPos =
        RecurrenceRule
          { recurrenceRuleBySetPos = S.empty,
            ..
          }
  recurrenceRuleBySetPos <- ignoreLoneBySetPos ruleWithoutBySetPos bySetPos

  pure ruleWithoutBySetPos {recurrenceRuleBySetPos = recurrenceRuleBySetPos}

-- | Use only the last value of a rule part that occurs more than once, and that
-- is not a list.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- Individual rule parts MUST
-- only be specified once.
-- @
--
-- The spec does not say what a repeated part means.
-- Only one value can be kept, and that is the last one because most other
-- implementations keep that one too.
lastRepeatedPart :: Text -> NonEmpty Text -> Conform Void PropertyTypeFixableError Void Text
lastRepeatedPart name values = do
  unless (null (NE.tail values)) $
    emitFixableError $
      PropertyTypeFixableErrorRecurrenceRulePartRepeated name values
  pure (NE.last values)

-- | Leave out a rule part that is a list, if it has no values.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- byhrlist    = ( hour *("," hour) )
-- @
--
-- The grammar of every list needs at least one value.
-- A part without values most likely means that there is no such restriction,
-- which is what a rule without the part says.
leaveOutPartWithoutValues :: Text -> Text -> Conform Void PropertyTypeFixableError Void (Maybe Text)
leaveOutPartWithoutValues name values =
  if T.null values
    then do
      emitFixableError $ PropertyTypeFixableErrorRecurrenceRulePartWithoutValues name
      pure Nothing
    else pure (Just values)

-- | Report a rule part that occurs more than once, and that is a list.
--
-- Nothing that was written is lost, because the lists can be combined.
reportRepeatedListPart :: Text -> NonEmpty Text -> Conform Void PropertyTypeFixableError Void ()
reportRepeatedListPart name values =
  unless (null (NE.tail values)) $
    emitFixableError $
      PropertyTypeFixableErrorRecurrenceRuleListPartRepeated name values

-- | Leave out an UNTIL beside a COUNT.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The UNTIL or COUNT rule parts are OPTIONAL,
-- ; but they MUST NOT occur in the same 'recur'.
-- @
--
-- A rule that specifies both is not conforming, but it is not ambiguous
-- enough to refuse either: each part on its own says something usable.
-- So one is kept and the other reported.
--
-- Which one is kept is arbitrary, because the spec does not say.
omitUntilBesideCount ::
  Maybe Until ->
  Maybe Count ->
  Conform Void PropertyTypeFixableError Void (Maybe (Either Until Count))
omitUntilBesideCount mUntil mCount = case (mUntil, mCount) of
  (Nothing, Nothing) -> pure Nothing
  (Just u, Nothing) -> pure $ Just $ Left u
  (Nothing, Just c) -> pure $ Just $ Right c
  (Just u, Just c) -> do
    emitFixableError $ PropertyTypeFixableErrorRecurrenceRuleHasBothUntilAndCount (untilB u) (countB c)
    pure $ Just $ Right c

-- | Refuse a rule with a part that its frequency does not allow.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The term "N/A" means that the corresponding BYxxx rule part MUST
-- NOT be used with the corresponding FREQ value.
-- @
--
-- The spec does not say what such a rule means.
-- Without the part, the rule would recur more often than anybody asked for:
-- a weekly rule for the third of the month would recur every week.
refuseForbiddenParts ::
  Frequency ->
  Set ByMonthDay ->
  Set ByYearDay ->
  Set ByWeekNo ->
  Conform PropertyTypeParseError Void Void ()
refuseForbiddenParts frequency byMonthDay byYearDay byWeekNo = do
  let refuse :: Text -> Text -> Conform PropertyTypeParseError Void Void ()
      refuse name value =
        unfixableError $
          PropertyTypeParseErrorRecurrenceRulePartForbidden (frequencyB frequency) name value
  unless (allowsByMonthDay frequency || S.null byMonthDay) $
    refuse (recurrenceRulePartName (Proxy :: Proxy (Set ByMonthDay))) (recurrenceRulePartB byMonthDay)
  unless (allowsByYearDay frequency || S.null byYearDay) $
    refuse (recurrenceRulePartName (Proxy :: Proxy (Set ByYearDay))) (recurrenceRulePartB byYearDay)
  unless (allowsByWeekNo frequency || S.null byWeekNo) $
    refuse (recurrenceRulePartName (Proxy :: Proxy (Set ByWeekNo))) (recurrenceRulePartB byWeekNo)

-- | Ignore the numbers in a BYDAY where they are forbidden, and keep the days.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- If an integer
-- modifier is not present, it means all days of this type within the
-- specified frequency.
-- @
--
-- So the day without its number is the closest to what was written.
-- Ignoring the whole part would make the rule recur on other days too.
ignoreForbiddenByDayNumbers ::
  Frequency ->
  Set ByWeekNo ->
  Set ByDay ->
  Conform Void PropertyTypeFixableError Void (Set ByDay)
ignoreForbiddenByDayNumbers frequency byWeekNo byDay =
  if allowsByDayNumbers frequency byWeekNo || not (any byDayHasNumber byDay)
    then pure byDay
    else do
      emitFixableError $ PropertyTypeFixableErrorRecurrenceRuleByDayNumbersIgnored (recurrenceRulePartB byDay)
      pure $ S.map (ByDayEvery . byDayDayOfWeek) byDay

-- | Ignore a BYSETPOS without any other BYxxx rule part, if that does not change
-- what the rule means.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- BYSETPOS operates on
-- a set of recurrence instances in one interval of the recurrence
-- rule.
-- @
--
-- Without any other BYxxx rule part, that set has only one instance.
-- So a BYSETPOS that selects it selects every instance, as if it were not there.
-- Any other one selects none, so ignoring it would make the rule recur where it
-- did not.
ignoreLoneBySetPos ::
  -- | The rule without its BYSETPOS
  RecurrenceRule ->
  Set BySetPos ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (Set BySetPos)
ignoreLoneBySetPos ruleWithoutBySetPos bySetPos
  | S.null bySetPos || allowsBySetPos ruleWithoutBySetPos = pure bySetPos
  | selectsOnlyInstance bySetPos = do
      emitFixableError $ PropertyTypeFixableErrorRecurrenceRuleLoneBySetPosIgnored (recurrenceRulePartB bySetPos)
      pure S.empty
  | otherwise = unfixableError $ PropertyTypeParseErrorRecurrenceRuleLoneBySetPos (recurrenceRulePartB bySetPos)

knownRecurrenceRulePartNames :: [Text]
knownRecurrenceRulePartNames =
  [ recurrenceRulePartName (Proxy :: Proxy Frequency),
    recurrenceRulePartName (Proxy :: Proxy Interval),
    recurrenceRulePartName (Proxy :: Proxy Until),
    recurrenceRulePartName (Proxy :: Proxy Count),
    recurrenceRulePartName (Proxy :: Proxy (Set BySecond)),
    recurrenceRulePartName (Proxy :: Proxy (Set ByMinute)),
    recurrenceRulePartName (Proxy :: Proxy (Set ByHour)),
    recurrenceRulePartName (Proxy :: Proxy (Set ByDay)),
    recurrenceRulePartName (Proxy :: Proxy (Set ByMonthDay)),
    recurrenceRulePartName (Proxy :: Proxy (Set ByYearDay)),
    recurrenceRulePartName (Proxy :: Proxy (Set ByWeekNo)),
    recurrenceRulePartName (Proxy :: Proxy (Set ByMonth)),
    recurrenceRulePartName (Proxy :: Proxy WeekStart),
    recurrenceRulePartName (Proxy :: Proxy (Set BySetPos))
  ]

-- | Report a rule part that is not one of the known ones.
--
-- Leaving out the rule parts that RFC 7529 adds would change the dates of the
-- rule, unless they have the values that correspond to not having them.
--
-- [RFC 7529 section 4](https://datatracker.ietf.org/doc/html/rfc7529#section-4)
--
-- @
-- recur-rule-part =/   ("RSCALE" "=" rscale)
--                    / ("SKIP" "=" skip)
-- @
--
-- [RFC 7529 section 4.1](https://datatracker.ietf.org/doc/html/rfc7529#section-4.1)
--
-- @
--    "SKIP=OMIT": this is the default option and corresponds to the
--    existing iCalendar behavior of simply ignoring the invalid date.
-- @
unknownRecurrenceRulePart ::
  Text ->
  Text ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void ()
unknownRecurrenceRulePart name value =
  let changesDates = case T.toUpper name of
        "RSCALE" -> T.toUpper value /= "GREGORIAN"
        "SKIP" -> T.toUpper value /= "OMIT"
        _ -> False
   in if changesDates
        then unfixableError $ PropertyTypeParseErrorRecurrenceRulePartUnsupported name value
        else emitFixableError $ PropertyTypeFixableErrorRecurrenceRulePartUnknown name value

-- TODO comply with this:
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- Compliant applications MUST accept rule
-- parts ordered in any sequence, but to ensure backward
-- compatibility with applications that pre-date this revision of
-- iCalendar the FREQ rule part MUST be the first rule part specified
-- in a RECUR value.
-- @
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- recur           = recur-rule-part *( ";" recur-rule-part )
--                 ;
--                 ; The rule parts are not ordered in any
--                 ; particular sequence.
--                 ;
--                 ; The FREQ rule part is REQUIRED,
--                 ; but MUST NOT occur more than once.
--                 ;
--                 ; The UNTIL or COUNT rule parts are OPTIONAL,
--                 ; but they MUST NOT occur in the same 'recur'.
--                 ;
--
--                 ; The other rule parts are OPTIONAL,
--                 ; but MUST NOT occur more than once.
--
-- recur-rule-part = ( "FREQ" "=" freq )
--                 / ( "UNTIL" "=" enddate )
--                 / ( "COUNT" "=" 1*DIGIT )
--                 / ( "INTERVAL" "=" 1*DIGIT )
--                 / ( "BYSECOND" "=" byseclist )
--                 / ( "BYMINUTE" "=" byminlist )
--                 / ( "BYHOUR" "=" byhrlist )
--                 / ( "BYDAY" "=" bywdaylist )
--                 / ( "BYMONTHDAY" "=" bymodaylist )
--                 / ( "BYYEARDAY" "=" byyrdaylist )
--                 / ( "BYWEEKNO" "=" bywknolist )
--                 / ( "BYMONTH" "=" bymolist )
--                 / ( "BYSETPOS" "=" bysplist )
--                 / ( "WKST" "=" weekday )
-- @
recurrenceRuleB :: RecurrenceRule -> ContentLineValue
recurrenceRuleB = mkSimpleContentLineValue . renderRecurrenceRule

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- recur           = recur-rule-part *( ";" recur-rule-part )
--                 ;
--                 ; The rule parts are not ordered in any
--                 ; particular sequence.
--                 ;
--                 ; The FREQ rule part is REQUIRED,
--                 ; but MUST NOT occur more than once.
--                 ;
--                 ; The UNTIL or COUNT rule parts are OPTIONAL,
--                 ; but they MUST NOT occur in the same 'recur'.
--                 ;
--
--                 ; The other rule parts are OPTIONAL,
--                 ; but MUST NOT occur more than once.
--
-- recur-rule-part = ( "FREQ" "=" freq )
--                 / ( "UNTIL" "=" enddate )
--                 / ( "COUNT" "=" 1*DIGIT )
--                 / ( "INTERVAL" "=" 1*DIGIT )
--                 / ( "BYSECOND" "=" byseclist )
--                 / ( "BYMINUTE" "=" byminlist )
--                 / ( "BYHOUR" "=" byhrlist )
--                 / ( "BYDAY" "=" bywdaylist )
--                 / ( "BYMONTHDAY" "=" bymodaylist )
--                 / ( "BYYEARDAY" "=" byyrdaylist )
--                 / ( "BYWEEKNO" "=" bywknolist )
--                 / ( "BYMONTH" "=" bymolist )
--                 / ( "BYSETPOS" "=" bysplist )
--                 / ( "WKST" "=" weekday )
-- @
renderRecurrenceRule :: RecurrenceRule -> Text
renderRecurrenceRule RecurrenceRule {..} =
  let tup :: forall part. (IsRecurrenceRulePart part) => part -> (Text, Text)
      tup part = (recurrenceRulePartName (Proxy :: Proxy part), recurrenceRulePartB part)
      dTup :: forall part. (Eq part, IsRecurrenceRulePart part) => part -> part -> [(Text, Text)]
      dTup defaultValue p = if p == defaultValue then [] else [tup p]
      setTup :: forall part. (IsRecurrenceRulePart (Set part)) => Set part -> [(Text, Text)]
      setTup set = if S.null set then [] else [tup set]
      tups :: [(Text, Text)]
      tups =
        concat
          [ [tup recurrenceRuleFrequency],
            dTup (Interval 1) recurrenceRuleInterval,
            case recurrenceRuleUntilCount of
              Just (Left u) -> [tup u]
              Just (Right c) -> [tup c]
              Nothing -> [],
            setTup recurrenceRuleBySecond,
            setTup recurrenceRuleByMinute,
            setTup recurrenceRuleByHour,
            setTup recurrenceRuleByDay,
            setTup recurrenceRuleByMonthDay,
            setTup recurrenceRuleByYearDay,
            setTup recurrenceRuleByWeekNo,
            setTup recurrenceRuleByMonth,
            dTup (WeekStart Time.Monday) recurrenceRuleWeekStart,
            setTup recurrenceRuleBySetPos
          ]
      parts :: [Text]
      parts = map (\(k, v) -> T.intercalate "=" [k, v]) tups
   in T.intercalate ";" parts

class IsRecurrenceRulePart part where
  recurrenceRulePartName :: Proxy part -> Text
  recurrenceRulePartP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void part
  recurrenceRulePartB :: part -> Text

-- | Refuse a rule part value that read but fell outside the range the spec
-- gives it
--
-- Each of these types already declares its range in its 'Validity' instance,
-- so asking that is what keeps the parser and the invariant from drifting
-- apart: tighten one and the other follows.
--
-- Refused rather than repaired.  The spec says which values are valid but not
-- what to do with one that is not, and dropping it would empty the rule part,
-- which for a part that limits rather than expands means no restriction at all
-- -- a forbidden value would widen the recurrence set instead of narrowing it.
-- BYMONTH already refused an out-of-range value, so this is also what the rest
-- of the module did.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- seconds     = 1*2DIGIT       ;0 to 60
-- [...]
-- minutes     = 1*2DIGIT       ;0 to 59
-- [...]
-- hour        = 1*2DIGIT       ;0 to 23
-- [...]
-- ordwk       = 1*2DIGIT       ;1 to 53
-- [...]
-- ordmoday    = 1*2DIGIT       ;1 to 31
-- [...]
-- ordyrday    = 1*3DIGIT      ;1 to 366
-- [...]
-- monthnum    = 1*2DIGIT       ;1 to 12
-- @
requireInRange ::
  (Validity part) =>
  -- | Rule part name, for the error
  Text ->
  -- | The value as it was written, for the error
  Text ->
  part ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void part
requireInRange name val part =
  if isValid part
    then pure part
    else unfixableError $ PropertyTypeParseErrorRecurrenceRulePartOutOfRange name val

setP ::
  (Ord part) =>
  (Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void part) ->
  Text ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void (Set part)
setP parser t = S.fromList <$> mapM parser (T.splitOn "," t)

setB :: (part -> Text) -> Set part -> Text
setB renderer set = T.intercalate "," (map renderer (S.toList set))

-- | Frequency
--
-- Part of [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
--
-- @
-- freq        = "SECONDLY" / "MINUTELY" / "HOURLY" / "DAILY"
--             / "WEEKLY" / "MONTHLY" / "YEARLY"
-- @
--
-- @
-- The FREQ rule part identifies the type of recurrence rule.  This
-- rule part MUST be specified in the recurrence rule.  Valid values
-- include SECONDLY, to specify repeating events based on an interval
-- of a second or more; MINUTELY, to specify repeating events based
-- on an interval of a minute or more; HOURLY, to specify repeating
-- events based on an interval of an hour or more; DAILY, to specify
-- repeating events based on an interval of a day or more; WEEKLY, to
-- specify repeating events based on an interval of a week or more;
-- MONTHLY, to specify repeating events based on an interval of a
-- month or more; and YEARLY, to specify repeating events based on an
-- interval of a year or more.
-- @
data Frequency
  = -- | Every so many seconds
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- SECONDLY, to specify repeating events based on an interval
    -- of a second or more;
    -- @
    FrequencySecondly
  | -- | Every so many minutes
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- MINUTELY, to specify repeating events based
    -- on an interval of a minute or more;
    -- @
    FrequencyMinutely
  | -- | Every so many hours
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- HOURLY, to specify repeating
    -- events based on an interval of an hour or more;
    -- @
    FrequencyHourly
  | -- | Every so many days
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- DAILY, to specify
    -- repeating events based on an interval of a day or more;
    -- @
    FrequencyDaily
  | -- | Every so many weeks
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- WEEKLY, to
    -- specify repeating events based on an interval of a week or more;
    -- @
    FrequencyWeekly
  | -- | Every so many months
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- MONTHLY, to specify repeating events based on an interval of a
    -- month or more;
    -- @
    FrequencyMonthly
  | -- | Every so many years
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- YEARLY, to specify repeating events based on an
    -- interval of a year or more.
    -- @
    FrequencyYearly
  deriving stock (Show, Eq, Ord, Generic, Enum, Bounded)

instance Validity Frequency

instance NFData Frequency

instance IsRecurrenceRulePart Frequency where
  recurrenceRulePartName Proxy = "FREQ"
  recurrenceRulePartP = frequencyP
  recurrenceRulePartB = frequencyB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- freq        = "SECONDLY" / "MINUTELY" / "HOURLY" / "DAILY"
--             / "WEEKLY" / "MONTHLY" / "YEARLY"
-- @
frequencyP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void Frequency
frequencyP = \case
  "SECONDLY" -> pure FrequencySecondly
  "MINUTELY" -> pure FrequencyMinutely
  "HOURLY" -> pure FrequencyHourly
  "DAILY" -> pure FrequencyDaily
  "WEEKLY" -> pure FrequencyWeekly
  "MONTHLY" -> pure FrequencyMonthly
  "YEARLY" -> pure FrequencyYearly
  t -> unfixableError $ PropertyTypeParseErrorUnknownFrequency t

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- freq        = "SECONDLY" / "MINUTELY" / "HOURLY" / "DAILY"
--             / "WEEKLY" / "MONTHLY" / "YEARLY"
-- @
frequencyB :: Frequency -> Text
frequencyB = \case
  FrequencySecondly -> "SECONDLY"
  FrequencyMinutely -> "MINUTELY"
  FrequencyHourly -> "HOURLY"
  FrequencyDaily -> "DAILY"
  FrequencyWeekly -> "WEEKLY"
  FrequencyMonthly -> "MONTHLY"
  FrequencyYearly -> "YEARLY"

-- | Interval
--
-- The default value is "1", meaning every second for a SECONDLY rule,
-- every minute for a MINUTELY rule, every hour for an HOURLY rule,
-- every day for a DAILY rule, every week for a WEEKLY rule, every
-- month for a MONTHLY rule, and every year for a YEARLY rule.  For
-- example, within a DAILY rule, a value of "8" means every eight days.
--
-- Note: We did not chose 'Maybe Word' because that would have two ways to represent the default value.
newtype Interval = Interval {unInterval :: Word}
  deriving stock (Show, Eq, Ord, Generic)

instance Validity Interval where
  validate = validateInterval

{-# ANN validateInterval ("DisableMutations" :: String) #-}
validateInterval :: Interval -> Validation
validateInterval i@(Interval w) = mconcat [genericValidate i, declare "The interval is not zero" $ w /= 0]

instance NFData Interval

instance IsRecurrenceRulePart Interval where
  recurrenceRulePartName Proxy = "INTERVAL"
  recurrenceRulePartP = intervalP
  recurrenceRulePartB = intervalB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- / ( "INTERVAL" "=" 1*DIGIT )
-- @
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- recur-rule-part = ( "FREQ" "=" freq )
--                 / ( "UNTIL" "=" enddate )
--                 / ( "COUNT" "=" 1*DIGIT )
--                 / ( "INTERVAL" "=" 1*DIGIT )
--                 / ( "BYSECOND" "=" byseclist )
--                 / ( "BYMINUTE" "=" byminlist )
--                 / ( "BYHOUR" "=" byhrlist )
--                 / ( "BYDAY" "=" bywdaylist )
--                 / ( "BYMONTHDAY" "=" bymodaylist )
--                 / ( "BYYEARDAY" "=" byyrdaylist )
--                 / ( "BYWEEKNO" "=" bywknolist )
--                 / ( "BYMONTH" "=" bymolist )
--                 / ( "BYSETPOS" "=" bysplist )
--                 / ( "WKST" "=" weekday )
-- @
intervalP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void Interval
intervalP t =
  parseIntegerWith NumberSignNotAllowed NumberDigitsUnlimited (PropertyTypeParseErrorUnReadableInterval t) t >>= requireInRange "INTERVAL" t . Interval

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- recur-rule-part = ( "FREQ" "=" freq )
--                 / ( "UNTIL" "=" enddate )
--                 / ( "COUNT" "=" 1*DIGIT )
--                 / ( "INTERVAL" "=" 1*DIGIT )
--                 / ( "BYSECOND" "=" byseclist )
--                 / ( "BYMINUTE" "=" byminlist )
--                 / ( "BYHOUR" "=" byhrlist )
--                 / ( "BYDAY" "=" bywdaylist )
--                 / ( "BYMONTHDAY" "=" bymodaylist )
--                 / ( "BYYEARDAY" "=" byyrdaylist )
--                 / ( "BYWEEKNO" "=" bywknolist )
--                 / ( "BYMONTH" "=" bymolist )
--                 / ( "BYSETPOS" "=" bysplist )
--                 / ( "WKST" "=" weekday )
-- @
intervalB :: Interval -> Text
intervalB = T.pack . show @Word . unInterval

-- | The UNTIL rule part defines a DATE or DATE-TIME value that bounds the recurrence rule in an inclusive manner.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- If the value specified by UNTIL is synchronized with the specified
-- recurrence, this DATE or DATE-TIME becomes the last instance of the
-- recurrence.  The value of the UNTIL rule part MUST have the same value
-- type as the "DTSTART" property.  Furthermore, if the "DTSTART" property
-- is specified as a date with local time, then the UNTIL rule part MUST
-- also be specified as a date with local time.  If the "DTSTART" property
-- is specified as a date with UTC time or a date with local time and time
-- zone reference, then the UNTIL rule part MUST be specified as a date
-- with UTC time.  In the case of the "STANDARD" and "DAYLIGHT"
-- sub-components the UNTIL rule part MUST always be specified as a date
-- with UTC time.  If specified as a DATE-TIME value, then it MUST be
-- specified in a UTC time format.
-- @
--
-- However, we find the following in [Erratum 4414 (verified)]https://www.rfc-editor.org/errata/eid4414):
--
-- @
-- Section 3.3.10 says:
--       The UNTIL rule part defines a DATE or DATE-TIME value that bounds
--       the recurrence rule in an inclusive manner.  If the value
--       specified by UNTIL is synchronized with the specified recurrence,
--       this DATE or DATE-TIME becomes the last instance of the
--       recurrence.  The value of the UNTIL rule part MUST have the same
--       value type as the "DTSTART" property.  Furthermore, if the
--       "DTSTART" property is specified as a date with local time, then
--       the UNTIL rule part MUST also be specified as a date with local
--       time.  If the "DTSTART" property is specified as a date with UTC
--       time or a date with local time and time zone reference, then the
--       UNTIL rule part MUST be specified as a date with UTC time.  In the
--       case of the "STANDARD" and "DAYLIGHT" sub-components the UNTIL
--       rule part MUST always be specified as a date with UTC time.  If
--       specified as a DATE-TIME value, then it MUST be specified in a UTC
--       time format.  If not present, and the COUNT rule part is also not
--       present, the "RRULE" is considered to repeat forever.
--
-- It should say:
--
--       The UNTIL rule part defines a DATE or DATE-TIME value that bounds
--       the recurrence rule in an inclusive manner.  If the value
--       specified by UNTIL is synchronized with the specified recurrence,
--       this DATE or DATE-TIME becomes the last instance of the
--       recurrence.  The value of the UNTIL rule part MUST have the same
--       value type as the "DTSTART" property.  Furthermore, if the
--       "DTSTART" property is specified as a date with local time, then
--       the UNTIL rule part MUST also be specified as a date with local
--       time.  If the "DTSTART" property is specified as a date with UTC
--       time or a date with local time and time zone reference, then the
--       UNTIL rule part MUST be specified as a date with UTC time.  In the
--       case of the "STANDARD" and "DAYLIGHT" sub-components the UNTIL
--       rule part MUST always be specified as a date with UTC time.
--       If not present, and the COUNT rule part is also not
--       present, the "RRULE" is considered to repeat forever.
--
-- Notes:
--
-- The following sentence from RFC 2445 should have been removed from the text.
--
-- If
-- specified as a DATE-TIME value, then it MUST be specified in a UTC
-- time format.
-- @
data Until
  = -- | The last date, for a series of dates
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- enddate     = date / date-time
    -- @
    UntilDate !Date
  | -- | The last local time, for a series in local time without a time zone
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- if the
    -- "DTSTART" property is specified as a date with local time, then
    -- the UNTIL rule part MUST also be specified as a date with local
    -- time.
    -- @
    UntilDateTimeFloating !WholeLocalTime
  | -- | The last instant, for a series in UTC or in a time zone
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- If the "DTSTART" property is specified as a date with UTC
    -- time or a date with local time and time zone reference, then the
    -- UNTIL rule part MUST be specified as a date with UTC time.
    -- @
    UntilDateTimeUTC !WholeUTCTime
  deriving (Show, Eq, Ord, Generic)

instance Validity Until

instance NFData Until

instance IsRecurrenceRulePart Until where
  recurrenceRulePartName Proxy = "UNTIL"
  recurrenceRulePartP = untilP
  recurrenceRulePartB = untilB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- enddate     = date / date-time
-- @
untilP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void Until
untilP t =
  (UntilDate <$> parseDate t)
    `altConform` (UntilDateTimeUTC <$> parseDateTimeUTC t)
    `altConform` (UntilDateTimeFloating <$> parseDateTimeFloating t)

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- enddate     = date / date-time
-- @
untilB :: Until -> Text
untilB = \case
  UntilDate d -> renderDate d
  UntilDateTimeFloating lt -> renderDateTimeFloating lt
  UntilDateTimeUTC ut -> renderDateTimeUTC ut

newtype Count = Count {unCount :: Word}
  deriving (Show, Eq, Ord, Generic)

-- | The spec bounds COUNT nowhere, so neither does this.
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The COUNT rule part defines the number of occurrences at which to
-- range-bound the recurrence.  The "DTSTART" property value always
-- counts as the first occurrence.
-- @
instance Validity Count

instance NFData Count

instance IsRecurrenceRulePart Count where
  recurrenceRulePartName Proxy = "COUNT"
  recurrenceRulePartP = countP
  recurrenceRulePartB = countB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- / ( "COUNT" "=" 1*DIGIT )
-- @
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- recur-rule-part = ( "FREQ" "=" freq )
--                 / ( "UNTIL" "=" enddate )
--                 / ( "COUNT" "=" 1*DIGIT )
--                 / ( "INTERVAL" "=" 1*DIGIT )
--                 / ( "BYSECOND" "=" byseclist )
--                 / ( "BYMINUTE" "=" byminlist )
--                 / ( "BYHOUR" "=" byhrlist )
--                 / ( "BYDAY" "=" bywdaylist )
--                 / ( "BYMONTHDAY" "=" bymodaylist )
--                 / ( "BYYEARDAY" "=" byyrdaylist )
--                 / ( "BYWEEKNO" "=" bywknolist )
--                 / ( "BYMONTH" "=" bymolist )
--                 / ( "BYSETPOS" "=" bysplist )
--                 / ( "WKST" "=" weekday )
-- @
countP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void Count
countP t =
  Count <$> parseIntegerWith NumberSignNotAllowed NumberDigitsUnlimited (PropertyTypeParseErrorUnReadableCount t) t

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- recur-rule-part = ( "FREQ" "=" freq )
--                 / ( "UNTIL" "=" enddate )
--                 / ( "COUNT" "=" 1*DIGIT )
--                 / ( "INTERVAL" "=" 1*DIGIT )
--                 / ( "BYSECOND" "=" byseclist )
--                 / ( "BYMINUTE" "=" byminlist )
--                 / ( "BYHOUR" "=" byhrlist )
--                 / ( "BYDAY" "=" bywdaylist )
--                 / ( "BYMONTHDAY" "=" bymodaylist )
--                 / ( "BYYEARDAY" "=" byyrdaylist )
--                 / ( "BYWEEKNO" "=" bywknolist )
--                 / ( "BYMONTH" "=" bymolist )
--                 / ( "BYSETPOS" "=" bysplist )
--                 / ( "WKST" "=" weekday )
-- @
countB :: Count -> Text
countB = T.pack . show @Word . unCount

-- | A second within a minute
--
-- Valid values are 0 to 60.
newtype BySecond = BySecond {unBySecond :: Word}
  deriving (Show, Eq, Ord, Generic)

instance Validity BySecond where
  validate = validateBySecond

{-# ANN validateBySecond ("DisableMutations" :: String) #-}
validateBySecond :: BySecond -> Validation
validateBySecond s@(BySecond w) =
  mconcat
    [ genericValidate s,
      declare "Valid values are 0 to 60." $
        w >= 0 && w <= 60
    ]

instance NFData BySecond

instance IsRecurrenceRulePart (Set BySecond) where
  recurrenceRulePartName Proxy = "BYSECOND"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- byseclist   = ( seconds *("," seconds) )
  -- @
  recurrenceRulePartP = setP bySecondP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- byseclist   = ( seconds *("," seconds) )
  -- @
  recurrenceRulePartB = setB bySecondB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- seconds     = 1*2DIGIT       ;0 to 60
-- @
bySecondP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void BySecond
bySecondP t =
  parseIntegerWith NumberSignNotAllowed (NumberDigitsAtMost 2) (PropertyTypeParseErrorUnReadableBySecond t) t >>= requireInRange "BYSECOND" t . BySecond

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- seconds     = 1*2DIGIT       ;0 to 60
-- @
bySecondB :: BySecond -> Text
bySecondB = T.pack . show @Word . unBySecond

-- | A minute within an hour
--
-- Valid values are 0 to 59.
newtype ByMinute = ByMinute {unByMinute :: Word}
  deriving (Show, Eq, Ord, Generic)

instance Validity ByMinute where
  validate = validateByMinute

{-# ANN validateByMinute ("DisableMutations" :: String) #-}
validateByMinute :: ByMinute -> Validation
validateByMinute s@(ByMinute w) =
  mconcat
    [ genericValidate s,
      declare "Valid values are 0 to 59." $
        w >= 0 && w <= 59
    ]

instance NFData ByMinute

instance IsRecurrenceRulePart (Set ByMinute) where
  recurrenceRulePartName Proxy = "BYMINUTE"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- byminlist   = ( minutes *("," minutes) )
  -- @
  recurrenceRulePartP = setP byMinuteP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- byminlist   = ( minutes *("," minutes) )
  -- @
  recurrenceRulePartB = setB byMinuteB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- minutes     = 1*2DIGIT       ;0 to 59
-- @
byMinuteP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByMinute
byMinuteP t =
  parseIntegerWith NumberSignNotAllowed (NumberDigitsAtMost 2) (PropertyTypeParseErrorUnReadableByMinute t) t >>= requireInRange "BYMINUTE" t . ByMinute

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- minutes     = 1*2DIGIT       ;0 to 59
-- @
byMinuteB :: ByMinute -> Text
byMinuteB = T.pack . show @Word . unByMinute

-- | An hour within a day
--
-- Valid values are 0 to 23.
newtype ByHour = ByHour {unByHour :: Word}
  deriving (Show, Eq, Ord, Generic)

instance Validity ByHour where
  validate = validateByHour

{-# ANN validateByHour ("DisableMutations" :: String) #-}
validateByHour :: ByHour -> Validation
validateByHour s@(ByHour w) =
  mconcat
    [ genericValidate s,
      declare "Valid values are 0 to 23." $
        w >= 0 && w <= 23
    ]

instance NFData ByHour

instance IsRecurrenceRulePart (Set ByHour) where
  recurrenceRulePartName Proxy = "BYHOUR"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- byhrlist    = ( hour *("," hour) )
  -- @
  recurrenceRulePartP = setP byHourP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- byhrlist    = ( hour *("," hour) )
  -- @
  recurrenceRulePartB = setB byHourB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- hour        = 1*2DIGIT       ;0 to 23
-- @
byHourP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByHour
byHourP t =
  parseIntegerWith NumberSignNotAllowed (NumberDigitsAtMost 2) (PropertyTypeParseErrorUnReadableByHour t) t >>= requireInRange "BYHOUR" t . ByHour

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- hour        = 1*2DIGIT       ;0 to 23
-- @
byHourB :: ByHour -> Text
byHourB = T.pack . show @Word . unByHour

-- | The BYDAY rule part specifies a COMMA-separated list of days of the week;
--
-- Each BYDAY value can also be preceded by a positive (+n) or
-- negative (-n) integer.  If present, this indicates the nth
-- occurrence of a specific day within the MONTHLY or YEARLY "RRULE".
--
-- For example, within a MONTHLY rule, +1MO (or simply 1MO)
-- represents the first Monday within the month, whereas -1MO
-- represents the last Monday of the month.  The numeric value in a
-- BYDAY rule part with the FREQ rule part set to YEARLY corresponds
-- to an offset within the month when the BYMONTH rule part is
-- present, and corresponds to an offset within the year when the
-- BYWEEKNO or BYMONTH rule parts are present.  If an integer
-- modifier is not present, it means all days of this type within the
-- specified frequency.  For example, within a MONTHLY rule, MO
-- represents all Mondays within the month.
data ByDay
  = ByDayEvery !Time.DayOfWeek
  | ByDaySpecific !Int !Time.DayOfWeek
  deriving stock (Show, Eq, Ord, Generic)

instance Validity ByDay where
  validate = validateByDay

{-# ANN validateByDay ("DisableMutations" :: String) #-}
validateByDay :: ByDay -> Validation
validateByDay bd =
  mconcat
    [ genericValidate bd,
      case bd of
        ByDayEvery _ -> valid
        -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
        --
        -- @
        --     ordwk       = 1*2DIGIT       ;1 to 53
        -- @
        --
        -- Not the tighter bound that a MONTHLY rule would allow, because the
        -- ordinal means an offset within the year for a YEARLY rule and this
        -- type does not know the frequency.  'Validity RecurrenceRule' is
        -- where a restriction that depends on the frequency belongs.
        ByDaySpecific i _ ->
          mconcat
            [ declare "The specific weekday number is not zero" $ i /= 0,
              declare "The specific weekday number is between -53 and 53" $ i >= -53 && i <= 53
            ]
    ]

instance NFData ByDay

byDayHasNumber :: ByDay -> Bool
byDayHasNumber = \case
  ByDayEvery _ -> False
  ByDaySpecific _ _ -> True

byDayDayOfWeek :: ByDay -> Time.DayOfWeek
byDayDayOfWeek = \case
  ByDayEvery dayOfWeek -> dayOfWeek
  ByDaySpecific _ dayOfWeek -> dayOfWeek

instance IsRecurrenceRulePart (Set ByDay) where
  recurrenceRulePartName Proxy = "BYDAY"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bywdaylist  = ( weekdaynum *("," weekdaynum) )
  -- @
  recurrenceRulePartP = setP byDayP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bywdaylist  = ( weekdaynum *("," weekdaynum) )
  -- @
  recurrenceRulePartB = setB byDayB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- weekdaynum  = [[plus / minus] ordwk] weekday
--
-- plus        = "+"
--
-- minus       = "-"
--
-- ordwk       = 1*2DIGIT       ;1 to 53
-- @
byDayP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByDay
byDayP t =
  let ci = CI.mk t
   in everyP ci `altConform` specificP ci

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- weekday     = "SU" / "MO" / "TU" / "WE" / "TH" / "FR" / "SA"
-- ;Corresponding to SUNDAY, MONDAY, TUESDAY, WEDNESDAY, THURSDAY,
-- ;FRIDAY, and SATURDAY days of the week.
-- @
everyP :: CI Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByDay
everyP = fmap ByDayEvery . parseDayOfWeek

-- | Parse a BYDAY value that carries an ordinal
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
--     weekdaynum  = [[plus / minus] ordwk] weekday
--
-- [...]
--
--     ordwk       = 1*2DIGIT       ;1 to 53
-- @
--
-- The digits are taken as a run rather than one at a time, so that the
-- two-digit ordinals the grammar allows can be read at all.
specificP :: CI Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByDay
specificP ci = do
  let t = CI.original ci
  let dayText = T.dropWhile isDigit (fromMaybe t (T.stripPrefix "+" t <|> T.stripPrefix "-" t))
  let number = T.dropEnd (T.length dayText) t
  i <- parseIntegerWith NumberSignAllowed (NumberDigitsAtMost 2) (PropertyTypeParseErrorUnReadableByDay t) number
  dow <- parseDayOfWeek (CI.mk dayText)
  requireInRange "BYDAY" t $ ByDaySpecific i dow

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- weekday     = "SU" / "MO" / "TU" / "WE" / "TH" / "FR" / "SA"
-- ;Corresponding to SUNDAY, MONDAY, TUESDAY, WEDNESDAY, THURSDAY,
-- ;FRIDAY, and SATURDAY days of the week.
-- @
parseDayOfWeek :: CI Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void Time.DayOfWeek
parseDayOfWeek = \case
  "MO" -> pure Time.Monday
  "TU" -> pure Time.Tuesday
  "WE" -> pure Time.Wednesday
  "TH" -> pure Time.Thursday
  "FR" -> pure Time.Friday
  "SA" -> pure Time.Saturday
  "SU" -> pure Time.Sunday
  t -> unfixableError $ PropertyTypeParseErrorUnReadableDayOfWeek t

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- weekday     = "SU" / "MO" / "TU" / "WE" / "TH" / "FR" / "SA"
-- ;Corresponding to SUNDAY, MONDAY, TUESDAY, WEDNESDAY, THURSDAY,
-- ;FRIDAY, and SATURDAY days of the week.
-- @
renderDayOfWeek :: Time.DayOfWeek -> CI Text
renderDayOfWeek = \case
  Time.Monday -> "MO"
  Time.Tuesday -> "TU"
  Time.Wednesday -> "WE"
  Time.Thursday -> "TH"
  Time.Friday -> "FR"
  Time.Saturday -> "SA"
  Time.Sunday -> "SU"

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- weekdaynum  = [[plus / minus] ordwk] weekday
--
-- plus        = "+"
--
-- minus       = "-"
--
-- ordwk       = 1*2DIGIT       ;1 to 53
-- @
byDayB :: ByDay -> Text
byDayB =
  CI.original . \case
    ByDayEvery dow -> renderDayOfWeek dow
    ByDaySpecific i dow -> CI.mk (T.pack (show @Int i)) <> renderDayOfWeek dow

-- | A day within a month
--
-- Valid values are 1 to 31 or -31 to -1.  For example, -10 represents the
-- tenth to the last day of the month.
newtype ByMonthDay = ByMonthDay {unByMonthDay :: Int}
  deriving (Show, Eq, Ord, Generic)

instance Validity ByMonthDay where
  validate = validateByMonthDay

{-# ANN validateByMonthDay ("DisableMutations" :: String) #-}
validateByMonthDay :: ByMonthDay -> Validation
validateByMonthDay md@(ByMonthDay i) =
  mconcat
    [ genericValidate md,
      declare "Valid values are 1 to 31 or -31 to -1." $
        i /= 0 && i >= -31 && i <= 31
    ]

instance NFData ByMonthDay

instance IsRecurrenceRulePart (Set ByMonthDay) where
  recurrenceRulePartName Proxy = "BYMONTHDAY"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bymodaylist = ( monthdaynum *("," monthdaynum) )
  -- @
  recurrenceRulePartP = setP byMonthDayP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bymodaylist = ( monthdaynum *("," monthdaynum) )
  -- @
  recurrenceRulePartB = setB byMonthDayB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- monthdaynum = [plus / minus] ordmoday
-- [...]
-- ordmoday    = 1*2DIGIT       ;1 to 31
-- @
byMonthDayP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByMonthDay
byMonthDayP t =
  parseIntegerWith NumberSignAllowed (NumberDigitsAtMost 2) (PropertyTypeParseErrorUnReadableByMonthDay t) t >>= requireInRange "BYMONTHDAY" t . ByMonthDay

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- monthdaynum = [plus / minus] ordmoday
--
-- ordmoday    = 1*2DIGIT       ;1 to 31
-- @
byMonthDayB :: ByMonthDay -> Text
byMonthDayB = T.pack . show @Int . unByMonthDay

-- | A day within a year
--
-- Valid values are 1 to 366 or -366 to -1.  For example, -1 represents the
-- last day of the year (December 31st) and -306 represents the 306th to the
-- last day of the year (March 1st).
newtype ByYearDay = ByYearDay {unByYearDay :: Int}
  deriving (Show, Eq, Ord, Generic)

instance Validity ByYearDay where
  validate = validateByYearDay

{-# ANN validateByYearDay ("DisableMutations" :: String) #-}
validateByYearDay :: ByYearDay -> Validation
validateByYearDay md@(ByYearDay i) =
  mconcat
    [ genericValidate md,
      declare "Valid values are 1 to 366 or -366 to -1." $
        i /= 0 && i >= -366 && i <= 366
    ]

instance NFData ByYearDay

instance IsRecurrenceRulePart (Set ByYearDay) where
  recurrenceRulePartName Proxy = "BYYEARDAY"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- byyrdaylist = ( yeardaynum *("," yeardaynum) )
  -- @
  recurrenceRulePartP = setP byYearDayP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- byyrdaylist = ( yeardaynum *("," yeardaynum) )
  -- @
  recurrenceRulePartB = setB byYearDayB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- yeardaynum  = [plus / minus] ordyrday
-- [...]
-- ordyrday    = 1*3DIGIT      ;1 to 366
-- @
byYearDayP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByYearDay
byYearDayP t =
  parseIntegerWith NumberSignAllowed (NumberDigitsAtMost 3) (PropertyTypeParseErrorUnReadableByYearDay t) t >>= requireInRange "BYYEARDAY" t . ByYearDay

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- yeardaynum  = [plus / minus] ordyrday
--
-- ordyrday    = 1*3DIGIT      ;1 to 366
-- @
byYearDayB :: ByYearDay -> Text
byYearDayB = T.pack . show @Int . unByYearDay

-- | A week within a year
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- Valid values are 1 to 53
-- or -53 to -1.  This corresponds to weeks according to week
-- numbering as defined in [ISO.8601.2004].  A week is defined as a
-- seven day period, starting on the day of the week defined to be
-- the week start (see WKST).  Week number one of the calendar year
-- is the first week that contains at least four (4) days in that
-- calendar year.  This rule part MUST NOT be used when the FREQ rule
-- part is set to anything other than YEARLY.  For example, 3
-- represents the third week of the year.
--
--    Note: Assuming a Monday week start, week 53 can only occur when
--    Thursday is January 1 or if it is a leap year and Wednesday is
--    January 1.
-- @
newtype ByWeekNo = ByWeekNo {unByWeekNo :: Int}
  deriving (Show, Eq, Ord, Generic)

instance Validity ByWeekNo where
  validate = validateByWeekNo

{-# ANN validateByWeekNo ("DisableMutations" :: String) #-}
validateByWeekNo :: ByWeekNo -> Validation
validateByWeekNo bwn@(ByWeekNo i) =
  mconcat
    [ genericValidate bwn,
      declare "Valid values are 1 to 53 or -53 to -1." $
        i /= 0 && i >= -53 && i <= 53
    ]

instance NFData ByWeekNo

instance IsRecurrenceRulePart (Set ByWeekNo) where
  recurrenceRulePartName Proxy = "BYWEEKNO"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bywknolist  = ( weeknum *("," weeknum) )
  -- @
  recurrenceRulePartP = setP byWeekNoP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bywknolist  = ( weeknum *("," weeknum) )
  -- @
  recurrenceRulePartB = setB byWeekNoB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- ordwk       = 1*2DIGIT       ;1 to 53
-- [...]
-- weeknum     = [plus / minus] ordwk
-- @
byWeekNoP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByWeekNo
byWeekNoP t =
  parseIntegerWith NumberSignAllowed (NumberDigitsAtMost 2) (PropertyTypeParseErrorUnReadableByWeekNo t) t >>= requireInRange "BYWEEKNO" t . ByWeekNo

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- weeknum     = [plus / minus] ordwk
-- @
byWeekNoB :: ByWeekNo -> Text
byWeekNoB = T.pack . show @Int . unByWeekNo

-- | A month within a year
--
-- Valid values are 1 to 12.
--
-- In Haskell we represent these using a 'Month' value.
newtype ByMonth = ByMonth {unByMonth :: Month}
  deriving (Show, Eq, Ord, Generic)

instance Validity ByMonth

instance NFData ByMonth

instance IsRecurrenceRulePart (Set ByMonth) where
  recurrenceRulePartName Proxy = "BYMONTH"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bymolist    = ( monthnum *("," monthnum) )
  -- @
  recurrenceRulePartP = setP byMonthP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bymolist    = ( monthnum *("," monthnum) )
  -- @
  recurrenceRulePartB = setB byMonthB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- monthnum    = 1*2DIGIT       ;1 to 12
-- @
byMonthP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void ByMonth
byMonthP t = do
  let unreadable = PropertyTypeParseErrorUnReadableByMonth t
  number <- parseIntegerWith NumberSignNotAllowed (NumberDigitsAtMost 2) unreadable t
  maybe (unfixableError unreadable) (pure . ByMonth) (monthNoToMonth number)

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- monthnum    = 1*2DIGIT       ;1 to 12
-- @
byMonthB :: ByMonth -> Text
byMonthB = T.pack . show @Int . monthToMonthNo . unByMonth

-- | A position within the recurrence set
--
-- BYSETPOS operates on
-- a set of recurrence instances in one interval of the recurrence
-- rule.  For example, in a WEEKLY rule, the interval would be one
-- week A set of recurrence instances starts at the beginning of the
-- interval defined by the FREQ rule part.  Valid values are 1 to 366
-- or -366 to -1.
--
-- For example "the last work day of the month"
-- could be represented as:
--
--  FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1
--
-- Each BYSETPOS value can include a positive (+n) or negative (-n)
-- integer.  If present, this indicates the nth occurrence of the
-- specific occurrence within the set of occurrences specified by the
-- rule.
newtype BySetPos = BySetPos {unBySetPos :: Int}
  deriving (Show, Eq, Ord, Generic)

instance Validity BySetPos where
  validate = validateBySetPos

{-# ANN validateBySetPos ("DisableMutations" :: String) #-}
validateBySetPos :: BySetPos -> Validation
validateBySetPos sp@(BySetPos w) =
  mconcat
    [ genericValidate sp,
      declare "Valid values are 1 to 366 or -366 to -1." $
        w /= 0 && w >= -366 && w <= 366
    ]

instance NFData BySetPos

instance IsRecurrenceRulePart (Set BySetPos) where
  recurrenceRulePartName Proxy = "BYSETPOS"

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bysplist    = ( setposday *("," setposday) )
  -- @
  recurrenceRulePartP = setP bySetPosP

  -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
  --
  -- @
  -- bysplist    = ( setposday *("," setposday) )
  -- @
  recurrenceRulePartB = setB bySetPosB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- yeardaynum  = [plus / minus] ordyrday
-- [...]
-- ordyrday    = 1*3DIGIT      ;1 to 366
-- [...]
-- setposday   = yeardaynum
-- @
bySetPosP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void BySetPos
bySetPosP t =
  parseIntegerWith NumberSignAllowed (NumberDigitsAtMost 3) (PropertyTypeParseErrorUnReadableBySetPos t) t >>= requireInRange "BYSETPOS" t . BySetPos

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- yeardaynum  = [plus / minus] ordyrday
-- [...]
-- setposday   = yeardaynum
-- @
bySetPosB :: BySetPos -> Text
bySetPosB = T.pack . show @Int . unBySetPos

-- | Week Start
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The WKST rule part specifies the day on which the workweek starts.
-- Valid values are MO, TU, WE, TH, FR, SA, and SU.  This is
-- significant when a WEEKLY "RRULE" has an interval greater than 1,
-- and a BYDAY rule part is specified.  This is also significant when
-- in a YEARLY "RRULE" when a BYWEEKNO rule part is specified.  The
-- default value is MO.
-- @
newtype WeekStart = WeekStart {unWeekStart :: Time.DayOfWeek}
  deriving (Show, Eq, Ord, Generic)

instance Validity WeekStart

instance NFData WeekStart

instance IsRecurrenceRulePart WeekStart where
  recurrenceRulePartName Proxy = "WKST"
  recurrenceRulePartP = weekStartP
  recurrenceRulePartB = weekStartB

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- weekday     = "SU" / "MO" / "TU" / "WE" / "TH" / "FR" / "SA"
-- ;Corresponding to SUNDAY, MONDAY, TUESDAY, WEDNESDAY, THURSDAY,
-- ;FRIDAY, and SATURDAY days of the week.
-- @
weekStartP :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void WeekStart
weekStartP = fmap WeekStart <$> parseDayOfWeek . CI.mk

-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- weekday     = "SU" / "MO" / "TU" / "WE" / "TH" / "FR" / "SA"
-- ;Corresponding to SUNDAY, MONDAY, TUESDAY, WEDNESDAY, THURSDAY,
-- ;FRIDAY, and SATURDAY days of the week.
-- @
weekStartB :: WeekStart -> Text
weekStartB = CI.original . renderDayOfWeek . unWeekStart

-- A month within a year
--
-- Until 'time' has this too'
data Month
  = MonthJanuary
  | MonthFebruary
  | MonthMarch
  | MonthApril
  | MonthMay
  | MonthJune
  | MonthJuly
  | MonthAugust
  | MonthSeptember
  | MonthOctober
  | MonthNovember
  | MonthDecember
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance Validity Month where
  validate = trivialValidation

instance NFData Month

monthToMonthNo :: Month -> Int
monthToMonthNo = \case
  MonthJanuary -> 1
  MonthFebruary -> 2
  MonthMarch -> 3
  MonthApril -> 4
  MonthMay -> 5
  MonthJune -> 6
  MonthJuly -> 7
  MonthAugust -> 8
  MonthSeptember -> 9
  MonthOctober -> 10
  MonthNovember -> 11
  MonthDecember -> 12

monthNoToMonth :: Int -> Maybe Month
monthNoToMonth = \case
  1 -> Just MonthJanuary
  2 -> Just MonthFebruary
  3 -> Just MonthMarch
  4 -> Just MonthApril
  5 -> Just MonthMay
  6 -> Just MonthJune
  7 -> Just MonthJuly
  8 -> Just MonthAugust
  9 -> Just MonthSeptember
  10 -> Just MonthOctober
  11 -> Just MonthNovember
  12 -> Just MonthDecember
  _ -> Nothing

makeRecurrenceRule :: Frequency -> RecurrenceRule
makeRecurrenceRule freq =
  RecurrenceRule
    { recurrenceRuleFrequency = freq,
      recurrenceRuleInterval = Interval 1,
      recurrenceRuleUntilCount = Nothing,
      recurrenceRuleBySecond = S.empty,
      recurrenceRuleByMinute = S.empty,
      recurrenceRuleByHour = S.empty,
      recurrenceRuleByDay = S.empty,
      recurrenceRuleByMonthDay = S.empty,
      recurrenceRuleByYearDay = S.empty,
      recurrenceRuleByWeekNo = S.empty,
      recurrenceRuleByMonth = S.empty,
      recurrenceRuleWeekStart = WeekStart Time.Monday,
      recurrenceRuleBySetPos = S.empty
    }
