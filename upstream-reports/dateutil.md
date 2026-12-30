# python-dateutil

Tried out with 2.9.0 and with the `master` branch of 2026-12-30.
All of these are still there on `master`.
They come from #60, #61 and #58.

| Draft | State |
| --- | --- |
| A | Already reported for `X-` properties and `TZUNTIL`: [#1185](https://github.com/dateutil/dateutil/issues/1185), [#1368](https://github.com/dateutil/dateutil/issues/1368) and [#1268](https://github.com/dateutil/dateutil/issues/1268) are open, and so is the pull request [#1273](https://github.com/dateutil/dateutil/pull/1273). A comment there about `TZID-ALIAS-OF` and the `LANGUAGE` of a TZNAME is enough. |
| B, D, E, F, H, I | No issue found |
| C | A pull request was closed without merging: [#1454](https://github.com/dateutil/dateutil/pull/1454). Read why before reporting it. |
| G | Already reported: [#1588](https://github.com/dateutil/dateutil/issues/1588), with the open pull request [#1589](https://github.com/dateutil/dateutil/pull/1589) |
| Days of the month without months | Already reported: [#1452](https://github.com/dateutil/dateutil/issues/1452) is open, and so are the pull requests [#1471](https://github.com/dateutil/dateutil/pull/1471) and [#1704](https://github.com/dateutil/dateutil/pull/1704). It says that Fastmail exports birthdays as such rules. |
| Weeks around New Year | Already reported: the pull requests [#1537](https://github.com/dateutil/dateutil/pull/1537) and [#1642](https://github.com/dateutil/dateutil/pull/1642) are open. [#1716](https://github.com/dateutil/dateutil/issues/1716) was closed because of them. |

The search covered the 1000 most recent issues and pull requests.

## Draft A: tzical fails for a VTIMEZONE with a property that it does not know

`tzical` raises `ValueError: unsupported property: TZID-ALIAS-OF` for the time
zones that libical ships, and for `TZUNTIL` (RFC 7808).
Section 3.8.8 of RFC 5545 expects applications to parse properties that they do not
know, and lets them ignore those.
`X-FOO:a` raises the same error.

The same goes for parameters of TZNAME: `TZNAME;LANGUAGE=en:EST` raises
`unsupported TZNAME parm: LANGUAGE=en`, though section 3.8.3.2 allows
`languageparam` there.

## Draft B: tzical breaks lines at characters like U+2028

`TZNAME:a<U+2029>b` raises `not enough values to unpack (expected 2, got 1)`.
`_parse_rfc` uses `str.splitlines`, which also breaks lines at U+0085, U+2028 and
U+2029, among others.
In iCalendar only CRLF ends a line, so these are ordinary characters.

## Draft C: TypeError for a time before the first onset if a VTIMEZONE has no STANDARD

`_tzicalvtz._find_comp` ends with `lastcomp = comp[0]` for a time zone without a
STANDARD component, but `comp` is one component there.
It raises `TypeError: '_tzicalvtzcomp' object is not subscriptable`.
`self._comps[0]` is probably what was meant.

## Draft D: The last onset of an observance with UNTIL is missing

For a VTIMEZONE with `TZOFFSETFROM:+0100`, `DTSTART:20010401T020000` and
`RRULE:FREQ=YEARLY;UNTIL=20020401T010000Z;BYMONTH=4;BYMONTHDAY=1`, the onset of
2002-04-01 is missing.
It is at 02:00 local time, which is 01:00 UTC, so it is not after the UNTIL.
The UNTIL of an observance is in UTC, but it is compared to the local time of the
onset.
Section 3.6.5 of RFC 5545 requires that UNTIL is exactly the last onset, so for
any time zone east of Greenwich the last onset is missing.

## Draft E: Local times that do not occur use the offset after the gap

With a VTIMEZONE for New York, 2020-03-08T02:30 becomes 06:30Z.
Section 3.3.5 of RFC 5545 says that a time that does not occur "is interpreted
using the UTC offset before the gap in local times", so this should be 07:30Z.

## Draft F: IndexError for BYDAY numbers that no month has

`FREQ=MONTHLY;BYDAY=1MO,32FR` from 2001-01-01 gives the first Mondays until June,
and then raises `IndexError: list index out of range`.
The grammar allows the numbers 1 to 53 for every frequency, so this should give
only the first Mondays.

## Draft G: BYDAY values with and without a number exclude each other

`FREQ=MONTHLY;BYDAY=MO,1TU` from 2001-01-01 gives no instances at all.
BYDAY is a list of days, so this should give every Monday, and the first Tuesday
of every month.

## Draft H: BYSETPOS in a weekly rule counts from DTSTART in the first week

`FREQ=WEEKLY;BYDAY=MO,TU,WE;BYSETPOS=2` from Tuesday 2001-01-02 gives 2001-01-03,
2001-01-09, 2001-01-16, and so on.
The first one is a Wednesday, but the second day of the set is always a Tuesday.
Section 3.3.10 of RFC 5545 says that a set of recurrence instances "starts at the
beginning of the interval defined by the FREQ rule part", so the first set starts
on Monday 2001-01-01, though that is before DTSTART.

## Draft I: BYWEEKNO without BYDAY gives the whole week

`FREQ=YEARLY;BYWEEKNO=20` from Monday 2001-01-01 gives every day from 2001-05-14 to
2001-05-20.
Section 3.3.10 of RFC 5545 says that if the "BYDAY, BYMONTHDAY, or BYMONTH rule part
were missing, the appropriate minute, hour, day, or month would have been retrieved
from the "DTSTART" property", so this should give only the Monday, 2001-05-14.
RFC 8984 says the same in section 4.3.3.1, for JSCalendar.
The RFC does not name BYWEEKNO there, so this is less clear than
[#1452](https://github.com/dateutil/dateutil/issues/1452), which has the same cause.

## Not drafted

- Weeks around New Year in rules with `INTERVAL` or `BYSETPOS`, or with week
  numbers counted from the end of the year.
  `ICal.Interop.Recurrence.PythonDateutil` has examples.
- Seconds of 60, which is a limit of Python.
