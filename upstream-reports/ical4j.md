# ical4j (#64)

Tried out with 4.5.2 only.
There have been fixes to recurrence since then, so try the drafts on the
development branch before reporting them.

| Entry | State |
| --- | --- |
| 1, 2 | Draft A |
| 3, 7, 12 | Draft B |
| 6, 13 | Draft C |
| 4 | Draft D |
| 5 | Draft E |
| 8 | Draft F |
| 14 | Draft G |
| 9, 10, 11 | Not worth a report, the input is unlikely |
| 15 | Draft H |
| 16 to 22 | Not worth a report, they are limits of Java |
| 23 | Not a bug |

Recurrence, from #58:

| Exclusion | State |
| --- | --- |
| Negative `BYYEARDAY` in rules of less than a day | [#1030](https://github.com/ical4j/ical4j/issues/1030) is about this, and was closed on 2026-12-26. Still there in 4.5.2. |
| `BYWEEKNO` with other limits | [#1043](https://github.com/ical4j/ical4j/pull/1043) fixed it for `BYMONTH` after 4.5.2 |
| `BYWEEKNO` with an `INTERVAL` | [#1043](https://github.com/ical4j/ical4j/pull/1043) may have fixed it, try it out first |
| Time zones whose rules will change | Draft I |
| `BYMONTHDAY` with `BYYEARDAY` | Draft J, but [#1042](https://github.com/ical4j/ical4j/pull/1042) fixed the same after 4.5.2, so there is probably nothing to report |
| `BYMONTHDAY` without `BYMONTH` | Draft L |
| `COUNT` of zero | Draft K |

New, from the example calendars: ical4j drops spaces at the end of a line, which
is Draft B again.

## Draft A: Some parameters reject values that they do not know

`IMAGE;VALUE=URI;DISPLAY=FOO:https://example.com/a.png` gives
`Invalid value FOO for DISPLAY`, and FEATURE does the same.
RFC 7986 allows an `iana-token` or `x-name` there, in sections 6.1 and 6.3.
`X-FOO` works, but `x-foo` does not, though names are case-insensitive.

## Draft B: Whitespace and empty values in text are dropped

| Input | Output |
| --- | --- |
| `CATEGORIES: a` | `CATEGORIES:a` |
| `CATEGORIES:a,` | `CATEGORIES:a` |

A TEXT value can start and end with whitespace, and can be empty (RFC 5545,
section 3.3.11).
Descriptions with a space at the end also lose it.

## Draft C: A list of values of a parameter becomes one value

| Input | Output |
| --- | --- |
| `IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL:...` | `DISPLAY="BADGE,THUMBNAIL"` |
| `X-A;X-P="a","b":c` | `X-A;X-P="a^',^'b":c` |

Section 3.2 of RFC 5545 allows any parameter to have a list of values.

## Draft D: DURATION:PT1H0M1S is written as PT1H1S

Section 3.3.6 of RFC 5545 has `dur-hour = 1*DIGIT "H" [dur-minute]`, so seconds can
only follow minutes, and a strict parser rejects `PT1H1S`.
`java.time.Duration.toString` leaves out the minutes.

## Draft E: DURATION:PT24H is written as P1D

Section 3.3.6 of RFC 5545 says that a duration in days is nominal and one in hours
is exact, so they differ when an event spans a change to or from daylight saving
time.

## Draft F: Small GEO values are written with an exponent

`GEO:1;0.0000001` comes back as `GEO:1;1E-7`.
The grammar of a FLOAT in RFC 5545, section 3.3.7, has no exponent.
`BigDecimal.toPlainString` does not use one.

## Draft G: TZID is dropped from properties of an observance

`X-A;VALUE=TIME;TZID=Test:010203` in a STANDARD comes back as
`X-A;VALUE=TIME:010203`, which is a floating time.
In a VEVENT the TZID stays.

## Draft H: An event that starts at a time that does not occur moves

`DTSTART;TZID=Test:20210328T023000`, in a zone where the clock went from 02:00 to
03:00 that day, comes back as `20210328T033000`.
The moment is right: section 3.3.5 of RFC 5545 uses the offset before the gap.
But with `RRULE:FREQ=DAILY`, every later instance is at 03:30 instead of 02:30.

## Draft I: Daylight saving time is ignored until a change of rules in the future

If the rules of a VTIMEZONE end in 2090 and new ones start in 2091, dates in the
summer of 2089 get the standard offset:

```
BEGIN:DAYLIGHT
DTSTART:19700405T020000
RRULE:FREQ=YEARLY;UNTIL=20900402T070000Z;BYMONTH=4;BYDAY=1SU
TZOFFSETFROM:-0500
TZOFFSETTO:-0400
END:DAYLIGHT
BEGIN:DAYLIGHT
DTSTART:20910311T020000
RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU
TZOFFSETFROM:-0500
TZOFFSETTO:-0400
END:DAYLIGHT
```

and likewise for STANDARD.
`20890701T120000` in this zone is 16:00Z, but ical4j gives 17:00Z.
It starts about two years from the current date: with a change in 2030, the
summers of 2028 to 2030 were wrong in December 2026, and with one in 2026 none
were.

## Draft J: BYMONTHDAY and BYYEARDAY are combined instead of limiting each other

`FREQ=YEARLY;BYMONTHDAY=1;BYYEARDAY=1,338` gives the days of either, though each
BYxxx part limits what the others give (RFC 5545, section 3.3.10).

## Draft K: A rule with COUNT=0 never ends

RFC 5545 does not say what a count of zero means, but no instances, or an error,
would be safer than instances without end.

## Draft L: BYMONTHDAY without BYMONTH recurs in every month

`FREQ=YEARLY;BYMONTHDAY=1` from 2001-01-01 gives the first of every month.
Section 3.3.10 of RFC 5545 says that if the "BYDAY, BYMONTHDAY, or BYMONTH rule part
were missing, the appropriate minute, hour, day, or month would have been retrieved
from the "DTSTART" property", so this should give only 1 January.
libical and ical.js do that, and RFC 8984 says the same in section 4.3.3.1, for
JSCalendar.

ical4j did this too, until [#1021](https://github.com/ical4j/ical4j/pull/1021) changed it on purpose on 2026-12-20.
Its reasons are that the table in section 3.3.10 says "Expand" for a yearly rule, and
that python-dateutil gives every month.
For python-dateutil that is an open bug report, with Fastmail's birthdays as an example:
[dateutil#1452](https://github.com/dateutil/dateutil/issues/1452).
"Expand" also holds within one month, as for `BYMONTHDAY=1,15`.
So a comment on that pull request may be better than a new issue.
