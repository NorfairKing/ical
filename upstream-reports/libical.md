# libical (#62)

Tried out with 3.0.20 only.
Version 4 has many fixes, so try the drafts on the current release first.

| Entry | State |
| --- | --- |
| 3, 15, 27 | Fixed for TEXT values ([#1505](https://github.com/libical/libical/pull/1505)) |
| 4 | There is a setting for it since 4.0 ([#1043](https://github.com/libical/libical/pull/1043)) |
| 12 | Fixed ([#1273](https://github.com/libical/libical/pull/1273)) |
| 21 | Fixed ([#1381](https://github.com/libical/libical/pull/1381)) |
| 1, 2 | Draft A |
| 8, 13, 14 | Draft B |
| 16, 26 | Draft C |
| 9 | Draft D |
| 10 | Draft E |
| 5, 6, 22 | Draft F |
| 17, 18 | Draft G |
| 11 | Draft H |
| 19, 20, 23, 24, 25 | Draft I |
| 7, 28 to 35 | Not worth a report |

Recurrence, from #58:

| Exclusion | State |
| --- | --- |
| `BYSETPOS` outside monthly and yearly rules | Fixed ([#795](https://github.com/libical/libical/issues/795)) |
| Weekly rules with an `INTERVAL` | Fixed ([#1465](https://github.com/libical/libical/pull/1465)) |
| Weeks around New Year, week 53, weeks from the end | Fixed ([#1466](https://github.com/libical/libical/pull/1466), [#1143](https://github.com/libical/libical/issues/1143)) |
| `BYYEARDAY` with other limits | Fixed ([#1538](https://github.com/libical/libical/pull/1538), [#1570](https://github.com/libical/libical/pull/1570)). With `BYWEEKNO` it is a known limitation ([#1276](https://github.com/libical/libical/issues/1276)). |
| Days counted twice for `BYSETPOS` | Fixed ([#945](https://github.com/libical/libical/issues/945)) for days that the rule names twice. The same day from both ends is not in the issue. |
| `INTERVAL` in rules of less than a day | Not found. [#1536](https://github.com/libical/libical/pull/1536) is close. |
| `BYWEEKNO` without `BYDAY` | Not found. 3.0.20 gives the day after the day of the week of the DTSTART, but with `WKST=SU` the right day. Try it out with version 4 first. |
| Local times that do not occur | Fixed ([#1402](https://github.com/libical/libical/issues/1402)) |
| Local times that occur twice | Fixed ([#1433](https://github.com/libical/libical/pull/1433)) |

So the best next step for libical is to package version 4 here, and see which
exclusions are still needed.

New, from the example calendars: libical writes `TZID="W. Europe Standard Time"`
without the quotes, which is fine.

## Draft A: REQUEST-STATUS loses parts of the code and unknown codes

| Input | Output |
| --- | --- |
| `REQUEST-STATUS:2.0.1;Success` | `REQUEST-STATUS:2.0;Success.` |
| `REQUEST-STATUS:9.9;Something` | An error, and the property is removed |

Section 3.8.8.3 of RFC 5545 allows a code of three levels, and any numbers.
The description also changes, here with a `.` at the end.

## Draft B: A list of values of a parameter becomes one value

| Input | Output |
| --- | --- |
| `X-A;X-P=a,b:c` | `X-A;X-P="a,b":c` |
| `X-A;X-P="a","b":c` | `X-A;X-P=a:c` |
| `ATTENDEE;DELEGATED-FROM="mailto:a@example.com","mailto:b@example.com":mailto:c@example.com` | Only the first `DELEGATED-FROM` value |

Section 3.2 of RFC 5545 allows a list of values, and section 3.2.4 for
DELEGATED-FROM.

## Draft C: CATEGORIES:a\,b becomes two values

`CATEGORIES:a\,b` comes back as `CATEGORIES:a,b`, and the same happens to
RESOURCES.
The escaped comma is part of the value, and without the backslash it separates two
values.
`X-A:a\,b` also loses the backslash, unless it has `VALUE=TEXT`.

## Draft D: A long line can be folded between the CR and the LF

If the rest of a content line with its CRLF is exactly 75 octets, and there is no
semicolon, colon or space to fold at, the output has `\r\r\n \n`.

## Draft E: DURATION:PT1H0M1S is written as PT1H1S

Section 3.3.6 of RFC 5545 has `dur-hour = 1*DIGIT "H" [dur-minute]`, so seconds can
only follow minutes, and a strict parser rejects `PT1H1S`.

## Draft F: Parameter values with a space or a backslash at the end change

| Input | Output |
| --- | --- |
| `ATTENDEE;CN= a :mailto:a@example.com` | `ATTENDEE;CN= a:mailto:a@example.com` |
| `ATTENDEE;CN=a\:mailto:a@example.com` | `ATTENDEE;CN="a\:mailto":a@example.com` |

A backslash does not escape anything in a parameter value: section 3.1 of RFC 5545
has `SAFE-CHAR`, which includes it.
In the second one, the start of the property value ends up in the parameter.

## Draft G: VALUE is dropped from unknown properties

`X-A;VALUE=TIME:010203` comes back as `X-A:010203`, and `X-A;VALUE=X-FOO:a;b` as
`X-A:a;b`.
Without VALUE the value is a TEXT, and the second one is not even a valid one.

## Draft H: Unknown properties without X- are rejected

`DRESSCODE:casual` gives `Parse error in property name: DRESSCODE`.
Section 3.8.8.2 of RFC 5545 expects applications to be able to parse
IANA-registered properties that they do not know, and this one is in RFC 9073.

## Draft I: Numbers that do not fit change without an error

| Input | Output |
| --- | --- |
| `X-A;VALUE=FLOAT:16777217` | `16777216.000000` |
| `DURATION:P4294967295D` | `DURATION:P294967295D` |
| `GEO:` with a longitude of 64 digits | Cut off after 79 characters |
| `RRULE:FREQ=DAILY;UNTIL=00000101T000000Z` | `RRULE:FREQ=DAILY`, which never ends |

An error would be better than another value.
