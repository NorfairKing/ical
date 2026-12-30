# ical.js (#63)

Tried out with 2.2.1 and with the `main` branch of 2026-12-30.

| Entry | State |
| --- | --- |
| 1 | Already reported: [#1020](https://github.com/kewisch/ical.js/issues/1020) (open) |
| 2, 4, 5, 6 | Draft A |
| 7, 10 | Draft B |
| 8, 9 | Draft C |
| 3 | Draft D |
| 11, 12 | Not worth a report |

Recurrence, from #58:

| Exclusion | State |
| --- | --- |
| Weeks of the year | Fixed on `main` ([#1057](https://github.com/kewisch/ical.js/pull/1057)). `WKST` other than Monday: [#1085](https://github.com/kewisch/ical.js/issues/1085) and `BYMONTH`: [#1125](https://github.com/kewisch/ical.js/pull/1125) are open. |
| Weeks of the year without a `BYDAY` | Draft G |
| Positions (`BYSETPOS`) | Fixed on `main` ([#1039](https://github.com/kewisch/ical.js/issues/1039)) |
| Times in monthly and yearly rules | Fixed on `main` ([#1037](https://github.com/kewisch/ical.js/issues/1037)). For days that a month does not have, [#1075](https://github.com/kewisch/ical.js/pull/1075) is open. |
| Endless search | Fixed on `main` ([#1038](https://github.com/kewisch/ical.js/issues/1038)) |
| Local times that do not occur or occur twice | Draft E |
| `COUNT` of zero | Draft F |
| The others | Still there on `main`, no issue found. `IcalJs.hs` has an example of each. |

## Draft A: A list of values for an unknown parameter becomes one value

Section 3.2 of RFC 5545 allows any parameter to have a comma-separated list of
values:

| Input | Output of `new ICAL.Component(ICAL.parse(input)).toString()` |
| --- | --- |
| `X-A;X-P=a,b:c` | `X-A;X-P="a,b":c` |
| `X-A;X-P="a","b":c` | `X-A;X-P=a:c` |
| `X-A;X-P=a,"b":c` | `X-A;X-P="a,^'b^'":c` |
| `IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL:https://example.com/a.png` | `IMAGE;DISPLAY="BADGE,THUMBNAIL";VALUE=URI:https://example.com/a.png` |

Quoting makes the list one value, and the second one loses `b`.
The parser only looks for a list for parameters with `multiValue` in the design
set.

## Draft B: A value that ends with a backslash is joined to the next one

In `CATEGORIES:a\\,b`, the backslash is escaped and the comma is a separator, so
this has the values `a\` and `b`.
ical.js reads it as one value, and writes `CATEGORIES:a\\\,b`.
`REQUEST-STATUS:2.0;a\\;b` has the same problem with the semicolon.

`unescapedIndexOf` only looks at the one character before the separator.
The separator is escaped if there is an odd number of backslashes before it.

## Draft C: Small and large FLOAT values are written with an exponent

`GEO:1;0.0000001` comes back as `GEO:1;1e-7`, and `X-A;VALUE=FLOAT:0.0000001` as
`X-A;VALUE=FLOAT:1e-7`.
Section 3.3.7 of RFC 5545 has no exponent in a FLOAT:
`float = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]`.

`toICAL` of the float type uses `String(aValue)`.

## Draft D: `Component.toString()` has no line break after the last line

The output ends with `END:VCALENDAR`, without a CRLF.
Section 3.1 of RFC 5545 says that content lines are delimited by a line break,
and the grammar has `contentline = name *(";" param ) ":" value CRLF`.
Some parsers reject the stream, and concatenating two calendars breaks both.
I realise that changing this could surprise users who add the line break
themselves.

## Draft E: Local times around a change of offset use the wrong offset

With `America/New_York`, where the clock went from 02:00 to 03:00 on 2020-03-08
and from 02:00 back to 01:00 on 2020-11-01:

| Local time | ical.js | RFC 5545 |
| --- | --- | --- |
| 2020-03-08T02:30 (does not occur) | 06:30Z | 07:30Z |
| 2020-11-01T01:30 (occurs twice) | 06:30Z | 05:30Z |

Section 3.3.5 says that a time that does not occur "is interpreted using the UTC
offset before the gap in local times", and that one that occurs twice "refers to
the first occurrence of the referenced time".

## Draft F: A rule with COUNT=0 never ends

`FREQ=DAILY;COUNT=0` gives instances without end, as if it had no COUNT.
RFC 5545 does not say what a count of zero means, but no instances (or only
DTSTART), or an error, would be safer.

## Draft G: BYWEEKNO without BYDAY gives no instances

`FREQ=YEARLY;BYWEEKNO=20` from Monday 2001-01-01 gives no instances at all, also on
`main`.
With `BYDAY=TU` it works there.
Section 3.3.10 of RFC 5545 says that if the "BYDAY, BYMONTHDAY, or BYMONTH rule part
were missing, the appropriate minute, hour, day, or month would have been retrieved
from the "DTSTART" property", so this should give the Monday of week 20: 2001-05-14,
2002-05-13 and so on.
