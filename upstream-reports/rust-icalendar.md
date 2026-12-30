# The Rust crate icalendar (#66)

Tried out with 0.17.18 only, so try the drafts on `main` before reporting them.

| Entry | State |
| --- | --- |
| 1 | A pull request is open: [#195](https://github.com/hoodie/icalendar/pull/195) |
| 3 | Fixed on `main` ([#193](https://github.com/hoodie/icalendar/pull/193)) |
| 2, 4 | Draft A |
| 5, 7, 8 | Draft B. [#181](https://github.com/hoodie/icalendar/pull/181) fixed it for `MEMBER`, `DELEGATED-TO` and `DELEGATED-FROM`. |
| 6 | Draft C |
| 9 | Draft D |
| 10 | Not a bug |

## Draft A: Only the last RRULE, DESCRIPTION, IMAGE or CONFERENCE is kept

This is the same as #193 for the other properties that may occur more than once
but are not in `MULTIS`:

- `DESCRIPTION` in a VJOURNAL (RFC 5545, section 3.6.3)
- `RRULE`, which SHOULD NOT occur more than once, but may (section 3.6.1)
- `IMAGE` and `CONFERENCE` in a VEVENT, and `NAME` in a VCALENDAR (RFC 7986)

A calendar with two of one of these has only the last one after parsing.

## Draft B: A list of values of a parameter becomes one value

| Input | Output |
| --- | --- |
| `X-A;X-P=a,b:c` | `X-A;X-P="a,b":c` |
| `IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL:...` | `DISPLAY="BADGE,THUMBNAIL"` |
| `X-A;X-P=a,"b":c` | `X-A;X-P="a,"b"":c` |

Section 3.2 of RFC 5545 allows any parameter to have a list of values, and quoting
it makes it one value.
The last one is not a valid parameter at all.

## Draft C: Parsing and writing a VALARM adds a DTSTAMP and a UID

A VALARM that has neither comes back with a `DTSTAMP` of the current time and a
new `UID`.
RFC 5545 has no DTSTAMP in a VALARM.
A UID is allowed by RFC 9074, but a parsed calendar should not get new ones each
time that it is written.

## Draft D: Values of an unknown type are escaped as TEXT

`X-A;VALUE=X-FOO:a;b` comes back as `X-A;VALUE=X-FOO:a\;b`.
Section 3.2.20 of RFC 5545 says to preserve the value data of a value type that an
application does not recognize.
