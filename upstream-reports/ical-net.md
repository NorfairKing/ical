# Ical.Net (#71)

Tried out with 5.2.4 only, so try the drafts on `main` before reporting them.

| Entry | State |
| --- | --- |
| 1 | Draft A. [#1022](https://github.com/ical-org/ical.net/pull/1022) changed how lines with multi-byte text are folded, and may have fixed it. |
| 10 | Draft B |
| 3, 4 | Draft C |
| 5, 6 | Draft D. The pull request [#1071](https://github.com/ical-org/ical.net/pull/1071) is open for unknown properties and CONFERENCE. |
| 11, 12 | Draft E |
| 7, 8, 9 | Draft F. [#1042](https://github.com/ical-org/ical.net/pull/1042) fixed something else about the extra data. |
| 13, 14 | Draft G |
| 2 | Draft H |
| 15 to 23 | Not worth a report |

Version 6 has a new serializer, so some of these may be fixed there.

## Draft A: Folding splits characters outside the BMP

`SUMMARY:` followed by 63 times `a` and then `😀b` comes back with two U+FFFD
instead of the emoji.
A line is folded between any two UTF-16 code units, so also in the middle of a
surrogate pair.

## Draft B: The period of a FREEBUSY is lost if it has a duration

A VFREEBUSY with `FREEBUSY:19970308T160000Z/PT3H` comes back without the FREEBUSY.
Section 3.3.9 of RFC 5545 allows a period with a start and a duration.

## Draft C: Binary values are decoded as text

| Input | Output |
| --- | --- |
| `IMAGE;VALUE=BINARY;ENCODING=BASE64:/w==` | `IMAGE;VALUE=BINARY;ENCODING=BASE64:77+9` |
| `X-A;VALUE=BINARY;ENCODING=BASE64:LA==` | `X-A;VALUE=BINARY;ENCODING=BASE64:XCw=` |

The first is decoded as UTF-8, which destroys any real image.
The second is also escaped as TEXT, which adds a backslash.

## Draft D: Values that are not TEXT are escaped as TEXT

| Input | Output |
| --- | --- |
| `CONFERENCE;VALUE=URI:https://example.com/a,b` | `CONFERENCE;VALUE=URI:https://example.com/a\,b` |
| `ORGANIZER:mailto:a,b@example.com` | `ORGANIZER:mailto:a\,b@example.com` |
| `X-A;VALUE=RECUR:FREQ=DAILY;COUNT=1` | `X-A;VALUE=RECUR:FREQ=DAILY\;COUNT=1` |

Only TEXT has backslash escapes, so these become other values, and the last one is
no longer a rule.

## Draft E: Calendar addresses that are not mailto change

| Input | Output |
| --- | --- |
| `ATTENDEE:https://example.com/a` | `ATTENDEE:mailto:https://example.com/a` |
| `ORGANIZER:urn:x` | `ORGANIZER:` |

A CAL-ADDRESS can be any URI (RFC 5545, section 3.3.3).

## Draft F: REQUEST-STATUS changes

| Input | Output |
| --- | --- |
| `REQUEST-STATUS:12.0;a` | `REQUEST-STATUS:1;a` |
| `REQUEST-STATUS:2.0;` | Nothing |
| `REQUEST-STATUS:2.0;a;` | `REQUEST-STATUS:2.0;a\;` |

Section 3.8.8.3 of RFC 5545 allows a code with more digits, and an empty
description or exception data.

## Draft G: A list of values of a parameter becomes one value

`X-A;X-P=a,b:c` comes back as `X-A;X-P="a,b":c`, and the same happens to DISPLAY and
DELEGATED-FROM.
Section 3.2 of RFC 5545 allows any parameter to have a list of values.
A value of only spaces is also lost: `X-A;X-P= :c` comes back as `X-A;X-P=:c`.

## Draft H: DURATION:PT1H0M1S is written as PT1H1S

Section 3.3.6 of RFC 5545 has `dur-hour = 1*DIGIT "H" [dur-minute]`, so seconds can
only follow minutes, and a strict parser rejects `PT1H1S`.
