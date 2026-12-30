# biweekly (#65)

Tried out with 0.6.8 only, which is the last release.
No existing issue is about any of these.

| Entry | State |
| --- | --- |
| 12 | Draft A |
| 9, 10 | Draft B |
| 7 | Draft C |
| 1, 2 | Draft D |
| 15, 16 | Draft E |
| 4, 6 | Draft F |
| 3 | Draft G |
| 14 | Draft H |
| 8, 13 | Draft I |
| 5, 11, 17 to 23 | Not worth a report |

Entry 12 matters most: from the example calendars, it changes more than a thousand
VTIMEZONEs of ical4j and libical.

## Draft A: Seconds of a UTC offset are dropped

`TZOFFSETFROM:-040030` comes back as `TZOFFSETFROM:-0400`.
Section 3.3.14 of RFC 5545 allows seconds.
The time zones that ical4j and libical ship have them for local mean time, for
example `TZOFFSETFROM:+000921` for Europe/Paris.

## Draft B: Floating times depend on the time zone of the machine

With the JVM in `America/New_York`, `DTSTART:20200308T023000` comes back as
`DTSTART:20200308T033000`.
A floating time is not in any time zone, but it is parsed as a `Date` in the
default one, which does not have 02:30 on that day.

## Draft C: Commas and semicolons in URIs are escaped

`URL:https://example.com/a,b;c` comes back as `URL:https://example.com/a\,b\;c`.
A URI value has no backslash escapes (RFC 5545, section 3.3.13), so this is another
URI.
SOURCE and TZURL do the same.

## Draft D: Parameter values are decoded by RFC 6868 but not encoded

`X-A;X-P=a^^nb:c` comes back as `X-A;X-P=a^nb:c`, which now means `a`, a line break
and `b`.
`ATTENDEE;CN=a^'b:mailto:a@example.com` cannot be written at all: the parameter
"contains one or more invalid characters".
`setCaretEncodingEnabled` exists, but the reader decodes by default and the writer
does not encode.

## Draft E: Some rules in a VTIMEZONE use up all memory or throw an Error

- `RRULE:FREQ=WEEKLY;BYHOUR=1,23;BYSETPOS=-1` in an observance runs out
  of memory (with 512 MB, after some seconds).
- `RRULE:FREQ=MONTHLY;INTERVAL=2147483647` throws an `AssertionError`, which a
  caller that catches exceptions does not expect.

Calendars from others can contain either.

## Draft F: VALUE=URI is dropped from IMAGE and CONFERENCE

RFC 7986 gives neither property a default value type, and requires `VALUE=URI`
(sections 5.10 and 5.11), but both are written without it.

## Draft G: A COUNT or INTERVAL that does not fit an int is dropped

`RRULE:FREQ=DAILY;COUNT=2147483648` comes back as `RRULE:FREQ=DAILY`, which never
ends.
A warning or an error would be better.

## Draft H: A time moves by an hour in a zone without a change of offset

With a VTIMEZONE that has a STANDARD from `20000101T000000` and a DAYLIGHT from
`20100601T053342`, both with offsets of -0500,
`DTSTART;TZID=Test:20100601T131500` comes back as `20100601T121500`.

## Draft I: Old dates change

- `DTEND:15821010T000000Z` comes back as `DTEND:15821020T000000Z`, because
  `GregorianCalendar` switches from the Julian calendar there.
- `DTSTART:04450101T020000` in an observance comes back as
  `DTSTART:4450101T020000`, which has too few digits.
