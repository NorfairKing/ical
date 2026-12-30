# Python's icalendar (#60)

Tried out with 7.3.0 and with the `main` branch of 2026-12-30.

| Entry | State |
| --- | --- |
| 1, 3, 12, 16 | Bugs in dateutil, see [dateutil.md](dateutil.md). icalendar passes every VTIMEZONE to it. |
| 2 | Already reported: [#2123](https://github.com/collective/icalendar/issues/2123) (open) |
| 4 | Not worth a report, it is a limit |
| 5 | Draft C |
| 6 | Already reported: [#1497](https://github.com/collective/icalendar/issues/1497) (open) |
| 7 | Draft D |
| 8 | Draft A. The property was added for [#1667](https://github.com/collective/icalendar/issues/1667) (closed), which can be linked. |
| 9 | Draft B. [#2193](https://github.com/collective/icalendar/issues/2193) (open) mentions PT24H, but only for `Component.end`. |
| 10 | Draft E |
| 11, 14 | Draft F |
| 13, 15 | Fixed on `main` |
| 17 to 21 | Not worth a report, they are limits of Python or unclear |

New, from the example calendars: 245 files of libical's `zoneinfo` do not
parse, because dateutil raises `unsupported property: TZID-ALIAS-OF`.
This is entry 12 with a property that is in use.

## Draft A: RESOURCES with several values becomes one value

`RESOURCES` is a comma-separated list of TEXT values (RFC 5545, section
3.8.1.10), but it is parsed as one TEXT, so writing it escapes the separators:

```python
from icalendar import Event

event = Event.from_ical(
    "BEGIN:VEVENT\r\nUID:0\r\nRESOURCES:EASEL,PROJECTOR\r\nEND:VEVENT\r\n"
)
print(event.to_ical().decode())
```

This prints `RESOURCES:EASEL\,PROJECTOR`, which is one resource with a comma in
its name.
`CATEGORIES:a,b` comes back unchanged.

In `prop/factory.py`, `types_map` has `"resources": "text"`.

## Draft B: DURATION:PT24H is written as P1D

```python
from icalendar import Event

event = Event.from_ical(
    "BEGIN:VEVENT\r\nUID:0\r\nDURATION:PT24H\r\nEND:VEVENT\r\n"
)
print(event.to_ical().decode())
```

This prints `DURATION:P1D`.
The two are different durations: section 3.3.6 of RFC 5545 says that a duration
in days is nominal and one in hours is exact, so they differ when the event
spans a change to or from daylight saving time.
A `timedelta` cannot hold the difference, so I understand that this may be hard
to fix.

## Draft C: Spaces around a parameter value are dropped

```python
from icalendar import Event

event = Event.from_ical(
    "BEGIN:VEVENT\r\nUID:0\r\nATTENDEE;CN= a :mailto:a@example.com\r\nEND:VEVENT\r\n"
)
print(event.to_ical().decode())
```

This prints `ATTENDEE;CN=a:mailto:a@example.com`.
Section 3.1 of RFC 5545 has `paramtext = *SAFE-CHAR`, and `SAFE-CHAR` includes
WSP, so the spaces are part of the value.

## Draft D: A byte order mark at the start of a text value is dropped

`SUMMARY:\ufeffa` comes back as `SUMMARY:a`.
`parser_tools.to_unicode` decodes with `utf-8-sig` by default.
That makes sense for a whole file, but it is also used for single values, in
which U+FEFF is an ordinary character.

## Draft E: OSError for a long TZID when its VTIMEZONE comes after the event

```python
from icalendar import Calendar

tzid = "x" * 300
Calendar.from_ical("\r\n".join([
    "BEGIN:VCALENDAR", "PRODID:x", "VERSION:2.0",
    "BEGIN:VEVENT", "UID:0", "DTSTAMP:20000101T000000Z",
    f"DTSTART;TZID={tzid}:20200101T120000", "END:VEVENT",
    "BEGIN:VTIMEZONE", f"TZID:{tzid}",
    "BEGIN:STANDARD", "DTSTART:19671029T020000",
    "TZOFFSETFROM:-0400", "TZOFFSETTO:-0500", "END:STANDARD",
    "END:VTIMEZONE", "END:VCALENDAR", "",
]))
```

This raises `OSError: [Errno 36] File name too long`, because the TZID is looked
up as a file in tzdata.
A TZID that is not in tzdata otherwise does not raise, and with the VTIMEZONE
first this works.

## Draft F: N and ADR are parsed as vCard properties in iCalendar components

`N:a` in a VEVENT gives the error `N must have exactly 5 fields, got 1: a`.
iCalendar does not define `N` or `ADR`, so in a calendar they are unknown
`iana-prop`s, whose default type is TEXT (RFC 5545, section 3.8.8.2).
The same happens to `X-A;VALUE=N:x`, although section 3.2.20 says to keep the
value of an unknown value type as it is.
