# Python's vobject (#61)

Tried out with 0.9.9 and with the `master` branch of 2026-12-30.

| Entry | State |
| --- | --- |
| 1, 5, 11 | Fixed on `master` |
| 2, 3, 6 | Fixed on `master` ([#169](https://github.com/py-vobject/vobject/issues/169), [#274](https://github.com/py-vobject/vobject/pull/274)) |
| 10 | Fixed on `master` ([#244](https://github.com/py-vobject/vobject/issues/244) is related) |
| 19 | Does not fail on `master` any more, but the cause is in dateutil, see [dateutil.md](dateutil.md) |
| 15 | A pull request is open: [#284](https://github.com/py-vobject/vobject/pull/284) |
| 4, 20 | Draft D |
| 7, 9 | Draft B |
| 8 | Draft A |
| 13 | Draft E |
| 14 | Draft C |
| 12 | `master` gives `235959Z`, which is a limit of Python |
| 16, 17, 18 | Bugs in dateutil, see [dateutil.md](dateutil.md) |
| 21 to 25 | Not worth a report |

## Draft A: A VJOURNAL cannot have more than one DESCRIPTION

```python
import vobject

journal = vobject.readOne("\r\n".join([
    "BEGIN:VCALENDAR", "PRODID:x", "VERSION:2.0",
    "BEGIN:VJOURNAL", "UID:0", "DTSTAMP:20000101T000000Z",
    "DESCRIPTION:a", "DESCRIPTION:b",
    "END:VJOURNAL", "END:VCALENDAR", "",
]))
journal.serialize()
```

This raises `VJOURNAL components cannot contain more than 1 DESCRIPTION`.
Section 3.6.3 of RFC 5545 lists `description` with the properties that are
optional and may occur more than once in a VJOURNAL.

## Draft B: An empty last value of a list is dropped

`CATEGORIES:a,` comes back as `CATEGORIES:a`, and `REQUEST-STATUS:2.0;` as
`REQUEST-STATUS:2.0`.
The second one is no longer valid: section 3.8.8.3 of RFC 5545 has
`statcode ";" statdesc [";" extdata]`, and `statdesc` is a TEXT, which
can be empty.

`stringToTextValues` only adds the last value `if current or not results`.
An empty value in the middle stays.

## Draft C: DURATION:PT24H is written as P1D

Section 3.3.6 of RFC 5545 says that a duration in days is nominal and one in
hours is exact, so they differ when an event spans a change to or from daylight
saving time.
Reading `DURATION:PT24H` and serializing it gives `DURATION:P1D`.
A `timedelta` cannot hold the difference, so I understand that this may be hard
to fix.

## Draft D: Serializing fails if a text property has a TZID

`X-A;TZID=Foo:x` in a VEVENT makes `serialize()` raise
`VTIMEZONE components must contain a valid TZID`.
The property has no time, so the TZID has no meaning here, and there is no
VTIMEZONE to be invalid.
The same happens to a TZID that differs from the one of its VTIMEZONE only in
case, though parameter values that are not quoted are case-insensitive (RFC 5545,
section 3.2).

## Draft E: The year 0000 is read as 2000

`DTEND:00000101T000000Z` comes back as `DTEND:20000101T000000Z`.
Python has no year 0, but an error would be better than another year.
