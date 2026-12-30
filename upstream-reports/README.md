# Drafts of reports for the other implementations

These are for the overviews #60 to #71, and for what the comparison of recurrence rules
and time zones (#58) and the example calendars (#59) found.
**None of them has been reported.**

Each file has a table with the state of every entry of the overview, and then the
drafts, with entries that have the same cause in one draft.
"Fixed" and "already reported" link to the upstream issue or pull request, so those
entries can be ticked off.
The inputs and outputs were tried out with the versions that a file mentions, except
for a few of the recurrence and size limits, which come from the overviews and the
tests.

| Overview | File | Drafts | Tried out with the development version |
| --- | --- | --- | --- |
| #60 | [python-icalendar.md](python-icalendar.md) | 6 | yes |
| #61 | [python-vobject.md](python-vobject.md) | 5 | yes |
| #60, #61, #58 | [dateutil.md](dateutil.md) | 9 | yes |
| #62 | [libical.md](libical.md) | 9 | no |
| #63 | [ical-js.md](ical-js.md) | 7 | yes |
| #64 | [ical4j.md](ical4j.md) | 12 | no |
| #65 | [biweekly.md](biweekly.md) | 9 | no, 0.6.8 is the last release |
| #66 | [rust-icalendar.md](rust-icalendar.md) | 4 | no |
| #67 | [ruby-icalendar.md](ruby-icalendar.md) | 6 | yes |
| #67 | [ice-cube.md](ice-cube.md) | 2 | no |
| #68, #69 | [go.md](go.md) | 1 | no |
| #70 | [sabre-vobject.md](sabre-vobject.md) | 5 | yes |
| #71 | [ical-net.md](ical-net.md) | 8 | no |

Start with these, because they lose or change data in ordinary calendars:

1. Ical.Net, drafts A, B and C: emoji, FREEBUSY and images are destroyed.
2. dateutil, draft D: the last onset of an observance is missing, for every zone
   east of Greenwich.
3. Python's icalendar, draft A: a list of RESOURCES becomes one resource.
4. biweekly, draft A: seconds of UTC offsets are dropped.
5. ical.js, draft E: the wrong offset for times around a change of offset.
6. ical4j, draft I: no daylight saving time for some years before a VTIMEZONE changes
   its rules, if that is still to come.
