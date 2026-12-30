# ice_cube (#67)

Tried out with 0.18.0 through the Ruby gem icalendar, which passes it the rules of
every VTIMEZONE.

| Entry of #67 | State |
| --- | --- |
| 28 | Already reported: [#288](https://github.com/ice-cube-ruby/ice_cube/issues/288) (open). It was also asked for in [#419](https://github.com/ice-cube-ruby/ice_cube/issues/419) (closed). |
| 29 | Draft A |
| 30, 32 | [#593](https://github.com/ice-cube-ruby/ice_cube/pull/593) (merged) makes `previous_occurrence` search backwards, which probably fixes this. Try it out before reporting draft B. |

## Draft A: Valid rules are rejected

| Rule | Error |
| --- | --- |
| `FREQ=YEARLY;BYWEEKNO=1` | `Invalid rule validation type: BYWEEKNO` |
| `FREQ=YEARLY;BYDAY=6SU` | `Invalid day_of_week occurrence: 6` |

Both are valid by section 3.3.10 of RFC 5545.

## Draft B: Finding a late occurrence takes long

ice_cube goes through every occurrence from the start, so a VTIMEZONE from 1967
with `RRULE:FREQ=HOURLY` takes some seconds for an event in 2020.
