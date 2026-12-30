# golang-ical (#68) and go-ical (#69)

Tried out with golang-ical 0.4.0 and go-ical a50ced66ec10.

| Entry | State |
| --- | --- |
| #68, 1 | A pull request is open: [#188](https://github.com/arran4/golang-ical/pull/188) |
| #69, 1 | Draft A |

## Draft A (go-ical): An event with two RRULEs cannot be encoded

A VEVENT with `RRULE:FREQ=DAILY` and `RRULE:FREQ=WEEKLY` can be decoded, but
encoding it again gives
`failed to encode "VEVENT": want at most one "RRULE" property, got 2`.
Section 3.6.1 of RFC 5545 says that `rrule` "SHOULD NOT occur more than once",
where it says "MUST NOT" for others.
RFC 2445 allowed several.
