# The Ruby gem icalendar (#67)

Tried out with 2.14.0 and with the `main` branch of 2026-12-30.

| Entry | State |
| --- | --- |
| 1, 2, 3 | Fixed on `main` |
| 15, 16, 17 | Fixed on `main` ([#344](https://github.com/icalendar/icalendar/pull/344)) |
| 20, 25 | A pull request is open: [#350](https://github.com/icalendar/icalendar/pull/350) |
| 7 | Draft A |
| 5, 6, 19, 31 | Draft B |
| 4, 21 | Draft C |
| 23, 24 | Draft D |
| 8 to 14, 22 | Draft E |
| 26 | Draft F. Entry 18 is probably the same. |
| 27 | Not worth a report, it is a limit |
| 28, 29, 30, 32 | Limits of ice_cube, see [ice-cube.md](ice-cube.md) |

## Draft A: NoMethodError for a CATEGORIES with only a comma

```ruby
require 'icalendar'

Icalendar::Calendar.parse(<<~ICS)
  BEGIN:VCALENDAR
  VERSION:2.0
  PRODID:x
  BEGIN:VEVENT
  UID:0
  CATEGORIES:,
  END:VEVENT
  END:VCALENDAR
ICS
```

This raises `undefined method 'value_type' for nil`.
The value is a list of two empty TEXT values.
`String#split` drops empty strings at the end, so nothing is left here.

## Draft B: Empty values at the end of a list are dropped

| Input | Output |
| --- | --- |
| `CATEGORIES:a,` | `CATEGORIES:a` |
| `REQUEST-STATUS:2.0;` | `REQUEST-STATUS:2.0` |
| `X-A;X-P=a,,b:c` | `X-A;X-P=a,b:c` |

The second one is no longer valid, because the description is required, though
it may be empty (RFC 5545, section 3.8.8.3).

`wrap_property_value` in `parser.rb` uses `split(regex)`, which drops empty
strings at the end.
`split(regex, -1)` keeps them, and would also fix the `NoMethodError` for
`CATEGORIES:,`.
For parameters, `parse_fields` skips empty values with
`if param_value.size > 0`.

## Draft C: The VALUE parameter is dropped

`X-A;VALUE=X-FOO:a;b` comes back as `X-A:a;b`.
Without VALUE the value is a TEXT, in which the `;` is invalid.
Section 3.2.20 of RFC 5545 says to preserve the value data of a value type that an
application does not recognize.

`IMAGE;VALUE=URI;DISPLAY=BADGE:https://example.com/a.png` comes back without
`VALUE=URI`, but RFC 7986 gives IMAGE no default value type and requires the
parameter.

## Draft D: Small and large FLOAT values are written with an exponent

`GEO:1;0.00001` comes back as `GEO:1.0;1.0e-05`.
Section 3.3.7 of RFC 5545 has no exponent in a FLOAT:
`float = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]`.
`Values::Float#value_ical` uses `to_s`.

## Draft E: URIs are normalised

A URI is parsed with `URI.parse` and written with `to_s`, which does not always
give the same URI:

| Input | Output |
| --- | --- |
| `URL:mailto:/a?b` | `URL:mailto:?b` |
| `URL:http://example.com/?a'b` | `URL:http://example.com/?a%27b` |
| `URL:ftp://example.com//a` | `URL:ftp://example.com/%2Fa` |
| `URL:http://example.com:080/` | `URL:http://example.com/` |
| `URL:file:/a` | `URL:file:///a` |

Most of these are equivalent, but the first one loses the path.
Keeping the original text next to the parsed URI would avoid all of them.

## Draft F: Dates from 5 to 14 October 1582 are rejected

`DTEND:15821010T000000Z` gives `Failed to parse "15821010T000000Z" - invalid
date`, because Ruby's `Date` switches from the Julian to the Gregorian calendar
there.
RFC 5545 uses the Gregorian calendar throughout, which is
`Date.new(1582, 10, 10, Date::GREGORIAN)`.
Dates before that also differ by some days if they are converted to a
`Time`.
