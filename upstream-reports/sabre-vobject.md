# sabre/vobject (#70)

Tried out with 4.6.1 and with the `master` branch of 2026-12-30.
All of these are still there on `master`.

| Entry | State |
| --- | --- |
| 4, 5 | A pull request is open, for commas: [#789](https://github.com/sabre-io/vobject/pull/789). The semicolon in entry 5 is not part of it. |
| 6 | A pull request is open: [#796](https://github.com/sabre-io/vobject/pull/796) |
| 1, 2 | Draft A |
| 7, 8 | Draft B |
| 9 | Draft C |
| 10 | Draft D |
| 3 | Draft E |
| 11 | Not worth a report, it is a limit |

## Draft A: Small and large FLOAT values are written with an exponent

`GEO:1;0.00001` comes back as `GEO:1;1.0E-5`, and `X-A;VALUE=FLOAT:0.00001` as
`X-A;VALUE=FLOAT:1.0E-5`.
Section 3.3.7 of RFC 5545 has no exponent in a FLOAT:
`float = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]`.

`FloatValue::setRawMimeDirValue` casts to `float`, and `getRawMimeDirValue` joins
the floats as strings.

## Draft B: Some values of a parameter with several values are dropped

| Input | Output |
| --- | --- |
| `X-A;X-P=a,a,b:c` | `X-A;X-P=a,b:c` |
| `X-A;X-P=a,"":c` | `X-A;X-P=a:c` |

`a,b,a` and `a,,b` come back unchanged.

## Draft C: A parameter with a quoted empty value becomes the value of TYPE

`X-A;PS="":x` comes back as `X-A;TYPE=PS:x`.
It is taken for a parameter without a name, as in vCard 2.1, though it has one and
this is an iCalendar object.
`X-A;PS=:x` comes back unchanged.

## Draft D: N and ADR have their vCard structure in iCalendar objects

`N:a` in a VEVENT comes back as `N:a;;;;`.
iCalendar does not define `N` or `ADR`, so in a calendar they are unknown
`iana-prop`s, whose default type is TEXT (RFC 5545, section 3.8.8.2).

## Draft E: FMTTYPE=image/svg+xml is written with quotes

`ATTACH;FMTTYPE=image/svg+xml:https://example.com/a` comes back with
`FMTTYPE="image/svg+xml"`.
`Parameter::serialize` quotes a value with a `+`.
The grammar of FMTTYPE in RFC 5545, section 3.2.8, has no quotes, so a strict
parser can reject this.
