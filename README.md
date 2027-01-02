# ICal

[![NixCI](https://staging.nix-ci.com/badge/gh:NorfairKing:ical)](https://staging.nix-ci.com/gh:NorfairKing:ical)

An implementation of:

* [RCF5545: Internet Calendaring and Scheduling Core Object Specification (iCalendar)](https://tools.ietf.org/html/rfc5545)
* [RFC6868: Parameter Value Encoding in iCalendar and vCard](https://datatracker.ietf.org/doc/html/rfc6868)
* [RFC7986: New Properties for iCalendar](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10).
* [RFC9253: Support for iCalendar Relationships](https://datatracker.ietf.org/doc/html/rfc9253)

## Status

This library now covers all of `RFC 5545`, `RFC 7986` and `RFC 9253`.
It also covers the parts of `RFC 10051` that change `STATUS` and `DURATION` in a `VTODO`.

It's already being used in production at https://smos.online and https://social-dance.today.

## Goals

* Strict RFC Compliance
* Being able to deal with some of other implementors' failures to comply with the spec

Values have exact representations internally, ical renders only valid iCalendar, and it parses invalid iCalendar by fixing it, with a fixable error that strict parsing refuses.

## Interoperability tests

`ical-interop-test` renders generated calendars, has other implementations
parse them and render them back, and tests that the result means the calendar
it started with.
Each implementation is an echo program in
`ical-interop-test/interop-packages/<language>/<library>`, which the nix
development shell puts on the `PATH`.
The programs follow the protocol that `ICal.Interop` documents.

Each implementation has bugs of its own.
Its module, `ICal.Interop.<Implementation>`, changes the generated calendars
to avoid them, with an `Exclusion` per bug.
Each exclusion holds examples that trigger the bug, and states what goes wrong
with each of them.
The tests fail when anything else happens to an example without the exclusion,
so that we remove the exclusion once the bug is fixed.

Run them with:

```
nix develop
cabal test ical-interop-test
```

Other seeds than the default find other bugs:

```
cabal test ical-interop-test --test-options="--seed 3"
```

The tests also parse the example calendars in the repositories of these
implementations, and have each implementation round-trip the valid ones.
The files in `ical-interop-test/test_resources/example-calendars` list what does
not work, because many examples are invalid on purpose and the implementations
have bugs:

- `parsing` has the calendars that we fix or reject, with the first reason.
- `round-trips` has the calendars that an implementation does not round-trip,
  with what goes wrong.

After a change, update them and review the difference:

```
cabal test ical-interop-test --test-options="--golden-reset ExampleCalendars"
```

### Recurrence

For the implementations that can expand recurrence rules, the tests also
compare the recurrence sets of generated rules with those that
`ical-recurrence` computes, and the UTC times of starts in generated time zones.
The programs for this follow the protocol that `ICal.Interop.Recurrence`
documents, and `ICal.Interop.Recurrence.<Implementation>` has the exclusions.

## Implementation checklist

Where a specification contradicts itself and no erratum says so yet, a comment that starts with `Needs an erratum` says what we follow, next to the code or the test that does.
It links to the issue about the erratum, and to the erratum itself instead of "not submitted yet" once that exists.

### RFC 5545

- [x] 1.  Introduction
- [x] 2.  Basic Grammar and Conventions
  - [x] 2.1.  Formatting Conventions
  - [x] 2.2.  Related Memos
- [x] 3.  iCalendar Object Specification
  - [x] 3.1.  Content Lines
    - [x] 3.1.1.  List and Field Separators
    - [x] 3.1.2.  Multiple Values
    - [x] 3.1.3.  Binary Content
    - [x] 3.1.4.  Character Set
  - [x] 3.2.  Property Parameters
    - [x] 3.2.1.  Alternate Text Representation
    - [x] 3.2.2.  Common Name
    - [x] 3.2.3.  Calendar User Type
    - [x] 3.2.4.  Delegators
    - [x] 3.2.5.  Delegatees
    - [x] 3.2.6.  Directory Entry Reference
    - [x] 3.2.7.  Inline Encoding
    - [x] 3.2.8.  Format Type
    - [x] 3.2.9.  Free/Busy Time Type
    - [x] 3.2.10. Language
    - [x] 3.2.11. Group or List Membership
    - [x] 3.2.12. Participation Status
    - [x] 3.2.13. Recurrence Identifier Range
    - [x] 3.2.14. Alarm Trigger Relationship
    - [x] 3.2.15. Relationship Type
    - [x] 3.2.16. Participation Role
    - [x] 3.2.17. RSVP Expectation
    - [x] 3.2.18. Sent By
    - [x] 3.2.19. Time Zone Identifier
    - [x] 3.2.20. Value Data Types
  - [x] 3.3.  Property Value Data Types
    - [x] 3.3.1.  Binary
    - [x] 3.3.2.  Boolean
    - [x] 3.3.3.  Calendar User Address
    - [x] 3.3.4.  Date
    - [x] 3.3.5.  Date-Time
    - [x] 3.3.6.  Duration
    - [x] 3.3.7.  Float
    - [x] 3.3.8.  Integer
    - [x] 3.3.9.  Period of Time
    - [x] 3.3.10. Recurrence Rule
    - [x] 3.3.11. Text
    - [x] 3.3.12. Time
    - [x] 3.3.13. URI
    - [x] 3.3.14. UTC Offset
  - [x] 3.4.  iCalendar Object
  - [x] 3.5.  Property
  - [x] 3.6.  Calendar Components
    - [x] 3.6.1.  Event Component
    - [x] 3.6.2.  To-Do Component
    - [x] 3.6.3.  Journal Component
    - [x] 3.6.4.  Free/Busy Component
    - [x] 3.6.5.  Time Zone Component
    - [x] 3.6.6.  Alarm Component
  - [x] 3.7.  Calendar Properties
    - [x] 3.7.1.  Calendar Scale
    - [x] 3.7.2.  Method
    - [x] 3.7.3.  Product Identifier
    - [x] 3.7.4.  Version
  - [x] 3.8.  Component Properties
    - [x] 3.8.1.  Descriptive Component Properties
      - [x] 3.8.1.1.  Attachment
      - [x] 3.8.1.2.  Categories
      - [x] 3.8.1.3.  Classification
      - [x] 3.8.1.4.  Comment
      - [x] 3.8.1.5.  Description
      - [x] 3.8.1.6.  Geographic Position
      - [x] 3.8.1.7.  Location
      - [x] 3.8.1.8.  Percent Complete
      - [x] 3.8.1.9.  Priority
      - [x] 3.8.1.10. Resources
      - [x] 3.8.1.11. Status
      - [x] 3.8.1.12. Summary
    - [x] 3.8.2.  Date and Time Component Properties
      - [x] 3.8.2.1.  Date-Time Completed
      - [x] 3.8.2.2.  Date-Time End
      - [x] 3.8.2.3.  Date-Time Due
      - [x] 3.8.2.4.  Date-Time Start
      - [x] 3.8.2.5.  Duration
      - [x] 3.8.2.6.  Free/Busy Time
      - [x] 3.8.2.7.  Time Transparency
    - [x] 3.8.3.  Time Zone Component Properties
      - [x] 3.8.3.1.  Time Zone Identifier
      - [x] 3.8.3.2.  Time Zone Name
      - [x] 3.8.3.3.  Time Zone Offset From
      - [x] 3.8.3.4.  Time Zone Offset To
      - [x] 3.8.3.5.  Time Zone URL
    - [x] 3.8.4.  Relationship Component Properties
      - [x] 3.8.4.1.  Attendee
      - [x] 3.8.4.2.  Contact
      - [x] 3.8.4.3.  Organizer
      - [x] 3.8.4.4.  Recurrence ID
      - [x] 3.8.4.5.  Related To
      - [x] 3.8.4.6.  Uniform Resource Locator
      - [x] 3.8.4.7.  Unique Identifier
    - [x] 3.8.5.  Recurrence Component Properties
      - [x] 3.8.5.1.  Exception Date-Times
      - [x] 3.8.5.2.  Recurrence Date-Times
      - [x] 3.8.5.3.  Recurrence Rule
    - [x] 3.8.6.  Alarm Component Properties
      - [x] 3.8.6.1.  Action
      - [x] 3.8.6.2.  Repeat Count
      - [x] 3.8.6.3.  Trigger
    - [x] 3.8.7.  Change Management Component Properties
      - [x] 3.8.7.1.  Date-Time Created
      - [x] 3.8.7.2.  Date-Time Stamp
      - [x] 3.8.7.3.  Last Modified
      - [x] 3.8.7.4.  Sequence Number
    - [x] 3.8.8.  Miscellaneous Component Properties
      - [x] 3.8.8.1.  IANA Properties
      - [x] 3.8.8.2.  Non-Standard Properties
      - [x] 3.8.8.3.  Request Status
- [x] 4.  iCalendar Object Examples
- [x] 5.  Recommended Practices
- [x] 6.  Internationalization Considerations
- [x] 7.  Security Considerations
- [x] 8.  IANA Considerations
  - [x] 8.1.  iCalendar Media Type Registration
  - [x] 8.2.  New iCalendar Elements Registration
    - [x] 8.2.1.  iCalendar Elements Registration Procedure
    - [x] 8.2.2.  Registration Template for Components
    - [x] 8.2.3.  Registration Template for Properties
    - [x] 8.2.4.  Registration Template for Parameters
    - [x] 8.2.5.  Registration Template for Value Data Types
    - [x] 8.2.6.  Registration Template for Values
  - [x] 8.3.  Initial iCalendar Elements Registries
    - [x] 8.3.1.  Components Registry
    - [x] 8.3.2.  Properties Registry
    - [x] 8.3.3.  Parameters Registry
    - [x] 8.3.4.  Value Data Types Registry
    - [x] 8.3.5.  Calendar User Types Registry
    - [x] 8.3.6.  Free/Busy Time Types Registry
    - [x] 8.3.7.  Participation Statuses Registry
    - [x] 8.3.8.  Relationship Types Registry
    - [x] 8.3.9.  Participation Roles Registry
    - [x] 8.3.10. Actions Registry
    - [x] 8.3.11. Classifications Registry
    - [x] 8.3.12. Methods Registry
- [x] 9.  Acknowledgments
- [x] 10. References
  - [x] 10.1. Normative References
  - [x] 10.2. Informative References
- [x] Appendix A.  Differences from RFC 2445
  - [x] A.1.  New Restrictions
  - [x] A.2.  Restrictions Removed
  - [x] A.3.  Deprecated Features

#### [Errata](https://www.rfc-editor.org/errata/rfc5545)


- [x] [1911](https://www.rfc-editor.org/errata/eid1911)
- [x] [1913](https://www.rfc-editor.org/errata/eid1913)
- [x] [1916](https://www.rfc-editor.org/errata/eid1916)
- [x] [4271](https://www.rfc-editor.org/errata/eid4271)
- [x] [2677](https://www.rfc-editor.org/errata/eid2677)
- [x] [3740](https://www.rfc-editor.org/errata/eid3740)
- [x] [3779](https://www.rfc-editor.org/errata/eid3779)
- [x] [3883](https://www.rfc-editor.org/errata/eid3883)
- [x] [4149](https://www.rfc-editor.org/errata/eid4149)
- [x] [2497](https://www.rfc-editor.org/errata/eid2497)
- [x] [2038](https://www.rfc-editor.org/errata/eid2038)
- [x] [2039](https://www.rfc-editor.org/errata/eid2039)
- [x] [2516](https://www.rfc-editor.org/errata/eid2516)
- [x] [2527](https://www.rfc-editor.org/errata/eid2527)
- [x] [3747](https://www.rfc-editor.org/errata/eid3747)
- [x] [4414](https://www.rfc-editor.org/errata/eid4414)
- [x] [7691 (Found while writing this library!)](https://www.rfc-editor.org/errata/eid7691)

- [x] [5794](https://www.rfc-editor.org/errata/eid5794)
- [x] [5214 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid5214)
- [x] [5215 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid5215)
- [x] [5505](https://www.rfc-editor.org/errata/eid5505)
- [x] [5602](https://www.rfc-editor.org/errata/eid5602)
- [x] [5920 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid5920)
- [x] [6212 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid6212)
- [x] [6109](https://www.rfc-editor.org/errata/eid6109)
- [x] [6316 (Deliberately not followed, because existing calendars do not)](https://www.rfc-editor.org/errata/eid6316)
- [x] [7332](https://www.rfc-editor.org/errata/eid7332)
- [x] [7945](https://www.rfc-editor.org/errata/eid7945)
- [x] [2495](https://www.rfc-editor.org/errata/eid2495)
- [x] [4626](https://www.rfc-editor.org/errata/eid4626)
- [x] [3038](https://www.rfc-editor.org/errata/eid3038)
- [x] [8398 (Only reported, but followed, because the definition of `EXDATE` agrees)](https://www.rfc-editor.org/errata/eid8398)
- [x] [2676 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid2676)
- [x] [3405 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid3405)
- [x] [3457 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid3457)
- [x] [4150 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid4150)
- [x] [4606 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid4606)
- [x] [5082 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid5082)
- [x] [5872 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid5872)

These still need an erratum:

- [ ] [#234 (The value type of `VERSION`)](https://github.com/NorfairKing/ical/issues/234)
- [ ] [#235 (The `TZID` parameter of `TRIGGER`)](https://github.com/NorfairKing/ical/issues/235)
- [ ] [#236 (The grammar of `ATTACH`)](https://github.com/NorfairKing/ical/issues/236)
- [ ] [#237 (`DTSTART` in a `VJOURNAL`)](https://github.com/NorfairKing/ical/issues/237)
- [ ] [#238 (The value type of `REQUEST-STATUS`)](https://github.com/NorfairKing/ical/issues/238)
- [ ] [#239 (The parameters of non-standard properties)](https://github.com/NorfairKing/ical/issues/239)
- [ ] [#240 (The case of letters in values)](https://github.com/NorfairKing/ical/issues/240)
- [ ] [#241 (Calendar properties after a component)](https://github.com/NorfairKing/ical/issues/241)
- [ ] [#242 (The definition of `BASE64`)](https://github.com/NorfairKing/ical/issues/242)
- [ ] [#255 (`COUNT=0`)](https://github.com/NorfairKing/ical/issues/255)
- [ ] [#305 (Properties after an alarm)](https://github.com/NorfairKing/ical/issues/305)

### RFC 6868

- [x] 1. Introduction
- [x] 2. Conventions Used in This Document
- [ ] 3. Parameter Value Encoding Scheme
    - [x] 3.1. iCalendar Example
    - [ ] 3.2. vCard Example
- [x] 4. Security Considerations
- [x] 5. Acknowledgments
- [x] 6. Normative References
- [x] Appendix A. Choice of Quoting Mechanism

#### [Errata](https://www.rfc-editor.org/errata/rfc6868)

- [x] [4383](https://www.rfc-editor.org/errata/eid4383)
- [x] [4374 (Deliberately not followed, because it would break the round trip of ^n)](https://www.rfc-editor.org/errata/eid4374)

### RFC 7986

- [x] 1. Introduction
- [x] 2. Conventions Used in This Document
- [x] 3. Backwards-Compatible Extension Properties
- [x] 4. Modifications to Calendar Components
- [x] 5. Properties
   - [x] 5.1. NAME Property
   - [x] 5.2. DESCRIPTION Property
   - [x] 5.3. UID Property
   - [x] 5.4. LAST-MODIFIED Property
   - [x] 5.5. URL Property
   - [x] 5.6. CATEGORIES Property
   - [x] 5.7. REFRESH-INTERVAL Property
   - [x] 5.8. SOURCE Property
   - [x] 5.9. COLOR Property
   - [x] 5.10. IMAGE Property
   - [x] 5.11. CONFERENCE Property
- [x] 6. Property Parameters
   - [x] 6.1. DISPLAY Property Parameter
   - [x] 6.2. EMAIL Property Parameter
   - [x] 6.3. FEATURE Property Parameter
   - [x] 6.4. LABEL Property Parameter
- [x] 7. Security Considerations
- [x] 8. Privacy Considerations
- [x] 9. IANA Considerations
   - [x] 9.1. Property Registrations
   - [x] 9.2. Parameter Registrations
   - [x] 9.3. Property Parameter Value Registries
- [x] 10. References
   - [x] 10.1. Normative References
   - [x] 10.2. Informative References

#### [Errata](https://www.rfc-editor.org/errata/rfc7986)

- [x] [5449 (Rejected, so there is nothing to implement)](https://www.rfc-editor.org/errata/eid5449)

These still need an erratum:

- [ ] [#243 (The example of `LABEL`)](https://github.com/NorfairKing/ical/issues/243)
- [ ] [#244 (The `VALUE` parameter of `SOURCE`)](https://github.com/NorfairKing/ical/issues/244)
- [ ] [#245 (The order of the parameters of `IMAGE`)](https://github.com/NorfairKing/ical/issues/245)
- [ ] [#246 (The grammar that adds properties to components)](https://github.com/NorfairKing/ical/issues/246)
- [ ] [#247 (The lists of property parameters)](https://github.com/NorfairKing/ical/issues/247)

### RFC 9253

- [x] 1. Introduction
   - [x] 1.1. Structured iCalendar Relationships
   - [x] 1.2. Grouped iCalendar Relationships
   - [x] 1.3. Concept Relationships
   - [x] 1.4. Linked Relationships
   - [x] 1.5. Caching and Offline Use
   - [x] 1.6. Conventions Used in This Document
- [x] 2. LINK Property Reference Types
- [x] 3. Link Relation Types
- [x] 4. New Temporal RELTYPE Parameter Values
- [x] 5. Additional New RELTYPE Parameter Values
- [x] 6. New Property Parameters
   - [x] 6.1. Link Relation
   - [x] 6.2. Gap
- [x] 7. New Value Data Types
- [x] 8. New Properties
   - [x] 8.1. Concept
   - [x] 8.2. Link (More than one `LINKREL` is allowed, as in the grammar)
   - [x] 8.3. Refid
- [x] 9. Updates to RFC 5545
   - [x] 9.1. RELATED-TO (The default value type is `UID`, as in the text, although a comment in the grammar says `TEXT`)
- [x] 10. Security Considerations
- [x] 11. IANA Considerations
   - [x] 11.1. iCalendar Property Registrations
   - [x] 11.2. iCalendar Property Parameter Registrations
   - [x] 11.3. iCalendar Value Data Type Registrations
   - [x] 11.4. iCalendar RELTYPE Value Registrations
- [x] 12. References
   - [x] 12.1. Normative References
   - [x] 12.2. Informative References
- [x] Acknowledgements

#### [Errata](https://www.rfc-editor.org/errata/rfc9253)

- [x] [8156 (Only reported, but followed, because the examples and other implementations do)](https://www.rfc-editor.org/errata/eid8156)
- [x] [8157 (Only reported. Both the original and the corrected example are accepted)](https://www.rfc-editor.org/errata/eid8157)

These still need an erratum:

- [ ] [#248 (The default value type of `RELATED-TO`)](https://github.com/NorfairKing/ical/issues/248)
- [ ] [#249 (The `XML-REFERENCE` example)](https://github.com/NorfairKing/ical/issues/249)
- [ ] [#250 (The names and lists of property parameters)](https://github.com/NorfairKing/ical/issues/250)

### [RFC 10051](https://www.rfc-editor.org/rfc/rfc10051)

Only the changes to what RFC 5545 allows are implemented.

- [ ] 9. New Parameter Values
   - [ ] 9.1. Redefined VTODO Participant Status (`PARTSTAT=FAILED` is kept as a `ParticipationStatusOther`)
- [ ] 10. New Properties
   - [ ] 10.1. Estimated Duration (Kept as another property, without a type of its own)
   - [ ] 10.2. Reason (Only for a `VSTATUS` or a `PARTICIPANT`, which ical does not support)
   - [ ] 10.3. Substate (Only for a `VSTATUS`)
   - [ ] 10.4. Task Mode (Kept as another property, without a type of its own)
- [x] 11. Property Extensions and Clarifications
   - [x] 11.1. Updated DURATION Property Definition for VTODO
   - [x] 11.2. Redefined STATUS Property
- [ ] 12. New Components
   - [ ] 12.1. Status Component (Left out by parsing, as every unknown component)
- [ ] 13. CalDAV Support for Task Mode (Not part of a data format library)

### RFC 5546 and RFC 6638

Not implemented, but their examples of a `VFREEBUSY` contradict RFC 5545.

#### Errata ([RFC 5546](https://www.rfc-editor.org/errata/rfc5546), [RFC 6638](https://www.rfc-editor.org/errata/rfc6638))

These still need an erratum:

- [ ] [#185 (The busy time examples)](https://github.com/NorfairKing/ical/issues/185)
