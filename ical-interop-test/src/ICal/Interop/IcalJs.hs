{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The JavaScript library ical.js.
module ICal.Interop.IcalJs
  ( icalJsImplementation,
  )
where

import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Text as T
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path

icalJsImplementation :: Implementation
icalJsImplementation =
  Implementation
    { implementationEchoProgram = [relfile|icaljs-echo|],
      implementationExclusions = icalJsExclusions,
      implementationRepairOutput = withFinalCRLF
    }

icalJsExclusions :: [Exclusion]
icalJsExclusions =
  [ -- ical.js escapes the semicolon between two versions, as if it were in a
    -- TEXT.
    exclusion
      "two versions"
      (rendersInvalid (T.replace "VERSION:2.0" "VERSION:1.0;2.0" (inEvent [])) :| [])
      withoutMinimumVersion,
    -- ical.js keeps only the first of the values of a property that it does not
    -- know, for these value types, and mixes periods with an end into one.
    exclusion
      "more than one value of an unknown property"
      ( changes (inEvent ["X-A;VALUE=DATE:20200101,20200102"])
          :| [ changes (inEvent ["X-A;VALUE=DATE-TIME:20200101T000000Z,20200102T000000Z"]),
               changes (inEvent ["X-A;VALUE=FLOAT:1.5,2.5"]),
               changes (inEvent ["X-A;VALUE=INTEGER:1,2"]),
               rendersInvalid (inEvent ["X-A;VALUE=PERIOD:20200101T000000Z/20200101T010000Z,20200102T000000Z/20200102T010000Z"]),
               changes (inEvent ["X-A;VALUE=TIME:100000,110000"])
             ]
      )
      (everywhere (\value -> withOneValuePerOtherProperty (const (not (icalJsKeepsList value))) value)),
    -- ical.js keeps only the last LINKREL of a property, but the grammar allows more
    -- than one.
    --
    -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- 1*(";" linkrelparam)
    -- @
    exclusion
      "more than one LINKREL"
      (changes (inEvent ["LINK;LINKREL=\"https://example.com/a\";LINKREL=\"https://example.com/b\";VALUE=URI:https://example.com/c"]) :| [])
      withOneLinkRelation,
    -- ical.js keeps only the last occurrence of a parameter that is repeated,
    -- but the grammar allows more than one.
    --
    -- [RFC 5545 section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
    --
    -- @
    -- x-prop = x-name *(";" icalparameter) ":" value CRLF
    -- @
    exclusion
      "repeated parameters of unknown properties"
      (changes (inEvent ["X-A;X-P=a;X-P=b:c"]) :| [])
      withOneOccurrencePerOtherParameter,
    -- ical.js keeps only the last occurrence of a repeated EMAIL, but no
    -- grammar limits how often it occurs.
    --
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- emailparam = "EMAIL" "=" param-value
    -- @
    exclusion
      "more than one EMAIL"
      (changes (inEvent ["ATTENDEE;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"]) :| [changes (inEvent ["ORGANIZER;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"])])
      withOneEmailPerCalendarUser,
    -- ical.js drops the VALUE parameter of a RELATED-TO with a TEXT, which
    -- makes its value a UID.
    exclusion
      "RELATED-TO with a TEXT"
      (changes (inEvent ["RELATED-TO;RELTYPE=REFID;VALUE=TEXT:a"]) :| [])
      ( withoutRelatives $ \case
          RelativeUID _ -> False
          RelativeURI _ -> False
          RelativeText _ -> True
      ),
    -- ical.js takes the values of a parameter that it does not know as one
    -- value if one of them is empty, and keeps only the first of them if they
    -- are quoted.
    exclusion
      "more than one value of an unknown parameter"
      ( changes (inEvent ["X-A;X-P=a,,b:c"])
          :| [ changes (inEvent ["X-A;X-P=\"a\",\"b\":c"])
             ]
      )
      withOneValuePerOtherParameter,
    -- ical.js takes an escaped backslash at the end of a value in a list,
    -- followed by the comma that separates it from the next one, as a
    -- backslash and an escaped comma.
    -- It does the same with the semicolon after the description of a
    -- REQUEST-STATUS.
    exclusion
      "escaped backslashes before separators"
      ( changes (inEvent ["CATEGORIES:a\\\\,b"])
          :| [ changes (inEvent ["RESOURCES:a\\\\,b"]),
               changes (inEvent ["REQUEST-STATUS:2.0;a\\\\;b"])
             ]
      )
      withoutBackslashesBeforeSeparators,
    -- ical.js parses a parameter with multiple quoted values, such as
    -- DELEGATED-FROM="mailto:a","mailto:b", into a broken property value.
    exclusion
      "more than one quoted value of a parameter"
      ( rendersInvalid (inEvent ["ATTENDEE;DELEGATED-FROM=\"mailto:a\",\"mailto:b\":mailto:c@example.com"])
          :| [ rendersInvalid (inEvent ["ATTENDEE;DELEGATED-TO=\"mailto:a\",\"mailto:b\":mailto:c@example.com"]),
               rendersInvalid (inEvent ["ATTENDEE;MEMBER=\"mailto:a\",\"mailto:b\":mailto:c@example.com"])
             ]
      )
      (everywhere withOneCalendarAddressPerParameter),
    -- ical.js quotes a parameter with multiple values as one value.
    exclusion
      "more than one unquoted value of a parameter"
      ( rendersInvalid (inEvent ["IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL:https://example.com/a.png"])
          :| [ rendersInvalid (inEvent ["CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://example.com/a"])
             ]
      )
      withOneDisplayAndFeature,
    -- ical.js holds COUNT and INTERVAL as JavaScript numbers, which lose
    -- precision past 2^53, but the grammar bounds neither.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- / ( "COUNT" "=" 1*DIGIT )
    -- / ( "INTERVAL" "=" 1*DIGIT )
    -- @
    exclusion
      "COUNTs and INTERVALs beyond 2^53"
      ( changes (inEvent ["RRULE:FREQ=DAILY;COUNT=9007199254740993"])
          :| [ changes (inEvent ["RRULE:FREQ=DAILY;INTERVAL=9007199254740993"])
             ]
      )
      (withIntervalsAndCountsAtMost maxSafeInteger maxSafeInteger),
    -- ical.js renders a FLOAT or a GEO number of a magnitude from 1e21 on, or
    -- below 1e-6, with an exponent, which their grammars do not allow.
    exclusion
      "numbers with an exponent"
      ( rendersInvalid (inEvent ["X-A;VALUE=FLOAT:0.0000001"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=FLOAT:1000000000000000000000.0"]),
               rendersInvalid (inEvent ["GEO:1;0.0000001"])
             ]
      )
      ( everywhere (withFloatsBetween 1e-6 1e21)
          . everywhere (withGeographicPositionsBetween 1e-6 1e21)
      )
  ]

maxSafeInteger :: Word
maxSafeInteger = 2 ^ (53 :: Int) - 1

-- | ical.js renders a calendar without the CRLF that ends its last line,
-- which RFC 5545 requires of every content line.
--
-- [RFC 5545 section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- The iCalendar object is organized into individual lines of text,
-- called content lines.  Content lines are delimited by a line break,
-- which is a CRLF sequence (CR character followed by LF character).
-- @
withFinalCRLF :: SB.ByteString -> SB.ByteString
withFinalCRLF output =
  if "\r\n" `SB.isSuffixOf` output
    then output
    else SB.concat [output, "\r\n"]

-- | Whether ical.js keeps a list of these values in a property that it does not
-- know, which it does for periods only if none of them has an end.
icalJsKeepsList :: OtherPropertyValue -> Bool
icalJsKeepsList = \case
  OtherPropertyValuePeriod periods ->
    let hasEnd :: Period -> Bool
        hasEnd = \case
          PeriodFloating period -> localPeriodHasEnd period
          PeriodUTC period -> utcPeriodHasEnd period
          PeriodZoned _ period -> localPeriodHasEnd period
        localPeriodHasEnd :: LocalPeriod -> Bool
        localPeriodHasEnd = \case
          LocalPeriodStartEnd _ _ -> True
          LocalPeriodStartDuration _ _ -> False
        utcPeriodHasEnd :: UTCPeriod -> Bool
        utcPeriodHasEnd = \case
          UTCPeriodStartEnd _ _ -> True
          UTCPeriodStartDuration _ _ -> False
     in not (any hasEnd periods)
  OtherPropertyValueDuration _ -> True
  OtherPropertyValueDate _ -> False
  OtherPropertyValueDateTime _ -> False
  OtherPropertyValueFloat _ -> False
  OtherPropertyValueInteger _ -> False
  OtherPropertyValueTime _ -> False
  OtherPropertyValueBinary _ -> True
  OtherPropertyValueBoolean _ -> True
  OtherPropertyValueCalendarAddress _ -> True
  OtherPropertyValueRecur _ -> True
  OtherPropertyValueText _ -> True
  OtherPropertyValueURI _ -> True
  OtherPropertyValueUTCOffset _ -> True
  OtherPropertyValueUID _ -> True
  OtherPropertyValueXMLReference _ -> True
  OtherPropertyValueOther _ _ -> True
