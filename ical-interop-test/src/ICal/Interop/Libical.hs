{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The C library libical.
module ICal.Interop.Libical
  ( libicalImplementation,
    withoutCRLFSplitByFolding,
    withSortedByDay,
  )
where

import qualified Data.ByteString as SB
import qualified Data.CaseInsensitive as CI
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Float (double2Float, float2Double)
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Bytes
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path

libicalImplementation :: Implementation
libicalImplementation =
  Implementation
    { implementationEchoProgram = [relfile|libical-echo|],
      implementationExclusions = libicalExclusions,
      implementationRepairOutput = withSortedByDay . withoutCRLFSplitByFolding
    }

libicalExclusions :: [Exclusion]
libicalExclusions =
  [ -- libical rejects a CONCEPT, LINK or REFID, as it does every property that
    -- it does not know, but RFC 5545 expects an application to parse them.
    --
    -- [RFC 5545 section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
    --
    -- @
    -- Description:  This specification allows other properties registered
    --    with IANA to be specified in any calendar components.  Compliant
    --    applications are expected to be able to parse these other IANA-
    --    registered properties but can ignore them.
    -- @
    exclusion
      "CONCEPT, LINK and REFID"
      ( rejects (inEvent ["CONCEPT;VALUE=URI:https://example.com/a"])
          :| [ rejects (inEvent ["LINK;LINKREL=about;VALUE=URI:https://example.com/a"]),
               rejects (inEvent ["REFID:a"])
             ]
      )
      ( everywhere (const S.empty :: Set Concept -> Set Concept)
          . everywhere (const S.empty :: Set Link -> Set Link)
          . everywhere (const S.empty :: Set ReferenceIdentifier -> Set ReferenceIdentifier)
      ),
    -- libical rejects a RELATED-TO with a URI, and drops the VALUE parameter of
    -- one with a TEXT, which makes its value a UID.
    exclusion
      "RELATED-TO with a URI or a TEXT"
      ( rejects (inEvent ["RELATED-TO;RELTYPE=CONCEPT;VALUE=URI:https://example.com/a"])
          :| [ changes (inEvent ["RELATED-TO;RELTYPE=REFID;VALUE=TEXT:a"])
             ]
      )
      ( withoutRelatives $ \case
          RelativeUID _ -> False
          RelativeURI _ -> True
          RelativeText _ -> True
      ),
    -- libical drops the GAP parameter, which it does not know.
    exclusion
      "GAP"
      (changes (inEvent ["RELATED-TO;RELTYPE=FINISHTOSTART;GAP=P1D:a"]) :| [])
      (everywhere (\relatedTo -> relatedTo {relatedToGap = Nothing})),
    -- libical only accepts the status codes it knows, drops the third level of
    -- a status code, and replaces the description with its own.
    exclusion
      "REQUEST-STATUS"
      ( changes (inEvent ["REQUEST-STATUS:2.0.1;Success"])
          :| [ rejects (inEvent ["REQUEST-STATUS:9.9;Something"])
             ]
      )
      (everywhere (const S.empty :: Set RequestStatus -> Set RequestStatus)),
    -- libical strips the whitespace around values, also around each value in a
    -- list, and rejects empty values, but the grammar allows an empty text.
    -- The link between a TZID and its VTIMEZONE has to survive the change.
    --
    -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
    --
    -- @
    -- text       = *(TSAFE-CHAR / ":" / DQUOTE / ESCAPED-CHAR)
    -- @
    exclusion
      "whitespace around values and empty values"
      ( changes (inEvent ["SUMMARY:  a  "])
          :| [ rejects (inEvent ["SUMMARY:"]),
               changes (inEvent ["CATEGORIES:a ,b"])
             ]
      )
      ( everywhere (\t -> let stripped = withoutSurroundingWhitespace t in if T.null stripped then "empty" else stripped)
          . withPlainTimeZoneIdentifiers (\t -> not (T.null t) && withoutSurroundingWhitespace t == t)
      ),
    -- libical renders the values of CATEGORIES and RESOURCES without the
    -- backslash before a comma or a semicolon, so that a value with a comma
    -- becomes two values.
    -- This can leave a text empty, which the change above then replaces.
    exclusion
      "separators in CATEGORIES and RESOURCES"
      ( changes (inEvent ["CATEGORIES:a\\,b"])
          :| [ changes (inEvent ["RESOURCES:a\\,b"])
             ]
      )
      ( everywhere (\c -> c {categories = NE.map withoutSeparators (categories c)})
          . everywhere (\r -> r {resources = NE.map withoutSeparators (resources r)})
          . everywhere (\(Binary b) -> Binary (if SB.null b then SB.singleton 0 else b))
      ),
    -- libical bounds COUNT by the range of an int, and INTERVAL by the range
    -- of a short, but the grammar bounds neither.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- / ( "COUNT" "=" 1*DIGIT )
    -- / ( "INTERVAL" "=" 1*DIGIT )
    -- @
    exclusion
      "large COUNTs and INTERVALs"
      ( rejects (inEvent ["RRULE:FREQ=DAILY;COUNT=2147483648"])
          :| [ rejects (inEvent ["RRULE:FREQ=DAILY;INTERVAL=32768"])
             ]
      )
      (withIntervalsAndCountsAtMost int16Max int32Max),
    -- libical rejects COUNT=0, but the grammar allows it.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- / ( "COUNT" "=" 1*DIGIT )
    -- @
    exclusion
      "a COUNT of zero"
      (rejects (inEvent ["RRULE:FREQ=DAILY;COUNT=0"]) :| [])
      (everywhere (\(Count c) -> Count (max 1 c))),
    -- libical drops a recurrence rule with an UNTIL in the year 0.
    exclusion
      "an UNTIL in the year 0"
      (changes (inEvent ["RRULE:FREQ=DAILY;UNTIL=00000101T000000Z"]) :| [])
      (everywhere (withoutYearZero :: Until -> Until)),
    -- libical takes an unquoted TZID parameter value up to the last colon of
    -- the line, and renders a TZID without quotes when it needs none, so it
    -- breaks a TZID parameter on a value with a colon in it when it parses
    -- its own output.
    exclusion
      "TZID on unknown properties"
      (rendersUnstably (inEvent ["X-A;VALUE=URI;TZID=a:ftp://x"]) :| [])
      (everywhere withoutTimeZoneIdentifierParameter),
    -- libical strips the whitespace around unquoted parameter values.
    exclusion
      "whitespace around parameter values"
      (changes (inEvent ["ATTENDEE;CN= a :mailto:a@example.com"]) :| [])
      ( everywhere stripUnquoted
          . withPlainTimeZoneIdentifiers (\t -> not (T.null t) && withoutSurroundingWhitespace t == t)
      ),
    -- libical takes a backslash in a parameter value as an escape, but
    -- paramtext allows a backslash.
    exclusion
      "backslashes in parameter values"
      (rendersInvalid (inEvent ["ATTENDEE;CN=a\\:mailto:a@example.com"]) :| [])
      ( everywhere withoutBackslashes
          . withPlainTimeZoneIdentifiers (T.all (/= '\\'))
      ),
    -- libical bounds how many values a BYxxx part can have, by fewer than
    -- the grammar allows.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- byseclist   = ( seconds *("," seconds) )
    -- [...]
    -- byminlist   = ( minutes *("," minutes) )
    -- [...]
    -- byhrlist    = ( hour *("," hour) )
    -- [...]
    -- bywdaylist  = ( weekdaynum *("," weekdaynum) )
    -- [...]
    -- bymodaylist = ( monthdaynum *("," monthdaynum) )
    -- [...]
    -- byyrdaylist = ( yeardaynum *("," yeardaynum) )
    -- [...]
    -- bywknolist  = ( weeknum *("," weeknum) )
    -- [...]
    -- bymolist    = ( monthnum *("," monthnum) )
    -- [...]
    -- bysplist    = ( setposday *("," setposday) )
    -- @
    exclusion
      "more BYxxx values than fit"
      (changes (inEvent ["RRULE:FREQ=MONTHLY;BYMONTHDAY=1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,-1"]) :| [])
      ( everywhere
          ( \r ->
              r
                { recurrenceRuleByMonthDay = S.take 31 (recurrenceRuleByMonthDay r),
                  recurrenceRuleByWeekNo = S.take 55 (recurrenceRuleByWeekNo r),
                  recurrenceRuleByYearDay = S.take 385 (recurrenceRuleByYearDay r),
                  recurrenceRuleBySetPos = S.take 385 (recurrenceRuleBySetPos r)
                }
          )
      ),
    -- libical renders a GEO with six decimals.
    exclusion
      "more than six decimals in GEO"
      (changes (inEvent ["GEO:1.12345678;2.0"]) :| [])
      (everywhere (\(GeographicPosition lat lon) -> GeographicPosition (roundToMicro lat) (roundToMicro lon))),
    -- libical renders a GEO into 80 bytes, and cuts off what does not fit, but
    -- the grammar bounds neither number.
    --
    -- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
    --
    -- @
    -- geovalue   = float ";" float
    -- @
    --
    -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
    --
    -- @
    -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
    -- @
    exclusion
      "long GEO numbers"
      (changes (inEvent ["GEO:-33.126162;10000000000000000000000000000000000000000000000000000000000000000000000.0"]) :| [])
      (everywhere (withGeographicPositionsBetween 0 1e59)),
    -- libical reads at most ten digits of each number of a duration, into an
    -- int, but the grammar bounds neither.
    --
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- dur-week   = 1*DIGIT "W"
    -- dur-hour   = 1*DIGIT "H" [dur-minute]
    -- dur-minute = 1*DIGIT "M" [dur-second]
    -- dur-second = 1*DIGIT "S"
    -- dur-day    = 1*DIGIT "D"
    -- @
    exclusion
      "large numbers in durations"
      (changes (inEvent ["DURATION:P4294967295D"]) :| [])
      (everywhere (withDurationNumbersAtMost int32Max int32Max)),
    -- libical quotes a parameter with multiple values as one value.
    exclusion
      "more than one value of a parameter"
      ( changes (inEvent ["ATTENDEE;DELEGATED-FROM=\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"])
          :| [ changes (inEvent ["ATTENDEE;DELEGATED-TO=\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"]),
               changes (inEvent ["ATTENDEE;MEMBER=\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"]),
               rendersInvalid (inEvent ["IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL:https://example.com/a.png"]),
               rendersInvalid (inEvent ["CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://example.com/a"])
             ]
      )
      ( everywhere withOneCalendarAddressPerParameter
          . withOneDisplayAndFeature
      ),
    -- libical renders a duration of hours and seconds without minutes, such
    -- as PT1H1S, which the grammar does not allow.
    --
    -- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
    --
    -- @
    -- dur-time   = "T" (dur-hour / dur-minute / dur-second)
    -- dur-week   = 1*DIGIT "W"
    -- dur-hour   = 1*DIGIT "H" [dur-minute]
    -- dur-minute = 1*DIGIT "M" [dur-second]
    -- dur-second = 1*DIGIT "S"
    -- @
    exclusion
      "hours and seconds without minutes"
      (rendersInvalid (inEvent ["DURATION:PT1H0M1S"]) :| [])
      (everywhere withoutHoursAndSecondsOnly),
    -- libical rejects a property that it does not know unless its name starts
    -- with an upper case "X-", but names are case-insensitive and RFC 5545
    -- expects an application to parse an IANA property that it does not know.
    --
    -- [RFC 5545 section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- All names of properties, property parameters, enumerated property
    -- values and property parameter values are case-insensitive.  However,
    -- all other property values are case-sensitive, unless otherwise
    -- stated.
    -- @
    --
    -- [RFC 5545 section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
    --
    -- @
    -- Description:  This specification allows other properties registered
    --    with IANA to be specified in any calendar components.  Compliant
    --    applications are expected to be able to parse these other IANA-
    --    registered properties but can ignore them.
    -- @
    exclusion
      "names of unknown properties without X-"
      ( rejects (inEvent ["DRESSCODE:casual"])
          :| [ rejects (inEvent ["x-foo:a"])
             ]
      )
      (everywhere xNamedOtherProperties),
    -- libical renders a property that it does not know without a VALUE of
    -- TIME or of a value type that it does not know, which makes its value
    -- TEXT.
    exclusion
      "unknown properties of type TIME and unknown types"
      ( changes (inEvent ["X-A;VALUE=TIME:010203"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=X-FOO:a;b"]),
               changes (inEvent ["X-A;VALUE=UID:a"]),
               changes (inEvent ["X-A;VALUE=XML-REFERENCE:https://example.com/a#b"])
             ]
      )
      (everywhere (withoutOtherPropertiesOfType (\t -> t `elem` [ValueDataTypeTime, ValueDataTypeUID, ValueDataTypeXMLReference] || isValueDataTypeOther t))),
    -- libical holds a FLOAT as a single-precision float, and renders it with
    -- six decimals, but the grammar bounds neither its precision nor its
    -- magnitude.
    -- It also cuts off a rendered FLOAT after 39 characters.
    --
    -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
    --
    -- @
    -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
    -- @
    exclusion
      "FLOATs that are not single-precision"
      ( changes (inEvent ["X-A;VALUE=FLOAT:16777217"])
          :| [ changes (inEvent ["X-A;VALUE=FLOAT:0.0000001"]),
               rendersInvalid (inEvent ["X-A;VALUE=FLOAT:-2500000000000000000000000000000000000.0"])
             ]
      )
      (everywhere (\(FloatingPoint d) -> FloatingPoint (libicalFloat d))),
    -- libical quotes the values of a parameter that it does not know as one
    -- value.
    exclusion
      "more than one value of an unknown parameter"
      (changes (inEvent ["X-A;X-P=a,b:c"]) :| [])
      withOneValuePerOtherParameter
  ]

withoutSeparators :: Text -> Text
withoutSeparators = T.filter (`notElem` [',', ';'])

-- | Like libical, which holds a FLOAT as a C float and renders it with
-- @printf("%f")@ into 39 characters, beyond which a FLOAT becomes zero here.
libicalFloat :: Double -> Double
libicalFloat d =
  let single = double2Float d
   in if abs single >= 1e30 then 0 else roundToMicro (float2Double single)

withoutTimeZoneIdentifierParameter :: OtherProperty -> OtherProperty
withoutTimeZoneIdentifierParameter p =
  p {otherPropertyParameters = M.delete (parameterName (Proxy :: Proxy TimeZoneIdentifierParam)) (otherPropertyParameters p)}

stripUnquoted :: ParamValue -> ParamValue
stripUnquoted = \case
  ParamValueUnquoted ci -> ParamValueUnquoted (CI.map withoutSurroundingWhitespace ci)
  ParamValueQuoted t -> ParamValueQuoted (if haveToQuoteText t then t else withoutSurroundingWhitespace t)

-- | libical folds a line between its CR and LF when the rest of the line,
-- with its CRLF, is exactly 75 octets without a semicolon, colon or space.
-- It then renders "\r\r\n \n" where "\r\n" was meant.
withoutCRLFSplitByFolding :: SB.ByteString -> SB.ByteString
withoutCRLFSplitByFolding output =
  let (before, rest) = SB.breakSubstring "\r\r\n \n" output
   in if SB.null rest
        then before
        else SB.concat [before, "\r\n", withoutCRLFSplitByFolding (SB.drop 5 rest)]

-- | libical renders the BYDAY entries of one weekday in an order that changes
-- each time it parses and renders them again, but the order carries no
-- meaning.
-- This unfolds the lines, to find every BYDAY entry.
withSortedByDay :: SB.ByteString -> SB.ByteString
withSortedByDay output =
  let unfolded = replaceAll "\r\n\t" "" (replaceAll "\r\n " "" output)
      sortByDay :: SB.ByteString -> SB.ByteString
      sortByDay part = case SB.stripPrefix "BYDAY=" part of
        Just byDays -> SB.concat ["BYDAY=", SB.intercalate "," (sort (splitOn "," byDays))]
        Nothing -> part
      sortLine :: SB.ByteString -> SB.ByteString
      sortLine line =
        if any (`SB.isPrefixOf` line) ["RRULE:", "EXRULE:"]
          -- A property that libical does not know renders its VALUE first.
          || any (`SB.isInfixOf` line) [";VALUE=RECUR:", ";VALUE=RECUR;"]
          then SB.intercalate ";" (map sortByDay (splitOn ";" line))
          else line
   in SB.intercalate "\r\n" (map sortLine (splitOn "\r\n" unfolded))

int16Max :: Word
int16Max = 2 ^ (15 :: Int) - 1
