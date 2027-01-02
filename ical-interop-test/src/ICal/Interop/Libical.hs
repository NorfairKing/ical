{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The C library libical.
module ICal.Interop.Libical
  ( libicalImplementation,
  )
where

import qualified Data.ByteString as SB
import qualified Data.CaseInsensitive as CI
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
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path

libicalImplementation :: Implementation
libicalImplementation =
  Implementation
    { implementationEchoProgram = [relfile|libical-echo|],
      implementationExclusions = libicalExclusions,
      implementationRepairOutput = id
    }

libicalExclusions :: [Exclusion]
libicalExclusions =
  [ -- libical drops the VALUE parameter of a RELATED-TO with a TEXT, which makes
    -- its value a UID.
    exclusion
      "RELATED-TO with a TEXT"
      (changes (inEvent ["RELATED-TO;RELTYPE=REFID;VALUE=TEXT:a"]) :| [])
      ( withoutRelatives $ \case
          RelativeUID _ -> False
          RelativeURI _ -> False
          RelativeText _ -> True
      ),
    -- libical renders a GAP that it cannot parse as PT0S, also on a property that
    -- it does not know.
    exclusion
      "GAP on unknown properties"
      (changes (inEvent ["X-A;GAP=P2147483648D:x"]) :| [])
      (everywhere (\p -> p {otherPropertyParameters = M.delete (parameterName (Proxy :: Proxy Gap)) (otherPropertyParameters p)})),
    -- libical only accepts the status codes it knows, drops the third level of
    -- a status code, and replaces the description with its own.
    exclusion
      "REQUEST-STATUS"
      ( changes (inEvent ["REQUEST-STATUS:2.0.1;Success"])
          :| [ rejects (inEvent ["REQUEST-STATUS:9.9;Something"])
             ]
      )
      (everywhere (const S.empty :: Set RequestStatus -> Set RequestStatus)),
    -- libical rejects empty values, but the grammar allows an empty text.
    -- The link between a TZID and its VTIMEZONE has to survive the change.
    --
    -- [section 3.3.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.11)
    --
    -- @
    -- text       = *(TSAFE-CHAR / ":" / DQUOTE / ESCAPED-CHAR)
    -- @
    exclusion
      "empty values"
      (rejects (inEvent ["SUMMARY:"]) :| [])
      ( everywhere (\t -> if T.null t then "empty" else t)
          . withPlainTimeZoneIdentifiers (not . T.null)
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
    -- libical keeps the first 15 characters of each number of a GEO, but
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
      ( changes (inEvent ["GEO:1.12345678901234;2.0"])
          :| [ changes (inEvent ["GEO:2.0;12345678901234567.0"])
             ]
      )
      (everywhere (withGeographicPositionsBetween 0 1e7 . (\(GeographicPosition lat lon) -> GeographicPosition (roundToMicro lat) (roundToMicro lon)))),
    -- libical rejects a duration with a number beyond the range of an int, but
    -- the grammar does not bound them.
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
      (rejects (inEvent ["DURATION:P2147483648D"]) :| [])
      (everywhere (withDurationNumbersAtMost int32Max int32Max)),
    -- libical takes a DISPLAY or a FEATURE for a known value if that starts with
    -- it, such as a "b" for a BADGE, but a client must not display an image with
    -- a DISPLAY that it does not recognize.
    --
    -- [RFC 7986 section 6.1](https://datatracker.ietf.org/doc/html/rfc7986#section-6.1)
    --
    -- @
    -- Servers and clients MUST handle x-name and iana-token values they
    -- don't recognize by not displaying any image at all.
    -- @
    exclusion
      "prefixes of DISPLAY and FEATURE values"
      ( changes (inEvent ["IMAGE;VALUE=URI;DISPLAY=B:https://example.com/a.png"])
          :| [ changes (inEvent ["CONFERENCE;VALUE=URI;FEATURE=A:https://example.com/a"]),
               changes (inEvent ["X-A;DISPLAY=B:x"]),
               changes (inEvent ["X-A;FEATURE=A:x"])
             ]
      )
      ( everywhere
          ( \case
              DisplayBadge -> DisplayBadge
              DisplayGraphic -> DisplayGraphic
              DisplayFullSize -> DisplayFullSize
              DisplayThumbnail -> DisplayThumbnail
              DisplayOther value -> DisplayOther (withoutPrefixOf displayValues value)
          )
          . everywhere
            ( \case
                FeatureAudio -> FeatureAudio
                FeatureChat -> FeatureChat
                FeatureFeed -> FeatureFeed
                FeatureModerator -> FeatureModerator
                FeaturePhone -> FeaturePhone
                FeatureScreen -> FeatureScreen
                FeatureVideo -> FeatureVideo
                FeatureOther value -> FeatureOther (withoutPrefixOf featureValues value)
            )
          . everywhere
            ( \p ->
                p
                  { otherPropertyParameters =
                      M.adjust (NE.map (NE.map (withoutPrefixOf displayValues))) (parameterName (Proxy :: Proxy Display))
                        . M.adjust (NE.map (NE.map (withoutPrefixOf featureValues))) (parameterName (Proxy :: Proxy Feature))
                        $ otherPropertyParameters p
                  }
            )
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
    -- with "X-", but RFC 5545 expects an application to parse an IANA property
    -- that it does not know.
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
      (rejects (inEvent ["DRESSCODE:casual"]) :| [])
      (everywhere xNamedOtherProperties),
    -- libical rejects a component that it does not know unless its name starts
    -- with "X-", but an application is to ignore it.
    -- It does not know VSTATUS.
    --
    -- [RFC 5545 section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    -- Applications MUST ignore
    -- x-comp and iana-comp values they don't recognize.
    -- @
    exclusion
      "names of unknown components without X-"
      ( rejects (inCalendar ["BEGIN:COMP", "X-A:b", "END:COMP"])
          :| [ rejects (inAlarm ["ACTION:AUDIO", "TRIGGER:-PT1H", "BEGIN:COMP", "X-A:b", "END:COMP"]),
               rejects (inEvent ["BEGIN:VSTATUS", "X-A:b", "END:VSTATUS"]),
               rejects (inTodo ["BEGIN:VSTATUS", "X-A:b", "END:VSTATUS"]),
               rejects (inJournal ["BEGIN:VSTATUS", "X-A:b", "END:VSTATUS"]),
               rejects (inFreeBusy ["BEGIN:VSTATUS", "X-A:b", "END:VSTATUS"])
             ]
      )
      ( everywhere (xNamedOtherComponents (S.fromList (map ComponentName ["PARTICIPANT", "VLOCATION", "VRESOURCE"])))
          -- No other name is allowed in these.
          . mapExtensionComponents (M.delete (ComponentName "VSTATUS"))
      ),
    -- libical renders a property that it does not know without a VALUE of
    -- TIME or of a value type that it does not know, which makes its value
    -- TEXT.
    exclusion
      "unknown properties of type TIME and unknown types"
      ( changes (inEvent ["X-A;VALUE=TIME:010203"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=X-FOO:a;b"])
             ]
      )
      (everywhere (withoutOtherPropertiesOfType (\t -> t == ValueDataTypeTime || isValueDataTypeOther t))),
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

displayValues :: [Text]
displayValues = ["BADGE", "GRAPHIC", "FULLSIZE", "THUMBNAIL"]

featureValues :: [Text]
featureValues = ["AUDIO", "CHAT", "FEED", "MODERATOR", "PHONE", "SCREEN", "VIDEO"]

-- | Replaces a value that one of the given values starts with, but that is not
-- one of them.
withoutPrefixOf :: [Text] -> ParamValue -> ParamValue
withoutPrefixOf known value =
  let name = T.toUpper (CI.original (paramValueCI value))
   in if name `notElem` known && any (name `T.isPrefixOf`) known
        then ParamValueUnquoted "X-A"
        else value

stripUnquoted :: ParamValue -> ParamValue
stripUnquoted = \case
  ParamValueUnquoted ci -> ParamValueUnquoted (CI.map withoutSurroundingWhitespace ci)
  ParamValueQuoted t -> ParamValueQuoted (if haveToQuoteText t then t else withoutSurroundingWhitespace t)

int16Max :: Word
int16Max = 2 ^ (15 :: Int) - 1
