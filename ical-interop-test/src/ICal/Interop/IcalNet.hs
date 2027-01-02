{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The .NET library Ical.Net.
module ICal.Interop.IcalNet
  ( icalNetImplementation,
  )
where

import qualified Data.ByteString as SB
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import qualified Data.Char as Char
import Data.Either (isRight)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Proxy (Proxy (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import qualified Network.URI as Network
import Path

icalNetImplementation :: Implementation
icalNetImplementation =
  Implementation
    { implementationEchoProgram = [relfile|icalnet-echo|],
      implementationExclusions = icalNetExclusions,
      implementationRepairOutput = id
    }

icalNetExclusions :: [Exclusion]
icalNetExclusions =
  [ -- Ical.Net escapes the semicolon between two versions, as if it were in a
    -- TEXT.
    exclusion
      "two versions"
      (rendersInvalid (T.replace "VERSION:2.0" "VERSION:1.0;2.0" (inEvent [])) :| [])
      withoutMinimumVersion,
    -- Ical.Net folds a line of more than 75 bytes between any two UTF-16 code
    -- units, and so can fold a character outside the Basic Multilingual Plane
    -- in the middle of its surrogate pair, which it then replaces on both
    -- sides of the fold.
    exclusion
      "characters outside of the Basic Multilingual Plane at a fold"
      ( changes (inEvent ["SUMMARY:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\x1f600\&b"])
          :| [ changes (inEvent ["SUMMARY:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\x1f600\&b"])
             ]
      )
      withoutFoldedSurrogatePairs,
    -- Ical.Net holds COUNT, INTERVAL and the numbers of a duration as an int,
    -- but the grammar bounds none of them.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- / ( "COUNT" "=" 1*DIGIT )
    -- / ( "INTERVAL" "=" 1*DIGIT )
    -- @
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
      "large COUNTs, INTERVALs and numbers in durations"
      ( rejects (inEvent ["RRULE:FREQ=DAILY;COUNT=2147483648"])
          :| [ rejects (inEvent ["RRULE:FREQ=DAILY;INTERVAL=2147483648"]),
               rejects (inEvent ["DURATION:P2147483648D"])
             ]
      )
      ( withIntervalsAndCountsAtMost int32Max int32Max
          . everywhere (withDurationNumbersAtMost int32Max int32Max)
      ),
    -- Ical.Net rejects a COUNT of zero, which the grammar allows.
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
    -- Ical.Net renders a duration of hours and seconds without minutes, such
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
    -- Ical.Net renders a GEO number with six decimals, and with fifteen
    -- significant digits.
    exclusion
      "more than six decimals in GEO"
      (changes (inEvent ["GEO:1.12345678;2.0"]) :| [])
      (everywhere (\(GeographicPosition latitude longitude) -> GeographicPosition (sixDecimals latitude) (sixDecimals longitude))),
    -- Ical.Net decodes the binary value of a property that it does not
    -- model, such as IMAGE, as UTF-8 text, so it replaces the bytes that are
    -- not UTF-8, and escapes the text before it encodes it again.
    exclusion
      "binary data that is not plain text"
      ( changes (inEvent ["IMAGE;VALUE=BINARY;ENCODING=BASE64:/w=="])
          :| [ changes (inEvent ["X-A;VALUE=BINARY;ENCODING=BASE64:LA=="])
             ]
      )
      ( everywhere (\i -> i {imageContents = fmap utf8Binary (imageContents i)})
          . everywhere utf8OtherBinary
      ),
    -- Ical.Net decodes the value of any property with an ENCODING parameter,
    -- whatever its value type.
    exclusion
      "ENCODING on values that are not binary"
      (rendersInvalid (inEvent ["X-A;ENCODING=BASE64;VALUE=INTEGER:1234"]) :| [])
      (everywhere (\p -> p {otherPropertyParameters = M.delete (parameterName (Proxy :: Proxy Encoding)) (otherPropertyParameters p)})),
    -- Ical.Net escapes the value of a property that it does not model, such
    -- as IMAGE, and of ORGANIZER, as if it were TEXT, whatever its value
    -- type.
    exclusion
      "separators in values that are not TEXT"
      ( rendersInvalid (inEvent ["IMAGE;VALUE=URI:https://example.com/a,b"])
          :| [ rendersInvalid (inEvent ["CONFERENCE;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inCalendar ["SOURCE;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inEvent ["ORGANIZER:mailto:a,b@example.com"]),
               rendersInvalid (inEvent ["X-A;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inEvent ["CONCEPT;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inEvent ["LINK;LINKREL=about;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inEvent ["LINK;LINKREL=about;VALUE=XML-REFERENCE:https://example.com/a,b#c"]),
               rendersInvalid (inEvent ["RELATED-TO;RELTYPE=CONCEPT;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inEvent ["X-A;VALUE=XML-REFERENCE:https://example.com/a,b#c"]),
               changes (inEvent ["X-A;VALUE=X-FOO:a,b"])
             ]
      )
      ( everywhere (\i -> i {imageContents = either (Left . withoutTextSpecials) Right (imageContents i)})
          . everywhere (\c -> c {conferenceURI = withoutTextSpecials (conferenceURI c)})
          . everywhere (\(Source s) -> Source (withoutTextSpecials s))
          . everywhere (\o -> o {organizerCalAddress = CalAddress (unURI (withoutTextSpecials (URI (unCalAddress (organizerCalAddress o)))))})
          . everywhere withoutTextSpecialsInOtherValue
          . everywhere (\(Concept uri) -> Concept (withoutTextSpecials uri))
          . everywhere
            ( \case
                LinkTargetURI uri -> LinkTargetURI (withoutTextSpecials uri)
                LinkTargetUID uid -> LinkTargetUID uid
                LinkTargetXMLReference reference -> LinkTargetXMLReference reference
            )
          . everywhere
            ( \case
                RelativeUID uid -> RelativeUID uid
                RelativeURI uri -> RelativeURI (withoutTextSpecials uri)
                RelativeText text -> RelativeText text
            )
          . everywhere withoutSeparatorsInXMLReference
      ),
    -- Ical.Net escapes the commas between the values of a property that it does
    -- not know.
    exclusion
      "more than one value of an unknown property"
      ( rendersInvalid (inEvent ["X-A;VALUE=DATE:20200101,20200102"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=DATE-TIME:20200101T000000Z,20200102T000000Z"]),
               rendersInvalid (inEvent ["X-A;VALUE=DURATION:PT1H,PT2H"]),
               rendersInvalid (inEvent ["X-A;VALUE=FLOAT:1.5,2.5"]),
               rendersInvalid (inEvent ["X-A;VALUE=INTEGER:1,2"]),
               rendersInvalid (inEvent ["X-A;VALUE=PERIOD:20200101T000000Z/PT1H,20200102T000000Z/PT1H"]),
               rendersInvalid (inEvent ["X-A;VALUE=TIME:100000,110000"])
             ]
      )
      (everywhere (withOneValuePerOtherProperty (const True))),
    -- A RECUR value cannot do without semicolons.
    exclusion
      "RECUR values of unknown properties"
      (rendersInvalid (inEvent ["X-A;VALUE=RECUR:FREQ=DAILY;COUNT=1"]) :| [])
      (everywhere (withoutOtherPropertiesOfType (== ValueDataTypeRecur))),
    -- Ical.Net mangles a REQUEST-STATUS with an empty description or
    -- exception data, or with a code that it cannot read as one digit
    -- followed by ints without leading zeros.
    exclusion
      "unusual parts of a REQUEST-STATUS"
      ( changes (inEvent ["REQUEST-STATUS:2.0;"])
          :| [ changes (inEvent ["REQUEST-STATUS:2.0;a;"]),
               changes (inEvent ["REQUEST-STATUS:2.0;a;\x1680"]),
               rendersInvalid (inEvent ["REQUEST-STATUS:12.0;a"]),
               changes (inEvent ["REQUEST-STATUS:2.01;a"])
             ]
      )
      (everywhere (S.filter icalNetReadsRequestStatus)),
    -- Ical.Net leaves out an empty TZID parameter, which makes the date-time
    -- floating.
    exclusion
      "empty time zone identifiers"
      ( changes
          ( withTimeZone
              [ "TZID:",
                "BEGIN:STANDARD",
                "DTSTART:19671029T020000",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=:20200101T120000"]
          )
          :| []
      )
      (withPlainTimeZoneIdentifiers (not . T.null)),
    -- Ical.Net rejects a leap second, which RFC 5545 allows.
    --
    -- [RFC 5545 section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- time-second  = 2DIGIT        ;00-60
    -- ;The "60" value is used to account for positive "leap" seconds.
    -- @
    exclusion
      "leap seconds"
      (rejects (inEvent ["DTEND:19970630T235960Z"]) :| [])
      withoutLeapSeconds,
    -- Ical.Net holds date-times as a .NET DateTime, which starts at the year 1.
    exclusion
      "the year 0"
      (rejects (inEvent ["DTSTART:00000101T000000Z"]) :| [])
      withoutYearZero,
    -- Ical.Net drops the FREEBUSY properties of a VFREEBUSY.
    exclusion
      "the FREEBUSY property"
      (changes (inFreeBusy ["FREEBUSY:19970308T160000Z/PT3H"]) :| [])
      (everywhere (\f -> f {freebusyFreeBusyIntervals = S.empty})),
    -- Ical.Net replaces an empty UID by a new one.
    exclusion
      "an empty UID"
      (changes (T.replace "UID:0" "UID:" (inEvent [])) :| [])
      (everywhere (\(UID u) -> UID (if T.null u then "empty" else u))),
    -- Ical.Net drops a URI that System.Uri rejects.
    exclusion
      "URIs that System.Uri rejects"
      (changes (inEvent ["URL:http://[v1.a]/"]) :| [])
      (everywhere (\(URI u) -> URI (dotnetAcceptedURI u))),
    -- Ical.Net reads a calendar user address as a mailto URI: it puts
    -- "mailto:" before one of another scheme, or drops it.
    exclusion
      "calendar user addresses that are not mailto URIs"
      ( changes (inEvent ["ATTENDEE:https://example.com/a"])
          :| [ rendersInvalid (inEvent ["ORGANIZER:urn:x"])
             ]
      )
      (everywhere (\(CalAddress u) -> CalAddress (mailtoURI u))),
    -- Ical.Net renders the values of a parameter with multiple values as one
    -- quoted value.
    exclusion
      "more than one value of a parameter"
      ( changes (inEvent ["X-A;X-P=a,b:c"])
          :| [ changes (inEvent ["ATTENDEE;DELEGATED-FROM=\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"]),
               changes (inEvent ["ATTENDEE;DELEGATED-TO=\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"]),
               changes (inEvent ["ATTENDEE;MEMBER=\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"]),
               rendersInvalid (inEvent ["IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL:https://example.com/a.png"]),
               rendersInvalid (inEvent ["CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://example.com/a"])
             ]
      )
      ( withOneValuePerOtherParameter
          . everywhere withOneCalendarAddressPerParameter
          . withOneDisplayAndFeature
      ),
    -- Ical.Net refuses an RDATE or EXDATE with values in different time zones,
    -- and takes UTC for one.
    --
    -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- rdate      = "RDATE" rdtparam ":" rdtval *("," rdtval) CRLF
    -- @
    --
    -- [section 3.8.5.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.1)
    --
    -- @
    -- exdate     = "EXDATE" exdtparam ":" exdtval *("," exdtval) CRLF
    -- @
    exclusion
      "floating values and values in UTC in one RDATE or EXDATE"
      ( rejects (inEvent ["RDATE;VALUE=PERIOD:20200102T100000/PT1H,20200103T100000Z/PT1H"])
          :| [ rejects (inEvent ["RDATE:20200102T100000,20200103T100000Z"]),
               rejects (inEvent ["EXDATE:20200102T100000,20200103T100000Z"])
             ]
      )
      ( everywhere withOneFormPerRDate
          . everywhere withOneFormPerExDate
      ),
    -- Ical.Net compares the start and the end of a period in an RDATE, for which
    -- it needs the time zone, but it only knows those of its own database and
    -- not those that the calendar defines.
    -- The time zones of generated calendars have arbitrary names, so this does
    -- not try to keep the end in those that Ical.Net knows.
    --
    -- [section 3.2.19](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.19)
    --
    -- @
    -- This property parameter specifies a text value
    -- that uniquely identifies the "VTIMEZONE" calendar component to be
    -- used when evaluating the time portion of the property.
    -- @
    exclusion
      "a period with an end in a time zone that the calendar defines"
      ( rejects
          ( withTimeZone
              [ "TZID:Test",
                "BEGIN:STANDARD",
                "DTSTART:19671029T020000",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "END:STANDARD"
              ]
              ["RDATE;TZID=Test;VALUE=PERIOD:20200102T100000/20200102T110000"]
          )
          :| []
      )
      (everywhere (everywhere withoutZonedPeriodEnd :: RecurrenceDateTimes -> RecurrenceDateTimes)),
    -- Ical.Net reads a parameter value of only whitespace as an empty one.
    exclusion
      "parameter values of only whitespace"
      (changes (inEvent ["ATTENDEE;CN=\" \":mailto:a@example.com"]) :| [])
      (everywhere withoutWhitespaceOnlyValue)
  ]

-- | Gives a period with an end in a time zone a duration of a second instead.
withoutZonedPeriodEnd :: Period -> Period
withoutZonedPeriodEnd = \case
  PeriodFloating period -> PeriodFloating period
  PeriodUTC period -> PeriodUTC period
  PeriodZoned tzid period -> case period of
    LocalPeriodStartEnd start _ ->
      PeriodZoned tzid $
        LocalPeriodStartDuration start $
          DurationTime
            DurTime
              { durTimeSign = SignPositive,
                durTimeHour = 0,
                durTimeMinute = 0,
                durTimeSecond = 1
              }
    LocalPeriodStartDuration start duration -> PeriodZoned tzid (LocalPeriodStartDuration start duration)

-- | Rounds to six decimals, and replaces a number that needs more than
-- fifteen significant digits for that by zero.
sixDecimals :: Double -> Double
sixDecimals d =
  if abs d < 1e9
    then roundToMicro d
    else 0

-- | Replaces a URI that System.Uri rejects: one with a scheme of one letter,
-- which it takes for a drive letter, with an authority that it does not
-- accept, or one that breaks a rule of its own for a scheme that it knows.
dotnetAcceptedURI :: Network.URI -> Network.URI
dotnetAcceptedURI u =
  let scheme = map Char.toLower (Network.uriScheme u)
      driveLetter = length scheme == 2
      -- System.Uri needs a host for these schemes.
      hostRequired = scheme `elem` ["http:", "https:", "ws:", "wss:", "ftp:", "gopher:", "nntp:", "telnet:", "net.tcp:", "net.pipe:"]
      hostless = maybe True (null . Network.uriRegName) (Network.uriAuthority u)
      mailto = scheme == "mailto:"
      -- System.Uri reads the part of a mailto URI up to the first "/" of its
      -- path as an authority, and rejects any percent-encoded octet in it.
      mailtoAuthority =
        let authority = L.takeWhile (/= '/') (Network.uriPath u)
            (userInfo, hostAndPort) = case L.break (== '@') authority of
              (beforeAt, '@' : afterAt) -> (concat [beforeAt, "@"], afterAt)
              _ -> ("", authority)
            (host, port) = case hostAndPort of
              '[' : _ -> let (literal, rest) = L.break (== ']') hostAndPort in (literal ++ L.take 1 rest, L.drop 1 rest)
              _ -> L.break (== ':') hostAndPort
         in Network.URIAuth
              { Network.uriUserInfo = userInfo,
                Network.uriRegName = host,
                Network.uriPort = port
              }
      rejected =
        driveLetter
          || (hostRequired && hostless)
          || (mailto && '%' `elem` Network.uriToString id u "")
          || (mailto && not (dotnetAcceptedAuthority mailtoAuthority))
          || not (maybe True dotnetAcceptedAuthority (Network.uriAuthority u))
   in if rejected
        then
          Network.nullURI
            { Network.uriScheme = "mailto:",
              Network.uriPath = "icalnet@example.com",
              Network.uriFragment = replacementFragment u
            }
        else u

-- | System.Uri rejects an IPvFuture host, a registered name with a character
-- other than a letter, digit, hyphen, underscore or dot or with an empty
-- label before its last dot, an empty host with user information or a port,
-- and a port above 65535, all of which RFC 3986 allows.
--
-- [RFC 3986 section 3.2.2](https://datatracker.ietf.org/doc/html/rfc3986#section-3.2.2)
--
-- @
-- IPvFuture  = "v" 1*HEXDIG "." 1*( unreserved / sub-delims / ":" )
-- @
--
-- [RFC 3986 section 3.2.2](https://datatracker.ietf.org/doc/html/rfc3986#section-3.2.2)
--
-- @
-- reg-name    = *( unreserved / pct-encoded / sub-delims )
-- @
--
-- [RFC 3986 section 3.2.3](https://datatracker.ietf.org/doc/html/rfc3986#section-3.2.3)
--
-- @
-- port        = *DIGIT
-- @
dotnetAcceptedAuthority :: Network.URIAuth -> Bool
dotnetAcceptedAuthority authority =
  let host = Network.uriRegName authority
      port = L.drop 1 (Network.uriPort authority)
      emptyLabel = "." `L.isPrefixOf` host || ".." `L.isInfixOf` host
      regNameChar c = Char.isAscii c && (Char.isAlphaNum c || c `elem` ("-_." :: String))
      acceptedHost = case host of
        '[' : 'v' : _ -> False
        '[' : 'V' : _ -> False
        '[' : _ -> True
        "" -> null (Network.uriUserInfo authority) && null port
        _ -> L.all regNameChar host && not emptyLabel
      portNumber :: Integer
      portNumber = L.foldl' (\n c -> n * 10 + toInteger (Char.ord c - Char.ord '0')) 0 port
   in acceptedHost && portNumber <= 65535

-- | Replaces a URI of a scheme other than mailto, or one that System.Uri
-- rejects.
mailtoURI :: Network.URI -> Network.URI
mailtoURI u =
  if map Char.toLower (Network.uriScheme u) == "mailto:"
    then dotnetAcceptedURI u
    else
      Network.nullURI
        { Network.uriScheme = "mailto:",
          Network.uriPath = "icalnet@example.com"
        }

withoutWhitespaceOnlyValue :: ParamValue -> ParamValue
withoutWhitespaceOnlyValue pv =
  let t = CI.original (paramValueCI pv)
   in if not (T.null t) && T.all dotnetWhiteSpace t
        then ParamValueUnquoted ""
        else pv

-- | What .NET's Char.IsWhiteSpace accepts.
dotnetWhiteSpace :: Char -> Bool
dotnetWhiteSpace c =
  (c >= '\t' && c <= '\r')
    || c == '\x85'
    || Char.generalCategory c `elem` [Char.Space, Char.LineSeparator, Char.ParagraphSeparator]

-- | Replaces binary data that is not UTF-8, or that has a character that TEXT
-- escapes, by nothing.
utf8Binary :: Binary -> Binary
utf8Binary (Binary b) =
  let escaped = SB.any (`SB.elem` ",;\\\n\r") b
   in Binary (if isRight (TE.decodeUtf8' b) && not escaped then b else SB.empty)

utf8OtherBinary :: OtherPropertyValue -> OtherPropertyValue
utf8OtherBinary = \case
  OtherPropertyValueBinary b -> OtherPropertyValueBinary (utf8Binary b)
  v@(OtherPropertyValueText _) -> v
  v@(OtherPropertyValueBoolean _) -> v
  v@(OtherPropertyValueCalendarAddress _) -> v
  v@(OtherPropertyValueDate _) -> v
  v@(OtherPropertyValueDateTime _) -> v
  v@(OtherPropertyValueDuration _) -> v
  v@(OtherPropertyValueFloat _) -> v
  v@(OtherPropertyValueInteger _) -> v
  v@(OtherPropertyValuePeriod _) -> v
  v@(OtherPropertyValueRecur _) -> v
  v@(OtherPropertyValueTime _) -> v
  v@(OtherPropertyValueURI _) -> v
  v@(OtherPropertyValueUTCOffset _) -> v
  v@(OtherPropertyValueUID _) -> v
  v@(OtherPropertyValueXMLReference _) -> v
  v@(OtherPropertyValueOther _ _) -> v

-- | Replaces a URI with a comma, semicolon or backslash.
withoutTextSpecials :: URI -> URI
withoutTextSpecials (URI u) =
  if any (`elem` [',', ';', '\\']) (Network.uriToString id u "")
    then
      URI
        Network.nullURI
          { Network.uriScheme = "mailto:",
            Network.uriPath = "icalnet@example.com"
          }
    else URI u

withoutTextSpecialsInOtherValue :: OtherPropertyValue -> OtherPropertyValue
withoutTextSpecialsInOtherValue = \case
  OtherPropertyValueURI u -> OtherPropertyValueURI (withoutTextSpecials u)
  OtherPropertyValueCalendarAddress (CalAddress u) -> OtherPropertyValueCalendarAddress (CalAddress (unURI (withoutTextSpecials (URI u))))
  OtherPropertyValueOther valueType raw -> OtherPropertyValueOther valueType (T.filter (`notElem` [',', ';', '\\']) raw)
  v@(OtherPropertyValueBinary _) -> v
  v@(OtherPropertyValueText _) -> v
  v@(OtherPropertyValueBoolean _) -> v
  v@(OtherPropertyValueDate _) -> v
  v@(OtherPropertyValueDateTime _) -> v
  v@(OtherPropertyValueDuration _) -> v
  v@(OtherPropertyValueFloat _) -> v
  v@(OtherPropertyValueInteger _) -> v
  v@(OtherPropertyValuePeriod _) -> v
  v@(OtherPropertyValueRecur _) -> v
  v@(OtherPropertyValueTime _) -> v
  v@(OtherPropertyValueUTCOffset _) -> v
  v@(OtherPropertyValueUID _) -> v
  v@(OtherPropertyValueXMLReference _) -> v

icalNetReadsRequestStatus :: RequestStatus -> Bool
icalNetReadsRequestStatus status =
  let RequestStatusCode classLevel subclassLevel detailLevel = requestStatusCode status
      intLevel :: RequestStatusLevel -> Bool
      intLevel (RequestStatusLevel digits) =
        T.length digits <= 9 && (digits == "0" || not ("0" `T.isPrefixOf` digits))
   in T.length (unRequestStatusLevel classLevel) == 1
        && intLevel subclassLevel
        && maybe True intLevel detailLevel
        && not (T.null (requestStatusDescription status))
        && maybe True (not . T.all dotnetWhiteSpace) (requestStatusExceptionData status)

-- | Leaves the characters outside of the Basic Multilingual Plane in a
-- calendar in which they are only on lines that Ical.Net does not fold.
--
-- Ical.Net renders some properties with more characters than we do, such as
-- quotes, so this keeps some distance from the limit.
withoutFoldedSurrogatePairs :: Calendar -> Calendar
withoutFoldedSurrogatePairs calendar =
  let contentLines = T.splitOn "\r\n" (T.replace "\r\n " "" (renderVCalendar calendar))
      outsidePlane c = Char.ord c > 0xFFFF
      isFolded line = T.any outsidePlane line && SB.length (TE.encodeUtf8 line) > 60
   in if any isFolded contentLines
        then
          everywhere (T.concatMap withinBasicMultilingualPlane) $
            everywhere (CI.map (T.concatMap withinBasicMultilingualPlane) :: CI Text -> CI Text) calendar
        else calendar

-- | Writes a character outside the Basic Multilingual Plane as two private
-- use characters, one for each half of its surrogate pair, so that
-- different text stays different.
-- It writes such a character in lower case first, because the private use
-- characters have no case, and a TZID parameter value refers to its
-- VTIMEZONE case-insensitively.
withinBasicMultilingualPlane :: Char -> Text
withinBasicMultilingualPlane c =
  let lower = Char.toLower c
      offset = Char.ord lower - 0x10000
   in if Char.ord c > 0xFFFF && offset >= 0
        then T.pack [Char.chr (0xE000 + offset `div` 0x400), Char.chr (0xE400 + offset `mod` 0x400)]
        else T.singleton (if Char.ord c > 0xFFFF then lower else c)
