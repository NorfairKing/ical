{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The Rust crate icalendar.
module ICal.Interop.RustIcalendar
  ( rustIcalendarImplementation,
    withoutAddedIdentifiers,
  )
where

import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Text as T
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid
import ICal.Interop.Bytes
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Path

rustIcalendarImplementation :: Implementation
rustIcalendarImplementation =
  Implementation
    { implementationEchoProgram = [relfile|rust-icalendar-echo|],
      implementationExclusions = rustIcalendarExclusions,
      implementationRepairOutput = withoutAddedIdentifiers
    }

rustIcalendarExclusions :: [Exclusion]
rustIcalendarExclusions =
  [ -- The crate keeps only the last LINKREL of a property, but the grammar allows more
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
    -- The crate keeps only the last occurrence of a parameter that is repeated,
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
    -- The Rust crate keeps only the last occurrence of a repeated EMAIL, but no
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
    -- The crate takes the unquoted values of a parameter that it does not know
    -- as one value.
    exclusion
      "more than one value of an unknown parameter"
      (changes (inEvent ["X-A;X-P=a,b:c"]) :| [])
      withOneValuePerOtherParameter,
    -- The crate escapes the commas, semicolons and backslashes in the value of
    -- a property of a value type that it does not know, as if it were TEXT,
    -- but RFC 5545 requires an application to keep such a value as it is.
    --
    -- [RFC 5545 section 3.2.20](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.20)
    --
    -- @
    -- Applications MUST preserve the value data for x-name and iana-
    -- token values that they don't recognize without attempting to
    -- interpret or parse the value data.
    -- @
    exclusion
      "separators in unknown value types"
      ( changes (inEvent ["X-A;VALUE=X-FOO:a;b"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=XML-REFERENCE:https://example.com/a;b#c"])
             ]
      )
      ( everywhere (mapOtherPropertyUnknownValue (T.filter (`notElem` [',', ';', '\\'])))
          . everywhere withoutSeparatorsInXMLReference
      ),
    -- The crate escapes the semicolons that separate the parts of a
    -- REQUEST-STATUS.
    exclusion
      "REQUEST-STATUS"
      (rendersInvalid (inEvent ["REQUEST-STATUS:2.0;Success"]) :| [])
      (everywhere (const S.empty :: Set RequestStatus -> Set RequestStatus)),
    -- The crate keeps one property per name, except for the names it lists
    -- as able to occur more than once, which leaves out some that RFC 5545,
    -- RFC 7986 and RFC 9253 allow more than once, and lists RELATED instead of
    -- RELATED-TO.
    --
    -- [RFC 5545 section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; and MAY occur more than once.
    -- ;
    -- attach / attendee / categories / comment /
    -- contact / description / exdate / related / rdate /
    -- rstatus / x-prop / iana-prop
    -- @
    --
    -- [RFC 7986 section 4](https://datatracker.ietf.org/doc/html/rfc7986#section-4)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; and MAY occur more than once.
    -- ;
    -- conference / image
    -- ;
    -- @
    --
    -- [RFC 9253 section 8.1](https://datatracker.ietf.org/doc/html/rfc9253#section-8.1)
    --
    -- @
    -- Conformance:  This property can be specified zero or more times in
    --    any iCalendar component.
    -- @
    exclusion
      "properties that occur more than once"
      ( changes (inEvent ["RRULE:FREQ=DAILY", "RRULE:FREQ=WEEKLY"])
          :| [ changes (inEvent ["RELATED-TO:a", "RELATED-TO:b"]),
               changes (inObservance ["TZNAME:a", "TZNAME:b"]),
               changes (inJournal ["DESCRIPTION:a", "DESCRIPTION:b"]),
               changes (inEvent ["IMAGE;VALUE=URI:https://example.com/a", "IMAGE;VALUE=URI:https://example.com/b"]),
               changes (inEvent ["CONFERENCE;VALUE=URI:https://example.com/a", "CONFERENCE;VALUE=URI:https://example.com/b"]),
               changes (inEvent ["CONCEPT;VALUE=URI:https://example.com/a", "CONCEPT;VALUE=URI:https://example.com/b"]),
               changes (inEvent ["LINK;LINKREL=about;VALUE=URI:https://example.com/a", "LINK;LINKREL=about;VALUE=URI:https://example.com/b"]),
               changes (inEvent ["REFID:a", "REFID:b"]),
               changes (inCalendar ["BEGIN:X-COMP", "X-A:a", "X-A:b", "END:X-COMP"])
             ]
      )
      ( everywhere (S.take 1 :: Set RecurrenceRule -> Set RecurrenceRule)
          . everywhere (S.take 1 :: Set RelatedTo -> Set RelatedTo)
          . everywhere (S.take 1 :: Set TimeZoneName -> Set TimeZoneName)
          . everywhere (S.take 1 :: Set Description -> Set Description)
          . everywhere (take 1 :: [Image] -> [Image])
          . everywhere (take 1 :: [Conference] -> [Conference])
          . everywhere (S.take 1 :: Set Concept -> Set Concept)
          . everywhere (S.take 1 :: Set Link -> Set Link)
          . everywhere (S.take 1 :: Set ReferenceIdentifier -> Set ReferenceIdentifier)
          . everywhere (M.map (NE.singleton . NE.head) :: Map ContentLineName (NonEmpty ContentLineValue) -> Map ContentLineName (NonEmpty ContentLineValue))
      ),
    -- The crate quotes a parameter with multiple values as one value.
    exclusion
      "more than one value of a parameter"
      ( rendersInvalid (inEvent ["IMAGE;VALUE=URI;DISPLAY=BADGE,THUMBNAIL:https://example.com/a.png"])
          :| [ rendersInvalid (inEvent ["CONFERENCE;VALUE=URI;FEATURE=AUDIO,VIDEO:https://example.com/a"])
             ]
      )
      withOneDisplayAndFeature
  ]

-- | The crate adds a DTSTAMP and a UID to every alarm, time zone, observance
-- and component that it does not know, but RFC 5545 gives them neither.
-- This also removes a property of theirs by those names that the crate was
-- given, which the comparison counts as dropped.
--
-- [RFC 5545 section 3.6.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.6)
--
-- @
-- audioprop  = *(
--            ;
--            ; 'action' and 'trigger' are both REQUIRED,
--
--            ; but MUST NOT occur more than once.
--            ;
--            action / trigger /
--            ;
--            ; 'duration' and 'repeat' are both OPTIONAL,
--            ; and MUST NOT occur more than once each;
--            ; but if one occurs, so MUST the other.
--            ;
--            duration / repeat /
--            ;
--            ; The following is OPTIONAL,
--            ; but MUST NOT occur more than once.
--            ;
--            attach /
--            ;
--            ; The following is OPTIONAL,
--            ; and MAY occur more than once.
--            ;
--            x-prop / iana-prop
-- @
--
-- [RFC 5545 section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
--
-- @
-- tzprop     = *(
--              ;
--              ; The following are REQUIRED,
--              ; but MUST NOT occur more than once.
--              ;
--              dtstart / tzoffsetto / tzoffsetfrom /
--              ;
--              ; The following is OPTIONAL,
--              ; but SHOULD NOT occur more than once.
--              ;
--              rrule /
--              ;
--              ; The following are OPTIONAL,
--              ; and MAY occur more than once.
--              ;
--              comment / rdate / tzname / x-prop / iana-prop
--              ;
--              )
-- @
--
-- [Erratum 8398](https://www.rfc-editor.org/errata/eid8398)
--
-- @
-- ; The following are OPTIONAL,
-- ; and MAY occur more than once.
-- ;
-- comment / exdate / rdate / tzname / x-prop / iana-prop
-- @
withoutAddedIdentifiers :: SB.ByteString -> SB.ByteString
withoutAddedIdentifiers output =
  let physicalLines = splitOn "\r\n" output
      -- A line that starts with whitespace continues the line before it.
      contentLines :: [SB.ByteString] -> [[SB.ByteString]]
      contentLines = \case
        [] -> []
        line : rest ->
          let (continuations, others) = span (\l -> SB.take 1 l `elem` [" ", "\t"]) rest
           in (line : continuations) : contentLines others
      isIdentifier :: SB.ByteString -> Bool
      isIdentifier line =
        any
          (\name -> any (`SB.isPrefixOf` line) [SB.append name ":", SB.append name ";"])
          ["DTSTAMP", "UID"]
      withoutIdentifiers :: [SB.ByteString] -> [[SB.ByteString]] -> [[SB.ByteString]]
      withoutIdentifiers components = \case
        [] -> []
        contentLine@(first : _) : rest -> case (SB.stripPrefix "BEGIN:" first, SB.stripPrefix "END:" first) of
          (Just name, _) -> contentLine : withoutIdentifiers (name : components) rest
          (_, Just _) -> contentLine : withoutIdentifiers (drop 1 components) rest
          (Nothing, Nothing)
            | take 1 components `notElem` [["VEVENT"], ["VTODO"], ["VJOURNAL"], ["VFREEBUSY"], ["VCALENDAR"]] && isIdentifier first -> withoutIdentifiers components rest
            | otherwise -> contentLine : withoutIdentifiers components rest
        [] : rest -> withoutIdentifiers components rest
   in SB.intercalate "\r\n" (concat (withoutIdentifiers [] (contentLines physicalLines)))
