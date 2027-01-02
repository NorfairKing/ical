{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | PHP's sabre/vobject.
module ICal.Interop.SabreVObject
  ( sabreVObjectImplementation,
  )
where

import qualified Data.CaseInsensitive as CI
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import ICal
import ICal.Interop (Implementation (..))
import ICal.Interop.Avoid (mapOtherPropertyUnknownValue, replacedURICharacters, withExactTimeZoneIdentifierParamsIf, withFloatsBetween, withGeographicPositionsBetween, withOneEmailPerCalendarUser, withOneLinkRelation, withOneOccurrencePerOtherParameter, withOneValuePerOtherProperty, withoutMinimumVersion, withoutSeparatorsInXMLReference, xNamed)
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import Numeric (showEFloat)
import Path
import Text.Read (readMaybe)

sabreVObjectImplementation :: Implementation
sabreVObjectImplementation =
  Implementation
    { implementationEchoProgram = [relfile|sabre-vobject-echo|],
      implementationExclusions = sabreVObjectExclusions,
      implementationRepairOutput = id
    }

sabreVObjectExclusions :: [Exclusion]
sabreVObjectExclusions =
  [ -- sabre/vobject escapes the semicolon between two versions, as if it were in a
    -- TEXT.
    exclusion
      "two versions"
      (rendersInvalid (T.replace "VERSION:2.0" "VERSION:1.0;2.0" (inEvent [])) :| [])
      withoutMinimumVersion,
    -- sabre/vobject keeps only the first of the FLOAT or INTEGER values of a
    -- property that it does not know, and escapes the commas between TIME
    -- values.
    exclusion
      "more than one value of an unknown property"
      ( changes (inEvent ["X-A;VALUE=FLOAT:1.5,2.5"])
          :| [ changes (inEvent ["X-A;VALUE=INTEGER:1,2"]),
               rendersInvalid (inEvent ["X-A;VALUE=TIME:100000,110000"])
             ]
      )
      (everywhere (withOneValuePerOtherProperty (`elem` [ValueDataTypeFloat, ValueDataTypeInteger, ValueDataTypeTime]))),
    -- sabre/vobject renders a repeated LINKREL as one with a list of values, which the
    -- grammar does not allow.
    --
    -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- 1*(";" linkrelparam)
    -- @
    exclusion
      "more than one LINKREL"
      (rendersInvalid (inEvent ["LINK;LINKREL=\"https://example.com/a\";LINKREL=\"https://example.com/b\";VALUE=URI:https://example.com/c"]) :| [])
      withOneLinkRelation,
    -- sabre/vobject renders a repeated parameter as one with a list of values,
    -- but the two are not the same.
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
    -- sabre/vobject merges the occurrences of a repeated EMAIL into a list,
    -- but each has one value.
    --
    -- [RFC 7986 section 6.2](https://datatracker.ietf.org/doc/html/rfc7986#section-6.2)
    --
    -- @
    -- emailparam = "EMAIL" "=" param-value
    -- @
    exclusion
      "more than one EMAIL"
      (rendersInvalid (inEvent ["ATTENDEE;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"]) :| [rendersInvalid (inEvent ["ORGANIZER;EMAIL=a@example.com;EMAIL=b@example.com:mailto:c@example.com"])])
      withOneEmailPerCalendarUser,
    -- sabre/vobject renders a float as PHP converts it to a string: with 14
    -- significant digits, and with an exponent from 1e14 on and below 1e-4,
    -- which the grammar of FLOAT does not allow.
    --
    -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
    --
    -- @
    -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
    -- @
    exclusion
      "numbers with an exponent or more than 14 digits"
      ( rendersInvalid (inEvent ["X-A;VALUE=FLOAT:100000000000000.0"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=FLOAT:0.00001"]),
               changes (inEvent ["X-A;VALUE=FLOAT:1.123456789012345678"]),
               rendersInvalid (inEvent ["GEO:1;0.00001"])
             ]
      )
      ( everywhere (withFloatsBetween 1e-4 1e14 . (\(FloatingPoint d) -> FloatingPoint (phpSignificantDigits d)))
          . everywhere (withGeographicPositionsBetween 1e-4 1e14 . phpGeographicPosition)
      ),
    -- sabre/vobject quotes a parameter value with a "+" or a "^", also for
    -- FMTTYPE, whose grammar has no quotes.
    exclusion
      "a plus or a caret in FMTTYPE"
      ( rendersInvalid (inEvent ["ATTACH;FMTTYPE=image/svg+xml:https://example.com/a"])
          :| [ rendersInvalid (inEvent ["X-A;FMTTYPE=image/svg+xml:a"])
             ]
      )
      ( everywhere (\(RegName name) -> RegName (CI.map withoutPlusOrCaret name))
          . everywhere (M.mapWithKey (NE.map . formatTypeWithoutPlusOrCaret))
      ),
    -- sabre/vobject escapes the commas in URI values as if they were TEXT, and
    -- the semicolons in CAL-ADDRESS values too.
    exclusion
      "separators in URIs"
      ( rendersInvalid (inEvent ["URL:https://example.com/a,b"])
          :| [ rendersInvalid (inEvent ["ORGANIZER:mailto:a;c@example.com"]),
               rendersInvalid (inEvent ["CONCEPT;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inEvent ["LINK;LINKREL=about;VALUE=URI:https://example.com/a,b"]),
               rendersInvalid (inEvent ["RELATED-TO;RELTYPE=CONCEPT;VALUE=URI:https://example.com/a,b"])
             ]
      )
      ( everywhere (\(URI u) -> URI (replacedURICharacters "," u))
          . everywhere (\(CalAddress u) -> CalAddress (replacedURICharacters ",;" u))
      ),
    -- sabre/vobject escapes backslashes and semicolons in the data of a value
    -- type that it does not know, as if it were TEXT, and XML-REFERENCE is one
    -- of those.
    exclusion
      "separators in unknown value types"
      ( changes (inEvent ["X-A;VALUE=X-FOO:a;b"])
          :| [ rendersInvalid (inEvent ["X-A;VALUE=XML-REFERENCE:https://example.com/a;b#c"]),
               rendersInvalid (inEvent ["LINK;LINKREL=about;VALUE=XML-REFERENCE:https://example.com/a;b#c"])
             ]
      )
      ( everywhere (mapOtherPropertyUnknownValue (T.map withoutBackslashOrSemicolon))
          . everywhere withoutSeparatorsInXMLReference
      ),
    -- sabre/vobject drops the values of a parameter that repeat its first value
    -- exactly before any other value, and the empty values of a parameter with
    -- other values.
    -- sabre/vobject also takes a parameter with only a quoted empty value as
    -- a vCard 2.1 parameter without a name, so it renders PS="" as TYPE=PS.
    exclusion
      "repeated and quoted empty values of a parameter"
      ( changes (inEvent ["X-A;X-P=a,a,b:c"])
          :| [ changes (inEvent ["X-A;X-P=a,\"\":c"]),
               changes (inEvent ["X-A;PS=\"\":x"]),
               changes (inEvent ["IMAGE;VALUE=URI;DISPLAY=BADGE,BADGE,GRAPHIC:https://example.com/a"]),
               changes (inEvent ["CONFERENCE;VALUE=URI;FEATURE=AUDIO,AUDIO,VIDEO:https://example.com/a"]),
               changes (inEvent ["ATTENDEE;DELEGATED-FROM=\"mailto:a@example.com\",\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"]),
               changes (inEvent ["ATTENDEE;DELEGATED-TO=\"mailto:a@example.com\",\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"]),
               changes (inEvent ["ATTENDEE;MEMBER=\"mailto:a@example.com\",\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"])
             ]
      )
      ( everywhere (fmap (NE.map sabreParameterValues) :: Map ParamName (NonEmpty (NonEmpty ParamValue)) -> Map ParamName (NonEmpty (NonEmpty ParamValue)))
          . everywhere (withoutLeadingRepeats :: NonEmpty Display -> NonEmpty Display)
          . everywhere (withoutLeadingRepeatsInList :: [Feature] -> [Feature])
          . everywhere (withoutLeadingRepeatsInList :: [Delegator] -> [Delegator])
          . everywhere (withoutLeadingRepeatsInList :: [Delegatee] -> [Delegatee])
          . everywhere (withoutLeadingRepeatsInList :: [Membership] -> [Membership])
      ),
    -- sabre/vobject pads the value of any property named N or ADR with the
    -- empty components of the vCard properties of those names.
    exclusion
      "properties named N and ADR"
      ( rendersInvalid (inEvent ["N:a"])
          :| [ rendersInvalid (inEvent ["ADR:a"])
             ]
      )
      (everywhere xNamedVCardStructuredNames),
    -- sabre/vobject quotes a parameter value with a line feed, a double quote,
    -- a "^" or a "+", and a TZID in quotes only refers to a VTIMEZONE in the
    -- same case.
    --
    -- [RFC 5545 section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
    --
    -- @
    -- Property parameter values that are not in quoted-strings are case-
    -- insensitive.
    -- @
    let -- A time zone with this identifier, escaped as TEXT, and an event with
        -- this TZID parameter, escaped as a parameter value.
        withTimeZoneNamed :: T.Text -> T.Text -> T.Text
        withTimeZoneNamed identifier param =
          withTimeZone
            (T.concat ["TZID:", identifier] : observanceWith [])
            [T.concat ["RDATE;TZID=", param, ":20200101T120000"]]
     in exclusion
          "a TZID that differs in case from its VTIMEZONE and gets quotes"
          ( rendersInvalid (withTimeZoneNamed "a\\nb" "A^nB")
              :| [ rendersInvalid (withTimeZoneNamed "a\"b" "A^'B"),
                   rendersInvalid (withTimeZoneNamed "a^b" "A^^B"),
                   rendersInvalid (withTimeZoneNamed "a+b" "A+B")
                 ]
          )
          (withExactTimeZoneIdentifierParamsIf (T.any (`elem` ['\n', '"', '^', '+'])))
  ]

formatTypeWithoutPlusOrCaret :: ParamName -> NonEmpty ParamValue -> NonEmpty ParamValue
formatTypeWithoutPlusOrCaret name values =
  if name == "FMTTYPE"
    then NE.map (ciToParamValue . CI.map withoutPlusOrCaret . paramValueCI) values
    else values

xNamedVCardStructuredNames ::
  Map ContentLineName (NonEmpty OtherProperty) ->
  Map ContentLineName (NonEmpty OtherProperty)
xNamedVCardStructuredNames =
  let xNamedVCardStructuredName :: ContentLineName -> ContentLineName
      xNamedVCardStructuredName name =
        if name `elem` [ContentLineName "N", ContentLineName "ADR"]
          then xNamed name
          else name
   in M.mapKeysWith (<>) xNamedVCardStructuredName

sabreParameterValues :: NonEmpty ParamValue -> NonEmpty ParamValue
sabreParameterValues (first :| rest) =
  let withoutQuotedEmptyValue :: ParamValue -> ParamValue
      withoutQuotedEmptyValue = \case
        ParamValueQuoted t -> if T.null t then ParamValueUnquoted (CI.mk t) else ParamValueQuoted t
        ParamValueUnquoted ci -> ParamValueUnquoted ci
      collapsed = first :| dropWhile ((== paramValueText first) . paramValueText) rest
   in NE.map withoutQuotedEmptyValue . fromMaybe collapsed $ NE.nonEmpty (NE.filter (not . T.null . paramValueText) collapsed)

paramValueText :: ParamValue -> T.Text
paramValueText = CI.original . paramValueCI

withoutLeadingRepeats :: (IsParameter param) => NonEmpty param -> NonEmpty param
withoutLeadingRepeats (first :| rest) =
  first :| dropWhile ((== paramValueText (parameterB first)) . paramValueText . parameterB) rest

withoutLeadingRepeatsInList :: (IsParameter param) => [param] -> [param]
withoutLeadingRepeatsInList = maybe [] (NE.toList . withoutLeadingRepeats) . NE.nonEmpty

phpGeographicPosition :: GeographicPosition -> GeographicPosition
phpGeographicPosition (GeographicPosition latitude longitude) =
  GeographicPosition (phpSignificantDigits latitude) (phpSignificantDigits longitude)

phpSignificantDigits :: Double -> Double
phpSignificantDigits d =
  fromMaybe d (readMaybe (showEFloat (Just 13) d ""))

withoutBackslashOrSemicolon :: Char -> Char
withoutBackslashOrSemicolon c =
  if c == '\\' || c == ';'
    then '-'
    else c

withoutPlusOrCaret :: T.Text -> T.Text
withoutPlusOrCaret =
  T.map $ \c ->
    if c == '+' || c == '^'
      then '-'
      else c
