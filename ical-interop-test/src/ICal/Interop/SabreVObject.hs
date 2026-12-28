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
import ICal.Interop.Avoid (mapOtherPropertyUnknownValue, withFloatsBetween, withGeographicPositionsBetween, xNamed)
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import qualified Network.URI as Network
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
  [ -- sabre/vobject renders a float as PHP converts it to a string: with 14
    -- significant digits, and with an exponent from 1e14 on and below 1e-4,
    -- which the grammar of FLOAT does not allow.
    exclusion
      "numbers with an exponent or more than 14 digits"
      ( inEvent ["X-A;VALUE=FLOAT:100000000000000.0"]
          :| [ inEvent ["X-A;VALUE=FLOAT:0.00001"],
               inEvent ["X-A;VALUE=FLOAT:1.123456789012345678"],
               inEvent ["GEO:1;0.00001"]
             ]
      )
      ( everywhere (withFloatsBetween 1e-4 1e14 . (\(FloatingPoint d) -> FloatingPoint (phpSignificantDigits d)))
          . everywhere (withGeographicPositionsBetween 1e-4 1e14 . (\(GeographicPosition latitude longitude) -> GeographicPosition (phpSignificantDigits latitude) (phpSignificantDigits longitude)))
      ),
    -- sabre/vobject quotes a parameter value with a "+" or a "^", also for
    -- FMTTYPE, whose grammar has no quotes.
    exclusion
      "a plus or a caret in FMTTYPE"
      ( inEvent ["ATTACH;FMTTYPE=image/svg+xml:https://example.com/a"]
          :| [ inEvent ["X-A;FMTTYPE=image/svg+xml:a"]
             ]
      )
      ( everywhere (\(RegName name) -> RegName (CI.map withoutPlusOrCaret name))
          . everywhere (M.mapWithKey formatTypeWithoutPlusOrCaret)
      ),
    -- sabre/vobject escapes the commas in URI values as if they were TEXT, and
    -- the semicolons in CAL-ADDRESS values too.
    exclusion
      "separators in URIs"
      ( inEvent ["URL:https://example.com/a,b"]
          :| [ inEvent ["ORGANIZER:mailto:a;c@example.com"]
             ]
      )
      ( everywhere (\(URI u) -> URI (replacedURICharacters "," u))
          . everywhere (\(CalAddress u) -> CalAddress (replacedURICharacters ",;" u))
      ),
    -- sabre/vobject escapes backslashes and semicolons in the data of a value
    -- type that it does not know, as if it were TEXT.
    exclusion
      "separators in unknown value types"
      (inEvent ["X-A;VALUE=X-FOO:a;b"] :| [])
      (everywhere (mapOtherPropertyUnknownValue (T.map withoutBackslashOrSemicolon))),
    -- sabre/vobject drops the values of a parameter that repeat its first value
    -- exactly before any other value, and the empty values of a parameter with
    -- other values.
    -- sabre/vobject also takes a parameter with only a quoted empty value as
    -- a vCard 2.1 parameter without a name, so it renders PS="" as TYPE=PS.
    exclusion
      "repeated and quoted empty values of a parameter"
      ( inEvent ["X-A;X-P=a,a,b:c"]
          :| [ inEvent ["X-A;X-P=a,\"\":c"],
               inEvent ["X-A;PS=\"\":x"],
               inEvent ["IMAGE;VALUE=URI;DISPLAY=BADGE,BADGE,GRAPHIC:https://example.com/a"],
               inEvent ["CONFERENCE;VALUE=URI;FEATURE=AUDIO,AUDIO,VIDEO:https://example.com/a"],
               inEvent ["ATTENDEE;DELEGATED-FROM=\"mailto:a@example.com\",\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"],
               inEvent ["ATTENDEE;DELEGATED-TO=\"mailto:a@example.com\",\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"],
               inEvent ["ATTENDEE;MEMBER=\"mailto:a@example.com\",\"mailto:a@example.com\",\"mailto:b@example.com\":mailto:c@example.com"]
             ]
      )
      ( everywhere (fmap sabreParameterValues :: Map ParamName (NonEmpty ParamValue) -> Map ParamName (NonEmpty ParamValue))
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
      ( inEvent ["N:a"]
          :| [ inEvent ["ADR:a"]
             ]
      )
      (everywhere (M.mapKeysWith (<>) xNamedVCardStructuredName :: Map ContentLineName (NonEmpty OtherProperty) -> Map ContentLineName (NonEmpty OtherProperty)))
  ]

formatTypeWithoutPlusOrCaret :: ParamName -> NonEmpty ParamValue -> NonEmpty ParamValue
formatTypeWithoutPlusOrCaret name values =
  if name == "FMTTYPE"
    then NE.map (ciToParamValue . CI.map withoutPlusOrCaret . paramValueCI) values
    else values

xNamedVCardStructuredName :: ContentLineName -> ContentLineName
xNamedVCardStructuredName name =
  if name `elem` [ContentLineName "N", ContentLineName "ADR"]
    then xNamed name
    else name

sabreParameterValues :: NonEmpty ParamValue -> NonEmpty ParamValue
sabreParameterValues (first :| rest) =
  let collapsed = first :| dropWhile ((== paramValueText first) . paramValueText) rest
   in NE.map withoutQuotedEmptyValue . fromMaybe collapsed $ NE.nonEmpty (NE.filter (not . T.null . paramValueText) collapsed)

withoutQuotedEmptyValue :: ParamValue -> ParamValue
withoutQuotedEmptyValue = \case
  ParamValueQuoted t -> if T.null t then ParamValueUnquoted (CI.mk t) else ParamValueQuoted t
  ParamValueUnquoted ci -> ParamValueUnquoted ci

paramValueText :: ParamValue -> T.Text
paramValueText = CI.original . paramValueCI

withoutLeadingRepeats :: (IsParameter param) => NonEmpty param -> NonEmpty param
withoutLeadingRepeats (first :| rest) =
  first :| dropWhile ((== paramValueText (parameterB first)) . paramValueText . parameterB) rest

withoutLeadingRepeatsInList :: (IsParameter param) => [param] -> [param]
withoutLeadingRepeatsInList = maybe [] (NE.toList . withoutLeadingRepeats) . NE.nonEmpty

-- | Replaces characters of a URI by another sub-delimiter, which is allowed
-- wherever they are.
replacedURICharacters :: String -> Network.URI -> Network.URI
replacedURICharacters characters u =
  let replace :: Char -> Char
      replace c = if c `elem` characters then '!' else c
   in fromMaybe u (Network.parseURI (map replace (Network.uriToString id u "")))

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
