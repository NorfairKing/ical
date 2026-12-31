{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.ContentLine
  ( ContentLine (..),
    mkSimpleContentLine,
    ContentLineName (..),
    ContentLineValue (..),
    emptyContentLineValue,
    mkSimpleContentLineValue,
    parseContentLineFromUnfoldedLine,
    conformContentLineFromUnfoldedLine,
    ContentLineFixableError (..),
    renderContentLineToUnfoldedLine,
    ParamName (..),
    ParamValue (..),
    paramValueCI,
    ciToParamValue,
    haveToQuoteText,
    escapeParamValue,
    unescapeParamValue,

    -- * Raw parser
    P,
    contentLineP,
    contentLineNameP,
    contentLineValueP,
    paramMap,
    paramNameP,
    paramValueP,

    -- * Raw builders
    contentLineB,
    contentLineNameB,
    renderContentLineName,
    contentLineValueB,
    paramNameB,
    paramValueB,

    -- * Validation helpers
    validateSafeChar,
    validateQSafeChar,
    validateNameChar,
    validateValueChar,
    validateVendorIdChar,
  )
where

import Conformance
import Control.Arrow (left)
import Control.DeepSeq
import Control.Exception (Exception (..))
import Control.Monad
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import Data.Char as Char
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.String
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Builder as LTB
import qualified Data.Text.Lazy.Builder as Text
import Data.Validity
import Data.Validity.CaseInsensitive ()
import Data.Validity.Containers ()
import Data.Validity.Text
import Data.Void
import GHC.Generics (Generic)
import ICal.UnfoldedLine
import Text.Megaparsec
import Text.Megaparsec.Char

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
-- @
-- The iCalendar object is organized into individual lines of text, called
-- content lines.
-- @
--
-- @
-- All names of properties, property parameters, enumerated property
-- values and property parameter values are case-insensitive.  However,
-- all other property values are case-sensitive, unless otherwise
-- stated.
-- @
--
-- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
-- @
-- A property can have attributes with which it is associated.  These
-- "property parameters" contain meta-information about the property or
-- the property value.  Property parameters are provided to specify such
-- information as the location of an alternate text representation for a
-- property value, the language of a text property value, the value type
-- of the property value, and other attributes.
-- @
data ContentLine = ContentLine
  { contentLineName :: !ContentLineName,
    contentLineValue :: !ContentLineValue
  }
  deriving stock (Show, Read, Eq, Ord, Generic)

instance Validity ContentLine

instance NFData ContentLine

instance IsString ContentLine where
  fromString s =
    let t = fromString s
     in case parse contentLineP "" t of
          Left err -> error $ errorBundlePretty err
          Right cln -> cln

mkSimpleContentLine :: CI Text -> Text -> ContentLine
mkSimpleContentLine name value =
  ContentLine
    { contentLineName = ContentLineName name,
      contentLineValue = mkSimpleContentLineValue value
    }

data ContentLineValue = ContentLineValue
  { contentLineValueParams :: !(Map ParamName (NonEmpty ParamValue)),
    contentLineValueRaw :: !Text
  }
  deriving stock (Show, Read, Eq, Ord, Generic)

instance Validity ContentLineValue where
  validate = validateContentLineValue

{-# ANN validateContentLineValue ("DisableMutations" :: String) #-}
validateContentLineValue :: ContentLineValue -> Validation
validateContentLineValue clv@ContentLineValue {..} =
  mconcat
    [ genericValidate clv,
      decorateText contentLineValueRaw validateValueChar
    ]

instance NFData ContentLineValue

mkSimpleContentLineValue :: Text -> ContentLineValue
mkSimpleContentLineValue value =
  ContentLineValue
    { contentLineValueParams = M.empty,
      contentLineValueRaw = value
    }

emptyContentLineValue :: ContentLineValue
emptyContentLineValue = mkSimpleContentLineValue ""

-- | [section 3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.5)
--
-- @
-- A property is the definition of an individual attribute describing a
-- calendar object or a calendar component.  A property takes the form
-- defined by the "contentline" notation defined in Section 3.1.
--
-- The following is an example of a property:
--
--     DTSTART:19960415T133000Z
--
-- This memo imposes no ordering of properties within an iCalendar
-- object.
--
-- Property names, parameter names, and enumerated parameter values are
-- case-insensitive.  For example, the property name "DUE" is the same
-- as "due" and "Due", DTSTART;TZID=America/New_York:19980714T120000 is
-- the same as DtStart;TzID=America/New_York:19980714T120000.
-- @
--
-- Components keep their properties by name, so their order is not kept.
newtype ContentLineName = ContentLineName {unContentLineName :: CI Text}
  deriving stock (Show, Read, Eq, Ord, Generic)

instance Validity ContentLineName where
  validate = validateContentLineName

{-# ANN validateContentLineName ("DisableMutations" :: String) #-}
validateContentLineName :: ContentLineName -> Validation
validateContentLineName cln@(ContentLineName t) =
  mconcat
    [ genericValidate cln,
      declare "The name is not empty" $ not $ T.null $ CI.original t,
      decorateText (CI.original t) validateNameChar
    ]

instance NFData ContentLineName

instance IsString ContentLineName where
  fromString s =
    let t = fromString s
     in case parse contentLineNameP "" t of
          Left err -> error $ errorBundlePretty err
          Right cln -> cln

newtype ParamName = ParamName {unParamName :: CI Text}
  deriving stock (Show, Read, Eq, Ord, Generic)

instance Validity ParamName where
  validate = validateParamName

{-# ANN validateParamName ("DisableMutations" :: String) #-}
validateParamName :: ParamName -> Validation
validateParamName pn@(ParamName t) =
  mconcat
    [ genericValidate pn,
      declare "The name is not empty" $ not $ T.null $ CI.original t,
      decorateText (CI.original t) validateNameChar
    ]

instance NFData ParamName

instance IsString ParamName where
  fromString s =
    let t = fromString s
     in case parse paramNameP "" t of
          Left err -> error $ errorBundlePretty err
          Right pn -> pn

-- | [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
--
-- @
-- Property parameter values that contain the COLON, SEMICOLON, or COMMA
-- character separators MUST be specified as quoted-string text values.
-- Property parameter values MUST NOT contain the DQUOTE character.  The
-- DQUOTE character is used as a delimiter for parameter values that
-- contain restricted characters or URI text.  For example:
-- [...]
-- Property parameter values that are not in quoted-strings are case-
-- insensitive.
-- @
--
-- A DQUOTE in a value is written with the escape from RFC 6868.
--
-- [RFC 6868 section 3](https://datatracker.ietf.org/doc/html/rfc6868#section-3)
--
-- @
-- o  the " character (U+0022) is encoded into ^' (U+005E, U+0027)
-- @
data ParamValue
  = -- | A value without quotes
    --
    -- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
    --
    -- @
    -- Property parameter values that are not in quoted-strings are case-
    -- insensitive.
    -- @
    ParamValueUnquoted !(CI Text)
  | -- | A value in quotes
    --
    -- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
    --
    -- @
    -- Property parameter values that contain the COLON, SEMICOLON, or COMMA
    -- character separators MUST be specified as quoted-string text values.
    -- @
    ParamValueQuoted !Text
  deriving stock (Show, Read, Eq, Ord, Generic)

instance Validity ParamValue where
  validate = validateParamValue

{-# ANN validateParamValue ("DisableMutations" :: String) #-}
validateParamValue :: ParamValue -> Validation
validateParamValue pv =
  mconcat
    [ genericValidate pv,
      case pv of
        ParamValueUnquoted c ->
          decorateText (escapeParamValue (CI.original c)) validateSafeChar
        ParamValueQuoted t ->
          decorateText (escapeParamValue t) validateQSafeChar
    ]

instance NFData ParamValue

instance IsString ParamValue where
  fromString = ciToParamValue . CI.mk . fromString

paramValueCI :: ParamValue -> CI Text
paramValueCI = \case
  ParamValueUnquoted ci -> ci
  ParamValueQuoted t -> CI.mk t

ciToParamValue :: CI Text -> ParamValue
ciToParamValue c =
  let t = CI.original c
   in if haveToQuoteText t
        then ParamValueQuoted t
        else ParamValueUnquoted c

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- When parsing a content line, folded lines MUST first be unfolded
-- according to the unfolding procedure described above.
-- @
--
-- @
--   ; When parsing a content line, folded lines MUST first
--   ; be unfolded according to the unfolding procedure
--   ; described above.  When generating a content line, lines
--   ; longer than 75 octets SHOULD be folded according to
--   ; the folding procedure described above.
-- @
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
parseContentLineFromUnfoldedLine :: UnfoldedLine -> Either (ParseErrorBundle Text Void) ContentLine
parseContentLineFromUnfoldedLine (UnfoldedLine t) = parse contentLineP "" t

-- | What lenient parsing accepts in a content line, although the grammar
-- forbids it
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- [...]
-- iana-token    = 1*(ALPHA / DIGIT / "-")
-- [...]
-- param         = param-name "=" param-value *("," param-value)
-- [...]
-- CONTROL       = %x00-08 / %x0A-1F / %x7F
-- ; All the controls except HTAB
-- @
--
-- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
--
-- @
-- ; The following are OPTIONAL,
-- ; but MUST NOT occur more than once.
-- ;
-- (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
-- (";" tzidparam) /
-- @
data ContentLineFixableError
  = -- | Control characters, which are removed before parsing
    --
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- VALUE-CHAR    = WSP / %x21-7E / NON-US-ASCII
    -- ; Any textual character
    -- [...]
    -- CONTROL       = %x00-08 / %x0A-1F / %x7F
    -- ; All the controls except HTAB
    -- @
    ContentLineFixableErrorControlCharacters !Text
  | -- | A property name with letters outside of ASCII, whose content line is
    -- omitted
    --
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- name          = iana-token / x-name
    --
    -- iana-token    = 1*(ALPHA / DIGIT / "-")
    -- @
    ContentLineFixableErrorNonAsciiPropertyName !Text
  | -- | A parameter name with letters outside of ASCII, whose parameter is
    -- omitted
    --
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- iana-token    = 1*(ALPHA / DIGIT / "-")
    -- [...]
    -- param-name    = iana-token / x-name
    -- @
    ContentLineFixableErrorNonAsciiParameterName !Text
  | -- | A parameter that occurs more than once, of which only the last
    -- occurrence is kept
    --
    -- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
    --
    -- @
    -- ; The following are OPTIONAL,
    -- ; but MUST NOT occur more than once.
    -- ;
    -- (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
    -- (";" tzidparam) /
    -- @
    ContentLineFixableErrorDuplicateParameter !ParamName
  | -- | A list of values for a parameter that is repeated instead, whose values
    -- are all kept
    --
    -- [RFC 9253 section 6.1](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
    --
    -- @
    -- linkrelparam = "LINKREL" "="
    --                 (DQUOTE uri DQUOTE
    --                / iana-token)   ; Other IANA registered type
    -- @
    --
    -- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
    --
    -- @
    -- 1*(";" linkrelparam)
    -- @
    ContentLineFixableErrorParameterValueList !ParamName !(NonEmpty ParamValue)
  deriving (Show, Eq)

instance Exception ContentLineFixableError where
  displayException = \case
    -- [check:ref ContentLineFixableErrorControlCharacters]
    ContentLineFixableErrorControlCharacters cs ->
      unwords ["The content line contained control characters, which were removed:", show @Text cs]
    -- [check:ref ContentLineFixableErrorNonAsciiPropertyName]
    ContentLineFixableErrorNonAsciiPropertyName n ->
      unwords ["The property name contains letters outside of ASCII, so its content line was omitted:", show @Text n]
    -- [check:ref ContentLineFixableErrorNonAsciiParameterName]
    ContentLineFixableErrorNonAsciiParameterName n ->
      unwords ["The parameter name contains letters outside of ASCII, so the parameter was omitted:", show @Text n]
    -- [check:ref ContentLineFixableErrorDuplicateParameter]
    ContentLineFixableErrorDuplicateParameter n ->
      unwords ["The parameter occurs more than once, so only its last occurrence was kept:", show @Text (CI.original (unParamName n))]
    -- [check:ref ContentLineFixableErrorParameterValueList]
    ContentLineFixableErrorParameterValueList n values ->
      unwords ["The parameter allows only one value for each time that it occurs, so its values were read as separate occurrences:", show @Text (CI.original (unParamName n)), show @[ParamValue] (NE.toList values)]

-- | Parse a content line, with a fixable error for each way in which it breaks
-- the grammar but can be read anyway.
--
-- The ALPHA of the grammar is ASCII only, and the property definitions say
-- of each parameter that it MUST NOT occur more than once, except for the
-- repeatable ones.
--
-- No part of a content line can hold a CONTROL character other than HTAB.
--
-- A name with letters outside of ASCII can name no property or parameter
-- that this library knows, so omitting it loses nothing that this library
-- would have understood.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- [...]
-- iana-token    = 1*(ALPHA / DIGIT / "-")
-- [...]
-- param         = param-name "=" param-value *("," param-value)
-- [...]
-- CONTROL       = %x00-08 / %x0A-1F / %x7F
-- ; All the controls except HTAB
-- @
--
-- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
--
-- @
-- ; The following are OPTIONAL,
-- ; but MUST NOT occur more than once.
-- ;
-- (";" "VALUE" "=" ("DATE-TIME" / "DATE")) /
-- (";" tzidparam) /
-- @
conformContentLineFromUnfoldedLine ::
  UnfoldedLine ->
  Conform String ContentLineFixableError Void (Maybe ContentLine)
conformContentLineFromUnfoldedLine (UnfoldedLine t) = do
  let isValueChar :: Char -> Bool
      isValueChar = validationIsValid . validateValueChar
  let controls = T.filter (not . isValueChar) t
  unless (T.null controls) $ emitFixableError $ ContentLineFixableErrorControlCharacters controls
  let cleaned = T.filter isValueChar t
  (name, allParams, raw) <- conformFromEither $ left errorBundlePretty $ parse contentLinePartsP "" cleaned
  let isAsciiName :: CI Text -> Bool
      isAsciiName = T.all Char.isAscii . CI.original
  let (params, nonAsciiParams) = partition (isAsciiName . unParamName . fst) allParams
  forM_ nonAsciiParams $ \(n, _) ->
    emitFixableError $ ContentLineFixableErrorNonAsciiParameterName (CI.original (unParamName n))
  let counts = M.fromListWith (+) (map (\(n, _) -> (n, 1 :: Int)) params)
  forM_ (M.keys (M.filter (> 1) counts)) $ \n ->
    unless (isRepeatableParameter n) $ emitFixableError $ ContentLineFixableErrorDuplicateParameter n
  forM_ params $ \(n, values) ->
    when (isRepeatableParameter n && length values > 1) $
      emitFixableError $
        ContentLineFixableErrorParameterValueList n values
  if isAsciiName (unContentLineName name)
    then
      pure $
        Just
          ContentLine
            { contentLineName = name,
              contentLineValue =
                ContentLineValue
                  { contentLineValueParams = paramMap params,
                    contentLineValueRaw = raw
                  }
            }
    else do
      emitFixableError $ ContentLineFixableErrorNonAsciiPropertyName (CI.original (unContentLineName name))
      pure Nothing

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
renderContentLineToUnfoldedLine :: ContentLine -> UnfoldedLine
renderContentLineToUnfoldedLine =
  UnfoldedLine . LT.toStrict . LTB.toLazyText . contentLineB

type P = Parsec Void Text

-- | [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- The content information associated with an iCalendar object is
-- formatted using a syntax similar to that defined by [RFC2425].  That
-- is, the content information consists of CRLF-separated content lines.
--
-- The following notation defines the lines of content in an iCalendar
-- object:
--
--   contentline   = name *(";" param ) ":" value CRLF
--   ; This ABNF is just a general definition for an initial parsing
--   ; of the content line into its property name, parameter list,
--   ; and value string
-- @
contentLineP :: P ContentLine
contentLineP = do
  contentLineName <- contentLineNameP
  contentLineValue <- contentLineValueP
  pure ContentLine {..}

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   name          = iana-token / x-name
--
--   iana-token    = 1*(ALPHA / DIGIT / "-")
--   ; iCalendar identifier registered with IANA
--
--   x-name        = "X-" [vendorid "-"] 1*(ALPHA / DIGIT / "-")
--   ; Reserved for experimental use.
-- @
--
-- An x-name is also an iana-token, so one parser reads both.
contentLineNameP :: P ContentLineName
contentLineNameP = ContentLineName <$> tokenTextP

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
contentLineValueP :: P ContentLineValue
contentLineValueP = do
  (params, contentLineValueRaw) <- contentLineValuePartsP
  let contentLineValueParams = paramMap params
  pure ContentLineValue {..}

-- | The last occurrence of each parameter, or the values of all occurrences for
-- a repeatable one
--
-- This goes from the last occurrence to the first, because adding values to
-- the end of a growing list would take quadratic time.
paramMap :: [(ParamName, NonEmpty ParamValue)] -> Map ParamName (NonEmpty ParamValue)
paramMap =
  let combine :: ParamName -> NonEmpty ParamValue -> NonEmpty ParamValue -> NonEmpty ParamValue
      combine name earlier later = if isRepeatableParameter name then earlier <> later else later
   in foldr (uncurry (M.insertWithKey combine)) M.empty

-- | Whether a parameter is given several values by repeating it, instead of by
-- a list of values.
--
-- [RFC 9253 section 8.2](https://datatracker.ietf.org/doc/html/rfc9253#section-8.2)
--
-- @
-- 1*(";" linkrelparam)
-- @
--
-- [RFC 9253 section 6.1](https://datatracker.ietf.org/doc/html/rfc9253#section-6.1)
--
-- @
-- linkrelparam = "LINKREL" "="
--                 (DQUOTE uri DQUOTE
--                / iana-token)   ; Other IANA registered type
-- @
isRepeatableParameter :: ParamName -> Bool
isRepeatableParameter = (== "LINKREL")

-- | The parts of a content line, with its parameters in the order they are in
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
contentLinePartsP :: P (ContentLineName, [(ParamName, NonEmpty ParamValue)], Text)
contentLinePartsP = do
  name <- contentLineNameP
  (params, raw) <- contentLineValuePartsP
  pure (name, params, raw)

-- [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
--
-- @
-- Some properties allow a list of parameters.  Each property parameter
-- in a list of property parameters MUST be separated by a SEMICOLON
-- character.
-- @
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
contentLineValuePartsP :: P ([(ParamName, NonEmpty ParamValue)], Text)
contentLineValuePartsP = do
  params <-
    many $ do
      void $ char ';'
      paramP
  void $ char ':'
  raw <- contentLineValueRawP
  pure (params, raw)

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   value         = *VALUE-CHAR
-- [...]
--   VALUE-CHAR    = WSP / %x21-7E / NON-US-ASCII
--   ; Any textual character
-- @
--
-- This takes the rest of the line without checking for VALUE-CHAR, so it
-- also accepts the CONTROL characters that VALUE-CHAR leaves out.
-- Lenient parsing removes those before this parser runs.
contentLineValueRawP :: P Text
contentLineValueRawP = takeRest

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- name          = iana-token / x-name
--
-- iana-token    = 1*(ALPHA / DIGIT / "-")
-- ; iCalendar identifier registered with IANA
--
-- x-name        = "X-" [vendorid "-"] 1*(ALPHA / DIGIT / "-")
-- ; Reserved for experimental use.
--
-- vendorid      = 3*(ALPHA / DIGIT)
-- ; Vendor identification
-- @
tokenTextP :: P (CI Text)
tokenTextP = CI.mk . T.pack <$> some (letterChar <|> digitChar <|> char '-')

-- | [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   VALUE-CHAR    = WSP / %x21-7E / NON-US-ASCII
--   ; Any textual character
-- @
validateValueChar :: Char -> Validation
validateValueChar c =
  declare "The character is a value character" $
    c == '\t' || (c >= ' ' && c /= '\DEL')

validateNameChar :: Char -> Validation
validateNameChar c = declare "The character is a name character" $ Char.isAsciiUpper c || Char.isAsciiLower c || Char.isDigit c || c == '-'

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   vendorid      = 3*(ALPHA / DIGIT)
--   ; Vendor identification
-- @
{-# ANN validateVendorIdChar ("DisableMutations" :: String) #-}
validateVendorIdChar :: Char -> Validation
validateVendorIdChar c =
  declare "The character is a letter or a digit" $
    Char.isAsciiUpper c || Char.isAsciiLower c || Char.isDigit c

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   param         = param-name "=" param-value *("," param-value)
--   ; Each property defines the specific ABNF for the parameters
--   ; allowed on the property.  Refer to specific properties for
--   ; precise parameter ABNF.
-- @
--
-- [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
--
-- @
-- Some properties and parameters allow a list of values.  Values in a
-- list of values MUST be separated by a COMMA character.  There is no
-- significance to the order of values in a list.  For those parameter
-- values (such as those that specify URI values) that are specified in
-- quoted-strings, the individual quoted-strings are separated by a
-- COMMA character.
-- @
paramP :: P (ParamName, NonEmpty ParamValue)
paramP = do
  name <- paramNameP
  void $ char' '='
  firstValue <- paramValueP
  restOfValues <- many $ do
    void $ char' ','
    paramValueP
  pure (name, firstValue :| restOfValues)

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   param-name    = iana-token / x-name
-- @
paramNameP :: P ParamName
paramNameP = ParamName <$> tokenTextP

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   param-value   = paramtext / quoted-string
-- @
paramValueP :: P ParamValue
paramValueP =
  (ParamValueQuoted <$> quotedStringP)
    <|> (ParamValueUnquoted <$> paramTextP)

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   paramtext     = *SAFE-CHAR
-- @
paramTextP :: P (CI Text)
paramTextP = CI.mk . unescapeParamValue . T.pack <$> many safeCharP

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   quoted-string = DQUOTE *QSAFE-CHAR DQUOTE
-- @
quotedStringP :: P Text
quotedStringP = do
  void $ char' '"'
  t <- unescapeParamValue . T.pack <$> many qSafeCharP
  void $ char' '"'
  pure t

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   QSAFE-CHAR    = WSP / %x21 / %x23-7E / NON-US-ASCII
--   ; Any character except CONTROL and DQUOTE
-- @
qSafeCharP :: P Char
qSafeCharP = satisfy $ validationIsValid . validateQSafeChar

validateQSafeChar :: Char -> Validation
validateQSafeChar c =
  declare "The character is a quote-safe character" $
    c == '\t' || (c >= ' ' && c `notElem` ['"', '\DEL'])

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   SAFE-CHAR     = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-7E
--                 / NON-US-ASCII
--   ; Any character except CONTROL, DQUOTE, ";", ":", ","
-- [...]
--   NON-US-ASCII  = UTF8-2 / UTF8-3 / UTF8-4
--   ; UTF8-2, UTF8-3, and UTF8-4 are defined in [RFC3629]
--
--   CONTROL       = %x00-08 / %x0A-1F / %x7F
--   ; All the controls except HTAB
-- @
safeCharP :: P Char
safeCharP = satisfy $ validationIsValid . validateSafeChar

validateSafeChar :: Char -> Validation
validateSafeChar c =
  declare "The character is a safe character" $
    c == '\t' || (c >= ' ' && c `notElem` ['"', ',', ':', ';', '\DEL'])

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
contentLineB :: ContentLine -> Text.Builder
contentLineB ContentLine {..} =
  mconcat
    [ contentLineNameB contentLineName,
      contentLineValueB contentLineValue
    ]

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- [...]
-- value         = *VALUE-CHAR
-- [...]
-- VALUE-CHAR    = WSP / %x21-7E / NON-US-ASCII
-- ; Any textual character
--
-- NON-US-ASCII  = UTF8-2 / UTF8-3 / UTF8-4
-- ; UTF8-2, UTF8-3, and UTF8-4 are defined in [RFC3629]
--
-- CONTROL       = %x00-08 / %x0A-1F / %x7F
-- ; All the controls except HTAB
-- @
contentLineValueB :: ContentLineValue -> Text.Builder
contentLineValueB ContentLineValue {..} =
  mconcat
    [ contentLineParamsB contentLineValueParams,
      LTB.singleton ':',
      LTB.fromText contentLineValueRaw
    ]

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- name          = iana-token / x-name
--
-- iana-token    = 1*(ALPHA / DIGIT / "-")
-- ; iCalendar identifier registered with IANA
--
-- x-name        = "X-" [vendorid "-"] 1*(ALPHA / DIGIT / "-")
-- ; Reserved for experimental use.
--
-- vendorid      = 3*(ALPHA / DIGIT)
-- ; Vendor identification
-- @
renderContentLineName :: ContentLineName -> Text
renderContentLineName = LT.toStrict . LTB.toLazyText . contentLineNameB

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- name          = iana-token / x-name
--
-- iana-token    = 1*(ALPHA / DIGIT / "-")
-- ; iCalendar identifier registered with IANA
--
-- x-name        = "X-" [vendorid "-"] 1*(ALPHA / DIGIT / "-")
-- ; Reserved for experimental use.
--
-- vendorid      = 3*(ALPHA / DIGIT)
-- ; Vendor identification
-- @
contentLineNameB :: ContentLineName -> Text.Builder
contentLineNameB = LTB.fromText . CI.original . unContentLineName

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- contentline   = name *(";" param ) ":" value CRLF
-- ; This ABNF is just a general definition for an initial parsing
-- ; of the content line into its property name, parameter list,
-- ; and value string
--
-- ; When parsing a content line, folded lines MUST first
-- ; be unfolded according to the unfolding procedure
-- ; described above.  When generating a content line, lines
-- ; longer than 75 octets SHOULD be folded according to
-- ; the folding procedure described above.
-- @
contentLineParamsB :: Map ParamName (NonEmpty ParamValue) -> Text.Builder
contentLineParamsB = foldMap go . M.toList
  where
    go :: (ParamName, NonEmpty ParamValue) -> Text.Builder
    go (key, values) =
      if isRepeatableParameter key
        then foldMap (paramB key . pure) values
        else paramB key values

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param         = param-name "=" param-value *("," param-value)
-- ; Each property defines the specific ABNF for the parameters
-- ; allowed on the property.  Refer to specific properties for
-- ; precise parameter ABNF.
-- @
paramB :: ParamName -> NonEmpty ParamValue -> Text.Builder
paramB key values =
  mconcat
    [ LTB.singleton ';',
      paramNameB key,
      LTB.singleton '=',
      paramValuesB values
    ]

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param         = param-name "=" param-value *("," param-value)
-- ; Each property defines the specific ABNF for the parameters
-- ; allowed on the property.  Refer to specific properties for
-- ; precise parameter ABNF.
-- @
paramValuesB :: NonEmpty ParamValue -> Text.Builder
paramValuesB = mconcat . intersperse (LTB.singleton ',') . map paramValueB . NE.toList

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param-name    = iana-token / x-name
-- @
paramNameB :: ParamName -> Text.Builder
paramNameB = LTB.fromText . CI.original . unParamName

-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- param-value   = paramtext / quoted-string
--
-- paramtext     = *SAFE-CHAR
-- [...]
-- quoted-string = DQUOTE *QSAFE-CHAR DQUOTE
--
-- QSAFE-CHAR    = WSP / %x21 / %x23-7E / NON-US-ASCII
-- ; Any character except CONTROL and DQUOTE
--
-- SAFE-CHAR     = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-7E
--               / NON-US-ASCII
-- ; Any character except CONTROL, DQUOTE, ";", ":", ","
-- @
paramValueB :: ParamValue -> Text.Builder
paramValueB = \case
  -- From [RFC 6868 Section 3](https://datatracker.ietf.org/doc/html/rfc6868#section-3)
  --
  -- @
  -- This specification defines the ^ character (U+005E -- Circumflex
  -- Accent) as an escape character in parameter values whose value type
  -- is defined using the "param-value" syntax element (Section 3.1 of
  -- iCalendar [RFC5545] and Section 3.3 of vCard [RFC6350]).  The
  -- \^-escaping mechanism can be used when the value is either unquoted or
  -- quoted (i.e., whether or not the value is surrounded by double-
  -- quotes).
  -- @
  ParamValueUnquoted c -> LTB.fromText (escapeParamValue (CI.original c))
  ParamValueQuoted t ->
    mconcat
      [ LTB.singleton '"',
        LTB.fromText (escapeParamValue t),
        LTB.singleton '"'
      ]

-- | Escape a parameter value
--
-- From [RFC 6868 Section 3](https://datatracker.ietf.org/doc/html/rfc6868#section-3)
--
-- @
-- When generating iCalendar or vCard parameter values, the following
-- apply:
--
-- o  formatted text line breaks are encoded into ^n (U+005E, U+006E)
--
-- o  the ^ character (U+005E) is encoded into ^^ (U+005E, U+005E)
--
-- o  the " character (U+0022) is encoded into ^' (U+005E, U+0027)
-- @
--
-- @
-- When converting between iCalendar and vCard text-based data formats
-- and alternative data-format representations such as XML (as described
-- in [RFC6321] and [RFC6351], respectively), implementations MUST
-- ensure that parameter value escape sequences are generated correctly
-- in the text-based format and are decoded when the parameter values
-- appear in the alternate data formats.
-- @
--
-- This library has no alternative data formats, so it only escapes when
-- rendering the text-based format.
escapeParamValue :: Text -> Text
escapeParamValue = T.concatMap go
  where
    -- FIXME this could probably go a LOT faster but we need to benchmark it
    go = \case
      '\n' -> "^n"
      '^' -> "^^"
      '"' -> "^'"
      c -> T.singleton c

-- | Un-escape a parameter value
--
-- From [RFC 6868 Section 3](https://datatracker.ietf.org/doc/html/rfc6868#section-3)
--
-- @
-- When parsing iCalendar or vCard parameter values, the following
-- apply:
--
-- o  the character sequence ^n (U+005E, U+006E) is decoded into an
--    appropriate formatted line break according to the type of system
--    being used
--
-- o  the character sequence ^^ (U+005E, U+005E) is decoded into the ^
--    character (U+005E)
--
-- o  the character sequence ^' (U+005E, U+0027) is decoded into the "
--    character (U+0022)
--
-- o  if a ^ (U+005E) character is followed by any character other than
--    the ones above, parsers MUST leave both the ^ and the following
--    character in place
-- @
--
-- [Erratum 4374](https://www.rfc-editor.org/errata/eid4374)
--
-- @
-- It should say:
--
-- When parsing iCalendar or vCard parameter values, the following
-- apply:
--
-- o  first all occurrences of the character sequence ^n (U+005E,
--    U+006E) is decoded into an appropriate formatted line break
--    according to the type of system being used
--
-- o  second all occurrences of the character sequence ^' (U+005E,
--    U+0027) is decoded into the " character (U+0022)
--
-- o  third all occurrences of the character sequence ^^ (U+005E,
--    U+005E) is decoded into the ^ character (U+005E)
--
-- o  if a ^ (U+005E) character is followed by any character other than
--    the ones above, parsers MUST leave both the ^ and the following
--    character in place
-- @
--
-- That erratum is only reported, and we do not follow it.
-- Escaping turns a ^ before an n into ^^n, which the erratum decodes into a ^
-- and a line break, so a value would not survive being rendered and parsed.
-- Decoding from left to right does give back the original value.
-- No implementation that we test with decodes in the order of the erratum.
unescapeParamValue :: Text -> Text
unescapeParamValue = T.pack . go . T.unpack
  where
    -- FIXME this could probably go a LOT faster

    go = \case
      [] -> []
      '^' : 'n' : rest -> '\n' : go rest
      '^' : '^' : rest -> '^' : go rest
      '^' : '\'' : rest -> '"' : go rest
      c : rest -> c : go rest

-- | [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
--
-- @
-- Property parameters with values containing a COLON character, a
-- SEMICOLON character or a COMMA character MUST be placed in quoted
-- text.
-- @
--
-- Control characters are quoted too, although QSAFE-CHAR does not allow
-- them either.
haveToQuoteText :: Text -> Bool
haveToQuoteText = T.any haveToQuoteChar

haveToQuoteChar :: Char -> Bool
haveToQuoteChar = \case
  ';' -> True
  ':' -> True
  ',' -> True
  c -> Char.isControl c
