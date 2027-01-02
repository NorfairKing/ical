{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The grammar of language tags, without the registry of their subtags.
--
-- [RFC 5646 section 2.2.9](https://datatracker.ietf.org/doc/html/rfc5646#section-2.2.9)
--
-- @
-- A tag is considered "well-formed" if it conforms to the ABNF
-- (Section 2.1).  Language tags may be well-formed in terms of syntax
-- but not valid in terms of content.
-- @
--
-- The registry changes over time, so whether a tag is in it cannot be a
-- question for the validity of a value.
module ICal.Parameter.LanguageTag
  ( isLanguageTag,
    irregularLanguageTags,
  )
where

import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import qualified Data.Char as Char
import Data.Text (Text)
import qualified Data.Text as T

-- | Whether this is a well-formed language tag.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- Language-Tag  = langtag             ; normal language tags
--               / privateuse          ; private use tag
--               / grandfathered       ; grandfathered tags
-- @
--
-- The grandfathered tags that are regular are normal language tags as well, so
-- only the irregular ones need a look of their own.
--
-- @
-- regular       = "art-lojban"        ; these tags match the 'langtag'
--               / "cel-gaulish"       ; production, but their subtags
-- @
--
-- Some characters outside of ASCII are equal to an ASCII letter when the case
-- is ignored, such as the Kelvin sign, so the characters have to be looked at
-- as they are written.
isLanguageTag :: CI Text -> Bool
isLanguageTag tag =
  let subtags :: [Text]
      subtags = T.splitOn "-" (CI.foldedCase tag)
   in T.all isLanguageTagChar (CI.original tag)
        && (isNormalLanguageTag subtags || isPrivateUse subtags || tag `elem` irregularLanguageTags)

-- | Whether a character can be in a language tag at all.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- Subtags, in turn, are a sequence of alphanumeric
-- characters (letters and digits), distinguished and separated from
-- other subtags in a tag by a hyphen ("-", [Unicode] U+002D).
-- @
isLanguageTagChar :: Char -> Bool
isLanguageTagChar c = Char.isAsciiUpper c || Char.isAsciiLower c || Char.isDigit c || c == '-'

-- | Whether these lower-case subtags are a @langtag@.
--
-- The length and the characters of a subtag tell which part it is, so each part
-- can be taken from the front without ever having to go back.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- langtag       = language
--                 ["-" script]
--                 ["-" region]
--                 *("-" variant)
--                 *("-" extension)
--                 ["-" privateuse]
-- @
isNormalLanguageTag :: [Text] -> Bool
isNormalLanguageTag subtags =
  case withoutLanguage subtags of
    Nothing -> False
    Just afterLanguage ->
      let rest :: [Text]
          rest = withoutExtensions $ withoutVariants $ withoutRegion $ withoutScript afterLanguage
       in null rest || isPrivateUse rest

-- | The subtags after the language, if they start with one.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- language      = 2*3ALPHA            ; shortest ISO 639 code
--                 ["-" extlang]       ; sometimes followed by
--                                     ; extended language subtags
--               / 4ALPHA              ; or reserved for future use
--               / 5*8ALPHA            ; or registered language subtag
-- @
withoutLanguage :: [Text] -> Maybe [Text]
withoutLanguage = \case
  subtag : rest
    | isAlphabetic subtag && hasLengthBetween 2 3 subtag -> Just (withoutExtendedLanguage rest)
    | isAlphabetic subtag && hasLengthBetween 4 8 subtag -> Just rest
  _ -> Nothing

-- | The subtags after the extended language, if they start with one.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- extlang       = 3ALPHA              ; selected ISO 639 codes
--                 *2("-" 3ALPHA)      ; permanently reserved
-- @
withoutExtendedLanguage :: [Text] -> [Text]
withoutExtendedLanguage subtags =
  let isExtendedLanguageSubtag :: Text -> Bool
      isExtendedLanguageSubtag subtag = isAlphabetic subtag && T.length subtag == 3
      (candidates, rest) = splitAt 3 subtags
   in dropWhile isExtendedLanguageSubtag candidates ++ rest

-- | The subtags after the script, if they start with one.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- script        = 4ALPHA              ; ISO 15924 code
-- @
withoutScript :: [Text] -> [Text]
withoutScript = \case
  subtag : rest | isAlphabetic subtag && T.length subtag == 4 -> rest
  subtags -> subtags

-- | The subtags after the region, if they start with one.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- region        = 2ALPHA              ; ISO 3166-1 code
--               / 3DIGIT              ; UN M.49 code
-- @
withoutRegion :: [Text] -> [Text]
withoutRegion = \case
  subtag : rest
    | isAlphabetic subtag && T.length subtag == 2 -> rest
    | T.all Char.isDigit subtag && T.length subtag == 3 -> rest
  subtags -> subtags

-- | The subtags after the variants.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- variant       = 5*8alphanum         ; registered variants
--               / (DIGIT 3alphanum)
-- @
withoutVariants :: [Text] -> [Text]
withoutVariants =
  let isVariant :: Text -> Bool
      isVariant subtag =
        hasLengthBetween 5 8 subtag
          || (T.length subtag == 4 && T.all Char.isDigit (T.take 1 subtag))
   in dropWhile isVariant

-- | The subtags after the extensions.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- extension     = singleton 1*("-" (2*8alphanum))
--
--                                     ; Single alphanumerics
--                                     ; "x" reserved for private use
-- singleton     = DIGIT               ; 0 - 9
--               / %x41-57             ; A - W
--               / %x59-5A             ; Y - Z
--               / %x61-77             ; a - w
--               / %x79-7A             ; y - z
-- @
withoutExtensions :: [Text] -> [Text]
withoutExtensions = \case
  singleton : subtag : rest
    | T.length singleton == 1 && singleton /= "x" && hasLengthBetween 2 8 subtag ->
        withoutExtensions $ dropWhile (hasLengthBetween 2 8) rest
  subtags -> subtags

-- | Whether these lower-case subtags are a @privateuse@.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- privateuse    = "x" 1*("-" (1*8alphanum))
-- @
isPrivateUse :: [Text] -> Bool
isPrivateUse = \case
  "x" : subtags -> not (null subtags) && all (hasLengthBetween 1 8) subtags
  _ -> False

isAlphabetic :: Text -> Bool
isAlphabetic = T.all Char.isAsciiLower

hasLengthBetween :: Int -> Int -> Text -> Bool
hasLengthBetween shortest longest subtag =
  T.length subtag >= shortest && T.length subtag <= longest

-- | The grandfathered tags that are no normal language tags.
--
-- [RFC 5646 section 2.1](https://datatracker.ietf.org/doc/html/rfc5646#section-2.1)
--
-- @
-- grandfathered = irregular           ; non-redundant tags registered
--               / regular             ; during the RFC 3066 era
--
-- irregular     = "en-GB-oed"         ; irregular tags do not match
--               / "i-ami"             ; the 'langtag' production and
--               / "i-bnn"             ; would not otherwise be
--               / "i-default"         ; considered 'well-formed'
--               / "i-enochian"        ; These tags are all valid,
--               / "i-hak"             ; but most are deprecated
--               / "i-klingon"         ; in favor of more modern
--               / "i-lux"             ; subtags or subtag
--               / "i-mingo"           ; combination
--               / "i-navajo"
--               / "i-pwn"
--               / "i-tao"
--               / "i-tay"
--               / "i-tsu"
--               / "sgn-BE-FR"
--               / "sgn-BE-NL"
--               / "sgn-CH-DE"
-- @
irregularLanguageTags :: [CI Text]
irregularLanguageTags =
  [ "en-GB-oed",
    "i-ami",
    "i-bnn",
    "i-default",
    "i-enochian",
    "i-hak",
    "i-klingon",
    "i-lux",
    "i-mingo",
    "i-navajo",
    "i-pwn",
    "i-tao",
    "i-tay",
    "i-tsu",
    "sgn-BE-FR",
    "sgn-BE-NL",
    "sgn-CH-DE"
  ]
