{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.CalAddress.Gen where

import Data.Char (toUpper)
import Data.GenValidity
import Data.GenValidity.ByteString ()
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Containers ()
import Data.GenValidity.Text ()
import Data.GenValidity.Time ()
import Data.GenValidity.URI (genURI)
import Data.List (intercalate)
import ICal.PropertyType hiding (URI (..))
import Network.URI (URI (..))
import Test.QuickCheck
import Text.Printf (printf)

instance GenValid CalAddress where
  genValid = CalAddress <$> genURI

-- | A mailto URI with an email address in it, either before the headers or in
-- one of them
genEmailCalAddress :: Gen CalAddress
genEmailCalAddress = do
  scheme <- genMailtoScheme
  recipients <- genEmailAddress
  before <- genListOf genMailtoHeader
  after <- genListOf genMailtoHeader
  (path, headers) <-
    oneof
      [ pure (recipients, before ++ after),
        do
          name <- elements ["to", "To", "TO", "%74o"]
          firstRecipients <- oneof [pure "", genEmailAddressPart, genEmailAddress]
          pure (firstRecipients, concat [before, [concat [name, "=", recipients]], after])
      ]
  fragment <- genMailtoText
  pure $
    CalAddress
      URI
        { uriScheme = scheme,
          uriAuthority = Nothing,
          uriPath = path,
          uriQuery = if null headers then "" else '?' : intercalate "&" headers,
          uriFragment = if null fragment then "" else '#' : fragment
        }

-- | The scheme of a mailto URI, in any case
genMailtoScheme :: Gen String
genMailtoScheme = mapM (\c -> elements [c, toUpper c]) "mailto:"

genMailtoHeader :: Gen String
genMailtoHeader = (\name value -> concat [name, "=", value]) <$> genMailtoText <*> genMailtoText

-- | An email address, encoded for a mailto URI
genEmailAddress :: Gen String
genEmailAddress = do
  localPart <- genEmailAddressPart
  at <- elements ["@", "%40"]
  domain <- genEmailAddressPart
  pure $ concat [localPart, at, domain]

-- | This starts with a letter, so that the start of a URI with this does not
-- look like the start of an authority.
genEmailAddressPart :: Gen String
genEmailAddressPart = (:) <$> elements ['a' .. 'z'] <*> genMailtoText

-- | Text without the characters that are reserved in a mailto URI
--
-- [RFC 2368 section 2](https://datatracker.ietf.org/doc/html/rfc2368#section-2)
--
-- @
-- Within mailto URLs, the characters "?", "=", "&" are reserved.
-- @
genMailtoText :: Gen String
genMailtoText =
  concat
    <$> genListOf
      ( frequency
          [ (4, pure <$> elements (concat [['a' .. 'z'], ['A' .. 'Z'], ['0' .. '9']])),
            (1, pure <$> elements "-._~!$'()*+,;:/"),
            (1, printf <$> elements ["%%%02X", "%%%02x"] <*> (choose (0, 255) :: Gen Int))
          ]
      )
