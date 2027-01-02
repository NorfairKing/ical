{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.CalAddress
  ( CalAddress (..),
    parseCalAddress,
    renderCalAddress,
    isMailtoCalAddress,
    calAddressHasEmailAddress,
  )
where

import Control.DeepSeq
import qualified Data.CaseInsensitive as CI
import Data.Maybe (isNothing)
import Data.Proxy
import Data.String
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter.ValueDataType
import ICal.PropertyType.Class
import ICal.PropertyType.URI
import qualified Network.URI as Network

-- | Calendar User Address
--
-- === [section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
--
-- @
-- Value Name:  CAL-ADDRESS
--
-- Purpose:  This value type is used to identify properties that contain
--    a calendar user address.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     cal-address        = uri
--
-- Description:  The value is a URI as defined by [RFC3986] or any other
--    IANA-registered form for a URI.  When used to address an Internet
--    email transport address for a calendar user, the value MUST be a
--    mailto URI, as defined by [RFC2368].  No additional content value
--    encoding (i.e., BACKSLASH character encoding, see Section 3.3.11)
--    is defined for this value type.
--
-- Example:
--
--  mailto:jane_doe@example.com
-- @
newtype CalAddress = CalAddress {unCalAddress :: Network.URI} -- Consider not making this a newtype.
  deriving (Show, Eq, Ord, Generic)

instance Validity CalAddress where
  validate = validateCalAddress

{-# ANN validateCalAddress ("DisableMutations" :: String) #-}
validateCalAddress :: CalAddress -> Validation
validateCalAddress ca =
  mconcat
    [ genericValidate ca,
      validate $ URI $ unCalAddress ca
    ]

instance NFData CalAddress

instance IsString CalAddress where
  fromString s = case parseCalAddress (fromString s) of
    Nothing -> error $ unwords ["unparseable calendar address in literal string:", s]
    Just ca -> ca

instance IsPropertyType CalAddress where
  propertyTypeValueType Proxy = ValueDataTypeCalendarAddress

  -- [section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
  --
  -- @
  -- cal-address        = uri
  -- @
  propertyTypeP clv = do
    URI uri <- propertyTypeP clv
    pure $ CalAddress uri

  -- [section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
  --
  -- @
  -- cal-address        = uri
  -- @
  propertyTypeB = mkSimpleContentLineValue . renderCalAddress

-- [section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
--
-- @
-- cal-address        = uri
-- @
parseCalAddress :: Text -> Maybe CalAddress
parseCalAddress = fmap (CalAddress . unURI) . parseURI

-- [section 3.3.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.3)
--
-- @
-- cal-address        = uri
-- @
renderCalAddress :: CalAddress -> Text
renderCalAddress = renderURI . URI . unCalAddress

-- | Whether a calendar address is a mailto URI.
--
-- [RFC 2368 section 2](https://datatracker.ietf.org/doc/html/rfc2368#section-2)
--
-- @
-- mailtoURL  =  "mailto:" [ to ] [ headers ]
-- to         =  #mailbox
-- headers    =  "?" header *( "&" header )
-- header     =  hname "=" hvalue
-- hname      =  *urlc
-- hvalue     =  *urlc
-- [...]
-- Within mailto URLs, the characters "?", "=", "&" are reserved.
-- @
--
-- This does not check that the @to@ part is a list of mailboxes.
--
-- [RFC 3986 section 3.1](https://datatracker.ietf.org/doc/html/rfc3986#section-3.1)
--
-- @
-- Although schemes are case-
-- insensitive, the canonical form is lowercase and documents that
-- specify schemes must do so with lowercase letters.
-- @
isMailtoCalAddress :: CalAddress -> Bool
isMailtoCalAddress (CalAddress uri) =
  let isHeader :: Text -> Bool
      isHeader header = T.count "=" header == 1 && T.all (/= '?') header
   in CI.mk (Network.uriScheme uri) == "mailto:"
        && isNothing (Network.uriAuthority uri)
        && case Network.uriQuery uri of
          "" -> True
          _ : headers -> all isHeader (T.splitOn "&" (T.pack headers))

-- | Whether a calendar address is a mailto URI with an email address in it.
--
-- The grammar allows a mailto URI without any recipient, and one with its
-- recipients in a header instead.
--
-- [RFC 2368 section 2](https://datatracker.ietf.org/doc/html/rfc2368#section-2)
--
-- @
-- "#mailbox" is as specified in RFC 822 [RFC822]. This means that it
-- consists of zero or more comma-separated mail addresses, possibly
-- including "phrase" and "comment" components.
-- [...]
-- "hname" and "hvalue" are encodings of an RFC 822 header name and
-- value, respectively.
-- [...]
-- Also note that it is legal to specify both "to" and an "hname" whose
-- value is "to".
-- @
--
-- This does not parse the recipients. It only looks for an @\@@ with text on
-- both sides, which every email address has.
calAddressHasEmailAddress :: CalAddress -> Bool
calAddressHasEmailAddress address@(CalAddress uri) =
  let decoded :: Text -> Text
      decoded = T.pack . Network.unEscapeString . T.unpack
      headers :: [(Text, Text)]
      headers = map (T.breakOn "=") (T.splitOn "&" (T.drop 1 (T.pack (Network.uriQuery uri))))
      recipients :: [Text]
      recipients = T.pack (Network.uriPath uri) : [T.drop 1 value | (name, value) <- headers, CI.mk (decoded name) == "to"]
      hasEmailAddress :: Text -> Bool
      hasEmailAddress recipient =
        let (localPart, domain) = T.breakOn "@" recipient
         in not (T.null localPart) && T.length domain > 1
   in isMailtoCalAddress address && any (hasEmailAddress . decoded) recipients
