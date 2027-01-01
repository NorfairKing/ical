{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.URI
  ( URI (..),
    parseURI,
    renderURI,
  )
where

import Conformance
import Control.DeepSeq
import Control.Monad (when)
import Data.Maybe (isJust)
import Data.Proxy
import Data.String
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Validity.URI
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter.ValueDataType
import ICal.PropertyType.Class
import ICal.Repair
import qualified Network.URI as Network

-- | URI
--
-- === [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
--
-- @
-- Value Name:  URI
--
-- Purpose:  This value type is used to identify values that contain a
--    uniform resource identifier (URI) type of reference to the
--    property value.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     uri = <As defined in Section 3 of [RFC3986]>
--
-- Description:  This value type might be used to reference binary
--    information, for values that are large, or otherwise undesirable
--    to include directly in the iCalendar object.
--
--    Property values with this value type MUST follow the generic URI
--    syntax defined in [RFC3986].
--
--    When a property parameter value is a URI value type, the URI MUST
--    be specified as a quoted-string value.
--
--    No additional content value encoding (i.e., BACKSLASH character
--    encoding, see Section 3.3.11) is defined for this value type.
--
-- Example:  The following is a URI for a network file:
--
--     http://example.com/my-report.txt
-- @
newtype URI = URI {unURI :: Network.URI} -- Consider not making this a newtype.
  deriving (Show, Eq, Ord, Generic)

instance Validity URI where
  validate = validateURI

{-# ANN validateURI ("DisableMutations" :: String) #-}
validateURI :: URI -> Validation
validateURI u =
  mconcat
    [ genericValidate u,
      -- uri = <As defined in Section 3 of [RFC3986]>
      -- which requires a scheme, unlike a relative reference.
      --
      -- [RFC 3986 section 3](https://datatracker.ietf.org/doc/html/rfc3986#section-3)
      --
      -- @
      -- URI         = scheme ":" hier-part [ "?" query ] [ "#" fragment ]
      -- @
      --
      -- [RFC 3986 section 3](https://datatracker.ietf.org/doc/html/rfc3986#section-3)
      --
      -- @
      -- The scheme and path components are required, though the path may be
      -- empty (no characters).
      -- @
      declare "The URI has a scheme" $ not $ null $ Network.uriScheme $ unURI u
    ]

instance NFData URI

instance IsString URI where
  fromString s = case parseURI (fromString s) of
    Nothing -> error $ unwords ["unparseable URI in literal string:", s]
    Just ca -> ca

instance IsPropertyType URI where
  propertyTypeValueType Proxy = ValueDataTypeURI

  -- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
  --
  -- @
  -- uri = <As defined in Section 3 of [RFC3986]>
  -- @
  propertyTypeP clv = do
    let t = contentLineValueRaw clv
    case parseURI t of
      Just uri -> pure uri
      Nothing ->
        infallible (decodeURIEncodedAsText t)
          >>= maybe (unfixableError $ PropertyTypeParseErrorUnparseableURI t) pure

  -- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
  --
  -- @
  -- uri = <As defined in Section 3 of [RFC3986]>
  -- @
  propertyTypeB = mkSimpleContentLineValue . renderURI

-- | Decode a URI that was encoded as if it were a TEXT, if that is what it is.
--
-- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
--
-- @
-- No additional content value encoding (i.e., BACKSLASH character
-- encoding, see Section 3.3.11) is defined for this value type.
-- @
--
-- However, some providers incorrectly encode commas in URLs, such as Google on
-- 2023-09-27.
--
-- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
--
-- @
-- For example, if a new property
-- "FOO" were defined with a default value type of URI and a URI value
-- with a comma was used, an iCalendar generator not aware of this fact
-- would likely treat the property value as "TEXT" and apply backslash
-- escaping to the comma in the value, effectively making it an invalid
-- URI value.
-- @
--
-- The encoding as TEXT is one mistake to report, so what is wrong with the
-- details of that encoding does not matter.
decodeURIEncodedAsText :: Text -> Conform Void PropertyTypeFixableError Void (Maybe URI)
decodeURIEncodedAsText t = do
  let decoded = either absurd fst $ runConformLenient $ parseText t
  let mURI = parseURI decoded
  when (isJust mURI) $ emitFixableError $ PropertyTypeFixableErrorUrlTextEncoded t
  pure mURI

-- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
--
-- @
-- uri = <As defined in Section 3 of [RFC3986]>
-- @
parseURI :: Text -> Maybe URI
parseURI = fmap URI . Network.parseURI . T.unpack

-- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
--
-- @
-- uri = <As defined in Section 3 of [RFC3986]>
-- @
renderURI :: URI -> Text
renderURI = T.pack . dangerousURIToString . unURI
