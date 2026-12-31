{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.PropertyType.Binary
  ( Binary (..),
    parseBinary,
    Base64Error (..),
    renderBase64Error,
    renderBinary,
  )
where

import Conformance
import Control.DeepSeq
import Data.Bifunctor (bimap)
import Data.ByteString (ByteString)
import Data.ByteString.Base64
import Data.Proxy
import Data.String
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Validity
import Data.Validity.ByteString ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
#if MIN_VERSION_base64(1,0,0)
import Data.Base64.Types
#endif

-- | Binary
--
-- === [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
--
-- @
-- Value Name:  BINARY
--
-- Purpose:  This value type is used to identify properties that contain
--    a character encoding of inline binary data.  For example, an
--    inline attachment of a document might be included in an iCalendar
--    object.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     binary     = *(4b-char) [b-end]
--     ; A "BASE64" encoded character string, as defined by [RFC4648].
--
--     b-end      = (2b-char "==") / (3b-char "=")
--
--     b-char = ALPHA / DIGIT / "+" / "/"
--
-- Description:  Property values with this value type MUST also include
--    the inline encoding parameter sequence of ";ENCODING=BASE64".
--    That is, all inline binary data MUST first be character encoded
--    using the "BASE64" encoding method defined in [RFC2045].  No
--    additional content value encoding (i.e., BACKSLASH character
--    encoding, see Section 3.3.11) is defined for this value type.
-- Example:  The following is an example of a "BASE64" encoded binary
--    value data:
--
--   ATTACH;FMTTYPE=image/vnd.microsoft.icon;ENCODING=BASE64;VALUE
--    =BINARY:AAABAAEAEBAQAAEABAAoAQAAFgAAACgAAAAQAAAAIAAAAAEABAAA
--    AAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAAAAgIAAAICAgADAwMAA////AAAA
--    AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
--    AAAAAAAAAAAAAAAAAAAAAAMwAAAAAAABNEMQAAAAAAAkQgAAAAAAJEREQgAA
--    ACECQ0QgEgAAQxQzM0E0AABERCRCREQAADRDJEJEQwAAAhA0QwEQAAAAAERE
--    AAAAAAAAREQAAAAAAAAkQgAAAAAAAAMgAAAAAAAAAAAAAAAAAAAAAAAAAAAA
--    AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
--    AAAAAAAAAAAA
-- @
newtype Binary = Binary {unBinary :: ByteString}
  deriving (Show, Eq, Ord, Generic)

instance IsString Binary where
  fromString s = case parseBinary (fromString s) of
    Left err -> error $ show @Base64Error err
    Right b -> b

instance Validity Binary

instance NFData Binary

instance IsPropertyType Binary where
  propertyTypeValueType Proxy = ValueDataTypeBinary
  propertyTypeP = binaryP
  propertyTypeB = binaryB

-- | [section 3.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.3)
--
-- @
-- Binary content information in an iCalendar object SHOULD be
-- referenced using a URI within a property value.  That is, the binary
-- content information SHOULD be placed in an external MIME entity that
-- can be referenced by a URI from within the iCalendar object.  In
-- applications where this is not feasible, binary content information
-- can be included within an iCalendar object, but only after first
-- encoding it into text using the "BASE64" encoding method defined in
-- [RFC4648].  Inline binary content SHOULD only be used in applications
-- whose special circumstances demand that an iCalendar object be
-- expressed as a single entity.  A property containing inline binary
-- content information MUST specify the "ENCODING" property parameter.
-- Binary content information placed external to the iCalendar object
-- MUST be referenced by a uniform resource identifier (URI).
-- @
--
-- [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
--
-- @
-- binary     = *(4b-char) [b-end]
-- ; A "BASE64" encoded character string, as defined by [RFC4648].
--
-- b-end      = (2b-char "==") / (3b-char "=")
--
-- b-char = ALPHA / DIGIT / "+" / "/"
-- @
binaryP ::
  ContentLineValue ->
  Conform PropertyTypeParseError PropertyTypeFixableError Void Binary
binaryP ContentLineValue {..} = do
  mEncoding <-
    propertyTypeParameterP $
      optionalParam contentLineValueParams
  case mEncoding of
    -- A missing or 8BIT encoding could be a fixable error that reads the value
    -- as BASE64 or as its octets instead, which it is not yet.
    Nothing -> unfixableError $ PropertyTypeParseErrorUnparseableBinary contentLineValueRaw "No ENCODING=BASE64 found for BINARY value"
    Just Encoding8Bit -> unfixableError $ PropertyTypeParseErrorUnparseableBinary contentLineValueRaw "ENCODING=8BIT found for BINARY value instead of ENCODING=BASE64"
    Just EncodingBase64 -> case parseBinary contentLineValueRaw of
      Left err -> unfixableError $ PropertyTypeParseErrorUnparseableBinary contentLineValueRaw (renderBase64Error err)
      Right b -> pure b

-- [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
--
-- @
-- binary     = *(4b-char) [b-end]
-- ; A "BASE64" encoded character string, as defined by [RFC4648].
--
-- b-end      = (2b-char "==") / (3b-char "=")
--
-- b-char = ALPHA / DIGIT / "+" / "/"
-- @
binaryB :: Binary -> ContentLineValue
binaryB = insertParam EncodingBase64 . mkSimpleContentLineValue . renderBinary

-- | Why a text is not BASE64
data Base64Error
  = -- | The base64 library could not decode it, for the reason it gives
    Base64ErrorUndecodable !Text
  deriving (Show, Eq, Ord, Generic)

renderBase64Error :: Base64Error -> Text
renderBase64Error = \case
  -- [check:ref Base64ErrorUndecodable]
  Base64ErrorUndecodable reason -> reason

#if MIN_VERSION_base64(1,0,0)
-- [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
--
-- @
-- binary     = *(4b-char) [b-end]
-- ; A "BASE64" encoded character string, as defined by [RFC4648].
--
-- b-end      = (2b-char "==") / (3b-char "=")
--
-- b-char = ALPHA / DIGIT / "+" / "/"
-- @
parseBinary :: Text -> Either Base64Error Binary
parseBinary t = bimap Base64ErrorUndecodable Binary (decodeBase64Untyped (TE.encodeUtf8 t))

-- [section 3.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.1)
--
-- @
-- binary     = *(4b-char) [b-end]
-- ; A "BASE64" encoded character string, as defined by [RFC4648].
--
-- b-end      = (2b-char "==") / (3b-char "=")
--
-- b-char = ALPHA / DIGIT / "+" / "/"
-- @
renderBinary :: Binary -> Text
renderBinary = extractBase64 . encodeBase64 . unBinary
#else
parseBinary :: Text -> Either Base64Error Binary
parseBinary t = bimap Base64ErrorUndecodable Binary (decodeBase64 (TE.encodeUtf8 t))

renderBinary :: Binary -> Text
renderBinary = encodeBase64 . unBinary
#endif
