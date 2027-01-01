{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

module ICal.PropertyType.XMLReference
  ( XMLReference (..),
    hasAnchor,
  )
where

import Conformance
import Control.DeepSeq
import Data.Maybe (isJust, isNothing)
import Data.Proxy
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter.ValueDataType
import ICal.PropertyType.Class
import ICal.PropertyType.URI
import ICal.Repair
import qualified Network.URI as Network

-- | XML reference
--
-- [section 7 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-7)
--
-- @
-- XML-REFERENCE:  VALUE=XML-REFERENCE indicates that the associated
--    value references an associated XML artifact and is a URI with an
--    XPointer anchor value.  The XPointer is defined in
--    [W3C.WD-xptr-xpointer-20021219], and its use as an anchor is
--    defined in [W3C.REC-xptr-framework-20030325].
-- @
--
-- [section 2 of RFC 9253](https://datatracker.ietf.org/doc/html/rfc9253#section-2)
--
-- @
-- XML-REFERENCE:  In an XML environment, it may be necessary to refer
--    to a fragment of an external XML artifact.  This value is a URI
--    with an XPointer anchor value.  The XPointer is defined in
--    [W3C.WD-xptr-xpointer-20021219], and its use as an anchor is
--    defined in [W3C.REC-xptr-framework-20030325].
-- @
newtype XMLReference = XMLReference {unXMLReference :: URI}
  deriving (Show, Eq, Ord, Generic)

instance Validity XMLReference where
  validate = validateXMLReference

{-# ANN validateXMLReference ("DisableMutations" :: String) #-}
validateXMLReference :: XMLReference -> Validation
validateXMLReference x =
  mconcat
    [ genericValidate x,
      declare "The URI has an anchor" $ hasAnchor (unXMLReference x)
    ]

instance NFData XMLReference

instance IsPropertyType XMLReference where
  propertyTypeValueType Proxy = ValueDataTypeXMLReference

  -- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
  --
  -- @
  -- uri = <As defined in Section 3 of [RFC3986]>
  -- @
  propertyTypeP clv = do
    let t = contentLineValueRaw clv
    encoded <- infallible $ encodeFragmentBrackets t
    uri <- propertyTypeP clv {contentLineValueRaw = encoded}
    if hasAnchor uri
      then pure $ XMLReference uri
      else unfixableError $ PropertyTypeParseErrorXMLReferenceWithoutAnchor t

  -- [section 3.3.13](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.13)
  --
  -- @
  -- uri = <As defined in Section 3 of [RFC3986]>
  -- @
  propertyTypeB = propertyTypeB . unXMLReference

-- | Encode the square brackets in the fragment of a URI that has them, if that
-- makes it a URI.
--
-- [RFC 3986 section 3.5](https://datatracker.ietf.org/doc/html/rfc3986#section-3.5)
--
-- @
-- fragment    = *( pchar / "/" / "?" )
-- @
--
-- Needs an erratum: The example of an XML-REFERENCE has square brackets in
-- its fragment, as XPointer predicates do, but the grammar of a fragment does
-- not allow them.
-- We follow the grammar, so strict parsing refuses the example.
-- Issue: https://github.com/NorfairKing/ical/issues/249
-- Erratum: not submitted yet
--
-- The brackets around an IPv6 address are before the fragment, and belong
-- there.
encodeFragmentBrackets :: Text -> Conform Void PropertyTypeFixableError Void Text
encodeFragmentBrackets t = do
  let encodeBracket :: Char -> Text
      encodeBracket = \case
        '[' -> T.pack "%5B"
        ']' -> T.pack "%5D"
        c -> T.singleton c
  let (beforeFragment, fragment) = T.breakOn (T.pack "#") t
  let encoded = T.append beforeFragment (T.concatMap encodeBracket fragment)
  if isNothing (parseURI t) && isJust (parseURI encoded)
    then do
      emitFixableError $ PropertyTypeFixableErrorXMLReferenceUnencodedBrackets t
      pure encoded
    else pure t

hasAnchor :: URI -> Bool
hasAnchor = (`notElem` ["", "#"]) . Network.uriFragment . unURI
