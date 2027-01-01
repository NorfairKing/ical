{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module ICal.PropertyType.FloatingPoint
  ( FloatingPoint (..),
    parseFloat,
    renderFloat,
  )
where

import Conformance
import Control.Applicative ((<|>))
import Control.DeepSeq
import Control.Monad (unless)
import qualified Data.Char as Char
import Data.List (isPrefixOf, isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Proxy
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Text ()
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.Repair
import Numeric (showFFloat)
import Text.Read

-- | Floating point number
--
-- === [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
--
-- @
-- Value Name:  FLOAT
--
-- Purpose:  This value type is used to identify properties that contain
--    a real-number value.
--
-- Format Definition:  This value type is defined by the following
--    notation:
--
--     float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
--
-- Description:  If the property permits, multiple "float" values are
--    specified by a COMMA-separated list of values.
--
--    No additional content value encoding (i.e., BACKSLASH character
--    encoding, see Section 3.3.11) is defined for this value type.
--
-- Example:
--
--     1000000.0000001
--     1.333
--     -3.14
-- @
newtype FloatingPoint = FloatingPoint {unFloatingPoint :: Double}
  deriving (Show, Eq, Ord, Generic)

instance Validity FloatingPoint where
  validate = validateFloatingPoint

{-# ANN validateFloatingPoint ("DisableMutations" :: String) #-}
validateFloatingPoint :: FloatingPoint -> Validation
validateFloatingPoint fp@FloatingPoint {..} =
  mconcat
    [ genericValidate fp,
      validateNotNaN unFloatingPoint,
      validateNotInfinite unFloatingPoint
    ]

instance NFData FloatingPoint

instance IsPropertyType FloatingPoint where
  propertyTypeValueType Proxy = ValueDataTypeFloat

  -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
  --
  -- @
  -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
  -- @
  propertyTypeP ContentLineValue {..} = FloatingPoint <$> parseFloat contentLineValueRaw

  -- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
  --
  -- @
  -- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
  -- @
  propertyTypeB = mkSimpleContentLineValue . renderFloat . unFloatingPoint

-- | @float = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]@
--
-- Anything else that Haskell's 'read' reads as a finite number, such as @1e5@,
-- is a fixable error.
--
-- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
--
-- @
-- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
-- @
parseFloat :: Text -> Conform PropertyTypeParseError PropertyTypeFixableError Void Double
parseFloat t = do
  let s = T.unpack t
  let withoutPlus = fromMaybe s (stripPrefix "+" s)
  let (sign, magnitude) = case withoutPlus of
        '-' : rest -> ("-", rest)
        _ -> ("", withoutPlus)
  let completeDot :: String -> String
      completeDot digits =
        concat
          [ if "." `isPrefixOf` digits then "0" else "",
            digits,
            if "." `isSuffixOf` digits then "0" else ""
          ]
  let readable =
        if any Char.isDigit magnitude
          then concat [sign, completeDot magnitude]
          else withoutPlus
  case readMaybe readable of
    Just d | not (isNaN d) && not (isInfinite d) -> d <$ infallible (reportFloatNotInGrammar t)
    _ -> unfixableError $ PropertyTypeParseErrorUnparseableFloatingPoint t

-- | Report a readable number that the grammar does not allow.
--
-- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
--
-- @
-- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
-- @
reportFloatNotInGrammar :: Text -> Conform Void PropertyTypeFixableError Void ()
reportFloatNotInGrammar t = do
  let unsigned = fromMaybe t (T.stripPrefix "+" t <|> T.stripPrefix "-" t)
  let isDigits :: Text -> Bool
      isDigits digits = not (T.null digits) && T.all Char.isDigit digits
  let (whole, dotAndFraction) = T.breakOn "." unsigned
  let inGrammar = isDigits whole && maybe True isDigits (T.stripPrefix "." dotAndFraction)
  unless inGrammar $ emitFixableError $ PropertyTypeFixableErrorFloatNotInGrammar t

-- | Renders without an exponent, which the grammar does not allow.
--
-- [section 3.3.7](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.7)
--
-- @
-- float      = (["+"] / "-") 1*DIGIT ["." 1*DIGIT]
-- @
renderFloat :: Double -> Text
renderFloat d = T.pack (showFFloat Nothing d "")
