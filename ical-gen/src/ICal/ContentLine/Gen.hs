{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.ContentLine.Gen where

import qualified Data.CaseInsensitive as CI
import Data.GenValidity
import Data.GenValidity.CaseInsensitive ()
import Data.GenValidity.Map ()
import Data.GenValidity.Text
import Data.Text (Text)
import qualified Data.Text as T
import ICal.ContentLine
import ICal.UnfoldedLine
import Test.QuickCheck

instance GenValid ContentLine where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid ContentLineValue where
  genValid = do
    contentLineValueParams <- genValid
    contentLineValueRaw <- genTextBy genValueChar
    pure ContentLineValue {..}

instance GenValid ContentLineName where
  genValid = ContentLineName . CI.mk <$> genNonEmptyTextBy genNameChar

instance GenValid ParamName where
  genValid = ParamName . CI.mk <$> genNonEmptyTextBy genNameChar

genNonEmptyTextBy :: Gen Char -> Gen Text
genNonEmptyTextBy gen = genTextBy gen `suchThat` (not . T.null)

genNameChar :: Gen Char
genNameChar = elements (concat [['A' .. 'Z'], ['a' .. 'z'], ['0' .. '9'], "-"])

instance GenValid ParamValue where
  genValid =
    oneof
      [ ParamValueUnquoted . CI.mk <$> genValid,
        ParamValueQuoted <$> genValid
      ]
      `suchThat` isValid

genValueChar :: Gen Char
genValueChar = genValid `suchThat` (validationIsValid . validateValueChar)

genQSafeChar :: Gen Char
genQSafeChar = genValid `suchThat` (validationIsValid . validateQSafeChar)

genSafeChar :: Gen Char
genSafeChar = genValid `suchThat` (validationIsValid . validateSafeChar)

renderContentLines :: [ContentLine] -> Text
renderContentLines =
  renderUnfoldedLines
    . map renderContentLineToUnfoldedLine
