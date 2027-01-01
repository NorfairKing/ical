{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.UnfoldedLine
  ( UnfoldedLine (..),
    UnfoldingError (..),
    UnfoldingFixableError (..),
    decodeFoldedText,
    parseUnfoldedLines,
    renderUnfoldedLines,
    splitAtOctets,
  )
where

import Conformance
import Control.Exception
import Control.Monad (when)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Char8 as SB8
import Data.Char (ord)
import Data.List (unsnoc)
import Data.Maybe (fromMaybe)
import Data.String
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (UnicodeException)
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Builder as LTB
import qualified Data.Text.Lazy.Builder as Text
import Data.Validity
import Data.Validity.Text ()
import Data.Void
import Data.Word (Word8)
import GHC.Generics (Generic)
import ICal.Repair

-- | An unfolded line of text, the required newlines are already stripped.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- Lines of text SHOULD NOT be longer than 75 octets, excluding the line
-- break.  Long content lines SHOULD be split into a multiple line
-- representations using a line "folding" technique.  That is, a long
-- line can be split between any two characters by inserting a CRLF
-- immediately followed by a single linear white-space character (i.e.,
-- SPACE or HTAB).  Any sequence of CRLF followed immediately by a
-- single linear white-space character is ignored (i.e., removed) when
-- processing the content type.
--
-- For example, the line:
--
--   DESCRIPTION:This is a long description that exists on a long line.
--
-- Can be represented as:
--
--   DESCRIPTION:This is a lo
--    ng description
--     that exists on a long line.
--
-- The process of moving from this folded multiple-line representation
-- to its single-line representation is called "unfolding".  Unfolding
-- is accomplished by removing the CRLF and the linear white-space
-- character that immediately follows.
--
-- When parsing a content line, folded lines MUST first be unfolded
-- according to the unfolding procedure described above.
--
--     Note: It is possible for very simple implementations to generate
--     improperly folded lines in the middle of a UTF-8 multi-octet
--     sequence.  For this reason, implementations need to unfold lines
--     in such a way to properly restore the original sequence.
--
--
-- The content information associated with an iCalendar object is
-- formatted using a syntax similar to that defined by [RFC2425].  That
-- is, the content information consists of CRLF-separated content lines.
-- @
newtype UnfoldedLine = UnfoldedLine {unUnfoldedLine :: Text}
  deriving stock (Eq, Generic)
  deriving newtype (Show, Read, IsString)

instance Validity UnfoldedLine where
  validate = validateUnfoldedLine

{-# ANN validateUnfoldedLine ("DisableMutations" :: String) #-}
validateUnfoldedLine :: UnfoldedLine -> Validation
validateUnfoldedLine ul@(UnfoldedLine t) =
  mconcat
    [ genericValidate ul,
      declare "contains no line break, because it is one line" $
        T.all (\c -> c /= '\r' && c /= '\n') t
    ]

data UnfoldingError = UnfoldingErrorNoCRLFAtEnd
  deriving (Show, Eq)

instance Exception UnfoldingError where
  displayException = \case
    -- [check:ref UnfoldingErrorNoCRLFAtEnd]
    UnfoldingErrorNoCRLFAtEnd -> "Document did not end in a crlf."

data UnfoldingFixableError
  = UnfoldingFixableErrorNoCRLFAtEnd
  | UnfoldingFixableErrorLFOnlyLineEndings
  | UnfoldingFixableErrorLoneLineFeed
  | UnfoldingFixableErrorLoneCarriageReturnRemoved
  | UnfoldingFixableErrorFoldedInsideCharacter
  deriving (Show, Eq)

instance Exception UnfoldingFixableError where
  displayException = \case
    -- [check:ref UnfoldingFixableErrorNoCRLFAtEnd]
    UnfoldingFixableErrorNoCRLFAtEnd -> "Document did not end in a crlf, but it ended in END:VCALENDAR so tried to parse it anyway."
    -- [check:ref UnfoldingFixableErrorLFOnlyLineEndings]
    UnfoldingFixableErrorLFOnlyLineEndings -> "Document uses LF line endings instead of CRLF as required by the spec."
    -- [check:ref UnfoldingFixableErrorLoneLineFeed]
    UnfoldingFixableErrorLoneLineFeed -> "Document uses LF line endings beside CRLF ones, so they were read as line breaks too."
    -- [check:ref UnfoldingFixableErrorLoneCarriageReturnRemoved]
    UnfoldingFixableErrorLoneCarriageReturnRemoved -> "Document contains a CR that is not part of a CRLF line break, so it was removed."
    -- [check:ref UnfoldingFixableErrorFoldedInsideCharacter]
    UnfoldingFixableErrorFoldedInsideCharacter -> "Document contains a line that is folded in the middle of a UTF-8 multi-octet sequence instead of between two characters, so the sequence was restored."

data UnfoldingWarning = UnfoldingWarningLineTooLong
  deriving (Show, Eq)

instance Exception UnfoldingWarning where
  displayException = \case
    UnfoldingWarningLineTooLong -> "Line was too long, so not folded according to spec: \"Lines of text SHOULD NOT be longer than 75 octets, excluding the line break.\""

-- | Decode the UTF-8 of lines that are still folded.
decodeFoldedText :: ByteString -> Conform UnicodeException UnfoldingFixableError Void Text
decodeFoldedText contents = case TE.decodeUtf8' contents of
  Right t -> pure t
  Left _ -> restoreCharactersSplitByFolds contents

-- | Undo the folds that are in the middle of a character, and decode the UTF-8.
--
-- A line may only be folded between two characters, but some implementations
-- count octets instead:
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--     Note: It is possible for very simple implementations to generate
--     improperly folded lines in the middle of a UTF-8 multi-octet
--     sequence.  For this reason, implementations need to unfold lines
--     in such a way to properly restore the original sequence.
-- @
--
-- The octets on either side of such a fold are not UTF-8 by themselves, so this
-- has to happen before decoding.
-- All other folds are left in place.
--
-- In UTF-8, a continuation octet never follows white space, so a fold that is
-- followed by one can only be in the middle of a character.
--
-- A line feed without a carriage return counts as a line break here too, because
-- that mistake is only repaired after decoding.
--
-- This fails if the text is not UTF-8 after that either, so that the error is
-- about the encoding and not about the folds.
restoreCharactersSplitByFolds :: ByteString -> Conform UnicodeException UnfoldingFixableError Void Text
restoreCharactersSplitByFolds contents = do
  let isContinuationOctet :: Word8 -> Bool
      isContinuationOctet w = w .&. 0xc0 == 0x80
  let afterFoldInsideCharacter :: ByteString -> Maybe ByteString
      afterFoldInsideCharacter line = do
        (whiteSpace, rest) <- SB8.uncons line
        (octet, _) <- SB.uncons rest
        if (whiteSpace == ' ' || whiteSpace == '\t') && isContinuationOctet octet
          then Just rest
          else Nothing
  let withoutCarriageReturn :: ByteString -> ByteString
      withoutCarriageReturn line = fromMaybe line $ SB.stripSuffix "\r" line
  let unfoldCharacters :: [ByteString] -> [ByteString]
      unfoldCharacters = \case
        [] -> []
        [line] -> [line]
        line : next : others -> case afterFoldInsideCharacter next of
          Just rest -> withoutCarriageReturn line : unfoldCharacters (rest : others)
          Nothing -> line : "\n" : unfoldCharacters (next : others)
  t <- conformFromEither $ TE.decodeUtf8' $ SB.concat $ unfoldCharacters $ SB8.split '\n' contents
  emitFixableError UnfoldingFixableErrorFoldedInsideCharacter
  pure t

parseUnfoldedLines :: Text -> Conform UnfoldingError UnfoldingFixableError Void [UnfoldedLine]
parseUnfoldedLines t
  | T.null t = pure []
  | otherwise = do
      withLineBreaks <- infallible $ normaliseLineBreaks t
      complete <- addMissingLineBreakAtEnd withLineBreaks
      pure
        . map UnfoldedLine
        -- Ignore the last, empty, line
        . maybe [] fst
        . unsnoc
        -- [Section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
        -- @
        -- Content lines are delimited by a line break,
        -- which is a CRLF sequence (CR character followed by LF character).
        -- @
        . T.splitOn "\r\n"
        -- [Section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
        -- @
        -- Any sequence of CRLF followed immediately by a
        -- single linear white-space character is ignored (i.e., removed) when
        -- processing the content type.
        -- @
        -- Replace a newline + tab character.
        . T.replace "\r\n\t" ""
        -- Replace a newline + space character.
        --
        -- [Section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
        -- @
        -- The process of moving from this folded multiple-line representation
        -- to its single-line representation is called "unfolding".  Unfolding
        -- is accomplished by removing the CRLF and the linear white-space
        -- character that immediately follows.
        -- @
        . T.replace "\r\n " ""
        $ complete

-- | Separate the lines by CRLF, and by nothing else.
normaliseLineBreaks :: Text -> Conform Void UnfoldingFixableError Void Text
normaliseLineBreaks t =
  if "\r\n" `T.isInfixOf` t
    then normaliseLoneLineBreaks t
    else normaliseLFOnlyLineEndings t

-- | Read every LF as a line break in a document without any CRLF, and remove
-- every CR.
--
-- Many producers use LF instead of CRLF as required by the spec.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- Content lines are delimited by a line break, which is a CRLF sequence
-- (CR character followed by LF character).
-- @
normaliseLFOnlyLineEndings :: Text -> Conform Void UnfoldingFixableError Void Text
normaliseLFOnlyLineEndings t = do
  emitFixableError UnfoldingFixableErrorLFOnlyLineEndings
  pure $ T.intercalate "\r\n" $ T.splitOn "\n" $ T.filter (/= '\r') t

-- | Read every LF that is not part of a CRLF as a line break, and remove every CR
-- that is not part of one, so that no line holds a line break.
normaliseLoneLineBreaks :: Text -> Conform Void UnfoldingFixableError Void Text
normaliseLoneLineBreaks t = do
  let segments = T.splitOn "\r\n" t
  when (any (T.any (== '\n')) segments) $
    emitFixableError UnfoldingFixableErrorLoneLineFeed
  when (any (T.any (== '\r')) segments) $
    emitFixableError UnfoldingFixableErrorLoneCarriageReturnRemoved
  pure $ T.intercalate "\r\n" $ concatMap (T.splitOn "\n" . T.filter (/= '\r')) segments

-- | End the last line, if it is the end of a calendar.
--
-- Without that, the document may have been cut off.
addMissingLineBreakAtEnd :: Text -> Conform UnfoldingError UnfoldingFixableError Void Text
addMissingLineBreakAtEnd t =
  if T.takeEnd 2 t == "\r\n"
    then pure t
    else do
      let stripped = T.stripEnd t
      if T.takeEnd (T.length "END:VCALENDAR") stripped == "END:VCALENDAR"
        then do
          emitFixableError UnfoldingFixableErrorNoCRLFAtEnd
          pure $ T.concat [stripped, "\r\n"]
        else unfixableError UnfoldingErrorNoCRLFAtEnd

renderUnfoldedLines :: [UnfoldedLine] -> Text
renderUnfoldedLines = LT.toStrict . LTB.toLazyText . unfoldedLinesB

unfoldedLinesB :: [UnfoldedLine] -> Text.Builder
unfoldedLinesB = foldMap unfoldedLineB

-- [section 5](https://datatracker.ietf.org/doc/html/rfc5545#section-5)
--
-- @
-- These recommended practices should be followed in order to assure
-- consistent handling of the following cases for an iCalendar object.
--
-- 1.  Content lines longer than 75 octets SHOULD be folded.
-- @
unfoldedLineB :: UnfoldedLine -> Text.Builder
unfoldedLineB = go . unUnfoldedLine
  where
    -- [Section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    -- @
    -- Lines of text SHOULD NOT be longer than 75 octets, excluding the line
    -- break.  Long content lines SHOULD be split into a multiple line
    -- representations using a line "folding" technique.  That is, a long
    -- line can be split between any two characters by inserting a CRLF
    -- immediately followed by a single linear white-space character (i.e.,
    -- SPACE or HTAB).
    -- @
    go t =
      let (firstPart, rest) = splitAtOctets maxLineOctets t
       in if T.null rest
            then LTB.fromText firstPart <> LTB.fromString "\r\n"
            else LTB.fromText firstPart <> LTB.fromString "\r\n " <> go rest
    maxLineOctets = 73

-- | Split a text after as many characters as fit in a number of octets of
-- UTF-8, but after at least one character, so that folding a text always
-- makes progress.
splitAtOctets :: Int -> Text -> (Text, Text)
splitAtOctets budget t =
  let utf8Length :: Char -> Int
      utf8Length c
        | ord c < 0x80 = 1
        | ord c < 0x800 = 2
        | ord c < 0x10000 = 3
        | otherwise = 4
      fitting = length (takeWhile (<= budget) (scanl1 (+) (map utf8Length (T.unpack t))))
   in T.splitAt (max 1 fitting) t
