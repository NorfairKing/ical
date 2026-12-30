{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Spec quotes in Haskell comments.
--
-- Every Haddock code block (between two lines that consist of only @\@@) in a
-- line comment is a quote.
-- A @[...]@ in a quote stands for text that the quote leaves out.
module ICal.SpecCheck.Quote where

import Control.Applicative ((<|>))
import Data.Char (isSpace)
import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import ICal.SpecCheck.Link
import ICal.SpecCheck.Reference
import ICal.SpecCheck.Spec

data Quote = Quote
  { -- | One-based line number of the line that opens the quote
    quoteLine :: !Int,
    -- | The words of the quote, split at elisions
    quoteSegments :: !(NonEmpty (Vector Text)),
    -- | The last spec link above the quote in the same comment
    quoteHint :: !(Maybe Hint)
  }
  deriving (Show)

quoteWords :: Quote -> Vector Text
quoteWords = V.concat . NE.toList . quoteSegments

data QuoteError
  = -- | A code block that is still open at the end of its comment
    QuoteErrorUnclosedQuote !Int
  deriving (Show)

-- | A run of consecutive comment lines.
data Comment = Comment
  { commentQuoteErrors :: ![QuoteError],
    commentQuotes :: ![Quote],
    -- | The references outside of the quotes
    commentReferences :: ![Reference]
  }
  deriving (Show)

-- | The comments of a Haskell file.
fileComments :: Text -> [Comment]
fileComments contents =
  let withHints run =
        snd (mapAccumL (\h (n, c) -> (lastMaybe (mapMaybe linkHint (lineLinks n c)) <|> h, (h, n, c))) Nothing run)
      toComment run =
        let (quoteErrors, quotes) = runQuotes (withHints run)
         in Comment
              { commentQuoteErrors = quoteErrors,
                commentQuotes = quotes,
                commentReferences = concatMap proseReferences (runProse run)
              }
   in map toComment (groupRuns (zip [1 ..] (T.lines contents)))

-- | The lines between the quotes of a comment
runProse :: [(Int, Text)] -> [[(Int, Text)]]
runProse ls =
  let (prose, quoteAndRest) = break (isDelimiter . snd) ls
   in prose : case quoteAndRest of
        [] -> []
        (_ : afterOpen) -> runProse (drop 1 (dropWhile (not . isDelimiter . snd) afterOpen))

-- | Consecutive comment lines, with their contents
groupRuns :: [(Int, Text)] -> [[(Int, Text)]]
groupRuns = \case
  [] -> []
  ls ->
    let isComment (_, l) = isJust (commentContent l)
        (run, rest) = span isComment (dropWhile (not . isComment) ls)
        toCommentLine (n, l) = (\c -> (n, c)) <$> commentContent l
     in if null run then [] else mapMaybe toCommentLine run : groupRuns rest

runQuotes :: [(Maybe Hint, Int, Text)] -> ([QuoteError], [Quote])
runQuotes = \case
  [] -> ([], [])
  ls -> case dropWhile (\(_, _, c) -> not (isDelimiter c)) ls of
    [] -> ([], [])
    ((hint, openLine, _) : afterOpen) ->
      let (body, closeAndRest) = break (\(_, _, c) -> isDelimiter c) afterOpen
       in case closeAndRest of
            [] -> ([QuoteErrorUnclosedQuote openLine], [])
            (_ : rest) ->
              let segments =
                    NE.filter (not . V.null) $
                      fmap V.fromList $
                        splitOnElision $
                          concatMap (\(_, _, c) -> T.words c) body
                  (errs, quotes) = runQuotes rest
                  quote = case segments of
                    [] -> []
                    (s : ss) ->
                      [ Quote
                          { quoteLine = openLine,
                            quoteSegments = s :| ss,
                            quoteHint = hint
                          }
                      ]
               in (errs, quote ++ quotes)

splitOnElision :: [Text] -> NonEmpty [Text]
splitOnElision = \case
  [] -> [] :| []
  (w : ws) ->
    let (s :| ss) = splitOnElision ws
     in if w == "[...]" then [] :| (s : ss) else (w : s) :| ss

isDelimiter :: Text -> Bool
isDelimiter c =
  let stripped = T.strip c
      withoutMarker = maybe stripped (T.strip . snd) $ do
        (m, rest) <- T.uncons stripped
        if m == '|' || m == '^' then Just (m, rest) else Nothing
   in withoutMarker == "@"

-- | The text of a line comment, without the comment marker and the space
-- after it.
--
-- A line comment may follow punctuation, such as what opens a record or starts
-- a constructor, as in @{ -- \@@.
commentContent :: Text -> Maybe Text
commentContent line =
  let (before, rest) = T.breakOn "--" line
   in if T.all (\c -> isSpace c || c `elem` ("{,([=|" :: String)) before
        then do
          afterDashes <- T.stripPrefix "--" rest
          case T.uncons afterDashes of
            Nothing -> Just ""
            Just (' ', content) -> Just content
            Just _ -> Nothing
        else Nothing
