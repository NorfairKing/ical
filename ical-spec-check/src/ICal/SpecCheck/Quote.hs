{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Spec quotes in Haskell comments.
--
-- Every Haddock code block (between two lines that consist of only @\@@) in a
-- line comment is a quote.
-- A @[...]@ in a quote stands for text that the quote leaves out.
module ICal.SpecCheck.Quote where

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (mapAccumL, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import ICal.SpecCheck.Spec

data Quote = Quote
  { -- | One-based line number of the line that opens the quote
    quoteLine :: !Int,
    -- | The words of the quote, split at elisions
    quoteSegments :: !(NonEmpty (Vector Text)),
    -- | The last spec link above the quote in the same file
    quoteHint :: !(Maybe Hint)
  }
  deriving (Show)

quoteWords :: Quote -> Vector Text
quoteWords = V.concat . NE.toList . quoteSegments

-- | Where a link in a comment says the text comes from
data Hint
  = HintSection !RfcName !SectionId
  | HintErratum !ErratumId
  deriving (Show, Eq)

data QuoteError
  = -- | A code block that is still open at the end of its comment
    UnclosedQuote !Int
  deriving (Show)

-- | The quotes in the comments of a Haskell file.
fileQuotes :: Text -> ([QuoteError], [Quote])
fileQuotes contents =
  let numberedLines = zip [1 ..] (T.lines contents)
      hintsByLine = snd (mapAccumL (\h (_, l) -> let h' = lastMaybe (lineHints l) <|> h in (h', h)) Nothing numberedLines)
      commentRuns = groupRuns (zip hintsByLine numberedLines)
      results = map runQuotes commentRuns
   in (concatMap fst results, concatMap snd results)

-- | Consecutive comment lines, each with the hint from the lines above it
groupRuns :: [(Maybe Hint, (Int, Text))] -> [[(Maybe Hint, Int, Text)]]
groupRuns = \case
  [] -> []
  ls ->
    let isComment (_, (_, l)) = isJust (commentContent l)
        (run, rest) = span isComment (dropWhile (not . isComment) ls)
        toCommentLine (h, (n, l)) = (\c -> (h, n, c)) <$> commentContent l
     in if null run then [] else mapMaybe toCommentLine run : groupRuns rest

runQuotes :: [(Maybe Hint, Int, Text)] -> ([QuoteError], [Quote])
runQuotes = \case
  [] -> ([], [])
  ls -> case dropWhile (\(_, _, c) -> not (isDelimiter c)) ls of
    [] -> ([], [])
    ((hint, openLine, _) : afterOpen) ->
      let (body, closeAndRest) = break (\(_, _, c) -> isDelimiter c) afterOpen
       in case closeAndRest of
            [] -> ([UnclosedQuote openLine], [])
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
-- A line comment may follow the punctuation that opens a record or a list,
-- as in @{ -- \@@.
commentContent :: Text -> Maybe Text
commentContent line =
  let (before, rest) = T.breakOn "--" line
   in if T.all (\c -> isSpace c || c `elem` ("{,([" :: String)) before
        then do
          afterDashes <- T.stripPrefix "--" rest
          case T.uncons afterDashes of
            Nothing -> Just ""
            Just (' ', content) -> Just content
            Just _ -> Nothing
        else Nothing

-- | The spec links in a line, in order.
lineHints :: Text -> [Hint]
lineHints line =
  let sectionHints =
        mapMaybe
          ( \(before, after) -> do
              let section = T.dropWhileEnd (== '.') (T.takeWhile (\c -> isAlphaNum c || c == '.') (T.drop (T.length "#section-") after))
              let rfcNumber = T.takeWhile isDigit (snd (T.breakOnEnd "rfc" before))
              if T.null section || T.null rfcNumber
                then Nothing
                else Just (T.length before, HintSection (RfcName (T.append "rfc" rfcNumber)) (SectionId section))
          )
          (T.breakOnAll "#section-" line)
      erratumHints marker =
        mapMaybe
          ( \(before, after) ->
              (\eid -> (T.length before, HintErratum eid))
                <$> parseErratumId (T.takeWhile isDigit (T.drop (T.length marker) after))
          )
          (T.breakOnAll marker line)
      positioned = sectionHints ++ erratumHints "errata/eid" ++ erratumHints "#btn_" ++ erratumHints "errata.rfc-editor.org/eid"
   in map snd (sortOn fst positioned)
