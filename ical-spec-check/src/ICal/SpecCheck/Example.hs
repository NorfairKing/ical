{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Finding the examples in the spec, and the ones that no test quotes.
module ICal.SpecCheck.Example where

import Data.Char (isAlphaNum, isLower, isPunctuation, isSpace)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import ICal.SpecCheck.Check
import ICal.SpecCheck.Spec

data Example = Example
  { exampleRfc :: !RfcName,
    exampleSection :: !SectionId,
    -- | One-based line number in the RFC file of the first word
    exampleLine :: !Int,
    -- | The positions among the words of the RFC
    exampleWords :: !IntSet
  }
  deriving (Show, Eq)

-- | Consecutive lines of an RFC with words on them, of the same kind
data Paragraph = Paragraph
  { paragraphKind :: !WordKind,
    paragraphSection :: !SectionId,
    -- | The indentation of the first line
    paragraphIndentation :: !Int,
    -- | The indentation of the last line
    paragraphLastIndentation :: !Int,
    -- | The words, with their positions among the words of the RFC
    paragraphWords :: !(NonEmpty (Int, RfcWord))
  }
  deriving (Show)

-- | The examples in the sections that have to be quoted.
--
-- Examples are in three places:
--
-- * Below a label like @Example:@, up to the end of the section or the next
--   label.
-- * In a section with a title that ends in @Example@ or @Examples@.
-- * In a sentence that speaks of an example, together with the text that is set
--   apart below it.
rfcExamples :: [UnquotedSection] -> Rfc -> [Example]
rfcExamples unquoted rfc =
  let isUnquoted section = any (\u -> unquotedSectionRfc u == rfcName rfc && sectionWithin (unquotedSectionId u) section) unquoted
      isRelevant p = not (isBoilerplate (paragraphSection p)) && not (isUnquoted (paragraphSection p))
      toExample ws@((_, firstWord) :| _) =
        Example
          { exampleRfc = rfcName rfc,
            exampleSection = rfcWordSection firstWord,
            exampleLine = rfcWordLine firstWord,
            exampleWords = IS.fromList (map fst (NE.toList ws))
          }
      isHeading p = paragraphKind p == WordKindHeading
      go = \case
        [] -> []
        (p : ps)
          | isHeading p && endsInExample p ->
              let (section, rest) = break isHeading ps
               in splitExamples section ++ go rest
          | isHeading p -> go ps
          | isLabelled p ->
              let (labelled, rest) = break (\q -> isHeading q || isLabelled q) ps
               in splitExamples (p : labelled) ++ go rest
          | otherwise ->
              let (examples, rest) = sentenceExamples p ps
               in examples ++ go rest
   in map toExample (go (filter isRelevant (rfcParagraphs rfc)))

rfcParagraphs :: Rfc -> [Paragraph]
rfcParagraphs rfc =
  let indentationOf (_, w) = maybe 0 (T.length . T.takeWhile isSpace) (rfcLines rfc V.!? (rfcWordLine w - 1))
      continues (_, a) (_, b) = rfcWordKind a == rfcWordKind b && rfcWordLine b - rfcWordLine a <= 1
      toParagraph ws =
        Paragraph
          { paragraphKind = rfcWordKind (snd (NE.head ws)),
            paragraphSection = rfcWordSection (snd (NE.head ws)),
            paragraphIndentation = indentationOf (NE.head ws),
            paragraphLastIndentation = indentationOf (NE.last ws),
            paragraphWords = ws
          }
   in joinInterrupted rfc (map toParagraph (groupConsecutive continues (V.toList (V.indexed (rfcWords rfc)))))

-- | Group elements as long as each one continues the one before it.
groupConsecutive :: (a -> a -> Bool) -> [a] -> [NonEmpty a]
groupConsecutive continues = \case
  [] -> []
  (x : xs) -> case groupConsecutive continues xs of
    ((y :| ys) : groups) | continues x y -> (x :| y : ys) : groups
    groups -> (x :| []) : groups

-- | Join the parts of paragraphs that a page boundary interrupts in the middle
-- of a sentence.
joinInterrupted :: Rfc -> [Paragraph] -> [Paragraph]
joinInterrupted rfc = \case
  (p : q : ps)
    | paragraphKind p == WordKindBody,
      paragraphKind q == WordKindBody,
      paragraphLastIndentation p == paragraphIndentation q,
      not (endsSentence (lastWord p)),
      pageBoundaryBetween rfc (snd (NE.last (paragraphWords p))) (snd (NE.head (paragraphWords q))) ->
        joinInterrupted
          rfc
          ( p
              { paragraphLastIndentation = paragraphLastIndentation q,
                paragraphWords = paragraphWords p <> paragraphWords q
              }
              : ps
          )
  (p : ps) -> p : joinInterrupted rfc ps
  [] -> []

pageBoundaryBetween :: Rfc -> RfcWord -> RfcWord -> Bool
pageBoundaryBetween rfc from to =
  let between = V.take (rfcWordLine to - rfcWordLine from) (V.drop (rfcWordLine from) (rfcLines rfc))
      isPageBoundary l = case classifyRfcLine l of
        RfcLinePageBoundary -> True
        RfcLineHeading _ -> False
        RfcLineBody -> False
   in V.any isPageBoundary between

firstWordOf :: Paragraph -> Text
firstWordOf = rfcWordText . snd . NE.head . paragraphWords

lastWord :: Paragraph -> Text
lastWord = rfcWordText . snd . NE.last . paragraphWords

isLabelled :: Paragraph -> Bool
isLabelled p = paragraphKind p == WordKindBody && firstWordOf p `elem` ["Example:", "Examples:"]

endsInExample :: Paragraph -> Bool
endsInExample = isExampleWord . lastWord

isExampleWord :: Text -> Bool
isExampleWord w = T.toLower (T.dropAround isPunctuation w) `elem` ["example", "examples"]

-- | Split text that consists of examples into the separate ones.
--
-- An example starts with a paragraph that introduces what is set apart below
-- it, by deeper indentation.
splitExamples :: [Paragraph] -> [NonEmpty (Int, RfcWord)]
splitExamples paragraphs =
  let introduces p next = paragraphIndentation next > paragraphIndentation p
      nexts = map Just (drop 1 paragraphs) ++ [Nothing]
      marked = zipWith (\p mNext -> (maybe False (introduces p) mNext, p)) paragraphs nexts
      -- The introduction of a whole list of examples belongs to the first one.
      continues (isIntroduction, _) (nextIsIntroduction, _) = isIntroduction || not nextIsIntroduction
   in map (foldr1 (<>) . NE.map (paragraphWords . snd)) (groupConsecutive continues marked)

-- | The examples in the sentences of a paragraph, and the paragraphs that are
-- left after them.
sentenceExamples :: Paragraph -> [Paragraph] -> ([NonEmpty (Int, RfcWord)], [Paragraph])
sentenceExamples p following =
  let sentences = paragraphSentences p
      isMention = mentionsExample . map (rfcWordText . snd) . NE.toList
      earlier = filter isMention (NE.init sentences)
      final = NE.last sentences
      (apart, rest) = case (textSetApart (paragraphLastIndentation p) following, following) of
        -- Some RFCs do not indent what a colon introduces.
        (([], _), q : qs) | ":" `T.isSuffixOf` lastWord p && paragraphKind q == WordKindBody -> ([q], qs)
        (result, _) -> result
   in if isMention final
        then (earlier ++ [foldl' (\ws q -> ws <> paragraphWords q) final apart], rest)
        else (earlier, following)

-- | The paragraphs that are set apart below text with the given indentation,
-- including more of them that a next paragraph introduces with a colon.
--
-- Diagrams, which start with punctuation, do not count.
textSetApart :: Int -> [Paragraph] -> ([Paragraph], [Paragraph])
textSetApart indentation paragraphs =
  let isApart q = paragraphKind q == WordKindBody && paragraphIndentation q > indentation && maybe False (isAlphaNum . fst) (T.uncons (firstWordOf q))
      introducesMore q =
        paragraphKind q == WordKindBody
          && paragraphIndentation q == indentation
          && ":" `T.isSuffixOf` lastWord q
          && not (mentionsExample (map (rfcWordText . snd) (NE.toList (paragraphWords q))))
      (apart, rest) = span isApart paragraphs
   in case rest of
        (q : next : others)
          | not (null apart),
            introducesMore q,
            isApart next ->
              let (more, others') = textSetApart indentation (next : others)
               in (apart ++ q : more, others')
        _ -> (apart, rest)

mentionsExample :: [Text] -> Bool
mentionsExample ws =
  let plain = map (T.toLower . T.dropAround isPunctuation) ws
   in any isExampleWord ws || ("for", "instance") `elem` zip plain (drop 1 plain)

paragraphSentences :: Paragraph -> NonEmpty (NonEmpty (Int, RfcWord))
paragraphSentences p =
  let continues (_, a) (_, b) = not (endsSentence (rfcWordText a) && startsSentence (rfcWordText b))
      startsSentence = maybe False (not . isLower . fst) . T.uncons
   in case groupConsecutive continues (NE.toList (paragraphWords p)) of
        (s : ss) -> s :| ss
        [] -> paragraphWords p :| []

-- | Whether a word can be the last one of a sentence
endsSentence :: Text -> Bool
endsSentence w = maybe False ((`elem` (".?!:" :: String)) . snd) (T.unsnoc (T.dropWhileEnd (`elem` ("\")" :: String)) w))

-- | An example that has words that no enabled test quotes
data UntestedExample = UntestedExample
  { untestedExample :: !Example,
    -- | The lines of the words that no enabled test quotes
    untestedExampleLines :: !(NonEmpty Int),
    untestedExampleReason :: !UntestedReason
  }
  deriving (Show)

data UntestedReason
  = UntestedReasonNotQuoted
  | -- | Together with the tests that are disabled, the tests quote it all
    UntestedReasonOnlyDisabled
  deriving (Show, Eq)

-- | The examples that are not quoted completely, given which words the enabled
-- and the disabled tests quote.
untestedExamples :: Rfc -> IntSet -> IntSet -> [Example] -> [UntestedExample]
untestedExamples rfc enabled disabled =
  mapMaybe $ \example ->
    let missing = IS.difference (exampleWords example) enabled
        linesOf = S.toAscList . S.fromList . mapMaybe (fmap rfcWordLine . (rfcWords rfc V.!?)) . IS.toList
     in ( \ls ->
            UntestedExample
              { untestedExample = example,
                untestedExampleLines = ls,
                untestedExampleReason = if IS.isSubsetOf missing disabled then UntestedReasonOnlyDisabled else UntestedReasonNotQuoted
              }
        )
          <$> NE.nonEmpty (linesOf missing)
