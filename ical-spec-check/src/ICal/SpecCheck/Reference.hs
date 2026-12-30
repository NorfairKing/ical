{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | References to the spec in the prose of Haskell comments.
module ICal.SpecCheck.Reference where

import Control.Applicative ((<|>))
import Data.Char (isAsciiUpper, isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import ICal.SpecCheck.Link
import ICal.SpecCheck.Spec

data Reference = Reference
  { -- | One-based line number
    referenceLine :: !Int,
    referenceTarget :: !ReferenceTarget
  }
  deriving (Show, Eq)

data ReferenceTarget
  = ReferenceTargetRfc !RfcName
  | -- | A section, of any RFC if the reference does not name one
    ReferenceTargetSection !(Maybe RfcName) !SectionId
  | ReferenceTargetErratum !ErratumId
  | -- | A spec without its number, by the word that the comment uses for it
    ReferenceTargetUnnumbered !Text
  deriving (Show, Eq)

-- | The references in the numbered lines of a comment.
--
-- A reference may continue on the next line.
proseReferences :: [(Int, Text)] -> [Reference]
proseReferences ls =
  let links = concatMap (uncurry lineLinks) ls
      linkReferences =
        mapMaybe
          (\l -> Reference (linkLine l) . linkTargetReference <$> urlTarget (linkUrl l))
          links
      ws = concatMap (\(n, l) -> map ((,) n . stripPunctuation) (T.words (withoutLinks l))) ls
   in linkReferences ++ wordReferences ws

linkTargetReference :: LinkTarget -> ReferenceTarget
linkTargetReference = \case
  LinkTargetHint (HintSection rfc section) -> ReferenceTargetSection (Just rfc) section
  LinkTargetHint (HintErratum eid) -> ReferenceTargetErratum eid
  LinkTargetRfc rfc _ -> ReferenceTargetRfc rfc

-- | A line without its Markdown links, whose text says the same as their URL.
withoutLinks :: Text -> Text
withoutLinks line =
  case T.breakOn "](" line of
    (_, "") -> line
    (before, after) ->
      let beforeLink = maybe before (\text -> T.dropEnd (T.length text + 1) before) (markdownLinkText (T.append before "]("))
          afterLink = T.drop 1 (T.dropWhile (/= ')') after)
       in T.concat [beforeLink, " ", withoutLinks afterLink]

stripPunctuation :: Text -> Text
stripPunctuation w =
  let stripped = T.dropAround (`elem` ("()[].,:;\"" :: String)) w
   in maybe stripped (T.dropWhileEnd (== '.')) (T.stripSuffix "'s" stripped)

wordReferences :: [(Int, Text)] -> [Reference]
wordReferences = \case
  [] -> []
  ws@((n, _) : others) ->
    let at = map (Reference n)
     in case rfcPrefix ws of
          Just (rfc, afterRfc) -> case sectionsPrefix afterRfc of
            Just (sections, rest) -> at (map (ReferenceTargetSection (Just rfc)) (NE.toList sections)) ++ wordReferences rest
            Nothing -> at [ReferenceTargetRfc rfc] ++ wordReferences afterRfc
          Nothing -> case sectionsPrefix ws of
            Just (sections, afterSections) ->
              let ofRfc = case afterSections of
                    ((_, "of") : rest) -> rfcPrefix rest
                    _ -> Nothing
               in case ofRfc of
                    Just (rfc, rest) -> at (map (ReferenceTargetSection (Just rfc)) (NE.toList sections)) ++ wordReferences rest
                    Nothing -> at (map (ReferenceTargetSection Nothing) (NE.toList sections)) ++ wordReferences afterSections
            Nothing -> case errataPrefix ws of
              Just (errata, rest) -> at (map ReferenceTargetErratum (NE.toList errata)) ++ wordReferences rest
              Nothing -> case unnumberedPrefix ws of
                Just (word, rest) -> at [ReferenceTargetUnnumbered word] ++ wordReferences rest
                Nothing -> wordReferences others

-- | Phrases like @the RFC@ and @the grammar@, but not @the RFC 5545@.
unnumberedPrefix :: [(Int, Text)] -> Maybe (Text, [(Int, Text)])
unnumberedPrefix = \case
  ((_, article) : ws@((_, w) : rest))
    | T.toLower article == "the",
      w `elem` ["RFC", "spec", "specification", "grammar"],
      Nothing <- rfcPrefix ws ->
        Just (w, rest)
  _ -> Nothing

rfcPrefix :: [(Int, Text)] -> Maybe (RfcName, [(Int, Text)])
rfcPrefix = \case
  ((_, "RFC") : (_, number) : rest) | isNumber number -> Just (RfcName (T.append "rfc" number), rest)
  ((_, w) : rest) | Just number <- T.stripPrefix "RFC" w, isNumber number -> Just (RfcName (T.append "rfc" number), rest)
  _ -> Nothing

sectionsPrefix :: [(Int, Text)] -> Maybe (NonEmpty SectionId, [(Int, Text)])
sectionsPrefix = \case
  ((_, w) : rest)
    | T.toLower w `elem` ["section", "sections"] -> listPrefix (numberedSection <|>. appendixSubsection) rest
    | T.toLower w `elem` ["appendix", "appendices"] -> listPrefix appendixSection rest
  _ -> Nothing
  where
    (f <|>. g) t = f t <|> g t

numberedSection :: Text -> Maybe SectionId
numberedSection t =
  if all isNumber (T.splitOn "." t) then Just (SectionId t) else Nothing

appendixSection :: Text -> Maybe SectionId
appendixSection t = case T.splitOn "." t of
  (letter : numbers) | T.length letter == 1 && T.all isAsciiUpper letter && all isNumber numbers -> Just (SectionId t)
  _ -> Nothing

appendixSubsection :: Text -> Maybe SectionId
appendixSubsection t = if T.any (== '.') t then appendixSection t else Nothing

errataPrefix :: [(Int, Text)] -> Maybe (NonEmpty ErratumId, [(Int, Text)])
errataPrefix = \case
  ((_, w) : rest) | T.toLower w `elem` ["erratum", "errata"] -> listPrefix parseErratumId rest
  _ -> Nothing

-- | Items like in @5.1, 5.2 and 5.3@
listPrefix :: (Text -> Maybe a) -> [(Int, Text)] -> Maybe (NonEmpty a, [(Int, Text)])
listPrefix item = \case
  ((_, w) : rest)
    | Just a <- item w ->
        let next = case rest of
              ((_, conjunction) : others) | conjunction `elem` ["and", "or"] -> listPrefix item others
              _ -> listPrefix item rest
         in Just $ case next of
              Just (as, rest') -> (NE.cons a as, rest')
              Nothing -> (a :| [], rest)
  _ -> Nothing

isNumber :: Text -> Bool
isNumber t = not (T.null t) && T.all isDigit t

-- | Whether a quote with this link above it shows what a reference refers to.
hintShows :: ReferenceTarget -> Hint -> Bool
hintShows target hint = case (target, hint) of
  (ReferenceTargetRfc rfc, HintSection r _) -> r == rfc
  (ReferenceTargetRfc _, HintErratum _) -> False
  (ReferenceTargetSection mRfc section, HintSection r s) -> all (== r) mRfc && sectionWithin section s
  (ReferenceTargetSection _ _, HintErratum _) -> False
  (ReferenceTargetErratum eid, HintErratum e) -> e == eid
  (ReferenceTargetErratum _, HintSection _ _) -> False
  (ReferenceTargetUnnumbered _, HintSection _ _) -> True
  (ReferenceTargetUnnumbered _, HintErratum _) -> True

data ReferenceProblem
  = -- | No quote in the comment is from what the reference refers to
    ReferenceProblemNotQuoted
  | -- | The RFC is not among the spec texts, so quotes of it cannot be checked
    ReferenceProblemUnknownRfc
  deriving (Show, Eq)

referenceProblem :: (RfcName -> Bool) -> [Hint] -> Reference -> Maybe ReferenceProblem
referenceProblem rfcKnown hints reference =
  let target = referenceTarget reference
      mRfc = case target of
        ReferenceTargetRfc rfc -> Just rfc
        ReferenceTargetSection r _ -> r
        ReferenceTargetErratum _ -> Nothing
        ReferenceTargetUnnumbered _ -> Nothing
   in case mRfc of
        Just rfc | not (rfcKnown rfc) -> Just ReferenceProblemUnknownRfc
        _ -> if any (hintShows target) hints then Nothing else Just ReferenceProblemNotQuoted
