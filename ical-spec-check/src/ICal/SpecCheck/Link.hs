{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Links to the spec in Haskell comments.
module ICal.SpecCheck.Link where

import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import ICal.SpecCheck.Spec

data Link = Link
  { -- | One-based line number
    linkLine :: !Int,
    -- | The text between the brackets of a Markdown link
    linkText :: !(Maybe Text),
    linkUrl :: !Text
  }
  deriving (Show)

-- | Where a link points in the spec
data LinkTarget
  = LinkTargetHint !Hint
  | -- | Somewhere else in an RFC, with the fragment of the URL
    LinkTargetRfc !RfcName !(Maybe Text)
  deriving (Show, Eq)

-- | Where a link in a comment says the text below it comes from
data Hint
  = HintSection !RfcName !SectionId
  | HintErratum !ErratumId
  deriving (Show, Eq)

data LinkProblem
  = -- | A link to a spec site that does not point at a known kind of page
    LinkProblemUnrecognisedSpecUrl
  | -- | The URL that the link should use instead
    LinkProblemNonCanonicalUrl !Text
  | LinkProblemUnknownSection
  | LinkProblemUnknownErratum
  | -- | The link text names another section, RFC or erratum than the URL
    LinkProblemTextDisagrees
  deriving (Show, Eq)

-- | The links in a text, in order.
textLinks :: Text -> [Link]
textLinks contents =
  concatMap (uncurry lineLinks) (zip [1 ..] (T.lines contents))

lineLinks :: Int -> Text -> [Link]
lineLinks lineNumber line =
  let urlStarts = filter (\(_, after) -> any (`T.isPrefixOf` after) ["https://", "http://"]) (T.breakOnAll "http" line)
      toLink (before, after) =
        let url = T.dropWhileEnd (`elem` (".,:;" :: String)) (T.takeWhile (\c -> not (isSpace c) && c `notElem` (")>\"'`" :: String)) after)
         in Link
              { linkLine = lineNumber,
                linkText = markdownLinkText before,
                linkUrl = url
              }
   in map toLink urlStarts

-- | The text of a Markdown link, given the text before its URL.
markdownLinkText :: Text -> Maybe Text
markdownLinkText before = do
  inside <- T.stripSuffix "](" before
  let go :: Int -> String -> String -> Maybe Text
      go depth acc = \case
        [] -> Nothing
        (c : cs)
          | c == ']' -> go (depth + 1) (c : acc) cs
          | c == '[' && depth == 0 -> Just (T.pack acc)
          | c == '[' -> go (depth - 1) (c : acc) cs
          | otherwise -> go depth (c : acc) cs
  go 0 [] (reverse (T.unpack inside))

-- | Whether a URL is on a site that hosts the spec.
isSpecUrl :: Text -> Bool
isSpecUrl url =
  let host = T.takeWhile (/= '/') (T.drop 2 (snd (T.breakOn "//" url)))
   in host `elem` ["datatracker.ietf.org", "tools.ietf.org", "www.rfc-editor.org", "rfc-editor.org", "errata.rfc-editor.org", "www.ietf.org"]

-- | Where a URL on a spec site points.
urlTarget :: Text -> Maybe LinkTarget
urlTarget url =
  let (beforeFragment, fragmentWithHash) = T.breakOn "#" url
      fragment = T.drop 1 fragmentWithHash
      path = T.dropWhileEnd (== '/') beforeFragment
      lastComponent = snd (T.breakOnEnd "/" path)
      urlRfc = do
        let withoutExtension = T.takeWhile (/= '.') lastComponent
        number <- T.stripPrefix "rfc" withoutExtension
        if not (T.null number) && T.all isDigit number then Just (RfcName withoutExtension) else Nothing
      inRfc rfc
        | Just section <- T.stripPrefix "section-" fragment = sectionTarget rfc section
        | Just section <- T.stripPrefix "appendix-" fragment = sectionTarget rfc section
        | Just eid <- T.stripPrefix "btn_" fragment = LinkTargetHint . HintErratum <$> parseErratumId eid
        | T.null fragment = Just (LinkTargetRfc rfc Nothing)
        | otherwise = Just (LinkTargetRfc rfc (Just fragment))
      sectionTarget rfc section =
        if not (T.null section) && T.all (\c -> isAlphaNum c || c == '.') section
          then Just (LinkTargetHint (HintSection rfc (SectionId section)))
          else Nothing
   in case T.stripPrefix "eid" lastComponent of
        Just eid | "errata" `T.isInfixOf` path -> LinkTargetHint . HintErratum <$> parseErratumId eid
        _ -> urlRfc >>= inRfc

canonicalUrl :: LinkTarget -> Text
canonicalUrl = \case
  LinkTargetHint (HintSection rfc (SectionId section)) ->
    let kind = if T.all (\c -> isDigit c || c == '.') section then "section-" else "appendix-"
     in T.concat [rfcUrl rfc, "#", kind, section]
  LinkTargetHint (HintErratum (ErratumId eid)) -> T.pack (concat ["https://www.rfc-editor.org/errata/eid", show @Word eid])
  LinkTargetRfc rfc fragment -> T.concat [rfcUrl rfc, maybe "" (T.cons '#') fragment]

rfcUrl :: RfcName -> Text
rfcUrl (RfcName rfc) = T.append "https://datatracker.ietf.org/doc/html/" rfc

-- | What is wrong with a link to a spec site, given which sections and errata
-- the spec texts have.
linkProblems :: (RfcName -> Maybe [SectionId]) -> (ErratumId -> Bool) -> Link -> [LinkProblem]
linkProblems rfcSectionsOf erratumKnown link =
  case urlTarget (linkUrl link) of
    Nothing -> [LinkProblemUnrecognisedSpecUrl | isSpecUrl (linkUrl link)]
    Just target ->
      let canonical = canonicalUrl target
          existence = case target of
            LinkTargetHint (HintSection rfc section) -> case rfcSectionsOf rfc of
              Just sections | section `notElem` sections -> [LinkProblemUnknownSection]
              _ -> []
            LinkTargetHint (HintErratum eid) -> [LinkProblemUnknownErratum | not (erratumKnown eid)]
            LinkTargetRfc _ _ -> []
       in concat
            [ [LinkProblemNonCanonicalUrl canonical | linkUrl link /= canonical],
              existence,
              [LinkProblemTextDisagrees | Just text <- [linkText link], not (linkTextAgrees text target)]
            ]

-- | Whether the text of a link names what the link points at.
--
-- A text that names no RFC does not disagree about the RFC, but the text of a
-- link to a section or erratum has to name it.
linkTextAgrees :: Text -> LinkTarget -> Bool
linkTextAgrees text target =
  let ws = map (T.dropWhileEnd (`elem` (".,:;" :: String))) (T.words (T.toLower text))
      namedRfcs = mapMaybe namedRfc (zip ws (drop 1 ws ++ [""]))
      namedRfc (w, next)
        | w == "rfc" && not (T.null next) && T.all isDigit next = Just (RfcName (T.append "rfc" next))
        | Just n <- T.stripPrefix "rfc" w, not (T.null n), T.all isDigit n = Just (RfcName w)
        | otherwise = Nothing
      rfcAgrees rfc = all (== rfc) namedRfcs
   in case target of
        LinkTargetHint (HintSection rfc (SectionId section)) -> rfcAgrees rfc && T.toLower section `elem` ws
        LinkTargetHint (HintErratum (ErratumId eid)) -> T.pack (show @Word eid) `elem` ws
        LinkTargetRfc rfc _ -> rfcAgrees rfc

linkHint :: Link -> Maybe Hint
linkHint link = case urlTarget (linkUrl link) of
  Just (LinkTargetHint hint) -> Just hint
  _ -> Nothing
