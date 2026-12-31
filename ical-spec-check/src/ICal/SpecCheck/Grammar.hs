{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Connecting the grammar rules of the spec with the functions that parse and
-- render them.
module ICal.SpecCheck.Grammar where

import Data.Char (isAlpha, isAlphaNum, isUpper)
import qualified Data.IntSet as IS
import Data.List (find)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import GHC.Hs hiding (Match (..))
import qualified GHC.Hs as Hs (Match (..))
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)
import ICal.SpecCheck.Check
import ICal.SpecCheck.Haskell
import ICal.SpecCheck.Quote
import ICal.SpecCheck.Spec

-- | The definition of a grammar rule
data Rule = Rule
  { ruleRfc :: !RfcName,
    ruleName :: !Text,
    -- | One-based line number in the RFC file
    ruleLine :: !Int,
    -- | The position of the name among the words of the RFC
    rulePosition :: !Int
  }
  deriving (Show, Eq)

-- | The rules that the sections define that have to be quoted.
--
-- A definition starts a line, and has spaces around the equals sign.
grammarRules :: [UnquotedSection] -> Rfc -> [Rule]
grammarRules unquoted rfc =
  let ws = rfcWords rfc
      isRuleName name = T.all (\c -> isAlphaNum c || c == '-') name && maybe False (isAlpha . fst) (T.uncons name)
      startsLine i w = maybe True ((/= rfcWordLine w) . rfcWordLine) (ws V.!? (i - 1))
      isDefinition i = maybe False ((`elem` ["=", "=/"]) . rfcWordText) (ws V.!? (i + 1))
      isUnquoted section = any (\u -> unquotedSectionRfc u == rfcName rfc && sectionWithin (unquotedSectionId u) section) unquoted
   in [ Rule
          { ruleRfc = rfcName rfc,
            ruleName = rfcWordText w,
            ruleLine = rfcWordLine w,
            rulePosition = i
          }
      | (i, w) <- V.toList (V.indexed ws),
        rfcWordKind w == WordKindBody,
        isRuleName (rfcWordText w),
        startsLine i w,
        isDefinition i,
        not (isBoilerplate (rfcWordSection w)),
        not (isUnquoted (rfcWordSection w))
      ]

-- | Whether a match has the start of the definition of a rule: its name, the
-- equals sign and what comes first after it.
matchDefines :: Rule -> Match -> Bool
matchDefines Rule {..} match = case matchSource match of
  SourceIdRfc rfc -> rfc == ruleRfc && IS.isSubsetOf (IS.fromList [rulePosition .. rulePosition + 2]) (matchWords match)
  SourceIdErratum _ _ -> False

data Direction
  = DirectionParse
  | DirectionRender
  deriving (Show, Eq)

-- | A function that parses or renders, going by its name
data GrammarFunction = GrammarFunction
  { grammarFunctionDirection :: !Direction,
    -- | The module of a top-level function, or the type of an instance
    grammarFunctionScope :: !Text,
    grammarFunctionName :: !Text,
    grammarFunctionDefinition :: !Definition,
    grammarFunctionLine :: !Int,
    -- | The lines of the function, with the comment above it
    grammarFunctionLines :: !(Int, Int)
  }
  deriving (Show, Eq)

-- | Whether a function does anything itself
data Definition
  = DefinitionOwn
  | -- | The whole definition is the name of another parser or renderer.
    -- That one has to quote the grammar, but this one may.
    DefinitionOtherName
  deriving (Show, Eq)

functionContains :: GrammarFunction -> Int -> Bool
functionContains GrammarFunction {..} l =
  let (start, end) = grammarFunctionLines
   in start <= l && l <= end

-- | The convention for names in the code: @parseThing@ and @thingP@ parse,
-- @renderThing@ and @thingB@ render.
functionDirection :: Text -> Maybe Direction
functionDirection name =
  let hasPrefix prefix = maybe False (maybe False (isUpper . fst) . T.uncons) (T.stripPrefix prefix name)
   in if hasPrefix "parse" || "P" `T.isSuffixOf` name
        then Just DirectionParse
        else
          if hasPrefix "render" || "B" `T.isSuffixOf` name
            then Just DirectionRender
            else Nothing

-- | The parsers and renderers of a module, at the top level and in instances.
grammarFunctions :: Text -> [LHsDecl GhcPs] -> [GrammarFunction]
grammarFunctions contents declarations =
  let sourceLines = V.fromList (T.lines contents)
      isAbove l = maybe False (\t -> isJust (commentContent t) || "{-#" `T.isPrefixOf` T.stripStart t) (sourceLines V.!? (l - 1))
      withCommentAbove l = if isAbove (l - 1) then withCommentAbove (l - 1) else l
      signatureLines =
        M.fromListWith
          min
          [ (nameText name, nameLine name)
          | L _ (SigD _ (TypeSig _ names _)) <- declarations,
            name <- names
          ]
      moduleName = fromMaybe "" $ do
        l <- find ("module " `T.isPrefixOf`) (V.toList sourceLines)
        case T.words l of
          (_ : name : _) -> Just name
          _ -> Nothing
      toFunction scope signatureLine (bindingStart, end) = \case
        FunBind {..}
          | Just direction <- functionDirection (nameText fun_id) ->
              let start = fromMaybe bindingStart (signatureLine (nameText fun_id))
               in [ GrammarFunction
                      { grammarFunctionDirection = direction,
                        grammarFunctionScope = scope,
                        grammarFunctionName = nameText fun_id,
                        grammarFunctionDefinition = functionDefinition fun_matches,
                        grammarFunctionLine = start,
                        grammarFunctionLines = (withCommentAbove start, end)
                      }
                  ]
        _ -> []
   in concatMap
        ( \case
            L location (ValD _ binding) -> toFunction moduleName (`M.lookup` signatureLines) (spanLines (locA location)) binding
            L _ (InstD _ (ClsInstD _ ClsInstDecl {..})) ->
              concatMap (\(L location binding) -> toFunction (instanceType cid_poly_ty) (const Nothing) (spanLines (locA location)) binding) cid_binds
            _ -> []
        )
        declarations

functionDefinition :: MatchGroup GhcPs (LHsExpr GhcPs) -> Definition
functionDefinition group = case map unLoc (unLoc (mg_alts group)) of
  [Hs.Match {Hs.m_pats = L _ [], Hs.m_grhss = GRHSs {grhssGRHSs = guarded}}]
    | [GRHS _ [] (L _ (HsVar _ name))] <- map unLoc guarded,
      isJust (functionDirection (nameText name)) ->
        DefinitionOtherName
  _ -> DefinitionOwn

-- | The type that an instance is for, without its arguments
instanceType :: LHsSigType GhcPs -> Text
instanceType =
  maybe "" NE.last . NE.nonEmpty . T.words . T.filter (`notElem` ("()" :: String)) . T.pack . showSDocUnsafe . ppr
