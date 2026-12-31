{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Finding the constructors that do not say where in the spec they come from.
module ICal.SpecCheck.Constructor where

import Data.List (stripPrefix)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Data.EnumSet (EnumSet)
import qualified GHC.Data.EnumSet as EnumSet
import GHC.Data.FastString (mkFastString)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.DynFlags (Language (Haskell2010), languageExtensions)
import GHC.Driver.Session (flagSpecFlag, flagSpecName, impliedXFlags, xFlags)
import GHC.Hs
import GHC.LanguageExtensions (Extension)
import GHC.Parser (parseModule)
import GHC.Parser.Header (getOptions)
import GHC.Parser.Lexer (P (..), ParseResult (..), ParserOpts, getPsErrorMessages, initParserState, mkParserOpts)
import GHC.Types.Error (isEmptyMessages)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan (..), mkRealSrcLoc, srcSpanStartLine, unLoc)
import GHC.Utils.Error (emptyDiagOpts)
import ICal.SpecCheck.Link

data DocumentedType = DocumentedType
  { documentedTypeName :: !Text,
    documentedTypeHaddock :: !(Maybe Text),
    documentedTypeConstructors :: ![DocumentedConstructor]
  }
  deriving (Show, Eq)

data DocumentedConstructor = DocumentedConstructor
  { -- | One-based line number of the name of the constructor
    documentedConstructorLine :: !Int,
    documentedConstructorName :: !Text,
    documentedConstructorHaddock :: !(Maybe Text)
  }
  deriving (Show, Eq)

-- | A constructor without a reference to the spec, of a type that has one
data UnreferencedConstructor = UnreferencedConstructor
  { unreferencedConstructorLine :: !Int,
    unreferencedConstructorType :: !Text,
    unreferencedConstructorName :: !Text
  }
  deriving (Show, Eq)

-- | The constructors that need a reference to the spec but have none.
--
-- The reference of a type with one constructor is about that constructor, so
-- it does not need another one.
unreferencedConstructors :: DocumentedType -> [UnreferencedConstructor]
unreferencedConstructors DocumentedType {..} =
  case documentedTypeConstructors of
    (_ : _ : _)
      | refersToSpec documentedTypeHaddock ->
          map
            ( \DocumentedConstructor {..} ->
                UnreferencedConstructor
                  { unreferencedConstructorLine = documentedConstructorLine,
                    unreferencedConstructorType = documentedTypeName,
                    unreferencedConstructorName = documentedConstructorName
                  }
            )
            (filter (not . refersToSpec . documentedConstructorHaddock) documentedTypeConstructors)
    _ -> []

-- | Whether a haddock links to a section or an erratum.
refersToSpec :: Maybe Text -> Bool
refersToSpec = maybe False (any (isJust . linkHint) . textLinks)

-- | The types that a Haskell module declares, or 'Nothing' if it does not
-- parse.
documentedTypes :: Text -> Maybe [DocumentedType]
documentedTypes contents =
  let buffer = stringToStringBuffer (T.unpack (withoutDirectives contents))
      -- Nothing shows this, because the locations are only used for their lines.
      fileName = "Module.hs"
      baseExtensions = EnumSet.fromList (languageExtensions (Just Haskell2010))
      pragmas = map unLoc (snd (getOptions (parserOpts baseExtensions) buffer fileName))
      opts = parserOpts (foldl' (flip applyPragma) baseExtensions pragmas)
      start = initParserState opts buffer (mkRealSrcLoc (mkFastString fileName) 1 1)
   in case unP parseModule start of
        -- The parser recovers from some errors, and only records them.
        POk end (L _ hsModule)
          | isEmptyMessages (getPsErrorMessages end) -> Just (declaredTypes (map unLoc (hsmodDecls hsModule)))
          | otherwise -> Nothing
        PFailed _ -> Nothing

-- | A module without its CPP directives, but with the same lines.
--
-- The parser does not run CPP, and what is between directives parses without it.
withoutDirectives :: Text -> Text
withoutDirectives =
  T.unlines . map (\line -> if "#" `T.isPrefixOf` line then "" else line) . T.lines

parserOpts :: EnumSet Extension -> ParserOpts
parserOpts extensions =
  let supportedExtensions = concatMap (\spec -> [flagSpecName spec, concat ["No", flagSpecName spec]]) xFlags
      safeImports = False
      keepHaddocks = True
      keepComments = False
      useLinePragmas = False
   in mkParserOpts extensions emptyDiagOpts supportedExtensions safeImports keepHaddocks keepComments useLinePragmas

-- | Turn on or off the extension that a @LANGUAGE@ pragma names.
applyPragma :: String -> EnumSet Extension -> EnumSet Extension
applyPragma pragma =
  let extensionsNamed n = [flagSpecFlag spec | spec <- xFlags, flagSpecName spec == n]
      name = fromMaybe pragma (stripPrefix "-X" pragma)
   in case (extensionsNamed name, name) of
        (extension : _, _) -> turnOn extension
        ([], 'N' : 'o' : positive) -> \extensions -> foldr EnumSet.delete extensions (extensionsNamed positive)
        ([], _) -> id

-- | Turn on an extension and what it implies.
turnOn :: Extension -> EnumSet Extension -> EnumSet Extension
turnOn extension extensions =
  let applyImplied (on, implied) = if on then turnOn implied else EnumSet.delete implied
   in foldr applyImplied (EnumSet.insert extension extensions) [(on, implied) | (e, on, implied) <- impliedXFlags, e == extension]

-- | The parser puts the haddock of a declaration right before it.
declaredTypes :: [HsDecl GhcPs] -> [DocumentedType]
declaredTypes decls =
  let haddocks = Nothing : map declarationHaddock decls
   in mapMaybe (uncurry declaredType) (zip haddocks decls)

declarationHaddock :: HsDecl GhcPs -> Maybe Text
declarationHaddock = \case
  DocD _ (DocCommentNext doc) -> Just (haddockText doc)
  _ -> Nothing

declaredType :: Maybe Text -> HsDecl GhcPs -> Maybe DocumentedType
declaredType mHaddock = \case
  TyClD _ DataDecl {..} ->
    Just
      DocumentedType
        { documentedTypeName = nameText tcdLName,
          documentedTypeHaddock = mHaddock,
          documentedTypeConstructors = concatMap (declaredConstructors . unLoc) (dd_cons tcdDataDefn)
        }
  _ -> Nothing

declaredConstructors :: ConDecl GhcPs -> [DocumentedConstructor]
declaredConstructors constructor =
  let names = case constructor of
        ConDeclGADT {..} -> NE.toList con_names
        ConDeclH98 {..} -> [con_name]
   in map
        ( \name ->
            DocumentedConstructor
              { documentedConstructorLine = nameLine name,
                documentedConstructorName = nameText name,
                documentedConstructorHaddock = haddockText <$> con_doc constructor
              }
        )
        names

nameText :: LIdP GhcPs -> Text
nameText = T.pack . occNameString . rdrNameOcc . unLoc

nameLine :: LIdP GhcPs -> Int
nameLine name = case getLocA name of
  RealSrcSpan srcSpan _ -> srcSpanStartLine srcSpan
  -- The parser gives every name that it reads a location.
  UnhelpfulSpan _ -> 1

haddockText :: LHsDoc GhcPs -> Text
haddockText = T.pack . renderHsDocString . hsDocString . unLoc
