{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

-- | Finding the constructors that do not say where in the spec they come from.
module ICal.SpecCheck.Constructor where

import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import ICal.SpecCheck.Haskell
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

haddockText :: LHsDoc GhcPs -> Text
haddockText = T.pack . renderHsDocString . hsDocString . unLoc
