{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Parsing Haskell modules with GHC's parser.
module ICal.SpecCheck.Haskell where

import Data.List (stripPrefix)
import Data.Maybe (fromMaybe)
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
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan (..), mkRealSrcLoc, srcSpanEndLine, srcSpanStartLine, unLoc)
import GHC.Utils.Error (emptyDiagOpts)

-- | The declarations of a Haskell module, or 'Nothing' if it does not parse.
moduleDeclarations :: Text -> Maybe [LHsDecl GhcPs]
moduleDeclarations contents =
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
          | isEmptyMessages (getPsErrorMessages end) -> Just (hsmodDecls hsModule)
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

nameText :: LIdP GhcPs -> Text
nameText = T.pack . occNameString . rdrNameOcc . unLoc

nameLine :: LIdP GhcPs -> Int
nameLine = fst . spanLines . getLocA

-- | The first and the last line
spanLines :: SrcSpan -> (Int, Int)
spanLines = \case
  RealSrcSpan srcSpan _ -> (srcSpanStartLine srcSpan, srcSpanEndLine srcSpan)
  -- The parser gives everything that it reads a location.
  UnhelpfulSpan _ -> (1, 1)
