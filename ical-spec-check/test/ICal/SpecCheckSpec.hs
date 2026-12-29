{-# LANGUAGE QuasiQuotes #-}

module ICal.SpecCheckSpec (spec) where

import Control.Monad (when)
import qualified Data.Text as T
import ICal.SpecCheck
import Path
import Path.IO
import Test.Syd
import Text.Colour

spec :: Spec
spec = do
  let scenariosDir = [reldir|test_resources/scenarios|]
  scenarioDirRecur scenariosDir $ \rf ->
    when (fileExtension rf == Just ".hs") $
      it "reports the same problems as before" $ do
        let sourceFile = scenariosDir </> rf
        reportFile <- replaceExtension ".report" sourceFile
        specDir <- resolveDir' "test_resources/specs"
        unquotedSections <- resolveFile' "test_resources/unquoted-sections.txt"
        sourceDir <- makeAbsolute (parent sourceFile)
        report <-
          produceReport
            Settings
              { settingSpecDir = specDir,
                settingsUnquotedSections = unquotedSections,
                settingSourceDirs = pure sourceDir
              }
        pure $
          pureGoldenTextFile (fromRelFile reportFile) $
            T.concat
              [ renderChunksText WithoutColours (renderReport report),
                T.pack (unwords ["Passes:", show (reportPasses report)]),
                T.pack "\n"
              ]
