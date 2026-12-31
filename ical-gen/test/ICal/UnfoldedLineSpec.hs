{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.UnfoldedLineSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad
import qualified Data.ByteString as SB
import Data.GenValidity.Text (genTextBy)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (UnicodeException (..))
import Data.Void (Void)
import ICal.UnfoldedLine
import ICal.UnfoldedLine.Gen ()
import Path
import Test.QuickCheck (choose, elements, forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "UnfoldedLine" $ do
    genValidSpec @UnfoldedLine
    it "is invalid with a line feed in it" $
      shouldBeInvalid (UnfoldedLine "a\nb")
    it "is invalid with a carriage return in it" $
      shouldBeInvalid (UnfoldedLine "a\rb")
  describe "decodeFoldedText" $ do
    -- Test based on this comment in the spec:
    --
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- Note: It is possible for very simple implementations to generate
    -- improperly folded lines in the middle of a UTF-8 multi-octet
    -- sequence.  For this reason, implementations need to unfold lines
    -- in such a way to properly restore the original sequence.
    -- @
    it "restores any line that is folded after any number of octets" $
      forAllValid $ \unfoldedLine ->
        forAll (choose (1, 75)) $ \octets ->
          forAll (elements ["\r\n ", "\r\n\t"]) $ \fold -> do
            let chunksOf bs = case SB.splitAt octets bs of
                  (chunk, rest)
                    | SB.null rest -> [chunk]
                    | otherwise -> chunk : chunksOf rest
            let folded = SB.concat [SB.intercalate fold (chunksOf (TE.encodeUtf8 (unUnfoldedLine unfoldedLine))), "\r\n"]
            text <- shouldConformLenient (decodeFoldedText folded)
            shouldConformStrict (parseUnfoldedLines text) `shouldReturn` [unfoldedLine]
    -- [check:tag UnfoldingFixableErrorFoldedInsideCharacter] Make sure that this still reaches the error.
    it "refuses a fold inside a character when parsing strictly" $
      runConformStrict (decodeFoldedText "caf\xc3\r\n \xa9\r\n")
        `shouldBe` Left (Right (Notes [UnfoldingFixableErrorFoldedInsideCharacter] []))
    it "restores a character that is folded after each of its octets, and leaves other folds in place" $
      runConformLenient (decodeFoldedText "a\r\n b\xe2\r\n \x82\r\n\t\xac\r\n c\r\n")
        `shouldBe` Right ("a\r\n b\8364\r\n c\r\n", Notes [UnfoldingFixableErrorFoldedInsideCharacter] [])
    it "restores a character that is folded with only a line feed" $
      runConformLenient (decodeFoldedText "caf\xc3\n \xa9\n")
        `shouldBe` Right ("caf\233\n", Notes [UnfoldingFixableErrorFoldedInsideCharacter] [])
    it "accepts a fold between two characters of multiple octets" $
      runConformStrict (decodeFoldedText "\xc3\xa9\r\n \xc3\xa9\r\n")
        `shouldBe` Right "\233\r\n \233\r\n"
    it "does not join a character across a line break that is not a fold" $
      runConformLenient (decodeFoldedText "caf\xc3\r\n\xa9\r\n")
        `shouldBe` Left (DecodeError "Data.Text.Encoding: Invalid UTF-8 stream" (Just 0xc3))
    it "does not drop an octet other than white space after a line break" $
      runConformLenient (decodeFoldedText "caf\xc3\r\nX\xa9\r\n")
        `shouldBe` Left (DecodeError "Data.Text.Encoding: Invalid UTF-8 stream" (Just 0xc3))
    it "keeps a last line without a line break when restoring a character" $
      runConformLenient (decodeFoldedText "caf\xc3\r\n \xa9\r\nEND")
        `shouldBe` Right ("caf\233\r\nEND", Notes [UnfoldingFixableErrorFoldedInsideCharacter] [])
  describe "parseUnfoldedLines" $ do
    it "produces only valid lines when parsing leniently" $
      forAll (genTextBy (elements "A \r\n")) $ \t ->
        case runConformLenient (parseUnfoldedLines t) of
          Left _ -> pure ()
          Right (unfoldedLines, _) -> shouldBeValid unfoldedLines
    -- [check:tag UnfoldingFixableErrorLoneLineFeed] Make sure that this still reaches the error.
    it "refuses a lone line feed in a document with CRLF line breaks when parsing strictly" $
      runConformStrict (parseUnfoldedLines "A\r\nB\nC\r\n")
        `shouldBe` (Left (Right (Notes [UnfoldingFixableErrorLoneLineFeed] [])) :: Either (Either UnfoldingError (Notes UnfoldingFixableError Void)) [UnfoldedLine])
    it "reads a lone line feed in a document with CRLF line breaks as a line break when parsing leniently" $
      (fst <$> runConformLenient (parseUnfoldedLines "A\r\nB\nC\r\n"))
        `shouldBe` (Right ["A", "B", "C"] :: Either UnfoldingError [UnfoldedLine])
    -- [check:tag UnfoldingFixableErrorLoneCarriageReturnRemoved] Make sure that this still reaches the error.
    it "refuses a lone carriage return when parsing strictly" $
      runConformStrict (parseUnfoldedLines "A\rB\r\n")
        `shouldBe` (Left (Right (Notes [UnfoldingFixableErrorLoneCarriageReturnRemoved] [])) :: Either (Either UnfoldingError (Notes UnfoldingFixableError Void)) [UnfoldedLine])
    it "removes a lone carriage return when parsing leniently" $
      (fst <$> runConformLenient (parseUnfoldedLines "A\rB\r\n"))
        `shouldBe` (Right ["AB"] :: Either UnfoldingError [UnfoldedLine])
    it "parses empty text as no lines" $
      shouldConformStrict (parseUnfoldedLines "") `shouldReturn` []
    it "parses an empty line as such" $
      shouldConformStrict (parseUnfoldedLines "\r\n") `shouldReturn` [""]
    it "roundtrips with renderUnfoldedLinesText" $
      forAllValid $ \unfoldedLines ->
        shouldConformStrict (parseUnfoldedLines (renderUnfoldedLines unfoldedLines))
          `shouldReturn` unfoldedLines

    -- Test based on this part of the spec:
    --
    -- [Section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    -- @
    -- For example, the line:
    --
    --   DESCRIPTION:This is a long description that exists on a long line.
    --
    -- Can be represented as:
    --
    --   DESCRIPTION:This is a lo
    --    ng description
    --     that exists on a long line.
    -- @
    it "parses these two into the same unfolded lines:" $ do
      let line1 = "DESCRIPTION:This is a long description that exists on a long line.\r\n"
      let line2 = "DESCRIPTION:This is a lo\r\n ng description\r\n  that exists on a long line.\r\n"
      runConformStrict (parseUnfoldedLines line1) `shouldBe` runConformStrict (parseUnfoldedLines line2)
  describe "renderUnfoldedLinesText" $ do
    it "renders no lines as nothing" $
      renderUnfoldedLines [] `shouldBe` ""
    it "renders an empty line as such" $
      renderUnfoldedLines [""] `shouldBe` "\r\n"
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- Lines of text SHOULD NOT be longer than 75 octets, excluding the line
    -- break.
    -- @
    it "renders no line longer than 75 octets" $
      forAllValid $ \unfoldedLine ->
        let physicalLines = T.splitOn "\r\n" (renderUnfoldedLines [unfoldedLine])
         in filter ((> 75) . SB.length . TE.encodeUtf8) physicalLines `shouldBe` []
    it "fits as many characters on a line as their UTF-8 encoding allows" $ do
      let charactersPerLine c =
            map T.length $
              T.splitOn "\r\n " $
                T.dropEnd 2 $
                  renderUnfoldedLines [UnfoldedLine (T.replicate 80 (T.singleton c))]
      map
        charactersPerLine
        ['\x7f', '\x80', '\x7ff', '\x800', '\xffff', '\x10000']
        `shouldBe` [ [73, 7],
                     [36, 36, 8],
                     [36, 36, 8],
                     [24, 24, 24, 8],
                     [24, 24, 24, 8],
                     [18, 18, 18, 18, 8]
                   ]
    it "produces the same folded line as before" $
      pureGoldenTextFile
        "test_resources/unfolded-lines.txt"
        ( renderUnfoldedLines
            [ "", -- empty line
              "This is rather a short line.",
              "This is a very long line which definitely contains more than seventy five characters.",
              "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non proident, sunt in culpa qui officia deserunt mollit anim id est laborum."
            ]
        )

  -- Tests based on example calendars
  let calendarValidDir = [reldir|test_resources/calendar/valid|]
  scenarioDirRecur calendarValidDir $ \rf -> do
    let relCalFile = calendarValidDir </> rf
    when (fileExtension relCalFile == Just ".ics") $
      it "can parse and unfold every line" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile relCalFile)
        unfoldedLines <- shouldConformStrict (parseUnfoldedLines contents)
        shouldBeValid unfoldedLines

  let calendarFixableDir = [reldir|test_resources/calendar/fixable|]
  scenarioDirRecur calendarFixableDir $ \rf -> do
    let relCalFile = calendarFixableDir </> rf
    when (fileExtension relCalFile == Just ".ics") $
      it "can parse and unfold every line" $ do
        contents <- SB.readFile (fromRelFile relCalFile) >>= shouldConformLenient . decodeFoldedText
        unfoldedLines <- shouldConformLenient (parseUnfoldedLines contents)
        shouldBeValid unfoldedLines

  describe "splitAtOctets" $ do
    it "splits after as many characters as fit" $
      splitAtOctets 3 "a\233b" `shouldBe` ("a\233", "b")
    it "splits after at least one character" $
      splitAtOctets 0 "ab" `shouldBe` ("a", "b")
