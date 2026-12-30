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
import Data.Void (Void)
import ICal.UnfoldedLine
import ICal.UnfoldedLine.Gen ()
import Path
import Test.QuickCheck (elements, forAll)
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

  -- Test based on this coment in the spec:
  --
  -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
  --
  -- @
  -- Note: It is possible for very simple implementations to generate
  -- improperly folded lines in the middle of a UTF-8 multi-octet
  -- sequence.  For this reason, implementations need to unfold lines
  -- in such a way to properly restore the original sequence.
  -- @
  pending "that multi-octet UTF-8 sequences are preserved correctly"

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
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile relCalFile)
        unfoldedLines <- shouldConformLenient (parseUnfoldedLines contents)
        shouldBeValid unfoldedLines

  describe "splitAtOctets" $ do
    it "splits after as many characters as fit" $
      splitAtOctets 3 "a\233b" `shouldBe` ("a\233", "b")
    it "splits after at least one character" $
      splitAtOctets 0 "ab" `shouldBe` ("a", "b")
