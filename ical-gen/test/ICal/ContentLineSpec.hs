{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.ContentLineSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad
import qualified Data.ByteString as SB
import Data.GenValidity.Text
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Builder as LTB
import qualified Data.Text.Lazy.Builder as Text
import ICal.ContentLine
import ICal.ContentLine.Gen ()
import ICal.UnfoldedLine
import Path
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity
import Text.Megaparsec

spec :: Spec
spec = do
  let parserBuilderRoundtrip ::
        (Show a, Eq a, GenValid a) =>
        P a ->
        (a -> Text.Builder) ->
        Property
      parserBuilderRoundtrip parser builder = forAllValid $ \a ->
        let rendered = LT.toStrict $ LTB.toLazyText $ builder a
         in context (T.unpack rendered) $
              case parse parser "test input" rendered of
                Left err -> expectationFailure $ errorBundlePretty err
                Right parsed -> parsed `shouldBe` a
  describe "escapeParamValue" $ do
    it "roundtrips with unescapeParamValue" $
      forAll (genTextBy (oneof [pure '^', genValid])) $ \t -> do
        let rendered = escapeParamValue t
        context (show rendered) $ unescapeParamValue rendered `shouldBe` t

  describe "paramValuesEquivalent" $ do
    -- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
    --
    -- @
    -- Property parameter values that are not in quoted-strings are case-
    -- insensitive.
    -- @
    it "ignores the case of values unless both are quoted" $ do
      paramValuesEquivalent (ParamValueUnquoted "a") (ParamValueUnquoted "A") `shouldBe` True
      paramValuesEquivalent (ParamValueUnquoted "a") (ParamValueQuoted "A") `shouldBe` True
      paramValuesEquivalent (ParamValueQuoted "a") (ParamValueUnquoted "A") `shouldBe` True
      paramValuesEquivalent (ParamValueQuoted "a") (ParamValueQuoted "A") `shouldBe` False
    it "tells different values apart" $ do
      paramValuesEquivalent (ParamValueUnquoted "a") (ParamValueUnquoted "b") `shouldBe` False
      paramValuesEquivalent (ParamValueUnquoted "a") (ParamValueQuoted "b") `shouldBe` False
      paramValuesEquivalent (ParamValueQuoted "a") (ParamValueUnquoted "b") `shouldBe` False
    it "holds for a value and itself" $
      forAllValid $ \value ->
        paramValuesEquivalent value value `shouldBe` True

  describe "paramMap" $ do
    -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
    --
    -- @
    -- contentline   = name *(";" param ) ":" value CRLF
    -- [...]
    -- param         = param-name "=" param-value *("," param-value)
    -- @
    it "keeps the occurrences of a parameter apart, in order" $
      paramMap [("X-A", ["a"]), ("X-B", ["x"]), ("X-A", ["b", "c"]), ("X-A", ["d"])]
        `shouldBe` [("X-A", [["a"], ["b", "c"], ["d"]]), ("X-B", [["x"]])]
    it "is the inverse of paramList" $
      forAllValid $ \params ->
        paramMap (paramList params) `shouldBe` params

  describe "paramList" $
    it "lists each occurrence of a parameter on its own" $
      paramList [("X-A", [["a"], ["b", "c"]]), ("X-B", [["x"]])]
        `shouldBe` [("X-A", ["a"]), ("X-A", ["b", "c"]), ("X-B", ["x"])]

  describe "conformContentLineFromUnfoldedLine" $
    it "omits a property with a name that is only equal to a known one by the rules of Unicode" $
      runConformLenient (conformContentLineFromUnfoldedLine (UnfoldedLine "DE\383CRIPTION:a"))
        `shouldBe` Right
          ( Nothing,
            Notes
              { notesFixableErrors = [ContentLineFixableErrorNonAsciiPropertyName "DE\383CRIPTION"],
                notesWarnings = []
              }
          )

  -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
  --
  -- @
  --   name          = iana-token / x-name
  --   iana-token    = 1*(ALPHA / DIGIT / "-")
  -- @
  describe "validateNameChar" $
    it "allows letters, digits and hyphens" $
      filter (validationIsValid . validateNameChar) ['\NUL' .. '\x80']
        `shouldBe` concat @[] ["-", ['0' .. '9'], ['A' .. 'Z'], ['a' .. 'z']]

  -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
  --
  -- @
  --   VALUE-CHAR    = WSP / %x21-7E / NON-US-ASCII
  -- @
  describe "validateValueChar" $
    it "allows every character except controls other than a tab" $
      filter (validationIsValid . validateValueChar) ['\NUL' .. '\x80']
        `shouldBe` concat @[] ["\t", ['\x20' .. '\x7E'], "\x80"]

  -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
  --
  -- @
  --   QSAFE-CHAR    = WSP / %x21 / %x23-7E / NON-US-ASCII
  -- @
  describe "validateQSafeChar" $
    it "allows every value character except a double quote" $
      filter (validationIsValid . validateQSafeChar) ['\NUL' .. '\x80']
        `shouldBe` concat @[] ["\t", ['\x20' .. '\x21'], ['\x23' .. '\x7E'], "\x80"]

  -- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
  --
  -- @
  --   SAFE-CHAR     = WSP / %x21 / %x23-2B / %x2D-39 / %x3C-7E
  --                 / NON-US-ASCII
  -- @
  describe "validateSafeChar" $
    it "allows every quote-safe character except a comma, a colon and a semicolon" $
      filter (validationIsValid . validateSafeChar) ['\NUL' .. '\x80']
        `shouldBe` concat @[] ["\t", ['\x20' .. '\x21'], ['\x23' .. '\x2B'], ['\x2D' .. '\x39'], ['\x3C' .. '\x7E'], "\x80"]

  describe "ciToParamValue" $ do
    it "quotes a value with a character that has to be quoted" $
      map ciToParamValue ["a;b", "a:b", "a,b", "a\nb"]
        `shouldBe` [ParamValueQuoted "a;b", ParamValueQuoted "a:b", ParamValueQuoted "a,b", ParamValueQuoted "a\nb"]
    it "does not quote any other value" $
      ciToParamValue "a b" `shouldBe` ParamValueUnquoted "a b"

  describe "ParamValue" $ do
    genValidSpec @ParamValue
    it "escapes a caret in a value without quotes" $
      LTB.toLazyText (paramValueB (ParamValueUnquoted "a^b")) `shouldBe` "a^^b"
    -- Decoding every ^n first, as erratum 4374 proposes, would give a caret
    -- and a line break here.
    --
    -- [section 3](https://datatracker.ietf.org/doc/html/rfc6868#section-3)
    --
    -- @
    -- o  the character sequence ^^ (U+005E, U+005E) is decoded into the ^
    --    character (U+005E)
    -- @
    --
    -- [Erratum 4374](https://www.rfc-editor.org/errata/eid4374)
    --
    -- @
    -- It should say:
    --
    -- When parsing iCalendar or vCard parameter values, the following
    -- apply:
    --
    -- o  first all occurrences of the character sequence ^n (U+005E,
    --    U+006E) is decoded into an appropriate formatted line break
    --    according to the type of system being used
    --
    -- o  second all occurrences of the character sequence ^' (U+005E,
    --    U+0027) is decoded into the " character (U+0022)
    --
    -- o  third all occurrences of the character sequence ^^ (U+005E,
    --    U+005E) is decoded into the ^ character (U+005E)
    --
    -- o  if a ^ (U+005E) character is followed by any character other than
    --    the ones above, parsers MUST leave both the ^ and the following
    --    character in place
    -- @
    it "decodes an escaped caret in front of an n into a caret and an n" $
      case parse paramValueP "" "a^^nb" of
        Left err -> expectationFailure $ errorBundlePretty err
        Right actual -> actual `shouldBe` ParamValueUnquoted "a^nb"
    it "roundtrips ParamValues" $ parserBuilderRoundtrip paramValueP paramValueB

  describe "ParamName" $ do
    genValidSpec @ParamName
    it "roundtrips ParamNames" $ parserBuilderRoundtrip paramNameP paramNameB

  describe "ContentLineName" $ do
    genValidSpec @ContentLineName
    it "roundtrips ContentLineNames" $ parserBuilderRoundtrip contentLineNameP contentLineNameB

  describe "ContentLineValue" $ do
    genValidSpec @ContentLineValue
    it "roundtrips ContentLineValues" $ parserBuilderRoundtrip contentLineValueP contentLineValueB

  describe "ContentLine" $ do
    genValidSpec @ContentLine
    it "roundtrips ContentLines" $ parserBuilderRoundtrip contentLineP contentLineB

  describe "parseContentLineFromUnfoldedLine" $
    it "roundtrips with renderContentLineToUnfoldedLine" $
      forAllValid $ \contentLine ->
        case parseContentLineFromUnfoldedLine (renderContentLineToUnfoldedLine contentLine) of
          Left err -> expectationFailure (errorBundlePretty err)
          Right actual -> actual `shouldBe` contentLine

  describe "examples" $ do
    let examples :: [(ContentLine, Text)]
        examples =
          [ -- [section 3.1.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
            --
            -- @
            -- For example, in the following properties, a SEMICOLON is used to
            -- separate property parameters from each other and a COMMA character is
            -- used to separate property values in a value list.
            --
            --   ATTENDEE;RSVP=TRUE;ROLE=REQ-PARTICIPANT:mailto:
            --    jsmith@example.com
            --
            --   RDATE;VALUE=DATE:19970304,19970504,19970704,19970904
            -- @
            ( ContentLine
                { contentLineName = "ATTENDEE",
                  contentLineValue =
                    ContentLineValue
                      { contentLineValueParams =
                          M.fromList
                            [ ("RSVP", [["TRUE"]]),
                              ("ROLE", [["REQ-PARTICIPANT"]])
                            ],
                        contentLineValueRaw = "mailto:jsmith@example.com"
                      }
                },
              "ATTENDEE;RSVP=TRUE;ROLE=REQ-PARTICIPANT:mailto:jsmith@example.com"
            ),
            ( ContentLine
                { contentLineName = "RDATE",
                  contentLineValue =
                    ContentLineValue
                      { contentLineValueParams = M.fromList [("VALUE", [["DATE"]])],
                        contentLineValueRaw = "19970304,19970504,19970704,19970904"
                      }
                },
              "RDATE;VALUE=DATE:19970304,19970504,19970704,19970904"
            ),
            -- [section 3.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.3)
            --
            -- @
            -- The following example specifies an "ATTACH" property that references
            -- an attachment external to the iCalendar object with a URI reference:
            --
            --   ATTACH:http://example.com/public/quarterly-report.doc
            -- @
            ( ContentLine
                { contentLineName = "ATTACH",
                  contentLineValue =
                    ContentLineValue
                      { contentLineValueParams = M.empty,
                        contentLineValueRaw = "http://example.com/public/quarterly-report.doc"
                      }
                },
              "ATTACH:http://example.com/public/quarterly-report.doc"
            ),
            -- [section 3.1.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.3)
            --
            -- @
            -- The following example specifies an "ATTACH" property with inline
            -- binary encoded content information:
            --
            --   ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIH
            --    F1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4
            -- @
            --
            -- [Erratum 5602](https://www.rfc-editor.org/errata/eid5602)
            --
            -- @
            -- It should say:
            --
            -- ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIH
            --  F1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4=
            -- @
            ( ContentLine
                { contentLineName = "ATTACH",
                  contentLineValue =
                    ContentLineValue
                      { contentLineValueParams =
                          M.fromList
                            [ ("FMTTYPE", [["text/plain"]]),
                              ("ENCODING", [["BASE64"]]),
                              ("VALUE", [["BINARY"]])
                            ],
                        contentLineValueRaw = "VGhlIHF1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4="
                      }
                },
              "ATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:VGhlIHF1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4="
            ),
            -- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
            --
            -- @
            -- DESCRIPTION;ALTREP="cid:part1.0001@example.org":The Fall'98 Wild
            --   Wizards Conference - - Las Vegas\, NV\, USA
            -- @
            ( ContentLine
                { contentLineName = "DESCRIPTION",
                  contentLineValue =
                    ContentLineValue
                      { contentLineValueParams =
                          M.fromList
                            [ ( "ALTREP",
                                [["cid:part1.0001@example.org"]]
                              )
                            ],
                        contentLineValueRaw = "The Fall'98 Wild Wizards Conference - - Las Vegas\\, NV\\, USA"
                      }
                },
              "DESCRIPTION;ALTREP=\"cid:part1.0001@example.org\":The Fall'98 Wild Wizards Conference - - Las Vegas\\, NV\\, USA"
            ),
            -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
            --
            -- @
            -- Here is an example of evaluating multiple BYxxx rule parts.
            --
            --  DTSTART;TZID=America/New_York:19970105T083000
            --  RRULE:FREQ=YEARLY;INTERVAL=2;BYMONTH=1;BYDAY=SU;BYHOUR=8,9;
            --   BYMINUTE=30
            -- @
            ( ContentLine
                { contentLineName = "DTSTART",
                  contentLineValue =
                    ContentLineValue
                      { contentLineValueParams =
                          M.fromList
                            [ ("TZID", [[ParamValueUnquoted "America/New_York"]])
                            ],
                        contentLineValueRaw = "19970105T083000"
                      }
                },
              "DTSTART;TZID=America/New_York:19970105T083000"
            ),
            ( ContentLine
                { contentLineName = "RRULE",
                  contentLineValue =
                    ContentLineValue
                      { contentLineValueParams = M.empty,
                        contentLineValueRaw = "FREQ=YEARLY;INTERVAL=2;BYMONTH=1;BYDAY=SU;BYHOUR=8,9;BYMINUTE=30"
                      }
                },
              "RRULE:FREQ=YEARLY;INTERVAL=2;BYMONTH=1;BYDAY=SU;BYHOUR=8,9;BYMINUTE=30"
            ),
            -- [RFC 6868 section 3.2](https://datatracker.ietf.org/doc/html/rfc6868#section-3.2)
            --
            -- @
            -- The following example is a "GEO" property with an "X-ADDRESS"
            -- parameter whose value includes several line feed characters.  The
            -- parameter value is also quoted, since it contains a comma, which
            -- triggers quoting as required by vCard.
            --
            -- GEO;X-ADDRESS="Pittsburgh Pirates^n115 Federal St^nPitt
            --  sburgh, PA 15212":geo:40.446816,-80.00566
            --
            -- The unescaped parameter value (where each line is terminated by a
            -- line break character sequence) is
            --
            -- Pittsburgh Pirates
            -- 115 Federal St
            -- Pittsburgh, PA 15212
            -- @
            --
            -- [Erratum 4383](https://www.rfc-editor.org/errata/eid4383)
            --
            -- @
            -- It should say:
            --
            -- GEO;X-ADDRESS="Pittsburgh Pirates^n115 Federal St^nPitt
            --  sburgh, PA 15212":geo:40.446816\,-80.00566
            -- @
            --
            -- The test has the text of the erratum, which escapes the COMMA.
            --
            -- This example is for vCard, and iCalendar parameters have the same
            -- escaping.
            ( ContentLine
                { contentLineName = "GEO",
                  contentLineValue =
                    ContentLineValue
                      { contentLineValueParams =
                          M.fromList
                            [ ("X-ADDRESS", [[ParamValueQuoted "Pittsburgh Pirates\n115 Federal St\nPittsburgh, PA 15212"]])
                            ],
                        contentLineValueRaw = "geo:40.446816\\,-80.00566"
                      }
                },
              "GEO;X-ADDRESS=\"Pittsburgh Pirates^n115 Federal St^nPittsburgh, PA 15212\":geo:40.446816\\,-80.00566"
            )
          ]
    forM_ examples $ \(contentLine, rendered) -> do
      it "renders this example correctly" $
        let actualRendered = renderContentLineToUnfoldedLine contentLine
         in case (,)
              <$> parseContentLineFromUnfoldedLine actualRendered
              <*> parseContentLineFromUnfoldedLine (UnfoldedLine rendered) of
              Left err -> expectationFailure (errorBundlePretty err)
              Right (actual, expected) -> actual `shouldBe` expected
      it "parses this example correctly" $
        case parseContentLineFromUnfoldedLine (UnfoldedLine rendered) of
          Left err -> expectationFailure (errorBundlePretty err)
          Right actual -> actual `shouldBe` contentLine

    -- [RFC 6868 appendix A](https://datatracker.ietf.org/doc/html/rfc6868#appendix-A)
    --
    -- @
    -- Consider what the example in
    -- Section 3.1 might look like using \-escaping:
    --
    -- ATTENDEE;CN="George Herman \"Babe\" Ruth":mailto:babe@example.com
    -- @
    it "refuses a double quote that is escaped with a backslash" $
      case parseContentLineFromUnfoldedLine (UnfoldedLine "ATTENDEE;CN=\"George Herman \\\"Babe\\\" Ruth\":mailto:babe@example.com") of
        Left _ -> pure ()
        Right contentLine -> expectationFailure $ show contentLine

    -- Tests based on example calendars
    let calendarValidDir = [reldir|test_resources/calendar/valid|]
    scenarioDirRecur calendarValidDir $ \rf -> do
      let relCalFile = calendarValidDir </> rf
      when (fileExtension relCalFile == Just ".ics") $
        it "can parse and unfold every line" $ do
          contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile relCalFile)
          unfoldedLines <- shouldConformStrict $ parseUnfoldedLines contents
          case mapM parseContentLineFromUnfoldedLine unfoldedLines of
            Left err -> expectationFailure (errorBundlePretty err)
            Right contentLines -> shouldBeValid contentLines

    let calendarFixableDir = [reldir|test_resources/calendar/fixable|]
    scenarioDirRecur calendarFixableDir $ \rf -> do
      let relCalFile = calendarFixableDir </> rf
      when (fileExtension relCalFile == Just ".ics") $
        it "can parse and unfold every line" $ do
          contents <- SB.readFile (fromRelFile relCalFile) >>= shouldConformLenient . decodeFoldedText
          unfoldedLines <- shouldConformLenient $ parseUnfoldedLines contents
          contentLines <- shouldConformLenient $ mapM conformContentLineFromUnfoldedLine unfoldedLines
          shouldBeValid (catMaybes contentLines)
