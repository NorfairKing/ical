{-# LANGUAGE OverloadedStrings #-}

module ICal.Parameter.LanguageTagSpec (spec) where

import Control.Monad
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import Data.Text (Text)
import qualified Data.Text as T
import ICal.Parameter.LanguageTag
import Test.Syd

spec :: Spec
spec = do
  describe "isLanguageTag" $ do
    -- [RFC 5646 appendix A](https://datatracker.ietf.org/doc/html/rfc5646#appendix-A)
    --
    -- @
    -- Simple language subtag:
    --
    --    de (German)
    --
    --    fr (French)
    --
    --    ja (Japanese)
    --
    --    i-enochian (example of a grandfathered tag)
    --
    -- Language subtag plus Script subtag:
    --
    --    zh-Hant (Chinese written using the Traditional Chinese script)
    --
    --    zh-Hans (Chinese written using the Simplified Chinese script)
    --
    --    sr-Cyrl (Serbian written using the Cyrillic script)
    --
    --    sr-Latn (Serbian written using the Latin script)
    --
    -- Extended language subtags and their primary language subtag
    -- counterparts:
    --
    --    zh-cmn-Hans-CN (Chinese, Mandarin, Simplified script, as used in
    --    China)
    --
    --    cmn-Hans-CN (Mandarin Chinese, Simplified script, as used in
    --    China)
    --
    --    zh-yue-HK (Chinese, Cantonese, as used in Hong Kong SAR)
    --
    --    yue-HK (Cantonese Chinese, as used in Hong Kong SAR)
    --
    -- Language-Script-Region:
    --
    --    zh-Hans-CN (Chinese written using the Simplified script as used in
    --    mainland China)
    --
    --    sr-Latn-RS (Serbian written using the Latin script as used in
    --    Serbia)
    --
    -- Language-Variant:
    --
    --    sl-rozaj (Resian dialect of Slovenian)
    --
    --    sl-rozaj-biske (San Giorgio dialect of Resian dialect of
    --    Slovenian)
    --
    --    sl-nedis (Nadiza dialect of Slovenian)
    --
    -- Language-Region-Variant:
    --
    --    de-CH-1901 (German as used in Switzerland using the 1901 variant
    --    [orthography])
    --
    --    sl-IT-nedis (Slovenian as used in Italy, Nadiza dialect)
    --
    -- Language-Script-Region-Variant:
    --
    --    hy-Latn-IT-arevela (Eastern Armenian written in Latin script, as
    --    used in Italy)
    --
    -- Language-Region:
    --
    --    de-DE (German for Germany)
    --
    --    en-US (English as used in the United States)
    --
    --    es-419 (Spanish appropriate for the Latin America and Caribbean
    --    region using the UN region code)
    --
    -- Private use subtags:
    --
    --    de-CH-x-phonebk
    --
    --    az-Arab-x-AZE-derbend
    --
    -- Private use registry values:
    --
    --    x-whatever (private use using the singleton 'x')
    --
    --    qaa-Qaaa-QM-x-southern (all private tags)
    --
    --    de-Qaaa (German, with a private script)
    --
    --    sr-Latn-QM (Serbian, Latin script, private region)
    --
    --    sr-Qaaa-RS (Serbian, private script, for Serbia)
    --
    -- Tags that use extensions (examples ONLY -- extensions MUST be defined
    -- by revision or update to this document, or by RFC):
    --
    --    en-US-u-islamcal
    --
    --    zh-CN-a-myext-x-private
    --
    --    en-a-myext-b-another
    --
    -- Some Invalid Tags:
    --
    --    de-419-DE (two region tags)
    --
    --    a-DE (use of a single-character subtag in primary position; note
    --    that there are a few grandfathered tags that start with "i-" that
    --    are valid)
    --
    --    ar-a-aaa-b-bbb-a-ccc (two extensions with same single-letter
    --    prefix)
    -- @
    let examples :: [CI Text]
        examples =
          [ "de",
            "fr",
            "ja",
            "i-enochian",
            "zh-Hant",
            "zh-Hans",
            "sr-Cyrl",
            "sr-Latn",
            "zh-cmn-Hans-CN",
            "cmn-Hans-CN",
            "zh-yue-HK",
            "yue-HK",
            "zh-Hans-CN",
            "sr-Latn-RS",
            "sl-rozaj",
            "sl-rozaj-biske",
            "sl-nedis",
            "de-CH-1901",
            "sl-IT-nedis",
            "hy-Latn-IT-arevela",
            "de-DE",
            "en-US",
            "es-419",
            "de-CH-x-phonebk",
            "az-Arab-x-AZE-derbend",
            "x-whatever",
            "qaa-Qaaa-QM-x-southern",
            "de-Qaaa",
            "sr-Latn-QM",
            "sr-Qaaa-RS",
            "en-US-u-islamcal",
            "zh-CN-a-myext-x-private",
            "en-a-myext-b-another"
          ]
    forM_ examples $ \tag ->
      it (unwords ["accepts the example", show tag]) $
        isLanguageTag tag `shouldBe` True
    it "refuses the invalid examples that do not match the grammar" $ do
      isLanguageTag "de-419-DE" `shouldBe` False
      isLanguageTag "a-DE" `shouldBe` False
    it "accepts the invalid example that matches the grammar" $
      isLanguageTag "ar-a-aaa-b-bbb-a-ccc" `shouldBe` True

    let accepted :: [CI Text]
        accepted =
          [ -- A language alone
            "de",
            "gsw",
            "abcd",
            "abcde",
            "abcdefgh",
            -- As many extended language subtags as there can be
            "zh-abc-def-ghi",
            "zh-abc-def-ghi-Hant",
            -- The shortest and the longest variants
            "en-abcde",
            "en-abcdefgh",
            "en-1abc",
            -- The shortest and the longest extension subtags
            "en-a-bb",
            "en-a-bbbbbbbb",
            "en-a-bb-cc-dd",
            "en-0-bb",
            -- The shortest and the longest private use subtags
            "x-a",
            "x-abcdefgh",
            "x-a-b-c",
            "en-x-a",
            -- Private use ends everything else
            "x-x",
            "en-x-a-bb-x",
            -- Not valid, but well-formed
            --
            -- [RFC 5646 section 2.2.9](https://datatracker.ietf.org/doc/html/rfc5646#section-2.2.9)
            --
            -- @
            -- o  There are no duplicate variant subtags.
            --
            -- o  There are no duplicate singleton (extension) subtags.
            -- @
            "qq-QQ",
            "de-1901-1901",
            "en-a-bbb-a-ccc"
          ]
    forM_ accepted $ \tag ->
      it (unwords ["accepts", show tag]) $
        isLanguageTag tag `shouldBe` True

    let irregular :: [CI Text]
        irregular =
          [ "en-GB-oed",
            "i-ami",
            "i-bnn",
            "i-default",
            "i-enochian",
            "i-hak",
            "i-klingon",
            "i-lux",
            "i-mingo",
            "i-navajo",
            "i-pwn",
            "i-tao",
            "i-tay",
            "i-tsu",
            "sgn-BE-FR",
            "sgn-BE-NL",
            "sgn-CH-DE"
          ]
    let regular :: [CI Text]
        regular =
          [ "art-lojban",
            "cel-gaulish",
            "no-bok",
            "no-nyn",
            "zh-guoyu",
            "zh-hakka",
            "zh-min",
            "zh-min-nan",
            "zh-xiang"
          ]
    forM_ (irregular ++ regular) $ \tag ->
      it (unwords ["accepts the grandfathered tag", show tag]) $
        isLanguageTag tag `shouldBe` True
    it "accepts no other irregular tags" $
      irregularLanguageTags `shouldBe` irregular

    let refused :: [CI Text]
        refused =
          [ "",
            "-",
            "en-",
            "-en",
            "en--US",
            "en US",
            "en-US ",
            "en_US",
            "en-US.UTF-8",
            "not a language!",
            -- A language has from 2 to 8 letters
            "e",
            "abcdefghi",
            "e1",
            "1234",
            "419",
            -- An extended language has three letters, and there are at most
            -- three of them, after a language of two or three letters
            "zh-ab1",
            "zh-abc-def-ghi-jkl",
            "abcd-efg",
            "abcde-fgh",
            -- A script has letters only, and comes before the region
            "en-Lat1",
            "en-US-Latn",
            "en-Latn-Latn",
            -- A region has two letters or three digits
            "en-U1",
            "en-12",
            "en-US-GB",
            "en-419-US",
            "en-41a",
            -- A variant has from 5 to 8 characters, or 4 after a digit
            "en-US-abc1",
            "en-123-abcd",
            "en-abcdefghi",
            "en-abcde-US",
            -- An extension has subtags of 2 to 8 characters
            "en-a",
            "en-a-b",
            "en-a-bb-c",
            "en-a-bbbbbbbbb",
            "en-a-b-x-c",
            "a-bbb",
            -- Private use has subtags of up to 8 characters
            "x",
            "x-",
            "x-abcdefghi",
            "en-x",
            "en-x-abcdefghi",
            -- Only the tags that are listed are grandfathered
            "i-other",
            "i-klingon-US",
            "sgn-BE-DE-FR",
            "en-GB-oxe",
            -- Letters and digits outside of ASCII, of which the Kelvin sign and
            -- the long s are equal to an ASCII letter in another case
            "\233n",
            "en-\1633\1634\1635",
            "\8490o",
            "i-\8490lingon",
            "i-t\383u"
          ]
    forM_ refused $ \tag ->
      it (unwords ["refuses", show tag]) $
        isLanguageTag tag `shouldBe` False

    it "ignores the case" $
      forM_ (concat [examples, accepted, irregular, regular]) $ \tag ->
        isLanguageTag (CI.mk (T.toUpper (CI.original tag))) `shouldBe` True
