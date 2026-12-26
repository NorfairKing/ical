{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.JournalSpec (spec) where

import Conformance.TestUtils
import qualified Data.Text as T
import ICal
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Journal" $ do
    genValidSpec @Journal
    componentSpec @Journal

    it "keeps an IMAGE property" $ do
      let rendered =
            T.concat
              [ "BEGIN:VJOURNAL\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "IMAGE;DISPLAY=THUMBNAIL;FMTTYPE=image/png;VALUE=URI:http://example.com/im\r\n ages/party.png\r\n",
                "UID:image@example.com\r\n",
                "END:VJOURNAL\r\n"
              ]
      component <- shouldConformStrict (parseComponentFromText @Journal rendered)
      renderComponentText component `shouldBe` rendered

  componentScenarioDir @Journal [reldir|test_resources/journal|]
