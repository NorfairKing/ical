{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.TodoSpec (spec) where

import Conformance.TestUtils
import qualified Data.Text as T
import ICal
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Todo" $ do
    genValidSpec @Todo
    componentSpec @Todo

    it "keeps an IMAGE property" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "IMAGE;DISPLAY=THUMBNAIL;FMTTYPE=image/png;VALUE=URI:http://example.com/im\r\n ages/party.png\r\n",
                "UID:image@example.com\r\n",
                "END:VTODO\r\n"
              ]
      component <- shouldConformStrict (parseComponentFromText @Todo rendered)
      renderComponentText component `shouldBe` rendered

    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    -- todoc      = "BEGIN" ":" "VTODO" CRLF
    --              todoprop *alarmc
    --              "END" ":" "VTODO" CRLF
    -- @
    it "keeps a VALARM" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "UID:alarm@example.com\r\n",
                "BEGIN:VALARM\r\n",
                "ACTION:DISPLAY\r\n",
                "DESCRIPTION:Breakfast meeting with executive\\nteam.\r\n",
                "TRIGGER:-PT12H\r\n",
                "END:VALARM\r\n",
                "END:VTODO\r\n"
              ]
      component <- shouldConformStrict (parseComponentFromText @Todo rendered)
      renderComponentText component `shouldBe` rendered

  componentScenarioDir @Todo [reldir|test_resources/todo|]
