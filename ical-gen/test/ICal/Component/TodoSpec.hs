{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.TodoSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad (forM_)
import qualified Data.Set as S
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

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The value of the UNTIL rule part MUST have the same
    -- value type as the "DTSTART" property.
    -- @
    it "refuses exactly the UNTILs that do not match the DTSTART, when parsing strictly" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \until_ -> do
              let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = Just start,
                        todoRecurrenceRules = S.singleton rule
                      }
              case runConformStrict (parseComponentFromText @Todo (renderComponentText todo)) of
                Left _ -> shouldBeInvalid todo
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` todo
    it "makes the UNTIL match the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \until_ -> do
              let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
              let todo =
                    (makeTodo uid stamp)
                      { todoDateTimeStart = Just start,
                        todoRecurrenceRules = S.singleton rule
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Todo $ renderComponentText todo
              shouldBeValid parsed
              reparsed <- shouldConformStrict $ parseComponentFromText @Todo $ renderComponentText parsed
              reparsed `shouldBe` parsed

    -- [section 3.6.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.2)
    --
    -- @
    --                ; If 'duration' appear in a 'todoprop',
    --                ; then 'dtstart' MUST also appear in
    --                ; the same 'todoprop'.
    -- @
    it "has a DTSTART whenever it has a DURATION" $
      forAllValid $ \todo ->
        case todoDateTimeDueDuration todo of
          Just (Right _) -> todoDateTimeStart todo `shouldSatisfy` (/= Nothing)
          Just (Left _) -> pure ()
          Nothing -> pure ()
    it "refuses a DURATION without a DTSTART, when parsing strictly" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DURATION:PT1H\r\n",
                "UID:duration@example.com\r\n",
                "END:VTODO\r\n"
              ]
      case runConformStrict (parseComponentFromText @Todo rendered) of
        Left _ -> pure ()
        Right todo -> expectationFailure $ show todo
    it "omits a DURATION without a DTSTART, when parsing leniently" $ do
      let rendered =
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "DURATION:PT1H\r\n",
                "UID:duration@example.com\r\n",
                "END:VTODO\r\n"
              ]
      expected <-
        shouldConformStrict $
          parseComponentFromText @Todo $
            T.concat
              [ "BEGIN:VTODO\r\n",
                "DTSTAMP:19970610T172345Z\r\n",
                "UID:duration@example.com\r\n",
                "END:VTODO\r\n"
              ]
      todo <- shouldConformLenient (parseComponentFromText @Todo rendered)
      todo `shouldBe` expected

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

    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- statvalue-todo  = "NEEDS-ACTION" ;Indicates to-do needs action.
    --                 / "COMPLETED"    ;Indicates to-do completed.
    --                 / "IN-PROCESS"   ;Indicates to-do in process of.
    --                 / "CANCELLED"    ;Indicates to-do was cancelled.
    -- @
    forM_ ["NEEDS-ACTION", "COMPLETED", "IN-PROCESS", "CANCELLED"] $ \status ->
      it (unwords ["keeps the status", T.unpack status]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VTODO\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["STATUS:", status, "\r\n"],
                  "UID:status@example.com\r\n",
                  "END:VTODO\r\n"
                ]
        component <- shouldConformStrict (parseComponentFromText @Todo rendered)
        renderComponentText component `shouldBe` rendered

  componentScenarioDir @Todo [reldir|test_resources/todo|]
