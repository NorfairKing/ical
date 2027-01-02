{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.JournalSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad (forM_)
import qualified Data.ByteString as SB
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (fromGregorian)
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
              let journal =
                    (makeJournal uid stamp)
                      { journalDateTimeStart = Just start,
                        journalRecurrenceRules = S.singleton rule
                      }
              case runConformStrict (parseComponentFromText @Journal (renderComponentText journal)) of
                Left _ -> shouldBeInvalid journal
                Right parsed -> do
                  shouldBeValid parsed
                  parsed `shouldBe` journal
    it "makes the UNTIL match the DTSTART, when parsing leniently" $
      forAllValid $ \uid ->
        forAllValid $ \stamp ->
          forAllValid $ \start ->
            forAllValid $ \until_ -> do
              let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Left until_)}
              let journal =
                    (makeJournal uid stamp)
                      { journalDateTimeStart = Just start,
                        journalRecurrenceRules = S.singleton rule
                      }
              parsed <- shouldConformLenient $ parseComponentFromText @Journal $ renderComponentText journal
              shouldBeValid parsed
              reparsed <- shouldConformStrict $ parseComponentFromText @Journal $ renderComponentText parsed
              reparsed `shouldBe` parsed

    -- [section 3.8.1.11](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.11)
    --
    -- @
    -- statvalue-jour  = "DRAFT"        ;Indicates journal is draft.
    --                 / "FINAL"        ;Indicates journal is final.
    --                 / "CANCELLED"    ;Indicates journal is removed.
    -- ;Status values for "VJOURNAL".
    -- @
    forM_ ["DRAFT", "FINAL", "CANCELLED"] $ \status ->
      it (unwords ["keeps the status", T.unpack status]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VJOURNAL\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["STATUS:", status, "\r\n"],
                  "UID:status@example.com\r\n",
                  "END:VJOURNAL\r\n"
                ]
        component <- shouldConformStrict (parseComponentFromText @Journal rendered)
        renderComponentText component `shouldBe` rendered
    forM_ ["TENTATIVE", "CONFIRMED", "NEEDS-ACTION", "COMPLETED", "IN-PROCESS", "PENDING", "FAILED"] $ \status ->
      it (unwords ["refuses the status", T.unpack status, "of another component, when parsing strictly"]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VJOURNAL\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  T.concat ["STATUS:", status, "\r\n"],
                  "UID:status@example.com\r\n",
                  "END:VJOURNAL\r\n"
                ]
        case runConformStrict (parseComponentFromText @Journal rendered) of
          Left _ -> pure ()
          Right journal -> expectationFailure $ show journal

    -- [section 3.2.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2.12)
    --
    -- @
    -- The parameter values differ depending on whether
    -- they are associated with a group-scheduled "VEVENT", "VTODO", or
    -- "VJOURNAL".  The values MUST match one of the values allowed for
    -- the given calendar component.
    -- @
    forM_ ["ACCEPTED", "DECLINED", "X-CUSTOM", "FOO"] $ \status ->
      it (unwords ["keeps the participation status", T.unpack status]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VJOURNAL\r\n",
                  T.concat ["ATTENDEE", ";PARTSTAT=", status, ":mailto:a@example.com\r\n"],
                  "DTSTAMP:19970610T172345Z\r\n",
                  "UID:partstat@example.com\r\n",
                  "END:VJOURNAL\r\n"
                ]
        component <- shouldConformStrict (parseComponentFromText @Journal rendered)
        renderComponentText component `shouldBe` rendered
    forM_ ["COMPLETED", "IN-PROCESS", "DELEGATED", "TENTATIVE"] $ \status ->
      it (unwords ["refuses the participation status", T.unpack status, "of another component when parsing strictly, and omits it when parsing leniently"]) $ do
        let rendered =
              T.concat
                [ "BEGIN:VJOURNAL\r\n",
                  T.concat ["ATTENDEE", ";PARTSTAT=", status, ":mailto:a@example.com\r\n"],
                  "DTSTAMP:19970610T172345Z\r\n",
                  "UID:partstat@example.com\r\n",
                  "END:VJOURNAL\r\n"
                ]
        case runConformStrict (parseComponentFromText @Journal rendered) of
          Left _ -> pure ()
          Right journal -> expectationFailure $ show journal
        journal <- shouldConformLenient (parseComponentFromText @Journal rendered)
        shouldBeValid journal
        let expected =
              T.concat
                [ "BEGIN:VJOURNAL\r\n",
                  "ATTENDEE:mailto:a@example.com\r\n",
                  "DTSTAMP:19970610T172345Z\r\n",
                  "UID:partstat@example.com\r\n",
                  "END:VJOURNAL\r\n"
                ]
        renderComponentText journal `shouldBe` expected

  describe "examples of section 3.6.3" $ do
    -- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
    --
    -- @
    -- Example:  The following is an example of the "VJOURNAL" calendar
    --    component:
    --
    --     BEGIN:VJOURNAL
    --     UID:19970901T130000Z-123405@example.com
    --     DTSTAMP:19970901T130000Z
    --     DTSTART;VALUE=DATE:19970317
    --     SUMMARY:Staff meeting minutes
    --     DESCRIPTION:1. Staff meeting: Participants include Joe\,
    --       Lisa\, and Bob. Aurora project plans were reviewed.
    --       There is currently no budget reserves for this project.
    --       Lisa will escalate to management. Next meeting on Tuesday.\n
    --      2. Telephone Conference: ABC Corp. sales representative
    --       called to discuss new printer. Promised to get us a demo by
    --       Friday.\n3. Henry Miller (Handsoff Insurance): Car was
    --       totaled by tree. Is looking into a loaner car. 555-2323
    --       (tel).
    --     END:VJOURNAL
    -- @
    it "parses a journal entry" $ do
      contents <- SB.readFile "test_resources/journal/spec-3.6.3-1"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeJournal (UID "19970901T130000Z-123405@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 09 01) (13 * 3600))))
          { journalDateTimeStart = Just (DateTimeStartDate (Date (fromGregorian 1997 03 17))),
            journalSummary = Just "Staff meeting minutes",
            journalDescriptions = S.singleton "1. Staff meeting: Participants include Joe, Lisa, and Bob. Aurora project plans were reviewed. There is currently no budget reserves for this project. Lisa will escalate to management. Next meeting on Tuesday.\n2. Telephone Conference: ABC Corp. sales representative called to discuss new printer. Promised to get us a demo by Friday.\n3. Henry Miller (Handsoff Insurance): Car was totaled by tree. Is looking into a loaner car. 555-2323 (tel)."
          }

    -- [section 3.6.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.3)
    --
    -- @
    -- Examples of a journal entry include a daily record of
    -- a legislative body or a journal entry of individual telephone
    -- contacts for the day or an ordered list of accomplishments for the
    -- day.
    -- @
    forM_
      [ "Daily record of the legislative body",
        "Telephone contacts of the day",
        "1. Finished the report\n2. Sent the invoice"
      ]
      $ \description ->
        it (unwords ["keeps the journal entry", show description]) $ do
          let journal =
                (makeJournal (UID "entry@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
                  { journalDateTimeStart = Just (DateTimeStartDate (Date (fromGregorian 1997 06 10))),
                    journalDescriptions = S.singleton (makeDescription description)
                  }
          let rendered =
                T.concat
                  [ "BEGIN:VJOURNAL\r\n",
                    T.concat ["DESCRIPTION:", T.replace "\n" "\\n" description, "\r\n"],
                    "DTSTAMP:19970610T172345Z\r\n",
                    "DTSTART;VALUE=DATE:19970610\r\n",
                    "UID:entry@example.com\r\n",
                    "END:VJOURNAL\r\n"
                  ]
          parsed <- shouldConformStrict (parseComponentFromText @Journal rendered)
          parsed `shouldBe` journal
          renderComponentText parsed `shouldBe` rendered

  componentScenarioDir @Journal [reldir|test_resources/journal|]
