{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.JournalSpec (spec) where

import Conformance
import Conformance.TestUtils
import qualified Data.Set as S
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

  componentScenarioDir @Journal [reldir|test_resources/journal|]
