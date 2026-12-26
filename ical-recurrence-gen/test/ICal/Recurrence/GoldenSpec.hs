module ICal.Recurrence.GoldenSpec (spec) where

import ICal.Recurrence.Gen ()
import ICal.Recurrence.Golden
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "parseOccurrences" $
    it "roundtrips with renderOccurrences" $
      forAllValid $ \occurrences ->
        parseOccurrences (renderOccurrences occurrences) `shouldBe` occurrences
  describe "parseResolveds" $
    it "roundtrips with renderResolveds" $
      forAllValid $ \resolveds ->
        parseResolveds (renderResolveds resolveds) `shouldBe` resolveds
