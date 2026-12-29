module ICal.NumberSpec (spec) where

import ICal.Number
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "int32ToWord8Clamped" $
    it "is the nearest number that fits" $
      map int32ToWord8Clamped [minBound, -1, 0, 1, 255, 256, maxBound] `shouldBe` [0, 0, 0, 1, 255, 255, 255]

  describe "intToWord8Clamped" $
    it "is the nearest number that fits" $
      map intToWord8Clamped [minBound, -1, 0, 1, 255, 256, maxBound] `shouldBe` [0, 0, 0, 1, 255, 255, 255]

  describe "integerToWordClamped" $ do
    it "is the nearest number that fits" $
      map integerToWordClamped [-1, 0, 1, toInteger (maxBound :: Word) + 1] `shouldBe` [0, 0, 1, maxBound]
    it "roundtrips with toInteger" $
      forAllValid $ \w ->
        integerToWordClamped (toInteger w) `shouldBe` w

  describe "integerToWord8Clamped" $
    it "is the nearest number that fits" $
      map integerToWord8Clamped [-1, 0, 1, 255, 256] `shouldBe` [0, 0, 1, 255, 255]

  describe "integerToWord32Clamped" $
    it "is the nearest number that fits" $
      map integerToWord32Clamped [-1, 0, 1, 4294967295, 4294967296] `shouldBe` [0, 0, 1, 4294967295, 4294967295]

  describe "integerToNominalDiffTime" $
    it "roundtrips with truncate" $
      forAllValid $ \i ->
        truncate (integerToNominalDiffTime i) `shouldBe` (i :: Integer)

  describe "word8ToPico" $
    it "roundtrips with truncate" $
      forAllValid $ \w ->
        truncate (word8ToPico w) `shouldBe` toInteger w

  describe "word32ToDiffTime" $
    it "roundtrips with truncate" $
      forAllValid $ \w ->
        truncate (word32ToDiffTime w) `shouldBe` toInteger w
