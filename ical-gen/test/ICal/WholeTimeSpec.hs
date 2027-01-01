{-# LANGUAGE TypeApplications #-}

module ICal.WholeTimeSpec (spec) where

import qualified Data.Time as Time
import ICal.Number (integerToNominalDiffTime)
import ICal.WholeTime
import ICal.WholeTime.Gen ()
import Test.QuickCheck (choose, forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "WholeTimeOfDay" $ do
    genValidSpec @WholeTimeOfDay
    it "is invalid with too many hours" $
      shouldBeInvalid (WholeTimeOfDay 24 0 0)
    it "is invalid with too many minutes" $
      shouldBeInvalid (WholeTimeOfDay 0 60 0)
    it "is valid with a leap second" $
      shouldBeValid (WholeTimeOfDay 23 59 60)
    it "is invalid with too many seconds" $
      shouldBeInvalid (WholeTimeOfDay 23 59 61)
  describe "wholeMidnight" $
    it "is midnight" $
      toTimeOfDay wholeMidnight `shouldBe` Time.midnight
  describe "toTimeOfDay" $ do
    it "produces valid times" $
      producesValid toTimeOfDay
    it "keeps the hour, the minute and the second" $
      toTimeOfDay (WholeTimeOfDay 1 2 3) `shouldBe` Time.TimeOfDay 1 2 3
  describe "floorTimeOfDay" $ do
    it "produces valid times" $
      producesValid floorTimeOfDay
    it "roundtrips with toTimeOfDay" $
      forAllValid $ \timeOfDay ->
        floorTimeOfDay (toTimeOfDay timeOfDay) `shouldBe` timeOfDay
    it "drops the fraction of the second" $
      floorTimeOfDay (Time.TimeOfDay 1 2 3.9) `shouldBe` WholeTimeOfDay 1 2 3
    it "clamps parts that do not fit" $ do
      floorTimeOfDay (Time.TimeOfDay 300 300 300) `shouldBe` WholeTimeOfDay 255 255 255
      floorTimeOfDay (Time.TimeOfDay (-1) (-1) (-1)) `shouldBe` WholeTimeOfDay 0 0 0
  describe "validateUTCTimeOfDay" $ do
    it "accepts every second but 60" $
      forAllValid $ \timeOfDay ->
        forAll (choose (0, 59)) $ \second ->
          validationIsValid (validateUTCTimeOfDay timeOfDay {wholeTimeOfDaySecond = second}) `shouldBe` True
    it "accepts a leap second at the end of the day" $
      validationIsValid (validateUTCTimeOfDay (WholeTimeOfDay 23 59 60)) `shouldBe` True
    it "refuses any other second 60" $ do
      validationIsValid (validateUTCTimeOfDay (WholeTimeOfDay 12 0 60)) `shouldBe` False
      validationIsValid (validateUTCTimeOfDay (WholeTimeOfDay 23 58 60)) `shouldBe` False
      validationIsValid (validateUTCTimeOfDay (WholeTimeOfDay 22 59 60)) `shouldBe` False
  describe "WholeLocalTime" $ do
    genValidSpec @WholeLocalTime
    it "is invalid before the year 0" $
      shouldBeInvalid (WholeLocalTime (Time.fromGregorian (-1) 12 31) wholeMidnight)
  describe "toLocalTime" $
    it "produces valid times" $
      producesValid toLocalTime
  describe "floorLocalTime" $ do
    it "produces valid times" $
      producesValid floorLocalTime
    it "roundtrips with toLocalTime" $
      forAllValid $ \localTime ->
        floorLocalTime (toLocalTime localTime) `shouldBe` localTime
  describe "addSecondsToLocalTime" $ do
    it "can leave the years that four digits can write" $
      shouldBeInvalid (addSecondsToLocalTime 1 (WholeLocalTime (Time.fromGregorian 9999 12 31) (WholeTimeOfDay 23 59 59)))
    it "crosses into the next day" $
      addSecondsToLocalTime 2 (WholeLocalTime (Time.fromGregorian 2020 02 28) (WholeTimeOfDay 23 59 59))
        `shouldBe` WholeLocalTime (Time.fromGregorian 2020 02 29) (WholeTimeOfDay 0 0 1)
    it "does the same as Data.Time" $
      forAllValid $ \localTime ->
        forAllValid $ \seconds ->
          addSecondsToLocalTime seconds localTime
            `shouldBe` floorLocalTime (Time.addLocalTime (integerToNominalDiffTime seconds) (toLocalTime localTime))
  describe "diffLocalTimeSeconds" $
    it "is the number of seconds that were added" $
      forAllValid $ \localTime ->
        forAllValid $ \seconds ->
          diffLocalTimeSeconds (addSecondsToLocalTime seconds localTime) (addSecondsToLocalTime 0 localTime)
            `shouldBe` seconds
  describe "WholeUTCTime" $ do
    genValidSpec @WholeUTCTime
    it "is invalid in a year of five digits" $
      shouldBeInvalid (WholeUTCTime (Time.fromGregorian 10000 01 01) 0)
    it "is valid with a leap second" $
      shouldBeValid (WholeUTCTime (Time.fromGregorian 2016 12 31) 86400)
    it "is invalid with too many seconds" $
      shouldBeInvalid (WholeUTCTime (Time.fromGregorian 2016 12 31) 86401)
  describe "toUTCTime" $
    it "produces valid times" $
      producesValid toUTCTime
  describe "floorUTCTime" $ do
    it "produces valid times" $
      producesValid floorUTCTime
    it "roundtrips with toUTCTime" $
      forAllValid $ \utcTime ->
        floorUTCTime (toUTCTime utcTime) `shouldBe` utcTime
    it "clamps seconds that do not fit" $ do
      let day = Time.fromGregorian 2020 01 01
      floorUTCTime (Time.UTCTime day (-1)) `shouldBe` WholeUTCTime day 0
      floorUTCTime (Time.UTCTime day 4294967296) `shouldBe` WholeUTCTime day 4294967295
  describe "addSecondsToUTCTime" $ do
    it "crosses into the next day" $
      addSecondsToUTCTime 2 (WholeUTCTime (Time.fromGregorian 2020 02 28) 86399)
        `shouldBe` WholeUTCTime (Time.fromGregorian 2020 02 29) 1
    it "can leave the years that four digits can write" $
      shouldBeInvalid (addSecondsToUTCTime 1 (WholeUTCTime (Time.fromGregorian 9999 12 31) 86399))
  describe "diffUTCTimeSeconds" $
    it "is the number of seconds that were added" $
      forAllValid $ \utcTime ->
        forAllValid $ \seconds ->
          diffUTCTimeSeconds (addSecondsToUTCTime seconds utcTime) utcTime `shouldBe` seconds
  describe "wholeUTCToLocalTime" $
    it "adds the offset of the time zone" $
      wholeUTCToLocalTime (Time.hoursToTimeZone 2) (WholeUTCTime (Time.fromGregorian 2020 12 31) 82801)
        `shouldBe` WholeLocalTime (Time.fromGregorian 2021 01 01) (WholeTimeOfDay 1 0 1)
  describe "wholeLocalTimeToUTC" $ do
    it "does the same as Data.Time for any second but 60" $
      forAll (choose (-1439, 1439)) $ \minutes ->
        forAllValid $ \day ->
          forAll ((\timeOfDay second -> timeOfDay {wholeTimeOfDaySecond = second}) <$> genValid <*> choose (0, 59)) $ \timeOfDay -> do
            let timeZone = Time.minutesToTimeZone minutes
            let localTime = WholeLocalTime day timeOfDay
            wholeLocalTimeToUTC timeZone localTime
              `shouldBe` floorUTCTime (Time.localTimeToUTC timeZone (toLocalTime localTime))
    it "keeps a leap second, which is not at the end of the day in every time zone" $
      wholeLocalTimeToUTC (Time.hoursToTimeZone 1) (WholeLocalTime (Time.fromGregorian 2017 01 01) (WholeTimeOfDay 0 59 60))
        `shouldBe` WholeUTCTime (Time.fromGregorian 2016 12 31) 86400
    it "gives the instant of the second 59 for a second 60 that is not a leap second in UTC" $
      wholeLocalTimeToUTC (Time.hoursToTimeZone 1) (WholeLocalTime (Time.fromGregorian 2016 12 31) (WholeTimeOfDay 23 59 60))
        `shouldBe` WholeUTCTime (Time.fromGregorian 2016 12 31) 82799
    it "roundtrips with wholeUTCToLocalTime" $
      forAll (choose (-1439, 1439)) $ \minutes ->
        forAllValid $ \localTime -> do
          let timeZone = Time.minutesToTimeZone minutes
          let utcTime = wholeLocalTimeToUTC timeZone localTime
          wholeLocalTimeToUTC timeZone (wholeUTCToLocalTime timeZone utcTime) `shouldBe` utcTime
