{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.DateTimeSpec (spec) where

import Conformance
import Data.Either
import qualified Data.Map.Strict as M
import Data.Time (fromGregorian, utc)
import Data.Void
import ICal.ContentLine
import ICal.PropertyType.Class
import ICal.PropertyType.Date
import ICal.PropertyType.DateTime
import ICal.PropertyType.Gen
import ICal.WholeTime
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "DateTime" $ do
    genValidSpec @DateTime
    propertyTypeSpec @DateTime
    propertyTypeRefusesSpec @DateTime
      ContentLineValue
        { contentLineValueParams = M.singleton "TZID" (pure (pure "America/New_York")),
          contentLineValueRaw = "20200101"
        }
      (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%S" "20200101")
    -- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
    --
    -- @
    --     date-fullyear      = 4DIGIT
    -- @
    it "is not valid in a year that four digits cannot write" $ do
      shouldBeInvalid (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 10000 1 1) (WholeTimeOfDay 0 0 0))))
      shouldBeInvalid (DateTimeFloating (WholeLocalTime (fromGregorian (-1) 1 1) (WholeTimeOfDay 0 0 0)))

  describe "dateTimeDate" $
    it "gives the date where the date-time was written, so the same instant can have different dates" $ do
      let inUTC = DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2024 1 1) (WholeTimeOfDay 1 0 0)))
      let inNewYork = DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2023 12 31) (WholeTimeOfDay 20 0 0))
      (dateTimeDate inUTC, dateTimeDate inNewYork)
        `shouldBe` (Date (fromGregorian 2024 1 1), Date (fromGregorian 2023 12 31))

  describe "parseDateTimeUTC" $ do
    -- A time value MUST only specify the second 60 when specifying a
    -- positive leap second.
    it "refuses a second 60 that is not a leap second, when parsing strictly" $
      runConformStrict (parseDateTimeUTC "20200101T120060Z" :: Conform PropertyTypeParseError PropertyTypeFixableError Void WholeUTCTime)
        `shouldBe` Left
          ( Right
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorNotLeapSecond "20200101T120060Z"],
                  notesWarnings = []
                }
          )
    it "reads a second 60 that is not a leap second as the second 59, when parsing leniently" $
      runConformLenient (parseDateTimeUTC "20200101T120060Z" :: Conform PropertyTypeParseError PropertyTypeFixableError Void WholeUTCTime)
        `shouldBe` Right
          ( wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 12 00 59)),
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorNotLeapSecond "20200101T120060Z"],
                notesWarnings = []
              }
          )

  describe "dateTimeP" $ do
    propertyTypeParseExampleSpec
      ( ContentLineValue
          { contentLineValueRaw = "19980118T230000",
            contentLineValueParams = M.singleton "VALUE" [["DATE-TIME"]]
          }
      )
      (DateTimeFloating $ WholeLocalTime (fromGregorian 1998 01 18) (WholeTimeOfDay 23 00 00))

    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- For example, the following represents January 18, 1998, at
    -- 11 PM:
    --
    --  19980118T230000
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "19980118T230000")
      (DateTimeFloating $ WholeLocalTime (fromGregorian 1998 01 18) (WholeTimeOfDay 23 00 00))

    propertyTypeExampleSpec
      (mkSimpleContentLineValue "20200101T120060")
      (DateTimeFloating $ WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 12 00 60))

    propertyTypeParseExampleSpec
      ( ContentLineValue
          { contentLineValueRaw = "19980119T070000Z",
            contentLineValueParams = M.singleton "VALUE" [["DATE-TIME"]]
          }
      )
      (DateTimeUTC $ wholeLocalTimeToUTC utc $ WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 07 00 00))

    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- For example, the following represents January 19,
    -- 1998, at 0700 UTC:
    --
    --  19980119T070000Z
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "19980119T070000Z")
      (DateTimeUTC $ wholeLocalTimeToUTC utc $ WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 07 00 00))

    -- [RFC 5234 section 2.3](https://datatracker.ietf.org/doc/html/rfc5234#section-2.3)
    --
    -- @
    -- ABNF strings are case insensitive and the character set for these
    -- strings is US-ASCII.
    -- @
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "19980118t230000")
      (DateTimeFloating $ WholeLocalTime (fromGregorian 1998 01 18) (WholeTimeOfDay 23 00 00))
    propertyTypeParseExampleSpec
      (mkSimpleContentLineValue "19980119t070000z")
      (DateTimeUTC $ wholeLocalTimeToUTC utc $ WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 07 00 00))
    propertyTypeParseExampleSpec
      ( ContentLineValue
          { contentLineValueParams = M.singleton "TZID" [["America/New_York"]],
            contentLineValueRaw = "19980119t020000"
          }
      )
      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 02 00 00)))

    propertyTypeParseExampleSpec
      ( ContentLineValue
          { contentLineValueRaw = "19970714T133000",
            contentLineValueParams = M.singleton "VALUE" [["DATE-TIME"]]
          }
      )
      (DateTimeFloating $ WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 13 30 00))

    propertyTypeExampleSpec
      (mkSimpleContentLineValue "19970714T133000")
      (DateTimeFloating $ WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 13 30 00))

    propertyTypeParseExampleSpec
      ( ContentLineValue
          { contentLineValueRaw = "19970714T173000Z",
            contentLineValueParams = M.singleton "VALUE" [["DATE-TIME"]]
          }
      )
      (DateTimeUTC $ wholeLocalTimeToUTC utc $ WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 17 30 00))

    propertyTypeExampleSpec
      (mkSimpleContentLineValue "19970714T173000Z")
      (DateTimeUTC $ wholeLocalTimeToUTC utc $ WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 17 30 00))

    propertyTypeParseExampleSpec
      ( ContentLineValue
          { contentLineValueParams =
              M.fromList
                [ ("TZID", [["America/New_York"]]),
                  ("VALUE", [["DATE-TIME"]])
                ],
            contentLineValueRaw = "19980119T020000"
          }
      )
      (DateTimeZoned "America/New_York" $ WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 02 00 00))

    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- For example, the following represents
    -- 2:00 A.M. in New York on January 19, 1998:
    --
    --  TZID=America/New_York:19980119T020000
    -- @
    propertyTypeExampleSpec
      ( ContentLineValue
          { contentLineValueParams = M.singleton "TZID" [["America/New_York"]],
            contentLineValueRaw = "19980119T020000"
          }
      )
      (DateTimeZoned "America/New_York" $ WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 02 00 00))

    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- For example:
    --
    -- 19970630T235960Z
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "19970630T235960Z")
      (DateTimeUTC $ WholeUTCTime (fromGregorian 1997 06 30) 86400)

    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    --       The form of date and time with UTC offset MUST NOT be used.  For
    --       example, the following is not valid for a DATE-TIME value:
    --
    --        19980119T230000-0800       ;Invalid time format
    -- @
    it "fails to parse this invalid datetime" $
      case runConformStrict (dateTimeP (mkSimpleContentLineValue "19980119T230000-0800")) of
        Left _ -> pure ()
        Right _ -> expectationFailure "Should have failed to parse."

    it "fails to parse this datetime with the wrong value type" $
      let clv =
            ContentLineValue
              { contentLineValueRaw = "19970714T173000Z",
                contentLineValueParams = M.singleton "VALUE" [["DATE"]]
              }
       in runConformStrict (typedPropertyTypeP clv :: Conform PropertyTypeParseError PropertyTypeFixableError Void DateTime) `shouldSatisfy` isLeft
