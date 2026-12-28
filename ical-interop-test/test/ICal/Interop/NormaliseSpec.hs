{-# LANGUAGE OverloadedStrings #-}

module ICal.Interop.NormaliseSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import ICal
import ICal.Interop.Normalise
import Test.Syd

spec :: Spec
spec = do
  describe "normalise" $
    it "gives value types that ical does not know the same case" $ do
      let withValueType valueType =
            (makeCalendar (ProductIdentifier "x"))
              { calendarOtherProperties =
                  M.singleton
                    "X-A"
                    ( OtherProperty
                        { otherPropertyValue = OtherPropertyValueOther (ParamValueUnquoted valueType) "y",
                          otherPropertyParameters = M.empty
                        }
                        :| []
                    )
              }
      normalise (withValueType "x-foo") `shouldBe` normalise (withValueType "X-FOO")
      renderICalendar [normalise (withValueType "x-foo")] `shouldBe` renderICalendar [normalise (withValueType "X-FOO")]
  describe "normaliseContentOrder" $ do
    it "sorts the properties and components within each component" $
      normaliseContentOrder
        ( mconcat
            [ "BEGIN:VCALENDAR\r\n",
              "VERSION:2.0\r\n",
              "BEGIN:VTODO\r\n",
              "UID:b\r\n",
              "END:VTODO\r\n",
              "BEGIN:VEVENT\r\n",
              "UID:a\r\n",
              "DTSTAMP:19960704T120000Z\r\n",
              "END:VEVENT\r\n",
              "PRODID:x\r\n",
              "END:VCALENDAR\r\n"
            ]
        )
        `shouldBe` mconcat
          [ "BEGIN:VCALENDAR\r\n",
            "PRODID:x\r\n",
            "VERSION:2.0\r\n",
            "BEGIN:VEVENT\r\n",
            "DTSTAMP:19960704T120000Z\r\n",
            "UID:a\r\n",
            "END:VEVENT\r\n",
            "BEGIN:VTODO\r\n",
            "UID:b\r\n",
            "END:VTODO\r\n",
            "END:VCALENDAR\r\n"
          ]

    it "unfolds lines" $
      normaliseContentOrder "BEGIN:VCALENDAR\r\nPRODID:a\r\n b\r\n\tc\r\nEND:VCALENDAR\r\n"
        `shouldBe` "BEGIN:VCALENDAR\r\nPRODID:abc\r\nEND:VCALENDAR\r\n"

    it "keeps the order within a value" $
      normaliseContentOrder "BEGIN:VEVENT\r\nRRULE:FREQ=YEARLY;BYDAY=2SA,1SA\r\nEND:VEVENT\r\n"
        `shouldBe` "BEGIN:VEVENT\r\nRRULE:FREQ=YEARLY;BYDAY=2SA,1SA\r\nEND:VEVENT\r\n"

    it "keeps a line that ends no component" $
      normaliseContentOrder "BEGIN:VCALENDAR\r\nEND:VEVENT\r\n"
        `shouldBe` "BEGIN:VCALENDAR\r\nEND:VEVENT\r\n"
