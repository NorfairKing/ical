{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.Recurrence.RecurrenceDateTimesSpec (spec) where

import qualified Data.Set.NonEmpty as NES
import Data.Time
import ICal.Property
import ICal.PropertyType
import ICal.Recurrence
import ICal.Recurrence.Gen ()
import ICal.Recurrence.TestUtils
import ICal.WholeTime
import Test.QuickCheck (property)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "recurRecurrenceDateTimes" $ do
    let exampleSpec mStart mEndOrDuration recurrenceDateTimess expected =
          it "works for this example" $
            let supplyStart p = case mStart of
                  Nothing -> forAllValid p
                  Just start -> property $ p start
             in supplyStart $ \dateTimeStart -> do
                  actual <- shouldRecur $ recurRecurrenceDateTimes () dateTimeStart mEndOrDuration recurrenceDateTimess
                  actual `shouldBe` expected

    -- [Section 3.8.5.2.  Recurrence Date-Times](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- RDATE:19970714T123000Z
    -- @
    exampleSpec
      Nothing
      Nothing
      [RecurrenceDateTimes (DateTimes $ NES.map DateTimeUTC $ NES.fromList [wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 23 00 00))])]
      [ Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 23 00 00))))),
            occurrenceEnd = Nothing
          }
      ]

    -- [Section 3.8.5.2.  Recurrence Date-Times](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- RDATE;TZID=America/New_York:19970714T083000
    -- @
    exampleSpec
      Nothing
      Nothing
      [RecurrenceDateTimes (DateTimes $ NES.map (DateTimeZoned "America/New_York") $ NES.fromList [WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 08 30 00)])]
      [ Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 1997 07 14) (WholeTimeOfDay 08 30 00)))),
            occurrenceEnd = Nothing
          }
      ]

    -- [Section 3.8.5.2.  Recurrence Date-Times](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
    --
    -- @
    -- RDATE;VALUE=DATE:19970101,19970120,19970217,19970421
    --  19970526,19970704,19970901,19971014,19971128,19971129,19971225
    -- @
    --
    -- [Erratum 2527](https://www.rfc-editor.org/errata/eid2527)
    --
    -- @
    -- It should say:
    --
    -- Example:  The following are examples of this property:
    --
    --      RDATE:19970714T123000Z
    --      RDATE;TZID=America/New_York:19970714T083000
    --
    --      RDATE;VALUE=PERIOD:19960403T020000Z/19960403T040000Z,
    --       19960404T010000Z/PT3H
    --
    --      RDATE;VALUE=DATE:19970101,19970120,19970217,19970421,
    --                                                          ^
    --       19970526,19970704,19970901,19971014,19971128,19971129,19971225
    -- @
    exampleSpec
      Nothing
      Nothing
      [ RecurrenceDateTimesDates . NES.fromList $
          [ Date $ fromGregorian 1997 01 01,
            Date $ fromGregorian 1997 01 20,
            Date $ fromGregorian 1997 02 17,
            Date $ fromGregorian 1997 04 21,
            Date $ fromGregorian 1997 05 26,
            Date $ fromGregorian 1997 07 04,
            Date $ fromGregorian 1997 09 01,
            Date $ fromGregorian 1997 10 14,
            Date $ fromGregorian 1997 11 28,
            Date $ fromGregorian 1997 11 29,
            Date $ fromGregorian 1997 12 25
          ]
      ]
      [ Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 01 01))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 01 20))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 02 17))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 04 21))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 05 26))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 07 04))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 09 01))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 10 14))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 11 28))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 11 29))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 12 25))),
            occurrenceEnd = Nothing
          }
      ]
    -- [Section 3.1.1.  List and Field Separators](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.1)
    --
    -- @
    -- RDATE;VALUE=DATE:19970304,19970504,19970704,19970904
    -- @
    exampleSpec
      Nothing
      Nothing
      [ RecurrenceDateTimesDates . NES.fromList $
          [ Date $ fromGregorian 1997 03 04,
            Date $ fromGregorian 1997 05 04,
            Date $ fromGregorian 1997 07 04,
            Date $ fromGregorian 1997 09 04
          ]
      ]
      [ Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 03 04))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 05 04))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 07 04))),
            occurrenceEnd = Nothing
          },
        Occurrence
          { occurrenceComponent = (),
            occurrenceStart =
              Just (DateTimeStartDate (Date (fromGregorian 1997 09 04))),
            occurrenceEnd = Nothing
          }
      ]

    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- BEGIN:DAYLIGHT
    -- DTSTART:19740106T020000
    -- RDATE:19750223T020000
    -- TZOFFSETFROM:-0500
    -- TZOFFSETTO:-0400
    -- TZNAME:EDT
    -- END:DAYLIGHT
    -- @
    exampleSpec
      (Just (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime (fromGregorian 1974 01 06) (WholeTimeOfDay 02 00 00)))))
      Nothing
      [RecurrenceDateTimes (DateTimes $ NES.map DateTimeFloating $ NES.fromList [WholeLocalTime (fromGregorian 1975 02 23) (WholeTimeOfDay 02 00 00)])]
      [ Occurrence
          { occurrenceComponent = (),
            occurrenceStart = Just (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime (fromGregorian 1975 02 23) (WholeTimeOfDay 02 00 00)))),
            occurrenceEnd = Nothing
          }
      ]
  describe "recurRecurrencePeriods" $
    it "gives the instances of the example in the spec" $
      -- [Section 3.8.5.2.  Recurrence Date-Times](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
      --
      -- @
      -- RDATE;VALUE=PERIOD:19960403T020000Z/19960403T040000Z,
      --  19960404T010000Z/PT3H
      -- @
      recurRecurrencePeriods
        ()
        [ RecurrenceDateTimesPeriods . NES.fromList $
            [ PeriodUTC $
                UTCPeriodStartEnd
                  (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 03) (WholeTimeOfDay 02 00 00)))
                  (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 03) (WholeTimeOfDay 04 00 00))),
              PeriodUTC $
                UTCPeriodStartDuration
                  (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 04) (WholeTimeOfDay 01 00 00)))
                  ( DurationTime
                      ( DurTime
                          { durTimeSign = SignPositive,
                            durTimeHour = 3,
                            durTimeMinute = 0,
                            durTimeSecond = 0
                          }
                      )
                  )
            ]
        ]
        `shouldBe` [ Occurrence
                       { occurrenceComponent = (),
                         occurrenceStart =
                           Just (DateTimeStartDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 03) (WholeTimeOfDay 02 00 00))))),
                         occurrenceEnd = Just (Left (RecurrenceEndDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 03) (WholeTimeOfDay 04 00 00))))))
                       },
                     Occurrence
                       { occurrenceComponent = (),
                         occurrenceStart =
                           Just (DateTimeStartDateTime (DateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1996 04 04) (WholeTimeOfDay 01 00 00))))),
                         occurrenceEnd =
                           Just
                             ( Right
                                 ( DurationTime
                                     ( DurTime
                                         { durTimeSign = SignPositive,
                                           durTimeHour = 3,
                                           durTimeMinute = 0,
                                           durTimeSecond = 0
                                         }
                                     )
                                 )
                             )
                       }
                   ]
