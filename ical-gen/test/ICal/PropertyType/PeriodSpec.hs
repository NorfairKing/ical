{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.PeriodSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Set.NonEmpty (NESet)
import Data.Time
import ICal.ContentLine
import ICal.PropertyType.Class (PropertyTypeParseError (..))
import ICal.PropertyType.Duration
import ICal.PropertyType.Gen
import ICal.PropertyType.Period
import ICal.WholeTime
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Period
  propertyTypeSpec @Period
  -- [check:tag PropertyTypeParseErrorUnparseablePeriod] Make sure that this still reaches the error.
  propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000Z") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000Z")
  propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000Z/PT0S") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000Z/PT0S")
  propertyTypeSpec @(NESet Period)
  -- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
  --
  -- @
  --     date-fullyear      = 4DIGIT
  -- @
  it "is not valid with an end in a year that four digits cannot write" $
    shouldBeInvalid $
      PeriodStartEnd
        (WholeUTCTime (fromGregorian 2000 1 1) 0)
        (WholeUTCTime (fromGregorian 10000 1 1) 0)
  -- period-start = date-time "/" dur-value
  -- ; period of time consisting of a start and positive duration
  it "is not valid with a zero duration" $
    shouldBeInvalid $
      PeriodStartDuration
        (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 18 00 00)))
        ( DurationWeek
            DurWeek
              { durWeekSign = SignPositive,
                durWeekWeek = 0
              }
        )
  -- From the spec:
  -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
  --
  -- @
  -- Example:  The period starting at 18:00:00 UTC, on January 1, 1997 and
  --    ending at 07:00:00 UTC on January 2, 1997 would be:
  --
  --     19970101T180000Z/19970102T070000Z
  --
  --    The period start at 18:00:00 on January 1, 1997 and lasting 5
  --    hours and 30 minutes would be:
  --
  --     19970101T180000Z/PT5H30M
  -- @
  --
  -- [Erratum 7332](https://www.rfc-editor.org/errata/eid7332)
  --
  -- @
  -- It should say:
  --
  -- The period start at 18:00:00 on January 1, 1997 and lasting 5
  -- hours and 30 minutes would be:
  --
  -- 19970101T180000/PT5H30M
  -- @
  let ex1 =
        PeriodStartEnd
          (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 18 00 00)))
          (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 01 02) (WholeTimeOfDay 07 00 00)))

  propertyTypeExampleSpec
    (mkSimpleContentLineValue "19970101T180000Z/19970102T070000Z")
    ex1
  propertyTypeParseExampleSpec
    ( ContentLineValue
        { contentLineValueParams = M.singleton "VALUE" ["PERIOD"],
          contentLineValueRaw = "19970101T180000Z/19970102T070000Z"
        }
    )
    ex1

  let ex2 =
        PeriodStartDuration
          (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 18 00 00)))
          ( DurationTime
              DurTime
                { durTimeSign = SignPositive,
                  durTimeHour = 5,
                  durTimeMinute = 30,
                  durTimeSecond = 0
                }
          )
  propertyTypeExampleSpec
    (mkSimpleContentLineValue "19970101T180000Z/PT5H30M")
    ex2
  propertyTypeParseExampleSpec
    ( ContentLineValue
        { contentLineValueParams = M.singleton "VALUE" ["PERIOD"],
          contentLineValueRaw = "19970101T180000Z/PT5H30M"
        }
    )
    ex2
  -- We reject the corrected version of the second example from
  -- [Erratum 7332](https://www.rfc-editor.org/errata/eid7332):
  --
  -- @
  -- Section 3.3.9 says:
  --
  -- The period start at 18:00:00 on January 1, 1997 and lasting 5
  -- hours and 30 minutes would be:
  --
  -- 19970101T180000Z/PT5H30M
  --
  -- It should say:
  --
  -- The period start at 18:00:00 on January 1, 1997 and lasting 5
  -- hours and 30 minutes would be:
  --
  -- 19970101T180000/PT5H30M
  --
  -- Notes:
  --
  -- I do not know if this is an editorial or technical issue.
  --
  -- If I understand the datetime value (Section 3.3.5) correct the last
  -- character should only be "Z" if the value is in UTC.
  --
  -- In the first example in section 3.3.9 UTC is explicitely mentioned but not
  -- in the second example.
  -- @
  xdescribe "rejected" $
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "19970101T180000/PT5H30M")
      ex2
