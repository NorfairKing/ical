{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

module ICal.RecurrenceSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad
import qualified Data.ByteString as SB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time
import Data.Word (Word32, Word8)
import ICal
import ICal.Recurrence
import ICal.Recurrence.Gen ()
import ICal.Recurrence.Golden
import ICal.Recurrence.TestUtils
import Path
import Test.QuickCheck (choose, forAll, suchThat)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let limit = fromGregorian 2023 01 01
  describe "renderOccurrences" $ do
    it "roundtrips with parseOccurrences" $
      forAllValid $ \occurrences ->
        parseOccurrences (renderOccurrences occurrences) `shouldBe` occurrences
    it "roundtrips occurrences when an earlier one has no end" $
      -- An occurrence with neither a DTEND nor a DURATION renders as one line
      -- instead of two, which shifts every occurrence after it in the file.
      --
      -- There have to be two occurrences to see this.  A single one roundtrips
      -- by accident, because the empty line that the final CRLF leaves behind
      -- stands in for the line it never wrote.
      let occurrences =
            S.fromList
              [ Occurrence
                  { occurrenceComponent = (),
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) 0,
                    occurrenceEnd = Nothing
                  },
                Occurrence
                  { occurrenceComponent = (),
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) 0,
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) 3600
                  }
              ]
       in parseOccurrences (renderOccurrences occurrences) `shouldBe` occurrences
    it "roundtrips an occurrence whose properties are folded over several lines" $ do
      -- A TZID of the shape that Thunderbird emits makes both content lines
      -- longer than the 75 octets after which they are folded.  Both
      -- properties are present here, so this covers folding on its own.
      let tzid = "/mozilla.org/20050126_1/America/Argentina/Buenos_Aires"
      let occurrences =
            S.singleton
              Occurrence
                { occurrenceComponent = (),
                  occurrenceStart =
                    Just $
                      DateTimeStartDateTime $
                        DateTimeZoned tzid $
                          WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 01 00 00),
                  occurrenceEnd =
                    Just $
                      Left $
                        RecurrenceEndDateTime $
                          DateTimeZoned tzid $
                            WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 02 00 00)
                }
      -- Assert that this is really folded, so that the test cannot quietly
      -- stop covering folding if the fold width ever changes.
      renderOccurrences occurrences `shouldSatisfy` T.isInfixOf "\r\n "
      parseOccurrences (renderOccurrences occurrences) `shouldBe` occurrences
  describe "removeExceptionDatetimes" $
    it "keeps an occurrence without a start" $
      forAllValid $ \exception -> do
        let occurrences =
              S.singleton
                Occurrence
                  { occurrenceComponent = (),
                    occurrenceStart = Nothing,
                    occurrenceEnd = Nothing
                  }
        shouldConform (runRWithoutZones (removeExceptionDatetimes exception occurrences))
          `shouldReturn` occurrences
  describe "recurRecurrenceRuleLocalTimes" $
    it "gives the same occurrences below a limit no matter where the limit is" $
      -- The limit is an implementation detail of this library rather than
      -- anything the recurrence rule says, so raising it must only ever reveal
      -- more occurrences.  It must never change the ones already below it.
      --
      -- This is the general form of the BYSETPOS bugs: those all came from a
      -- limit narrowing a set that a rule part then selected from.
      --
      -- SECONDLY, MINUTELY and HOURLY are left out.  The limit is a day, so the
      -- smallest window this can ask for still holds 86400 seconds, and
      -- generating that many occurrences per case is too slow to be worth it.
      -- They step through the same code as the others.
      forAllValid $ \start ->
        forAll (genValid `suchThat` (\rule -> recurrenceRuleFrequency rule `notElem` [FrequencySecondly, FrequencyMinutely, FrequencyHourly])) $ \rule ->
          forAll (choose (0, 40)) $ \offset1 ->
            forAll (choose (0, 40)) $ \offset2 -> do
              let startDay = wholeLocalTimeDay start
              let nearLimit = addDays (min offset1 offset2) startDay
              let farLimit = addDays (max offset1 offset2) startDay
              let belowNearLimit occurrence = wholeLocalTimeDay occurrence <= nearLimit
              near <- shouldRecur (recurRecurrenceRuleLocalTimes nearLimit start rule)
              far <- shouldRecur (recurRecurrenceRuleLocalTimes farLimit start rule)
              S.filter belowNearLimit far `shouldBe` S.filter belowNearLimit near
  describe "eventRecurring" $ do
    let event = makeEvent (UID "test") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
    it "gives an event on a date without an end a duration of one day" $
      -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
      --
      -- @
      -- For cases where a "VEVENT" calendar component
      -- specifies a "DTSTART" property with a DATE value type but no
      -- "DTEND" nor "DURATION" property, the event's duration is taken to
      -- be one day.
      -- @
      forAllValid $ \date ->
        recurringEnd (eventRecurring event {eventDateTimeStart = Just (DateTimeStartDate date)})
          `shouldBe` Just (Right (DurationDate (DurDate SignPositive 1 0 0 0)))
    it "ends an event at a time without an end when it starts" $
      -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
      --
      -- @
      -- For cases where a "VEVENT" calendar component
      -- specifies a "DTSTART" property with a DATE-TIME value type but no
      -- "DTEND" property, the event ends on the same calendar date and
      -- time of day specified by the "DTSTART" property.
      -- @
      forAllValid $ \dateTime ->
        recurringEnd (eventRecurring event {eventDateTimeStart = Just (DateTimeStartDateTime dateTime)})
          `shouldBe` Just (Left (RecurrenceEndDateTime dateTime))
    it "gives an event without a start and without an end no end" $
      recurringEnd (eventRecurring event) `shouldBe` Nothing
    it "gives every valid event with a start an end" $
      forAllValid $ \anyEvent ->
        when (isJust (eventDateTimeStart anyEvent)) $
          isJust (recurringEnd (eventRecurring anyEvent)) `shouldBe` True
  describe "expandRecurring" $ do
    -- A time zone without any transitions, so that the only thing that
    -- matters about it is its offset from UTC.
    let plusOne :: [Text]
        plusOne =
          [ "BEGIN:VTIMEZONE",
            "TZID:Test/PlusOne",
            "BEGIN:STANDARD",
            "DTSTART:19700101T000000",
            "TZOFFSETFROM:+0100",
            "TZOFFSETTO:+0100",
            "TZNAME:P1",
            "END:STANDARD",
            "END:VTIMEZONE"
          ]
    let calendarWith :: [Text] -> [Text] -> Text
        calendarWith timeZones event =
          T.intercalate "\r\n" $
            concat
              [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                timeZones,
                ["BEGIN:VEVENT", "DTSTAMP:20200101T000000Z", "UID:test"],
                event,
                ["END:VEVENT", "END:VCALENDAR", ""]
              ]
    let startsOf :: Day -> Text -> IO (Set (Maybe Timestamp))
        startsOf lim contents = do
          calendar <- shouldConform $ parseVCalendar contents
          shouldConform $
            runCalendarR lim calendar $ do
              occurrences <- allOccurrences <$> recurEvents lim (calendarEvents calendar)
              S.fromList . map resolvedStart
                <$> mapM resolveOccurrence (S.toList occurrences)
    let utcAt :: Integer -> Int -> Int -> Word32 -> Maybe Timestamp
        utcAt y m dd tod = Just $ TimestampUTCTime $ WholeUTCTime (fromGregorian y m dd) tod
    -- Europe/Zurich as Google Calendar emits it: +0100 in winter, +0200 in
    -- summer, switching on the last Sunday of March and of October.
    let zurich :: [Text]
        zurich =
          [ "BEGIN:VTIMEZONE",
            "TZID:Europe/Zurich",
            "BEGIN:DAYLIGHT",
            "TZOFFSETFROM:+0100",
            "TZOFFSETTO:+0200",
            "TZNAME:CEST",
            "DTSTART:19700329T020000",
            "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU",
            "END:DAYLIGHT",
            "BEGIN:STANDARD",
            "TZOFFSETFROM:+0200",
            "TZOFFSETTO:+0100",
            "TZNAME:CET",
            "DTSTART:19701025T030000",
            "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU",
            "END:STANDARD",
            "END:VTIMEZONE"
          ]
    -- The component each occurrence came from is dropped, because these
    -- calendars hold one event and what is being asserted is its instances.
    let occurrencesOf :: Day -> Text -> IO (Set (Occurrence ()))
        occurrencesOf lim contents = do
          calendar <- shouldConform $ parseVCalendar contents
          shouldConform $
            runCalendarR lim calendar $
              S.map void . allOccurrences <$> recurEvents lim (calendarEvents calendar)
    let plusTwo :: [Text]
        plusTwo =
          [ "BEGIN:VTIMEZONE",
            "TZID:Test/PlusTwo",
            "BEGIN:STANDARD",
            "DTSTART:19700101T000000",
            "TZOFFSETFROM:+0200",
            "TZOFFSETTO:+0200",
            "TZNAME:P2",
            "END:STANDARD",
            "END:VTIMEZONE"
          ]
    -- Only the offset that America/New_York had in September 1997 matters here,
    -- so this stands in for it without its transitions.
    let easternDaylight :: [Text]
        easternDaylight =
          [ "BEGIN:VTIMEZONE",
            "TZID:Test/EasternDaylight",
            "BEGIN:DAYLIGHT",
            "DTSTART:19700101T000000",
            "TZOFFSETFROM:-0400",
            "TZOFFSETTO:-0400",
            "TZNAME:EDT",
            "END:DAYLIGHT",
            "END:VTIMEZONE"
          ]
    let minus5 :: [Text]
        minus5 =
          [ "BEGIN:VTIMEZONE",
            "TZID:Test/MinusFive",
            "BEGIN:STANDARD",
            "DTSTART:19700101T000000",
            "TZOFFSETFROM:-0500",
            "TZOFFSETTO:-0500",
            "TZNAME:M5",
            "END:STANDARD",
            "END:VTIMEZONE"
          ]
    describe "Until" $ do
      it "includes the instance that falls exactly on a UTC Until of a zoned event" $
        -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
        --
        -- @
        -- The UNTIL rule part defines a DATE or DATE-TIME value that bounds
        -- the recurrence rule in an inclusive manner.
        -- @
        --
        -- The event starts at 01:00 local time, which is 00:00 UTC, so
        -- 20200105T000000Z is exactly the fifth instance.
        startsOf (fromGregorian 2020 02 01) (calendarWith plusOne ["DTSTART;TZID=Test/PlusOne:20200101T010000", "RRULE:FREQ=DAILY;UNTIL=20200105T000000Z"])
          `shouldReturn` S.fromList
            [ utcAt 2020 01 01 0,
              utcAt 2020 01 02 0,
              utcAt 2020 01 03 0,
              utcAt 2020 01 04 0,
              utcAt 2020 01 05 0
            ]
      it "excludes the instance that falls after a UTC Until of a zoned event" $
        -- The mirror of the case above.  West of UTC the same comparison
        -- over-generates rather than dropping an instance, so a fix that gets
        -- the direction of the offset wrong would still pass that one.
        --
        -- The event starts at 23:00 local time, which is 04:00 UTC the next
        -- day, so the third instance is at 20200104T040000Z, past the UNTIL.
        startsOf (fromGregorian 2020 02 01) (calendarWith minus5 ["DTSTART;TZID=Test/MinusFive:20200101T230000", "RRULE:FREQ=DAILY;UNTIL=20200104T000000Z"])
          `shouldReturn` S.fromList
            [ utcAt 2020 01 02 (4 * 3600),
              utcAt 2020 01 03 (4 * 3600)
            ]
      it "still recurs a zoned event whose time zone the calendar does not define" $ do
        -- Comparing the Until in the time zone of DTSTART needs that time zone,
        -- but computing the recurrence set never needed it before, so a
        -- calendar that refers to a time zone it does not define has to keep
        -- recurring rather than becoming an unfixable error.
        -- Such a calendar is not valid, and parsing makes its date-times
        -- floating, so this one loses its time zone after parsing.
        --
        -- The instances stay zoned and unresolved here, so this asserts the
        -- starts rather than resolving them.
        parsed <- shouldConform $ parseVCalendar (calendarWith plusOne ["DTSTART;TZID=Test/PlusOne:20200101T010000", "RRULE:FREQ=DAILY;UNTIL=20200105T000000Z"])
        let calendar = parsed {calendarTimeZones = []}
        occurrences <-
          shouldConform $
            runCalendarR limit calendar $
              allOccurrences <$> recurEvents limit (calendarEvents calendar)
        S.size occurrences `shouldBe` 4
      it "includes an instance at or before a UTC Until across a daylight saving transition" $
        -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
        --
        -- @
        -- The UNTIL rule part defines a DATE or DATE-TIME value that bounds
        -- the recurrence rule in an inclusive manner.
        -- @
        --
        -- The bound is an instant, so whether an instance is inside it is a
        -- question about instants.  Comparing local times answers that
        -- question only while the instance and the bound share an offset from
        -- UTC, because across a transition the local order and the order of
        -- the instants disagree.
        --
        -- Zurich goes back from 03:00 to 02:00 on the 30th of October 2022, so
        -- the 30th at 02:30 is still at +0200 while the Until, an hour later
        -- in absolute terms, is already at +0100.  In local terms the instance
        -- looks later than the bound; in instants it is half an hour earlier.
        --
        -- The 30th at 02:30 falls in the hour that happens twice, which is
        -- unavoidable: this disagreement can only arise for an instance inside
        -- that hour.  It is read as the earlier of the two, which is what
        -- 'chooseResolutionOffset' does.
        startsOf (fromGregorian 2022 11 05) (calendarWith zurich ["DTSTART;TZID=Europe/Zurich:20221029T023000", "RRULE:FREQ=DAILY;UNTIL=20221030T010000Z"])
          `shouldReturn` S.fromList
            [ utcAt 2022 10 29 (30 * 60),
              utcAt 2022 10 30 (30 * 60)
            ]
    describe "RecurrenceDateTimes" $ do
      it "does not produce two instances with the same start" $ do
        -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
        --
        -- @
        -- Where duplicate instances are generated by the "RRULE"
        -- and "RDATE" properties, only one recurrence is considered.
        -- Duplicate instances are ignored.
        -- @
        occurrences <-
          occurrencesOf limit $
            calendarWith
              []
              [ "DTSTART:20200101T000000Z",
                "DTEND:20200101T010000Z",
                "RRULE:FREQ=DAILY;COUNT=3",
                "RDATE;VALUE=PERIOD:20200102T000000Z/PT5H"
              ]
        S.size (S.map occurrenceStart occurrences) `shouldBe` S.size occurrences
        -- The size comparison on its own is also satisfied by dropping both of
        -- the colliding instances, or by dropping everything, so pin the whole
        -- set.  The period-valued RDATE is the one that carries the modified
        -- duration, so it is the one that survives.
        occurrences
          `shouldBe` S.fromList
            [ Occurrence
                { occurrenceComponent = (),
                  occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) 0,
                  occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) 3600
                },
              Occurrence
                { occurrenceComponent = (),
                  occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) 0,
                  occurrenceEnd =
                    Just $
                      Right $
                        DurationTime
                          DurTime
                            { durTimeSign = SignPositive,
                              durTimeHour = 5,
                              durTimeMinute = 0,
                              durTimeSecond = 0
                            }
                },
              Occurrence
                { occurrenceComponent = (),
                  occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) 0,
                  occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) 3600
                }
            ]
      -- [section 5](https://datatracker.ietf.org/doc/html/rfc5545#section-5)
      --
      -- @
      -- If the "RDATE" property is
      --     specified as a PERIOD value the duration of the recurrence
      --     instance will be the one specified by the "RDATE" property, and
      --     not the duration of the recurrence instance defined by the
      --     "DTSTART" property.
      -- @
      describe "an instance that both a plain RDATE and a PERIOD give" $ do
        let inUTC :: DayOfMonth -> DateTime
            inUTC day = DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 day) (15 * 3600)
        let inPlusOne :: DayOfMonth -> DateTime
            inPlusOne day = DateTimeZoned "Test/PlusOne" $ WholeLocalTime (fromGregorian 2020 01 day) (WholeTimeOfDay 16 0 0)
        let lasting :: Word -> DateTime -> Occurrence ()
            lasting hours start =
              Occurrence
                { occurrenceComponent = (),
                  occurrenceStart = Just $ DateTimeStartDateTime start,
                  occurrenceEnd =
                    Just $
                      Right $
                        DurationTime
                          DurTime
                            { durTimeSign = SignPositive,
                              durTimeHour = hours,
                              durTimeMinute = 0,
                              durTimeSecond = 0
                            }
                }
        let examples :: [(String, [Text], [Occurrence ()])]
            examples =
              [ ( "a shorter PERIOD",
                  ["DTSTART:20200101T150000Z", "RDATE:20200102T150000Z", "RDATE;VALUE=PERIOD:20200102T150000Z/PT3H"],
                  [lasting 5 (inUTC 1), lasting 3 (inUTC 2)]
                ),
                ( "a longer PERIOD",
                  ["DTSTART:20200101T150000Z", "RDATE:20200102T150000Z", "RDATE;VALUE=PERIOD:20200102T150000Z/PT7H"],
                  [lasting 5 (inUTC 1), lasting 7 (inUTC 2)]
                ),
                ( "a PERIOD in a time zone",
                  ["DTSTART;TZID=Test/PlusOne:20200101T160000", "RDATE;TZID=Test/PlusOne:20200102T160000", "RDATE;VALUE=PERIOD;TZID=Test/PlusOne:20200102T160000/PT3H"],
                  [lasting 5 (inPlusOne 1), lasting 3 (inPlusOne 2)]
                ),
                ( "a PERIOD in UTC beside a plain RDATE in a time zone",
                  ["DTSTART:20200101T150000Z", "RDATE;TZID=Test/PlusOne:20200102T160000", "RDATE;VALUE=PERIOD:20200102T150000Z/PT7H"],
                  [lasting 5 (inUTC 1), lasting 7 (inUTC 2)]
                ),
                ( "a PERIOD at the DTSTART",
                  ["DTSTART:20200101T150000Z", "RDATE:20200101T150000Z", "RDATE;VALUE=PERIOD:20200101T150000Z/PT3H"],
                  [lasting 3 (inUTC 1)]
                ),
                -- Which of two periods with the same start wins is our own choice.
                ( "the last of two PERIODs in the order of their type",
                  ["DTSTART:20200101T150000Z", "RDATE:20200102T150000Z", "RDATE;VALUE=PERIOD:20200102T150000Z/PT3H,20200102T150000Z/PT4H"],
                  [lasting 5 (inUTC 1), lasting 4 (inUTC 2)]
                )
              ]
        forM_ examples $ \(description, properties, expected) ->
          it (unwords ["has the duration of", description]) $
            occurrencesOf limit (calendarWith plusOne ("DURATION:PT5H" : properties))
              `shouldReturn` S.fromList expected
      it "adds a date-valued instance to an event that has a DTEND" $
        -- [section 3.8.5.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.2)
        --
        -- @
        -- Value Type: The default value type for this property is
        -- DATE-TIME.  The value type can be set to DATE or PERIOD.
        -- @
        startsOf limit (calendarWith [] ["DTSTART:20200101T000000Z", "DTEND:20200101T010000Z", "RDATE;VALUE=DATE:20200102"])
          `shouldReturn` S.fromList
            [ utcAt 2020 01 01 0,
              Just $ TimestampDay $ fromGregorian 2020 01 02
            ]
      -- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
      --
      -- @
      -- When the "DURATION" property relates to a
      -- "DTSTART" property that is specified as a DATE value, then the
      -- "DURATION" property MUST be specified as a "dur-day" or "dur-week"
      -- value.
      -- @
      describe "a date-valued instance of an event at a time with a DURATION" $ do
        let days :: Word -> Duration
            days count =
              DurationDate
                DurDate
                  { durDateSign = SignPositive,
                    durDateDay = count,
                    durDateHour = 0,
                    durDateMinute = 0,
                    durDateSecond = 0
                  }
        let examples :: [(Text, Duration)]
            examples =
              [ ("PT1S", days 1),
                ("PT1H", days 1),
                ("PT24H", days 1),
                ("PT86401S", days 2),
                ("P1D", days 1),
                ("P1DT1H", days 2),
                ("P2DT24H", days 3),
                ( "P2W",
                  DurationWeek
                    DurWeek
                      { durWeekSign = SignPositive,
                        durWeekWeek = 2
                      }
                ),
                ("P18446744073709551615DT1H", days maxBound)
              ]
        forM_ examples $ \(written, expected) ->
          it (unwords ["lasts whole days for", T.unpack written]) $ do
            occurrences <- occurrencesOf limit (calendarWith [] ["DTSTART:20200101T100000Z", T.append "DURATION:" written, "RDATE;VALUE=DATE:20200105"])
            let start = DateTimeStartDate $ Date $ fromGregorian 2020 01 05
            S.filter ((== Just start) . occurrenceStart) occurrences
              `shouldBe` S.singleton
                Occurrence
                  { occurrenceComponent = (),
                    occurrenceStart = Just start,
                    occurrenceEnd = Just $ Right expected
                  }
      it "adds a date-time-valued instance to an all-day event that has a DTEND" $
        -- The mirror of the case above.  computeNewEnd has the same gap in its
        -- all-day arm, so this fails the same way.
        startsOf limit (calendarWith [] ["DTSTART;VALUE=DATE:20200101", "DTEND;VALUE=DATE:20200102", "RDATE:20200103T000000Z"])
          `shouldReturn` S.fromList
            [ Just $ TimestampDay $ fromGregorian 2020 01 01,
              utcAt 2020 01 03 0
            ]
    describe "ExceptionDateTimes" $ do
      it "excludes an instance of a zoned event that is given in UTC" $
        -- 20200102T000000Z is the second instance, which is at 01:00 at
        -- +0100.
        startsOf limit (calendarWith plusOne ["DTSTART;TZID=Test/PlusOne:20200101T010000", "RRULE:FREQ=DAILY;COUNT=3", "EXDATE:20200102T000000Z"])
          `shouldReturn` S.fromList [utcAt 2020 01 01 0, utcAt 2020 01 03 0]
      it "keeps an instance that a UTC ExceptionDateTimes does not name" $
        -- Guards the other direction.  Matching on resolved instants must not
        -- start excluding instances the EXDATE never named: 01:00 UTC is
        -- 02:00 local, which is not an instance of this event.
        startsOf limit (calendarWith plusOne ["DTSTART;TZID=Test/PlusOne:20200101T010000", "RRULE:FREQ=DAILY;COUNT=3", "EXDATE:20200102T010000Z"])
          `shouldReturn` S.fromList [utcAt 2020 01 01 0, utcAt 2020 01 02 0, utcAt 2020 01 03 0]
      it "excludes an instance of a zoned event that is given in another time zone" $
        -- 02:00 at +0200 is the same instant as the second instance, which
        -- is at 01:00 at +0100.
        startsOf limit (calendarWith (plusOne <> plusTwo) ["DTSTART;TZID=Test/PlusOne:20200101T010000", "RRULE:FREQ=DAILY;COUNT=3", "EXDATE;TZID=Test/PlusTwo:20200102T020000"])
          `shouldReturn` S.fromList [utcAt 2020 01 01 0, utcAt 2020 01 03 0]
      it "keeps an instance that an ExceptionDateTimes in another time zone does not name" $
        -- Guards the other direction.  01:00 at +0200 is 23:00 UTC on the
        -- first, which is not an instance, so comparing the wall clocks while
        -- ignoring the time zone would wrongly exclude here.
        startsOf limit (calendarWith (plusOne <> plusTwo) ["DTSTART;TZID=Test/PlusOne:20200101T010000", "RRULE:FREQ=DAILY;COUNT=3", "EXDATE;TZID=Test/PlusTwo:20200102T010000"])
          `shouldReturn` S.fromList [utcAt 2020 01 01 0, utcAt 2020 01 02 0, utcAt 2020 01 03 0]
    describe "nonexistent local times" $ do
      it "interprets an instance that falls in a gap using the offset before the gap" $
        -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
        --
        -- @
        -- Recurrence rules may generate recurrence instances with an invalid
        -- date (e.g., February 30) or nonexistent local time (e.g., 1:30 AM
        -- on a day where the local time is moved forward by an hour at 1:00
        -- AM).  Such recurrence instances MUST be ignored and MUST NOT be
        -- counted as part of the recurrence set.
        -- @
        --
        -- [Erratum 4271](https://www.rfc-editor.org/errata/eid4271)
        --
        -- @
        -- It should say:
        --
        -- Recurrence rules may generate recurrence instances with an invalid
        -- date (e.g., February 30). Such recurrence instances MUST be ignored
        -- and MUST NOT be counted as part of the recurrence set.
        --
        -- Recurrence rules may generate recurrence instances with a nonexistent
        -- local time ((e.g., 1:30 AM on a day where the local time is moved
        -- forward by an hour at 1:00 AM).  Such recurrence instances are
        -- handled as specified in Section 3.3.5.
        -- @
        --
        -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
        --
        -- @
        -- If the local time described does not occur (when
        -- changing from standard to daylight time), the DATE-TIME value is
        -- interpreted using the UTC offset before the gap in local times.
        -- @
        startsOf (fromGregorian 2022 03 29) (calendarWith zurich ["DTSTART;TZID=Europe/Zurich:20220325T023000", "RRULE:FREQ=DAILY"])
          `shouldReturn` S.fromList
            [ utcAt 2022 03 25 (1 * 3600 + 30 * 60),
              utcAt 2022 03 26 (1 * 3600 + 30 * 60),
              utcAt 2022 03 27 (1 * 3600 + 30 * 60),
              utcAt 2022 03 28 (30 * 60),
              utcAt 2022 03 29 (30 * 60)
            ]
      it "spends a Count on an instance that falls in a gap" $
        startsOf (fromGregorian 2022 04 30) (calendarWith zurich ["DTSTART;TZID=Europe/Zurich:20220325T023000", "RRULE:FREQ=DAILY;COUNT=4"])
          `shouldReturn` S.fromList
            [ utcAt 2022 03 25 (1 * 3600 + 30 * 60),
              utcAt 2022 03 26 (1 * 3600 + 30 * 60),
              utcAt 2022 03 27 (1 * 3600 + 30 * 60),
              utcAt 2022 03 28 (30 * 60)
            ]
      it "counts an instant once when a gap maps two local times to it" $
        -- 02:30 is interpreted as 03:30, which the rule generates as well.
        startsOf (fromGregorian 2022 04 30) (calendarWith zurich ["DTSTART;TZID=Europe/Zurich:20220327T003000", "RRULE:FREQ=HOURLY;COUNT=4"])
          `shouldReturn` S.fromList
            [ utcAt 2022 03 26 (23 * 3600 + 30 * 60),
              utcAt 2022 03 27 (30 * 60),
              utcAt 2022 03 27 (1 * 3600 + 30 * 60),
              utcAt 2022 03 27 (2 * 3600 + 30 * 60)
            ]
      it "counts a DTSTART in a gap once" $
        startsOf (fromGregorian 2022 04 30) (calendarWith zurich ["DTSTART;TZID=Europe/Zurich:20220327T023000", "RRULE:FREQ=HOURLY;COUNT=2"])
          `shouldReturn` S.fromList
            [ utcAt 2022 03 27 (1 * 3600 + 30 * 60),
              utcAt 2022 03 27 (2 * 3600 + 30 * 60)
            ]
      it "excludes an instance in a gap that an ExceptionDateTimes names as the rule generates it" $
        startsOf (fromGregorian 2022 04 30) (calendarWith zurich ["DTSTART;TZID=Europe/Zurich:20220326T023000", "RRULE:FREQ=DAILY;COUNT=3", "EXDATE;TZID=Europe/Zurich:20220327T023000"])
          `shouldReturn` S.fromList
            [ utcAt 2022 03 26 (1 * 3600 + 30 * 60),
              utcAt 2022 03 28 (30 * 60)
            ]
      let overriddenBy :: Text -> [Text]
          overriddenBy identifier =
            [ "DTSTART;TZID=Europe/Zurich:20220326T023000",
              "RRULE:FREQ=DAILY;COUNT=3",
              "END:VEVENT",
              "BEGIN:VEVENT",
              "DTSTAMP:20200101T000000Z",
              "UID:test",
              T.concat ["RECURRENCE-ID;TZID=Europe/Zurich:", identifier],
              "DTSTART;TZID=Europe/Zurich:20220327T120000"
            ]
      let overridden :: Set (Maybe Timestamp)
          overridden =
            S.fromList
              [ utcAt 2022 03 26 (1 * 3600 + 30 * 60),
                utcAt 2022 03 27 (10 * 3600),
                utcAt 2022 03 28 (30 * 60)
              ]
      it "overrides an instance in a gap that a RecurrenceIdentifier names as the rule generates it" $
        startsOf (fromGregorian 2022 04 30) (calendarWith zurich (overriddenBy "20220327T023000"))
          `shouldReturn` overridden
      it "overrides an instance in a gap that a RecurrenceIdentifier names as it is interpreted" $
        startsOf (fromGregorian 2022 04 30) (calendarWith zurich (overriddenBy "20220327T033000"))
          `shouldReturn` overridden
      it "resolves an ambiguous instance to the earlier of the two" $
        -- On the 30th of October 2022 the local time in Zurich goes back from
        -- 03:00 to 02:00, so 02:30 happens twice that day.  This is not broken
        -- today, and a fix for the gap above must not change it.
        startsOf (fromGregorian 2022 10 31) (calendarWith zurich ["DTSTART;TZID=Europe/Zurich:20221029T023000", "RRULE:FREQ=DAILY"])
          `shouldReturn` S.fromList
            [ utcAt 2022 10 29 (30 * 60),
              utcAt 2022 10 30 (30 * 60),
              utcAt 2022 10 31 (1 * 3600 + 30 * 60)
            ]
    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- For example, an
    -- event can be defined that indicates that an individual will be
    -- busy from 11:00 AM to 1:00 PM every day, no matter which time zone
    -- the person is in.
    -- @
    --
    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- For example, an event can be
    -- defined that indicates that an individual will be busy from 11:00
    -- AM to 1:00 PM every day, no matter which time zone the person is
    -- in.
    -- @
    it "keeps the occurrences of an event with local times in local time, in whichever time zone the calendar is" $
      forM_ [[], zurich, easternDaylight] $ \timeZones ->
        occurrencesOf (fromGregorian 1997 12 31) (calendarWith timeZones ["DTSTART:19970902T110000", "DTEND:19970902T130000", "RRULE:FREQ=DAILY;COUNT=3"])
          `shouldReturn` S.fromList
            [ Occurrence
                { occurrenceComponent = (),
                  occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeFloating $ WholeLocalTime (fromGregorian 1997 09 day) (WholeTimeOfDay 11 00 00),
                  occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeFloating $ WholeLocalTime (fromGregorian 1997 09 day) (WholeTimeOfDay 13 00 00)
                }
            | day <- [2, 3, 4]
            ]
    describe "Frequency" $ do
      it "recurs an hourly event" $
        startsOf limit (calendarWith [] ["DTSTART:20200101T000000Z", "RRULE:FREQ=HOURLY;COUNT=3"])
          `shouldReturn` S.fromList
            [ utcAt 2020 01 01 0,
              utcAt 2020 01 01 3600,
              utcAt 2020 01 01 7200
            ]
      it "recurs a minutely event" $
        startsOf limit (calendarWith [] ["DTSTART:20200101T000000Z", "RRULE:FREQ=MINUTELY;COUNT=3"])
          `shouldReturn` S.fromList [utcAt 2020 01 01 0, utcAt 2020 01 01 60, utcAt 2020 01 01 120]
      it "recurs a secondly event" $
        startsOf limit (calendarWith [] ["DTSTART:20200101T000000Z", "RRULE:FREQ=SECONDLY;COUNT=3"])
          `shouldReturn` S.fromList [utcAt 2020 01 01 0, utcAt 2020 01 01 1, utcAt 2020 01 01 2]
      it "recurs every 3 hours from 9:00 AM to 5:00 PM on a specific day" $
        -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
        --
        -- @
        -- Every 3 hours from 9:00 AM to 5:00 PM on a specific day:
        --
        --  DTSTART;TZID=America/New_York:19970902T090000
        --  RRULE:FREQ=HOURLY;INTERVAL=3;UNTIL=19970902T170000Z
        --
        --  ==> (September 2, 1997 EDT) 09:00,12:00,15:00
        -- @
        --
        -- [Erratum 3883](https://www.rfc-editor.org/errata/eid3883)
        --
        -- @
        -- It should say:
        --
        -- Every 3 hours from 9:00 AM to 5:00 PM on a specific day:
        --
        --  DTSTART;TZID=America/New_York:19970902T090000
        --  RRULE:FREQ=HOURLY;INTERVAL=3;UNTIL=19970902T210000Z
        --
        --  ==> (September 2, 1997 EDT) 09:00,12:00,15:00
        -- @
        --
        -- With the UNTIL corrected to 19970902T210000Z, which is 17:00 at the
        -- -0400 that New York was on in September 1997.  The example as printed
        -- says 17:00 UTC, which is 13:00 there, and would stop after the first
        -- instance.
        --
        -- ICal.Recurrence.RecurrenceRuleSpec cannot express this one, because
        -- it works in local times with no time zone to compare a UTC UNTIL in.
        startsOf (fromGregorian 1997 09 30) (calendarWith easternDaylight ["DTSTART;TZID=Test/EasternDaylight:19970902T090000", "RRULE:FREQ=HOURLY;INTERVAL=3;UNTIL=19970902T210000Z"])
          `shouldReturn` S.fromList
            [ utcAt 1997 09 02 (13 * 3600),
              utcAt 1997 09 02 (16 * 3600),
              utcAt 1997 09 02 (19 * 3600)
            ]
      it "recurs every Friday the 13th, but not on the DTSTART that an EXDATE excludes" $ do
        -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
        --
        -- @
        -- Every Friday the 13th, forever:
        --
        -- DTSTART;TZID=America/New_York:19970902T090000
        -- EXDATE;TZID=America/New_York:19970902T090000
        -- RRULE:FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13
        --
        -- ==> (1998 9:00 AM EST) February 13;March 13;November 13
        --     (1999 9:00 AM EDT) August 13
        --     (2000 9:00 AM EDT) October 13
        --     ...
        -- @
        let newYork :: [Text]
            newYork =
              [ "BEGIN:VTIMEZONE",
                "TZID:America/New_York",
                "BEGIN:STANDARD",
                "DTSTART:19671029T020000",
                "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU;UNTIL=20061029T060000Z",
                "TZOFFSETFROM:-0400",
                "TZOFFSETTO:-0500",
                "TZNAME:EST",
                "END:STANDARD",
                "BEGIN:DAYLIGHT",
                "DTSTART:19870405T020000",
                "RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=1SU;UNTIL=20060402T070000Z",
                "TZOFFSETFROM:-0500",
                "TZOFFSETTO:-0400",
                "TZNAME:EDT",
                "END:DAYLIGHT",
                "END:VTIMEZONE"
              ]
        startsOf (fromGregorian 2000 10 14) (calendarWith newYork ["DTSTART;TZID=America/New_York:19970902T090000", "EXDATE;TZID=America/New_York:19970902T090000", "RRULE:FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13"])
          `shouldReturn` S.fromList
            [ utcAt 1998 02 13 (14 * 3600),
              utcAt 1998 03 13 (14 * 3600),
              utcAt 1998 11 13 (14 * 3600),
              utcAt 1999 08 13 (13 * 3600),
              utcAt 2000 10 13 (13 * 3600)
            ]
    describe "the limit" $ do
      it "keeps an explicitly listed instance that lies beyond it" $
        startsOf (fromGregorian 2020 12 31) (calendarWith [] ["DTSTART:20200101T000000Z", "DTEND:20200101T010000Z", "RDATE:20990101T000000Z"])
          `shouldReturn` S.fromList [utcAt 2020 01 01 0, utcAt 2099 01 01 0]
      it "keeps a DTSTART that lies beyond it" $
        startsOf (fromGregorian 2020 12 31) (calendarWith [] ["DTSTART:20990101T000000Z", "DTEND:20990101T010000Z", "RRULE:FREQ=DAILY;COUNT=3"])
          `shouldReturn` S.fromList [utcAt 2099 01 01 0]
      it "bounds what a recurrence rule generates" $
        startsOf (fromGregorian 2020 01 03) (calendarWith [] ["DTSTART:20200101T000000Z", "DTEND:20200101T010000Z", "RRULE:FREQ=DAILY;COUNT=10"])
          `shouldReturn` S.fromList [utcAt 2020 01 01 0, utcAt 2020 01 02 0, utcAt 2020 01 03 0]
    describe "a leap second that a rule generates" $ do
      -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
      --
      -- @
      -- The BYSECOND rule part specifies a COMMA-separated list of seconds
      -- within a minute.  Valid values are 0 to 60.
      -- @
      --
      -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
      --
      -- @
      -- Implementations that do not support leap seconds SHOULD interpret
      -- the second 60 as equivalent to the second 59.
      -- @
      --
      -- These assert the local starts rather than resolved instants, because
      -- resolving is what mangles a leap second and would hide what is being
      -- tested.
      let localStartsOf :: Day -> Text -> IO (Set (Maybe DateTimeStart))
          localStartsOf lim contents = do
            calendar <- shouldConform $ parseVCalendar contents
            shouldConform $
              runCalendarR lim calendar $
                S.map occurrenceStart . allOccurrences
                  <$> recurEvents lim (calendarEvents calendar)
      let floatingAt :: WholeTimeOfDay -> Maybe DateTimeStart
          floatingAt tod =
            Just $
              DateTimeStartDateTime $
                DateTimeFloating $
                  WholeLocalTime (fromGregorian 2020 01 01) tod
      it "is interpreted as second 59 when DTSTART is floating" $
        localStartsOf
          (fromGregorian 2020 01 02)
          (calendarWith [] ["DTSTART:20200101T120000", "RRULE:FREQ=MINUTELY;BYSECOND=60;COUNT=3"])
          `shouldReturn` S.fromList
            [ floatingAt (WholeTimeOfDay 12 00 00),
              floatingAt (WholeTimeOfDay 12 00 59),
              floatingAt (WholeTimeOfDay 12 01 59)
            ]
      it "counts once together with second 59" $
        localStartsOf
          (fromGregorian 2020 01 02)
          (calendarWith [] ["DTSTART:20200101T120000", "RRULE:FREQ=MINUTELY;BYSECOND=59,60;COUNT=3"])
          `shouldReturn` S.fromList
            [ floatingAt (WholeTimeOfDay 12 00 00),
              floatingAt (WholeTimeOfDay 12 00 59),
              floatingAt (WholeTimeOfDay 12 01 59)
            ]
      it "is excluded by a floating EXDATE at second 60" $
        localStartsOf
          (fromGregorian 2020 01 02)
          (calendarWith [] ["DTSTART:20200101T120000", "RRULE:FREQ=MINUTELY;BYSECOND=60;COUNT=3", "EXDATE:20200101T120060"])
          `shouldReturn` S.fromList
            [ floatingAt (WholeTimeOfDay 12 00 00),
              floatingAt (WholeTimeOfDay 12 01 59)
            ]
      let zonedAt :: WholeTimeOfDay -> Maybe DateTimeStart
          zonedAt tod =
            Just $
              DateTimeStartDateTime $
                DateTimeZoned "Test/PlusOne" $
                  WholeLocalTime (fromGregorian 2020 01 01) tod
      it "is interpreted as second 59 when DTSTART is zoned" $
        localStartsOf
          (fromGregorian 2020 01 02)
          (calendarWith plusOne ["DTSTART;TZID=Test/PlusOne:20200101T120000", "RRULE:FREQ=MINUTELY;BYSECOND=60;COUNT=3"])
          `shouldReturn` S.fromList
            [ zonedAt (WholeTimeOfDay 12 00 00),
              zonedAt (WholeTimeOfDay 12 00 59),
              zonedAt (WholeTimeOfDay 12 01 59)
            ]
  describe "recurEvents" $ do
    let calendarWithEvents :: [[Text]] -> Text
        calendarWithEvents events =
          T.intercalate "\r\n" $
            concat
              [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                concatMap
                  (\event -> concat [["BEGIN:VEVENT", "DTSTAMP:20200101T000000Z"], event, ["END:VEVENT"]])
                  events,
                ["END:VCALENDAR", ""]
              ]
    -- Narrowed to the SUMMARY of the component each instance came from, so
    -- that one assertion covers both which instances there are and which
    -- component contributed each of them.
    let summariesOf :: Day -> Text -> IO (Map UID (Set (Occurrence (Maybe Summary))))
        summariesOf lim contents = do
          calendar <- shouldConform $ parseVCalendar contents
          shouldConform $
            runCalendarR lim calendar $
              M.map (S.map (fmap eventSummary)) <$> recurEvents lim (calendarEvents calendar)
    it "replaces the instance that an override names instead of adding an occurrence beside it" $
      -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
      --
      -- @
      -- This property is used in conjunction with the "UID" and
      -- "SEQUENCE" properties to identify a specific instance of a
      -- recurring "VEVENT", "VTODO", or "VJOURNAL" calendar component.
      -- The property value is the original value of the "DTSTART" property
      -- of the recurrence instance.
      -- @
      --
      -- @
      -- The DATE-TIME value is set to the time when the original
      -- recurrence instance would occur; meaning that if the intent is to
      -- change a Friday meeting to Thursday, the DATE-TIME is still set to
      -- the original Friday meeting.
      -- @
      --
      -- So the RECURRENCE-ID says where the instance used to be, and the
      -- overriding component's own DTSTART says where it is now.  Both cannot
      -- be in the recurrence set: the meeting moved, it did not happen twice.
      --
      -- Google and Outlook emit an override of exactly this shape for every
      -- "this event only" edit, so this is what an ordinary calendar looks
      -- like rather than a corner case.
      summariesOf
        limit
        ( calendarWithEvents
            [ [ "UID:test",
                "DTSTART:20200101T000000Z",
                "DTEND:20200101T010000Z",
                "RRULE:FREQ=DAILY;COUNT=3",
                "SUMMARY:Series"
              ],
              [ "UID:test",
                "RECURRENCE-ID:20200102T000000Z",
                "DTSTART:20200102T120000Z",
                "DTEND:20200102T130000Z",
                "SUMMARY:Override"
              ]
            ]
        )
        `shouldReturn` M.singleton
          (UID "test")
          ( S.fromList
              [ Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) 0,
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) 3600
                  },
                Occurrence
                  { occurrenceComponent = Just "Override",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (12 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (13 * 3600)
                  },
                Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) 0,
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) 3600
                  }
              ]
          )
    it "takes the override with the higher SEQUENCE when two name the same instance" $
      -- [section 3.8.7.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.7.4)
      --
      -- @
      -- When a calendar component is created, its sequence
      -- number is 0.  It is monotonically incremented by the "Organizer's"
      -- CUA each time the "Organizer" makes a significant revision to the
      -- calendar component.
      -- @
      --
      -- Two components of one UID with the same RECURRENCE-ID are two
      -- revisions of one instance, so the higher SEQUENCE is the later
      -- revision.  The later revision is listed first here, so file order and
      -- SEQUENCE disagree and only one of them can be what decides.
      summariesOf
        limit
        ( calendarWithEvents
            [ [ "UID:test",
                "DTSTART:20200101T000000Z",
                "DTEND:20200101T010000Z",
                "RRULE:FREQ=DAILY;COUNT=2",
                "SUMMARY:Series"
              ],
              [ "UID:test",
                "RECURRENCE-ID:20200102T000000Z",
                "SEQUENCE:2",
                "DTSTART:20200102T120000Z",
                "DTEND:20200102T130000Z",
                "SUMMARY:Later revision"
              ],
              [ "UID:test",
                "RECURRENCE-ID:20200102T000000Z",
                "SEQUENCE:1",
                "DTSTART:20200102T180000Z",
                "DTEND:20200102T190000Z",
                "SUMMARY:Earlier revision"
              ]
            ]
        )
        `shouldReturn` M.singleton
          (UID "test")
          ( S.fromList
              [ Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) 0,
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) 3600
                  },
                Occurrence
                  { occurrenceComponent = Just "Later revision",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (12 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (13 * 3600)
                  }
              ]
          )
    it "reschedules every later instance by the same difference as a THISANDFUTURE override" $
      -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
      --
      -- @
      -- The "RANGE" parameter is used to specify the effective range of
      -- recurrence instances from the instance specified by the
      -- "RECURRENCE-ID" property value.  The value for the range parameter
      -- can only be "THISANDFUTURE" to indicate a range defined by the
      -- given recurrence instance and all subsequent instances.
      -- @
      --
      -- @
      -- When the given recurrence instance is
      -- rescheduled, all subsequent instances are also rescheduled by the
      -- same time difference.  For instance, if the given recurrence
      -- instance is rescheduled to start 2 hours later, then all
      -- subsequent instances are also rescheduled 2 hours later.
      -- @
      --
      -- The third instance moves from 09:00 to 11:00, so the fourth moves too.
      summariesOf
        limit
        ( calendarWithEvents
            [ [ "UID:test",
                "DTSTART:20200101T090000Z",
                "DTEND:20200101T100000Z",
                "RRULE:FREQ=DAILY;COUNT=4",
                "SUMMARY:Series"
              ],
              [ "UID:test",
                "RECURRENCE-ID;RANGE=THISANDFUTURE:20200103T090000Z",
                "DTSTART:20200103T110000Z",
                "DTEND:20200103T120000Z",
                "SUMMARY:Moved"
              ]
            ]
        )
        `shouldReturn` M.singleton
          (UID "test")
          ( S.fromList
              [ Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) (9 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) (10 * 3600)
                  },
                Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (9 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (10 * 3600)
                  },
                Occurrence
                  { occurrenceComponent = Just "Moved",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) (11 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) (12 * 3600)
                  },
                Occurrence
                  { occurrenceComponent = Just "Moved",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 04) (11 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 04) (12 * 3600)
                  }
              ]
          )
    it "gives every later instance the duration of a THISANDFUTURE override" $
      -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
      --
      -- @
      -- Similarly, if the duration of the given recurrence instance is
      -- modified, then all subsequence instances are also modified to have
      -- this same duration.
      -- @
      --
      -- The override starts where its instance already started, so nothing
      -- moves and only the duration propagates.  An hour becomes two and a
      -- half.
      summariesOf
        limit
        ( calendarWithEvents
            [ [ "UID:test",
                "DTSTART:20200101T090000Z",
                "DTEND:20200101T100000Z",
                "RRULE:FREQ=DAILY;COUNT=3",
                "SUMMARY:Series"
              ],
              [ "UID:test",
                "RECURRENCE-ID;RANGE=THISANDFUTURE:20200102T090000Z",
                "DTSTART:20200102T090000Z",
                "DTEND:20200102T113000Z",
                "SUMMARY:Longer"
              ]
            ]
        )
        `shouldReturn` M.singleton
          (UID "test")
          ( S.fromList
              [ Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) (9 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) (10 * 3600)
                  },
                Occurrence
                  { occurrenceComponent = Just "Longer",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (9 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (11 * 3600 + 30 * 60)
                  },
                Occurrence
                  { occurrenceComponent = Just "Longer",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) (9 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) (11 * 3600 + 30 * 60)
                  }
              ]
          )
    it "keeps a zoned instance on the same wall clock when a THISANDFUTURE override reschedules it across a daylight saving change" $
      -- The difference between the override and the instance it names is an
      -- exact duration, as it is for a DTEND, so rescheduling has to be exact
      -- too.  Zurich goes back from 03:00 to 02:00 on the 30th of October 2022,
      -- so the first instance is at +0200 and the two after it are at +0100:
      -- adding two hours to the instant and reading the result back in the
      -- time zone is what puts all three at 11:00 local.
      summariesOf
        (fromGregorian 2022 11 05)
        ( T.intercalate "\r\n" $
            concat
              [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                [ "BEGIN:VTIMEZONE",
                  "TZID:Europe/Zurich",
                  "BEGIN:DAYLIGHT",
                  "TZOFFSETFROM:+0100",
                  "TZOFFSETTO:+0200",
                  "TZNAME:CEST",
                  "DTSTART:19700329T020000",
                  "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU",
                  "END:DAYLIGHT",
                  "BEGIN:STANDARD",
                  "TZOFFSETFROM:+0200",
                  "TZOFFSETTO:+0100",
                  "TZNAME:CET",
                  "DTSTART:19701025T030000",
                  "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU",
                  "END:STANDARD",
                  "END:VTIMEZONE"
                ],
                [ "BEGIN:VEVENT",
                  "DTSTAMP:20200101T000000Z",
                  "UID:test",
                  "DTSTART;TZID=Europe/Zurich:20221029T090000",
                  "DTEND;TZID=Europe/Zurich:20221029T100000",
                  "RRULE:FREQ=DAILY;COUNT=3",
                  "SUMMARY:Series",
                  "END:VEVENT"
                ],
                [ "BEGIN:VEVENT",
                  "DTSTAMP:20200101T000000Z",
                  "UID:test",
                  "RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=Europe/Zurich:20221029T090000",
                  "DTSTART;TZID=Europe/Zurich:20221029T110000",
                  "DTEND;TZID=Europe/Zurich:20221029T120000",
                  "SUMMARY:Moved",
                  "END:VEVENT"
                ],
                ["END:VCALENDAR", ""]
              ]
        )
        `shouldReturn` M.singleton
          (UID "test")
          ( S.fromList
              [ Occurrence
                  { occurrenceComponent = Just "Moved",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeZoned "Europe/Zurich" $ WholeLocalTime (fromGregorian 2022 10 29) (WholeTimeOfDay 11 00 00),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeZoned "Europe/Zurich" $ WholeLocalTime (fromGregorian 2022 10 29) (WholeTimeOfDay 12 00 00)
                  },
                Occurrence
                  { occurrenceComponent = Just "Moved",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeZoned "Europe/Zurich" $ WholeLocalTime (fromGregorian 2022 10 30) (WholeTimeOfDay 11 00 00),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeZoned "Europe/Zurich" $ WholeLocalTime (fromGregorian 2022 10 30) (WholeTimeOfDay 12 00 00)
                  },
                Occurrence
                  { occurrenceComponent = Just "Moved",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeZoned "Europe/Zurich" $ WholeLocalTime (fromGregorian 2022 10 31) (WholeTimeOfDay 11 00 00),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeZoned "Europe/Zurich" $ WholeLocalTime (fromGregorian 2022 10 31) (WholeTimeOfDay 12 00 00)
                  }
              ]
          )
    it "reschedules an all-day instance by whole days" $
      -- An all-day instance has a DATE-valued start and a DATE-valued
      -- RECURRENCE-ID, so the difference between the override and the instance
      -- it names is a number of days rather than an exact duration.
      summariesOf
        limit
        ( calendarWithEvents
            [ [ "UID:test",
                "DTSTART;VALUE=DATE:20200101",
                "DTEND;VALUE=DATE:20200102",
                "RRULE:FREQ=WEEKLY;COUNT=3",
                "SUMMARY:Series"
              ],
              [ "UID:test",
                "RECURRENCE-ID;VALUE=DATE;RANGE=THISANDFUTURE:20200108",
                "DTSTART;VALUE=DATE:20200109",
                "DTEND;VALUE=DATE:20200110",
                "SUMMARY:A day later"
              ]
            ]
        )
        `shouldReturn` M.singleton
          (UID "test")
          ( S.fromList
              [ Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDate $ Date $ fromGregorian 2020 01 01,
                    occurrenceEnd = Just $ Left $ RecurrenceEndDate $ Date $ fromGregorian 2020 01 02
                  },
                Occurrence
                  { occurrenceComponent = Just "A day later",
                    occurrenceStart = Just $ DateTimeStartDate $ Date $ fromGregorian 2020 01 09,
                    occurrenceEnd = Just $ Left $ RecurrenceEndDate $ Date $ fromGregorian 2020 01 10
                  },
                Occurrence
                  { occurrenceComponent = Just "A day later",
                    occurrenceStart = Just $ DateTimeStartDate $ Date $ fromGregorian 2020 01 16,
                    occurrenceEnd = Just $ Left $ RecurrenceEndDate $ Date $ fromGregorian 2020 01 17
                  }
              ]
          )
    it "does not reschedule a later instance that has an override of its own" $
      -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
      --
      -- @
      -- Subsequent instances
      -- defined in separate components are not impacted by the given
      -- recurrence instance.
      -- @
      --
      -- The third instance has its own override, so the THISANDFUTURE shift of
      -- two hours must not reach it: it is at 15:00 where its own component
      -- puts it, not at 11:00.
      summariesOf
        limit
        ( calendarWithEvents
            [ [ "UID:test",
                "DTSTART:20200101T090000Z",
                "DTEND:20200101T100000Z",
                "RRULE:FREQ=DAILY;COUNT=3",
                "SUMMARY:Series"
              ],
              [ "UID:test",
                "RECURRENCE-ID;RANGE=THISANDFUTURE:20200102T090000Z",
                "DTSTART:20200102T110000Z",
                "DTEND:20200102T120000Z",
                "SUMMARY:Moved"
              ],
              [ "UID:test",
                "RECURRENCE-ID:20200103T090000Z",
                "DTSTART:20200103T150000Z",
                "DTEND:20200103T160000Z",
                "SUMMARY:Its own"
              ]
            ]
        )
        `shouldReturn` M.singleton
          (UID "test")
          ( S.fromList
              [ Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) (9 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) (10 * 3600)
                  },
                Occurrence
                  { occurrenceComponent = Just "Moved",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (11 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 02) (12 * 3600)
                  },
                Occurrence
                  { occurrenceComponent = Just "Its own",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) (15 * 3600),
                    occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) (16 * 3600)
                  }
              ]
          )
    describe "the floating and other instances that a THISANDFUTURE override covers" $ do
      -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
      --
      -- @
      -- The value for the range parameter
      -- can only be "THISANDFUTURE" to indicate a range defined by the
      -- given recurrence instance and all subsequent instances.
      -- @
      let startsIn :: [[Text]] -> IO (Set DateTime)
          startsIn events = do
            calendar <-
              shouldConformStrict $
                parseVCalendar $
                  T.intercalate "\r\n" $
                    concat
                      [ [ "BEGIN:VCALENDAR",
                          "PRODID:test",
                          "VERSION:2.0",
                          "BEGIN:VTIMEZONE",
                          "TZID:Test/MinusFive",
                          "BEGIN:STANDARD",
                          "DTSTART:19700101T000000",
                          "TZOFFSETFROM:-0500",
                          "TZOFFSETTO:-0500",
                          "END:STANDARD",
                          "END:VTIMEZONE",
                          "BEGIN:VTIMEZONE",
                          "TZID:Test/Skipping",
                          "BEGIN:STANDARD",
                          "DTSTART:19700101T000000",
                          "TZOFFSETFROM:-0500",
                          "TZOFFSETTO:-0500",
                          "END:STANDARD",
                          "BEGIN:DAYLIGHT",
                          "DTSTART:20070311T020000",
                          "TZOFFSETFROM:-0500",
                          "TZOFFSETTO:-0400",
                          "END:DAYLIGHT",
                          "END:VTIMEZONE"
                        ],
                        concatMap (\ls -> concat [["BEGIN:VEVENT", "UID:a", "DTSTAMP:20070101T000000Z"], ls, ["END:VEVENT"]]) events,
                        ["END:VCALENDAR", ""]
                      ]
            occurrences <-
              shouldConformStrict $
                runCalendarR limit calendar $
                  allOccurrences <$> recurEvents limit (calendarEvents calendar)
            pure $ S.fromList [dateTime | Just (DateTimeStartDateTime dateTime) <- map occurrenceStart (S.toList occurrences)]
      let localTime :: Int -> Word8 -> WholeLocalTime
          localTime day hour = WholeLocalTime (fromGregorian 2007 03 day) (WholeTimeOfDay hour 0 0)
      let floating :: Int -> Word8 -> DateTime
          floating day hour = DateTimeFloating $ localTime day hour
      let inUTC :: Int -> Word8 -> DateTime
          inUTC day hour = DateTimeUTC $ wholeLocalTimeToUTC utc $ localTime day hour
      let minusFive :: Int -> Word8 -> DateTime
          minusFive day hour = DateTimeZoned "Test/MinusFive" $ localTime day hour
      let examples :: [(String, [[Text]], [DateTime])]
          examples =
            [ ( "compares the days of floating instances with that of an override in UTC",
                [ ["DTSTART:20070301T100000Z", "RRULE:FREQ=DAILY;COUNT=5", "RDATE:20070301T120000,20070304T080000"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE:20070303T100000Z", "DTSTART:20070303T120000Z"]
                ],
                [inUTC 1 10, inUTC 2 10, inUTC 3 12, inUTC 4 12, inUTC 5 12, floating 1 12, floating 4 10]
              ),
              ( "compares the clock times of floating instances on the day of an override in UTC",
                [ ["DTSTART:20070303T100000Z", "RDATE:20070303T090000,20070303T100000,20070303T110000"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE:20070303T100000Z", "DTSTART:20070303T150000Z"]
                ],
                [inUTC 3 15, floating 3 9, floating 3 15, floating 3 16]
              ),
              -- The override names 01:00 on the 4th in UTC.
              ( "compares floating instances with the local time of an override in a time zone",
                [ ["DTSTART;TZID=Test/MinusFive:20070303T200000", "RDATE:20070303T190000,20070303T210000,20070304T003000"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=Test/MinusFive:20070303T200000", "DTSTART;TZID=Test/MinusFive:20070303T220000"]
                ],
                [minusFive 3 22, floating 3 19, floating 3 23, DateTimeFloating (WholeLocalTime (fromGregorian 2007 03 04) (WholeTimeOfDay 2 30 0))]
              ),
              ( "compares instances in UTC with a floating override",
                [ ["DTSTART:20070301T100000", "RRULE:FREQ=DAILY;COUNT=4", "RDATE:20070302T120000Z,20070303T090000Z,20070303T100000Z,20070303T110000Z,20070304T080000Z"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE:20070303T100000", "DTSTART:20070303T120000"]
                ],
                [floating 1 10, floating 2 10, floating 3 12, floating 4 12, inUTC 2 12, inUTC 3 9, inUTC 3 12, inUTC 3 13, inUTC 4 10]
              ),
              -- The instance at 21:00 is at 02:00 on the 4th in UTC.
              ( "compares the local time of instances in a time zone with a floating override",
                [ ["DTSTART:20070303T220000", "RDATE;TZID=Test/MinusFive:20070303T210000,20070303T230000"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE:20070303T220000", "DTSTART:20070303T190000"]
                ],
                [floating 3 19, minusFive 3 20, minusFive 3 21]
              ),
              -- The clock goes from 02:00 to 03:00 on that day, so 02:30 is 03:30.
              ( "compares an instance at a skipped local time by the time that it is interpreted as",
                [ ["DTSTART:20070311T030000", "RDATE;TZID=Test/Skipping:20070311T013000,20070311T023000"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE:20070311T030000", "DTSTART:20070311T050000"]
                ],
                [ floating 11 5,
                  DateTimeZoned "Test/Skipping" (WholeLocalTime (fromGregorian 2007 03 11) (WholeTimeOfDay 1 30 0)),
                  DateTimeZoned "Test/Skipping" (WholeLocalTime (fromGregorian 2007 03 11) (WholeTimeOfDay 5 30 0))
                ]
              ),
              -- The override in the time zone names 17:00 in UTC.
              ( "compares a floating instance with each of the overrides in different time zones",
                [ ["DTSTART:20070303T140000Z", "RDATE;TZID=Test/MinusFive:20070303T120000", "RDATE:20070303T130000,20070303T150000"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE:20070303T140000Z", "DTSTART:20070303T150000Z"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=Test/MinusFive:20070303T120000", "DTSTART;TZID=Test/MinusFive:20070303T140000"]
                ],
                [inUTC 3 15, minusFive 3 14, floating 3 15, floating 3 17]
              )
            ]
      forM_ examples $ \(description, events, expected) ->
        it description $
          startsIn events `shouldReturn` S.fromList expected

    describe "the length of a later instance that a THISANDFUTURE override covers" $ do
      -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
      --
      -- @
      -- Similarly, if the duration of the given recurrence instance is
      -- modified, then all subsequence instances are also modified to have
      -- this same duration.
      -- @
      let calendarWith :: [[Text]] -> Text
          calendarWith events =
            T.intercalate "\r\n" $
              concat
                [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                  [ "BEGIN:VTIMEZONE",
                    "TZID:America/New_York",
                    "BEGIN:DAYLIGHT",
                    "DTSTART:20070311T020000",
                    "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU",
                    "TZOFFSETFROM:-0500",
                    "TZOFFSETTO:-0400",
                    "END:DAYLIGHT",
                    "BEGIN:STANDARD",
                    "DTSTART:20071104T020000",
                    "RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU",
                    "TZOFFSETFROM:-0400",
                    "TZOFFSETTO:-0500",
                    "END:STANDARD",
                    "END:VTIMEZONE"
                  ],
                  concatMap (\ls -> concat [["BEGIN:VEVENT", "UID:a", "DTSTAMP:20200101T000000Z"], ls, ["END:VEVENT"]]) events,
                  ["END:VCALENDAR", ""]
                ]
      -- The last instance of every series here is this one, of three hours.
      let period = "RDATE;VALUE=PERIOD:20220415T140000Z/PT3H"
      let lastResolved :: Day -> [[Text]] -> IO (Maybe (Resolved ()))
          lastResolved lim events = do
            calendar <- shouldConform $ parseVCalendar $ calendarWith events
            resolveds <-
              shouldConformLenient $
                runCalendarR lim calendar $ do
                  occurrences <- allOccurrences <$> recurEvents lim (calendarEvents calendar)
                  mapM (fmap void . resolveOccurrence) (S.toList occurrences)
            pure $ S.lookupMax $ S.fromList resolveds
      let inApril :: Int -> Word32 -> Word32 -> Timestamp
          inApril dayOfMonth hour minute =
            TimestampUTCTime $
              WholeUTCTime (fromGregorian 2022 04 dayOfMonth) (hour * 3600 + minute * 60)
      let resolved :: Timestamp -> Maybe Timestamp -> Maybe (Resolved ())
          resolved start mEnd =
            Just
              Resolved
                { resolvedComponent = (),
                  resolvedStart = Just start,
                  resolvedEnd = mEnd
                }
      let hour = ["DTSTART:20220310T140000Z", "DTEND:20220310T150000Z", "RRULE:FREQ=DAILY;COUNT=5", period]
      let named = "RECURRENCE-ID;RANGE=THISANDFUTURE:20220311T140000Z"
      let kept =
            [ ( "a DTEND and a DURATION of an hour",
                [hour, [named, "DTSTART:20220311T160000Z", "DURATION:PT1H"]]
              ),
              ( "two ways to write a DURATION of an hour",
                [ ["DTSTART:20220310T140000Z", "DURATION:PT60M", "RRULE:FREQ=DAILY;COUNT=5", period],
                  [named, "DTSTART:20220311T160000Z", "DURATION:PT1H"]
                ]
              ),
              ( "a DURATION of a week and one of seven days",
                [ ["DTSTART:20220310T140000Z", "DURATION:P1W", "RRULE:FREQ=DAILY;COUNT=5", period],
                  [named, "DTSTART:20220311T160000Z", "DURATION:P7D"]
                ]
              ),
              ( "an override in another time zone with an end in UTC",
                [hour, [named, "DTSTART;TZID=America/New_York:20220311T110000", "DTEND:20220311T170000Z"]]
              ),
              ( "no end at all",
                [ ["DTSTART:20220310T140000Z", "RRULE:FREQ=DAILY;COUNT=5", period],
                  [named, "DTSTART:20220311T160000Z"]
                ]
              ),
              ( "a DTEND 24 hours later on the other side of a clock change",
                [ ["DTSTART;TZID=America/New_York:20220311T120000", "DTEND;TZID=America/New_York:20220312T120000", "RRULE:FREQ=DAILY;COUNT=5", period],
                  [ "RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=America/New_York:20220312T120000",
                    "DTSTART;TZID=America/New_York:20220312T140000",
                    "DTEND;TZID=America/New_York:20220313T150000"
                  ]
                ]
              ),
              ( "an override that names an instance with its own length",
                [ ["DTSTART:20220310T140000Z", "DTEND:20220310T150000Z", "RDATE;VALUE=PERIOD:20220311T140000Z/PT2H", period],
                  [named, "DTSTART:20220311T160000Z", "DTEND:20220311T180000Z"]
                ]
              ),
              ( "an override that restores the length after one that modified it",
                [ hour,
                  [named, "DTSTART:20220311T160000Z", "DURATION:PT2H"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE:20220313T140000Z", "DTSTART:20220313T160000Z", "DURATION:PT1H"]
                ]
              )
            ]
      forM_ kept $ \(description, events) ->
        it (unwords ["stays the same with", description]) $
          lastResolved limit events
            `shouldReturn` resolved (inApril 15 16 0) (Just (inApril 15 19 0))
      it "stays the same with the length of an instance of either of two series" $ do
        let eventsOf = fmap calendarEvents . shouldConform . parseVCalendar . calendarWith
        -- Parsing gives the second series in one calendar another UID.
        oneSeries <- eventsOf [hour, [named, "DTSTART:20220311T160000Z", "DTEND:20220311T180000Z"]]
        otherSeries <- eventsOf [["DTSTART:20220310T140000Z", "DTEND:20220310T160000Z", "RRULE:FREQ=DAILY;COUNT=5"]]
        resolveds <-
          shouldConformLenient $
            runRWithoutZones $ do
              occurrences <- allOccurrences <$> recurEvents limit (oneSeries ++ otherSeries)
              mapM (fmap void . resolveOccurrence) (S.toList occurrences)
        S.lookupMax (S.fromList resolveds) `shouldBe` resolved (inApril 15 16 0) (Just (inApril 15 19 0))
      it "stays the same with a DURATION of a day that is moved to the day of a clock change" $
        -- The clock goes forward on the 13th, so the day from the 12th is only
        -- 23 hours long, but it is still the same nominal duration.
        lastResolved
          limit
          [ ["DTSTART;TZID=America/New_York:20220310T120000", "DURATION:P1D", "RRULE:FREQ=DAILY;COUNT=5", period],
            [ "RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=America/New_York:20220311T120000",
              "DTSTART;TZID=America/New_York:20220312T120000",
              "DURATION:P1D"
            ]
          ]
          `shouldReturn` resolved (inApril 16 14 0) (Just (inApril 16 17 0))
      it "stays the same with a DURATION of a day and a DTEND a nominal day later" $
        -- From 14:00 on the 12th to 14:00 on the 13th is 23 hours, and so is the
        -- day that the DURATION gives an instance that starts there.
        lastResolved
          limit
          [ ["DTSTART;TZID=America/New_York:20220310T120000", "DURATION:P1D", "RRULE:FREQ=DAILY;COUNT=5", period],
            [ "RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=America/New_York:20220312T120000",
              "DTSTART;TZID=America/New_York:20220312T140000",
              "DTEND;TZID=America/New_York:20220313T140000"
            ]
          ]
          `shouldReturn` resolved (inApril 15 16 0) (Just (inApril 15 19 0))
      let modified =
            [ ( "a later DTEND",
                [hour, [named, "DTSTART:20220311T160000Z", "DTEND:20220311T173000Z"]],
                Just (inApril 15 17 30)
              ),
              ( "a DURATION where there was no end",
                [ ["DTSTART:20220310T140000Z", "RRULE:FREQ=DAILY;COUNT=5", period],
                  [named, "DTSTART:20220311T160000Z", "DURATION:PT1H"]
                ],
                Just (inApril 15 17 0)
              ),
              ( "no end where there was one",
                [hour, [named, "DTSTART:20220311T160000Z"]],
                Just (inApril 15 16 0)
              ),
              ( "the length of the series for an instance with its own length",
                [ ["DTSTART:20220310T140000Z", "DTEND:20220310T150000Z", "RDATE;VALUE=PERIOD:20220311T140000Z/PT2H", period],
                  [named, "DTSTART:20220311T160000Z", "DTEND:20220311T170000Z"]
                ],
                Just (inApril 15 17 0)
              ),
              ( "the length that an earlier override gave to the instance",
                [ hour,
                  [named, "DTSTART:20220311T160000Z", "DURATION:PT2H"],
                  ["RECURRENCE-ID;RANGE=THISANDFUTURE:20220313T140000Z", "DTSTART:20220313T160000Z", "DURATION:PT2H"]
                ],
                Just (inApril 15 18 0)
              )
            ]
      forM_ modified $ \(description, events, mEnd) ->
        it (unwords ["is that of an override with", description]) $
          lastResolved limit events `shouldReturn` resolved (inApril 15 16 0) mEnd
      it "is a nominal day for an override with a DURATION of a day where it was a number of hours" $ do
        -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
        --
        -- @
        -- For example, recurrence instances of a nominal
        -- duration of one day will have an exact duration of more or less
        -- than 24 hours on a day where a time zone shift occurs.
        -- @
        --
        -- The clock goes forward on the 13th, so a day from the 11th is as long
        -- as 24 hours, and one from the 12th is as long as 23 hours.
        let hours = DurationTime . (\number -> DurTime SignPositive number 0 0)
        let day = DurationDate $ DurDate SignPositive 1 0 0 0
        let occurrence :: Int -> Word8 -> Duration -> Occurrence ()
            occurrence dayOfMonth hourOfDay duration =
              Occurrence
                { occurrenceComponent = (),
                  occurrenceStart =
                    Just $
                      DateTimeStartDateTime $
                        DateTimeZoned "America/New_York" $
                          WholeLocalTime (fromGregorian 2022 03 dayOfMonth) (WholeTimeOfDay hourOfDay 0 0),
                  occurrenceEnd = Just $ Right duration
                }
        let occurrencesOf :: Text -> Text -> IO (Set (Occurrence ()))
            occurrencesOf duration dayOfMonth = do
              calendar <-
                shouldConform $
                  parseVCalendar $
                    calendarWith
                      [ ["DTSTART;TZID=America/New_York:20220310T120000", T.append "DURATION:" duration, "RRULE:FREQ=DAILY;COUNT=4"],
                        [ T.concat ["RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=America/New_York:202203", dayOfMonth, "T120000"],
                          T.concat ["DTSTART;TZID=America/New_York:202203", dayOfMonth, "T140000"],
                          "DURATION:P1D"
                        ]
                      ]
              shouldConform $
                runCalendarR limit calendar $
                  S.map void . allOccurrences <$> recurEvents limit (calendarEvents calendar)
        occurrencesOf "PT24H" "11"
          `shouldReturn` S.fromList
            [ occurrence 10 12 (hours 24),
              occurrence 11 14 day,
              occurrence 12 14 day,
              occurrence 13 14 day
            ]
        occurrencesOf "PT23H" "12"
          `shouldReturn` S.fromList
            [ occurrence 10 12 (hours 23),
              occurrence 11 12 (hours 23),
              occurrence 12 14 day,
              occurrence 13 14 day
            ]
      it "is more or less than 24 hours for a DURATION of a day across a clock change" $ do
        -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
        --
        -- @
        -- For example, recurrence instances of a nominal
        -- duration of one day will have an exact duration of more or less
        -- than 24 hours on a day where a time zone shift occurs.
        -- @
        --
        -- The clock goes forward on March 13 and back on November 6.
        let hoursOf :: Text -> Text -> IO [Maybe Integer]
            hoursOf start duration = do
              calendar <-
                shouldConformStrict $
                  parseVCalendar $
                    calendarWith
                      [ [ T.append "DTSTART;TZID=America/New_York:" start,
                          T.append "DURATION:" duration,
                          "RRULE:FREQ=DAILY;COUNT=3"
                        ]
                      ]
              seconds <-
                shouldConformStrict $
                  runCalendarR limit calendar $ do
                    occurrences <- allOccurrences <$> recurEvents limit (calendarEvents calendar)
                    mapM occurrenceSeconds (S.toAscList occurrences)
              pure $ map (fmap (`div` 3600)) seconds
        hoursOf "20220311T120000" "P1D" `shouldReturn` [Just 24, Just 23, Just 24]
        hoursOf "20221104T120000" "P1D" `shouldReturn` [Just 24, Just 25, Just 24]
        hoursOf "20220311T120000" "PT24H" `shouldReturn` [Just 24, Just 24, Just 24]
      it "depends in the same way on an override that names an instance after the limit" $
        forM_ [(1, 19), (2, 18)] $ \(hours, endHour) ->
          forM_ [fromGregorian 2022 03 10, limit] $ \lim ->
            context (show (hours, lim)) $
              lastResolved lim [hour, [named, "DTSTART:20220311T160000Z", T.pack (concat ["DURATION:PT", show (hours :: Int), "H"])]]
                `shouldReturn` resolved (inApril 15 16 0) (Just (inApril 15 endHour 0))
    -- The scenario directory pins what a calendar with a fixable error recurs
    -- into, and that a conforming run halts on it.  These pin which error it
    -- halted on, which that directory cannot say.
    let fixableErrorsOf :: Day -> Text -> IO [RecurrenceFixableError]
        fixableErrorsOf lim contents = do
          calendar <- shouldConform $ parseVCalendar contents
          case runConformLenient $ runCalendarR lim calendar $ recurEvents lim (calendarEvents calendar) of
            Left err -> expectationFailure $ show err
            Right (_, notes) -> pure $ notesFixableErrors notes
    -- [check:tag RecurrenceFixableErrorIdentifierUnmatched] Make sure that this still reaches the error.
    it "reports an override that names no instance of its series" $
      fixableErrorsOf
        limit
        ( calendarWithEvents
            [ ["UID:test", "DTSTART:20200101T000000Z", "RRULE:FREQ=DAILY;COUNT=3"],
              ["UID:test", "RECURRENCE-ID:20200205T000000Z", "DTSTART:20200205T120000Z"]
            ]
        )
        `shouldReturn` [ RecurrenceFixableErrorIdentifierUnmatched
                           (UID "test")
                           (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2020 02 05) 0)))
                       ]
    describe "overrides around the limit" $ do
      let day :: Int -> Day
          day = fromGregorian 2026 01
      let unmatched :: DateTimeStart -> [RecurrenceFixableError]
          unmatched named = [RecurrenceFixableErrorIdentifierUnmatched (UID "test") named]
      let inUTC :: Int -> WholeTimeOfDay -> DateTime
          inUTC dayOfMonth timeOfDay =
            DateTimeUTC $ wholeLocalTimeToUTC utc $ WholeLocalTime (day dayOfMonth) timeOfDay
      let utcStart :: Int -> WholeTimeOfDay -> DateTimeStart
          utcStart dayOfMonth = DateTimeStartDateTime . inUTC dayOfMonth
      let calendarInZone :: Text -> [[Text]] -> Text
          calendarInZone offset events =
            T.intercalate "\r\n" $
              concat
                [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                  [ "BEGIN:VTIMEZONE",
                    "TZID:Test/Fixed",
                    "BEGIN:STANDARD",
                    "DTSTART:19700101T000000",
                    T.concat ["TZOFFSETFROM:", offset],
                    T.concat ["TZOFFSETTO:", offset],
                    "END:STANDARD",
                    "END:VTIMEZONE"
                  ],
                  concatMap (\ls -> concat [["BEGIN:VEVENT", "DTSTAMP:20200101T000000Z"], ls, ["END:VEVENT"]]) events,
                  ["END:VCALENDAR", ""]
                ]
      it "does not report an override of an instance of the series, whatever the limit" $ do
        let calendar =
              calendarWithEvents
                [ ["UID:test", "DTSTART:20260101T100000Z", "RRULE:FREQ=DAILY;COUNT=20"],
                  ["UID:test", "RECURRENCE-ID:20260115T100000Z", "DTSTART:20260115T120000Z"]
                ]
        forM_ [day 3, day 14, day 15, day 16, fromGregorian 2026 02 03] $ \lim ->
          context (show lim) $ fixableErrorsOf lim calendar `shouldReturn` []
      it "keeps an override that moves an instance from after the limit to before it" $
        summariesOf
          (day 2)
          ( calendarWithEvents
              [ ["UID:test", "DTSTART:20260101T100000Z", "RRULE:FREQ=DAILY;COUNT=20", "SUMMARY:Series"],
                ["UID:test", "RECURRENCE-ID:20260115T100000Z", "DTSTART:20260102T120000Z", "SUMMARY:Override"]
              ]
          )
          `shouldReturn` M.singleton
            (UID "test")
            ( S.fromList
                [ Occurrence
                    { occurrenceComponent = Just "Series",
                      occurrenceStart = Just $ DateTimeStartDateTime $ inUTC 1 (WholeTimeOfDay 10 0 0),
                      occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ inUTC 1 (WholeTimeOfDay 10 0 0)
                    },
                  Occurrence
                    { occurrenceComponent = Just "Series",
                      occurrenceStart = Just $ DateTimeStartDateTime $ inUTC 2 (WholeTimeOfDay 10 0 0),
                      occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ inUTC 2 (WholeTimeOfDay 10 0 0)
                    },
                  Occurrence
                    { occurrenceComponent = Just "Override",
                      occurrenceStart = Just $ DateTimeStartDateTime $ inUTC 2 (WholeTimeOfDay 12 0 0),
                      occurrenceEnd = Just $ Left $ RecurrenceEndDateTime $ inUTC 2 (WholeTimeOfDay 12 0 0)
                    }
                ]
            )
      it "reports a missing instance in UTC only from its day on" $ do
        let calendar =
              calendarWithEvents
                [ ["UID:test", "DTSTART:20260101T100000Z", "RRULE:FREQ=DAILY;COUNT=20"],
                  ["UID:test", "RECURRENCE-ID:20260115T235959Z", "DTSTART:20260115T120000Z"]
                ]
        fixableErrorsOf (day 14) calendar `shouldReturn` []
        fixableErrorsOf (day 15) calendar `shouldReturn` unmatched (utcStart 15 (WholeTimeOfDay 23 59 59))
      it "reports a missing floating instance only from its day on" $ do
        let calendar =
              calendarWithEvents
                [ ["UID:test", "DTSTART:20260101T100000", "RRULE:FREQ=DAILY;COUNT=20"],
                  ["UID:test", "RECURRENCE-ID:20260115T000000", "DTSTART:20260115T120000"]
                ]
        fixableErrorsOf (day 14) calendar `shouldReturn` []
        fixableErrorsOf (day 15) calendar
          `shouldReturn` unmatched (DateTimeStartDateTime $ DateTimeFloating $ WholeLocalTime (day 15) (WholeTimeOfDay 0 0 0))
      it "reports a missing all-day instance only from its day on" $ do
        let calendar =
              calendarWithEvents
                [ ["UID:test", "DTSTART;VALUE=DATE:20260101", "RRULE:FREQ=DAILY;INTERVAL=2;COUNT=20"],
                  ["UID:test", "RECURRENCE-ID;VALUE=DATE:20260114", "DTSTART;VALUE=DATE:20260115"]
                ]
        fixableErrorsOf (day 13) calendar `shouldReturn` []
        fixableErrorsOf (day 14) calendar `shouldReturn` unmatched (DateTimeStartDate $ Date $ day 14)
      it "takes the day in the time zone of a series ahead of UTC" $ do
        -- 19:00 in UTC on the 14th is 05:00 on the 15th in the series.
        let calendar named =
              calendarInZone
                "+1000"
                [ ["UID:test", "DTSTART;TZID=Test/Fixed:20260101T050000", "RRULE:FREQ=DAILY;COUNT=20"],
                  ["UID:test", T.concat ["RECURRENCE-ID:", named], "DTSTART:20260115T120000Z"]
                ]
        fixableErrorsOf (day 14) (calendar "20260114T190000Z") `shouldReturn` []
        fixableErrorsOf (day 15) (calendar "20260114T190000Z") `shouldReturn` []
        fixableErrorsOf (day 14) (calendar "20260114T193000Z") `shouldReturn` []
        fixableErrorsOf (day 15) (calendar "20260114T193000Z") `shouldReturn` unmatched (utcStart 14 (WholeTimeOfDay 19 30 0))
      it "takes the day in the time zone of a series behind UTC" $ do
        -- 06:00 in UTC on the 15th is 20:00 on the 14th in the series.
        let calendar named =
              calendarInZone
                "-1000"
                [ ["UID:test", "DTSTART;TZID=Test/Fixed:20260101T200000", "RRULE:FREQ=DAILY;COUNT=20"],
                  ["UID:test", T.concat ["RECURRENCE-ID:", named], "DTSTART:20260115T120000Z"]
                ]
        fixableErrorsOf (day 13) (calendar "20260115T060000Z") `shouldReturn` []
        fixableErrorsOf (day 14) (calendar "20260115T060000Z") `shouldReturn` []
        fixableErrorsOf (day 13) (calendar "20260115T063000Z") `shouldReturn` []
        fixableErrorsOf (day 14) (calendar "20260115T063000Z") `shouldReturn` unmatched (utcStart 15 (WholeTimeOfDay 6 30 0))
      it "takes the day in UTC of a series in UTC, for a RECURRENCE-ID in a time zone" $ do
        -- 05:30 on the 15th in the time zone is 19:30 in UTC on the 14th.
        let calendar =
              calendarInZone
                "+1000"
                [ ["UID:test", "DTSTART:20260101T190000Z", "RRULE:FREQ=DAILY;COUNT=20"],
                  ["UID:test", "RECURRENCE-ID;TZID=Test/Fixed:20260115T053000", "DTSTART:20260115T120000Z"]
                ]
        fixableErrorsOf (day 13) calendar `shouldReturn` []
        fixableErrorsOf (day 14) calendar
          `shouldReturn` unmatched (DateTimeStartDateTime $ DateTimeZoned "Test/Fixed" $ WholeLocalTime (day 15) (WholeTimeOfDay 5 30 0))
      it "reschedules an RDATE after the limit by a THISANDFUTURE override after the limit" $ do
        -- The limit does not bound the RDATEs, so both of them are in the
        -- series, but the instance of the rule on the 15th is not.
        let calendar named =
              calendarWithEvents
                [ ["UID:test", "DTSTART:20260101T100000Z", "RRULE:FREQ=DAILY;COUNT=20", "RDATE:20260114T150000Z,20260116T150000Z", "SUMMARY:Series"],
                  ["UID:test", T.concat ["RECURRENCE-ID;RANGE=THISANDFUTURE:", named], "DTSTART:20260115T120000Z", "SUMMARY:Moved"]
                ]
        let occurrence :: Summary -> DateTime -> Occurrence (Maybe Summary)
            occurrence summary start =
              Occurrence
                { occurrenceComponent = Just summary,
                  occurrenceStart = Just $ DateTimeStartDateTime start,
                  occurrenceEnd = Just $ Left $ RecurrenceEndDateTime start
                }
        summariesOf (day 1) (calendar "20260114T150000Z")
          `shouldReturn` M.singleton
            (UID "test")
            ( S.fromList
                [ occurrence "Series" $ inUTC 1 (WholeTimeOfDay 10 0 0),
                  occurrence "Moved" $ inUTC 15 (WholeTimeOfDay 12 0 0),
                  occurrence "Moved" $ inUTC 17 (WholeTimeOfDay 12 0 0)
                ]
            )
        summariesOf (day 1) (calendar "20260115T100000Z")
          `shouldReturn` M.singleton
            (UID "test")
            ( S.fromList
                [ occurrence "Series" $ inUTC 1 (WholeTimeOfDay 10 0 0),
                  occurrence "Series" $ inUTC 14 (WholeTimeOfDay 15 0 0),
                  occurrence "Moved" $ inUTC 15 (WholeTimeOfDay 12 0 0),
                  occurrence "Moved" $ inUTC 16 (WholeTimeOfDay 17 0 0)
                ]
            )
      it "reports an override without a series, whatever the limit" $ do
        let calendar =
              calendarWithEvents
                [["UID:test", "RECURRENCE-ID:20260115T100000Z", "DTSTART:20260115T120000Z"]]
        fixableErrorsOf (day 14) calendar `shouldReturn` unmatched (utcStart 15 (WholeTimeOfDay 10 0 0))
        fixableErrorsOf (day 15) calendar `shouldReturn` unmatched (utcStart 15 (WholeTimeOfDay 10 0 0))
    describe "time zone transitions after the limit" $ do
      let zurich :: [Text]
          zurich =
            [ "BEGIN:VTIMEZONE",
              "TZID:Europe/Zurich",
              "BEGIN:DAYLIGHT",
              "DTSTART:20250330T020000",
              "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU",
              "TZOFFSETFROM:+0100",
              "TZOFFSETTO:+0200",
              "END:DAYLIGHT",
              "BEGIN:STANDARD",
              "DTSTART:20251026T030000",
              "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU",
              "TZOFFSETFROM:+0200",
              "TZOFFSETTO:+0100",
              "END:STANDARD",
              "END:VTIMEZONE"
            ]
      let bogota :: [Text]
          bogota =
            [ "BEGIN:VTIMEZONE",
              "TZID:America/Bogota",
              "BEGIN:STANDARD",
              "DTSTART:19700101T000000",
              "TZOFFSETFROM:-0500",
              "TZOFFSETTO:-0500",
              "END:STANDARD",
              "END:VTIMEZONE"
            ]
      let calendarWith :: [[Text]] -> Text
          calendarWith events =
            T.intercalate "\r\n" $
              concat
                [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                  zurich,
                  bogota,
                  concatMap (\ls -> concat [["BEGIN:VEVENT", "UID:a", "DTSTAMP:20260101T000000Z"], ls, ["END:VEVENT"]]) events,
                  ["END:VCALENDAR", ""]
                ]
      -- Running this strictly also asserts that there are no errors.
      let occurrencesOf :: Day -> Text -> IO (Set (Occurrence ()))
          occurrencesOf lim contents = do
            calendar <- shouldConformStrict $ parseVCalendar contents
            shouldConformStrict $
              runCalendarR lim calendar $
                S.map void . allOccurrences <$> recurEvents lim (calendarEvents calendar)
      let inUTC :: Day -> WholeTimeOfDay -> DateTime
          inUTC day timeOfDay = DateTimeUTC $ wholeLocalTimeToUTC utc $ WholeLocalTime day timeOfDay
      let inZone :: TimeZoneIdentifierParam -> Day -> WholeTimeOfDay -> DateTime
          inZone tzid day timeOfDay = DateTimeZoned tzid $ WholeLocalTime day timeOfDay
      let occurrence :: DateTime -> DateTime -> Occurrence ()
          occurrence start end =
            Occurrence
              { occurrenceComponent = (),
                occurrenceStart = Just $ DateTimeStartDateTime start,
                occurrenceEnd = Just $ Left $ RecurrenceEndDateTime end
              }
      -- An event at a time without a DTEND or DURATION ends when it starts.
      let occurrenceWithoutEnd :: DateTime -> Occurrence ()
          occurrenceWithoutEnd start = occurrence start start
      it "replaces an instance on the day of the limit that an override names in a time zone with a transition on the next day" $
        forM_ [28, 29] $ \lastDay ->
          context (show lastDay) $
            occurrencesOf
              (fromGregorian 2026 03 lastDay)
              ( calendarWith
                  [ ["DTSTART;TZID=America/Bogota:20260320T213000", "RRULE:FREQ=DAILY;COUNT=20"],
                    ["RECURRENCE-ID;TZID=Europe/Zurich:20260329T043000", "DTSTART;TZID=America/Bogota:20260328T223000"]
                  ]
              )
              `shouldReturn` S.fromList
                [ occurrenceWithoutEnd (inZone "America/Bogota" (fromGregorian 2026 03 dayOfMonth) (WholeTimeOfDay hour 30 0))
                | dayOfMonth <- [20 .. lastDay],
                  let hour = if dayOfMonth == 28 then 22 else 21
                ]
      let limits = [fromGregorian 2026 02 01, fromGregorian 2026 12 01]
      it "replaces an RDATE after the limit that an override names in another time zone" $
        forM_ limits $ \lim ->
          context (show lim) $
            occurrencesOf
              lim
              ( calendarWith
                  [ ["DTSTART:20260101T100000Z", "RDATE:20260701T100000Z"],
                    ["RECURRENCE-ID;TZID=Europe/Zurich:20260701T120000", "DTSTART:20260701T150000Z"]
                  ]
              )
              `shouldReturn` S.fromList
                [ occurrenceWithoutEnd (inUTC (fromGregorian 2026 01 01) (WholeTimeOfDay 10 0 0)),
                  occurrenceWithoutEnd (inUTC (fromGregorian 2026 07 01) (WholeTimeOfDay 15 0 0))
                ]
      it "excludes an RDATE after the limit that an EXDATE names in another time zone" $
        forM_ limits $ \lim ->
          context (show lim) $
            occurrencesOf
              lim
              (calendarWith [["DTSTART:20260101T100000Z", "RDATE:20260701T100000Z", "EXDATE;TZID=Europe/Zurich:20260701T120000"]])
              `shouldReturn` S.singleton (occurrenceWithoutEnd (inUTC (fromGregorian 2026 01 01) (WholeTimeOfDay 10 0 0)))
      it "ends an instance that spans a transition after the limit after its exact duration" $
        -- The clock goes from 02:00 to 03:00 on the 29th.
        forM_ [28, 29] $ \limitDay ->
          context (show limitDay) $
            occurrencesOf
              (fromGregorian 2026 03 limitDay)
              ( calendarWith
                  [ [ "DTSTART;TZID=Europe/Zurich:20260327T230000",
                      "DTEND;TZID=Europe/Zurich:20260328T050000",
                      "RRULE:FREQ=DAILY;COUNT=2"
                    ]
                  ]
              )
              `shouldReturn` S.fromList
                [ occurrence
                    (inZone "Europe/Zurich" (fromGregorian 2026 03 27) (WholeTimeOfDay 23 0 0))
                    (inZone "Europe/Zurich" (fromGregorian 2026 03 28) (WholeTimeOfDay 5 0 0)),
                  occurrence
                    (inZone "Europe/Zurich" (fromGregorian 2026 03 28) (WholeTimeOfDay 23 0 0))
                    (inZone "Europe/Zurich" (fromGregorian 2026 03 29) (WholeTimeOfDay 6 0 0))
                ]
      it "reschedules an RDATE after the limit by a THISANDFUTURE override in another time zone" $
        -- The override moves the instance at 10:00 in UTC two hours later.
        forM_ limits $ \lim ->
          context (show lim) $
            occurrencesOf
              lim
              ( calendarWith
                  [ ["DTSTART:20260101T100000Z", "RDATE:20260701T100000Z,20260801T100000Z"],
                    ["RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=Europe/Zurich:20260701T120000", "DTSTART;TZID=Europe/Zurich:20260701T140000"]
                  ]
              )
              `shouldReturn` S.fromList
                [ occurrenceWithoutEnd (inUTC (fromGregorian 2026 01 01) (WholeTimeOfDay 10 0 0)),
                  occurrenceWithoutEnd (inZone "Europe/Zurich" (fromGregorian 2026 07 01) (WholeTimeOfDay 14 0 0)),
                  occurrenceWithoutEnd (inUTC (fromGregorian 2026 08 01) (WholeTimeOfDay 12 0 0))
                ]
      it "generates every instance up to the limit for an UNTIL long after it" $
        -- 23:30 on the 29th is after the transition on that day.
        occurrencesOf
          (fromGregorian 2026 03 29)
          (calendarWith [["DTSTART;TZID=Europe/Zurich:20260327T233000", "RRULE:FREQ=DAILY;UNTIL=99991231T235959Z"]])
          `shouldReturn` S.fromList
            [ occurrenceWithoutEnd (inZone "Europe/Zurich" (fromGregorian 2026 03 dayOfMonth) (WholeTimeOfDay 23 30 0))
            | dayOfMonth <- [27 .. 29]
            ]
      it "excludes an RDATE thousands of years after the limit that an EXDATE names in another time zone" $
        occurrencesOf
          (fromGregorian 2026 02 01)
          (calendarWith [["DTSTART:20260101T100000Z", "RDATE:99980701T100000Z", "EXDATE;TZID=Europe/Zurich:99980701T120000"]])
          `shouldReturn` S.singleton (occurrenceWithoutEnd (inUTC (fromGregorian 2026 01 01) (WholeTimeOfDay 10 0 0)))
      it "ends an instance of thousands of years after an exact time or a number of local days" $ do
        let manyDays = 100000000000
        let start = fromGregorian 2026 07 01
        -- The start is at 10:00 in UTC, and the last transition that a
        -- DATE-TIME can express is to standard time, in which 12:00 is 11:00
        -- in UTC.
        let durations =
              [ ("P100000000000D", manyDays, 11),
                ("P100000000000W", 7 * manyDays, 11),
                ("P100000000000DT2H", manyDays, 13),
                ("P1DT2400000000000H", manyDays + 1, 10),
                ("PT2400000000000H", manyDays, 10)
              ]
        forM_ durations $ \(duration, days, endHour) ->
          forM_ [fromGregorian 2026 05 01, fromGregorian 2026 12 01] $ \lim ->
            context (show (duration, lim)) $ do
              calendar <-
                shouldConformStrict $
                  parseVCalendar $
                    calendarWith
                      [ ["DTSTART;TZID=Europe/Zurich:20260701T120000", "DURATION:PT1H", "RRULE:FREQ=DAILY;COUNT=2"],
                        ["RECURRENCE-ID;RANGE=THISANDFUTURE;TZID=Europe/Zurich:20260701T120000", "DTSTART;TZID=Europe/Zurich:20260701T120000", T.append "DURATION:" duration]
                      ]
              resolveds <-
                shouldConformStrict $
                  runCalendarR lim calendar $ do
                    occurrences <- allOccurrences <$> recurEvents (fromGregorian 2026 12 01) (calendarEvents calendar)
                    mapM (fmap void . resolveOccurrence) (S.toList occurrences)
              S.fromList resolveds
                `shouldBe` S.fromList
                  [ Resolved
                      { resolvedComponent = (),
                        resolvedStart = Just $ TimestampUTCTime $ WholeUTCTime (addDays offset start) (10 * 3600),
                        resolvedEnd = Just $ TimestampUTCTime $ WholeUTCTime (addDays (offset + days) start) (endHour * 3600)
                      }
                  | offset <- [0, 1]
                  ]
      it "resolves an occurrence after the limit" $ do
        calendar <- shouldConformStrict $ parseVCalendar $ calendarWith [["DTSTART;TZID=Europe/Zurich:20260101T100000"]]
        forM_ limits $ \lim ->
          context (show lim) $
            shouldConformStrict
              ( runCalendarR lim calendar $
                  resolveOccurrence $
                    occurrence
                      (inZone "Europe/Zurich" (fromGregorian 2026 07 01) (WholeTimeOfDay 12 0 0))
                      (inZone "Europe/Zurich" (fromGregorian 2026 11 01) (WholeTimeOfDay 12 0 0))
              )
              `shouldReturn` Resolved
                { resolvedComponent = (),
                  resolvedStart = Just $ TimestampUTCTime $ WholeUTCTime (fromGregorian 2026 07 01) (10 * 3600),
                  resolvedEnd = Just $ TimestampUTCTime $ WholeUTCTime (fromGregorian 2026 11 01) (11 * 3600)
                }
    -- [check:tag RecurrenceFixableErrorIdentifierDuplicate] Make sure that this still reaches the error.
    it "reports two overrides that name the same instance at the same SEQUENCE" $
      fixableErrorsOf
        limit
        ( calendarWithEvents
            [ ["UID:test", "DTSTART:20200101T000000Z", "RRULE:FREQ=DAILY;COUNT=3"],
              ["UID:test", "RECURRENCE-ID:20200102T000000Z", "DTSTART:20200102T120000Z"],
              ["UID:test", "RECURRENCE-ID:20200102T000000Z", "DTSTART:20200102T180000Z"]
            ]
        )
        `shouldReturn` [ RecurrenceFixableErrorIdentifierDuplicate
                           (UID "test")
                           (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2020 01 02) 0)))
                       ]
    -- [check:tag RecurrenceFixableErrorMultipleSeries] Make sure that this still reaches the error.
    it "expands and reports two components of one UID that both leave out the RECURRENCE-ID" $ do
      let day month dayOfMonth = DateTimeStartDate $ Date $ fromGregorian 2020 month dayOfMonth
      let series start =
            (makeEvent (UID "test") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0)))
              { eventDateTimeStart = Just start,
                eventRecurrenceRules = S.singleton $ (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Right (Count 2))}
              }
      case runConformLenient $ runRWithoutZones $ recurEvents limit [series (day 01 01), series (day 03 01)] of
        Left err -> expectationFailure $ show err
        Right (occurrences, notes) -> do
          map occurrenceStart (S.toList (allOccurrences occurrences)) `shouldMatchList` map Just [day 01 01, day 01 02, day 03 01, day 03 02]
          notesFixableErrors notes `shouldBe` [RecurrenceFixableErrorMultipleSeries (UID "test")]
    it "matches a RECURRENCE-ID at second 59 with an instance at second 60 in a time zone that the calendar does not define" $ do
      let at :: WholeTimeOfDay -> DateTime
          at timeOfDay = DateTimeZoned "Missing" $ WholeLocalTime (fromGregorian 2020 01 01) timeOfDay
      let event = makeEvent (UID "test") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
      let series = event {eventDateTimeStart = Just $ DateTimeStartDateTime $ at (WholeTimeOfDay 10 59 60)}
      let override =
            event
              { eventDateTimeStart = Just $ DateTimeStartDateTime $ at (WholeTimeOfDay 15 0 0),
                eventRecurrenceIdentifier = Just $ RecurrenceIdentifierDateTime Nothing $ at (WholeTimeOfDay 10 59 59)
              }
      occurrences <- shouldConformStrict $ runRWithoutZones $ recurEvents limit [series, override]
      map occurrenceStart (S.toList (allOccurrences occurrences)) `shouldBe` [eventDateTimeStart override]
  describe "recurTodos" $
    it "leaves the later instances as they are for a THISANDFUTURE override with a DURATION but no DTSTART" $ do
      -- [RFC 10051 section 11.1](https://datatracker.ietf.org/doc/html/rfc10051#section-11.1)
      --
      -- @
      -- Note: This allows a "VTODO" calendar component to only have a
      -- "DURATION" property.
      -- @
      --
      -- Such an override does not say where its own instance is, so there is
      -- no difference to reschedule the later instances by.
      calendar <-
        shouldConformStrict $
          parseVCalendar $
            T.intercalate "\r\n" $
              concat
                [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                  [ "BEGIN:VTODO",
                    "DTSTAMP:20200101T000000Z",
                    "UID:test",
                    "DTSTART:20200101T090000Z",
                    "DURATION:PT1H",
                    "RRULE:FREQ=DAILY;COUNT=3",
                    "SUMMARY:Series",
                    "END:VTODO"
                  ],
                  [ "BEGIN:VTODO",
                    "DTSTAMP:20200101T000000Z",
                    "UID:test",
                    "RECURRENCE-ID;RANGE=THISANDFUTURE:20200102T090000Z",
                    "DURATION:PT2H",
                    "SUMMARY:Longer",
                    "END:VTODO"
                  ],
                  ["END:VCALENDAR", ""]
                ]
      occurrences <-
        shouldConformStrict $
          runCalendarR limit calendar $
            M.map (S.map (fmap todoSummary)) <$> recurTodos limit (calendarTodos calendar)
      occurrences
        `shouldBe` M.singleton
          (UID "test")
          ( S.fromList
              [ Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 01) (9 * 3600),
                    occurrenceEnd = Just $ Right $ DurationTime $ DurTime SignPositive 1 0 0
                  },
                Occurrence
                  { occurrenceComponent = Just "Longer",
                    occurrenceStart = Nothing,
                    occurrenceEnd = Just $ Right $ DurationTime $ DurTime SignPositive 2 0 0
                  },
                Occurrence
                  { occurrenceComponent = Just "Series",
                    occurrenceStart = Just $ DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 03) (9 * 3600),
                    occurrenceEnd = Just $ Right $ DurationTime $ DurTime SignPositive 1 0 0
                  }
              ]
          )
  describe "resolveOccurrence" $
    it "gives neither a start nor an end to a to-do with only a DURATION" $ do
      let occurrence =
            Occurrence
              { occurrenceComponent = (),
                occurrenceStart = Nothing,
                occurrenceEnd = Just $ Right $ DurationTime $ DurTime SignPositive 1 0 0
              }
      resolved <- shouldConformStrict $ runRWithoutZones $ resolveOccurrence occurrence
      resolved
        `shouldBe` Resolved
          { resolvedComponent = (),
            resolvedStart = Nothing,
            resolvedEnd = Nothing
          }
  describe "dayInSeries" $ do
    let floating = DateTimeFloating . WholeLocalTime (fromGregorian 2020 01 15)
    let zoned tzid = DateTimeZoned tzid . WholeLocalTime (fromGregorian 2020 01 15)
    let inUTC = DateTimeUTC . WholeUTCTime (fromGregorian 2020 01 15)
    let noon = WholeTimeOfDay 12 0 0
    let dayOf seriesStart start = shouldConformStrict $ runRWithoutZones $ dayInSeries seriesStart start
    it "needs no definition of a time zone that both starts are in" $
      dayOf (DateTimeStartDateTime (zoned "Missing" noon)) (DateTimeStartDateTime (zoned "Missing" noon))
        `shouldReturn` Just (fromGregorian 2020 01 15)
    it "finds no day for a start that no rule of the series can generate" $ do
      let date = DateTimeStartDate (Date (fromGregorian 2020 01 15))
      let incomparable =
            [ (date, DateTimeStartDateTime (inUTC 0)),
              (DateTimeStartDateTime (inUTC 0), date),
              (DateTimeStartDateTime (floating noon), DateTimeStartDateTime (inUTC 0)),
              (DateTimeStartDateTime (inUTC 0), DateTimeStartDateTime (floating noon)),
              (DateTimeStartDateTime (zoned "Missing" noon), DateTimeStartDateTime (floating noon)),
              (DateTimeStartDateTime (zoned "Missing" noon), DateTimeStartDateTime (inUTC 0)),
              (DateTimeStartDateTime (inUTC 0), DateTimeStartDateTime (zoned "Missing" noon)),
              (DateTimeStartDateTime (zoned "Missing" noon), DateTimeStartDateTime (zoned "Elsewhere" noon))
            ]
      forM_ incomparable $ \(seriesStart, start) ->
        context (show (seriesStart, start)) $ dayOf seriesStart start `shouldReturn` Nothing
  describe "sameNominalDuration" $ do
    let days sign day hour = DurationDate $ DurDate sign day hour 0 0
    let time hour minute = DurationTime $ DurTime SignPositive hour minute 0
    let weeks = DurationWeek . DurWeek SignPositive
    it "considers every duration the same as itself" $
      forAllValid $
        \duration -> sameNominalDuration duration duration `shouldBe` True
    it "considers two ways to write a duration the same" $ do
      sameNominalDuration (weeks 1) (days SignPositive 7 0) `shouldBe` True
      sameNominalDuration (time 0 60) (time 1 0) `shouldBe` True
      sameNominalDuration (days SignPositive 0 2) (time 2 0) `shouldBe` True
    it "tells days from hours" $ do
      sameNominalDuration (days SignPositive 1 0) (time 24 0) `shouldBe` False
      sameNominalDuration (weeks 1) (time 168 0) `shouldBe` False
      sameNominalDuration (days SignPositive 1 24) (days SignPositive 2 0) `shouldBe` False
    it "tells durations with the same days apart" $ do
      sameNominalDuration (time 1 0) (time 2 0) `shouldBe` False
      sameNominalDuration (days SignPositive 1 1) (days SignPositive 1 2) `shouldBe` False
      sameNominalDuration (days SignPositive 1 0) (days SignNegative 1 0) `shouldBe` False
  describe "occurrenceSeconds" $ do
    let secondsOf start end =
          shouldConformStrict $
            runRWithoutZones $
              occurrenceSeconds
                Occurrence
                  { occurrenceComponent = (),
                    occurrenceStart = start,
                    occurrenceEnd = end
                  }
    let date = Date . fromGregorian 2020 01
    let floating hour = DateTimeFloating $ WholeLocalTime (fromGregorian 2020 01 15) (WholeTimeOfDay hour 0 0)
    let inUTC = DateTimeUTC . WholeUTCTime (fromGregorian 2020 01 15)
    let startDateTime = Just . DateTimeStartDateTime
    let endDateTime = Just . Left . RecurrenceEndDateTime
    it "counts the seconds of whole days" $
      secondsOf (Just (DateTimeStartDate (date 15))) (Just (Left (RecurrenceEndDate (date 17)))) `shouldReturn` Just 172800
    it "counts the seconds between floating times" $
      secondsOf (startDateTime (floating 10)) (endDateTime (floating 12)) `shouldReturn` Just 7200
    it "counts the seconds between times in UTC" $
      secondsOf (startDateTime (inUTC 100)) (endDateTime (inUTC 250)) `shouldReturn` Just 150
    it "gives no number without a start, without an end, or for different value types" $ do
      secondsOf Nothing (endDateTime (inUTC 250)) `shouldReturn` Nothing
      secondsOf (startDateTime (inUTC 100)) Nothing `shouldReturn` Nothing
      secondsOf (startDateTime (inUTC 100)) (endDateTime (floating 12)) `shouldReturn` Nothing
  describe "rescheduleThisAndFuture" $
    it "refuses an override with an end of another value type than its start" $ do
      let dateTimeStart day = DateTimeStartDateTime $ DateTimeUTC $ WholeUTCTime (fromGregorian 2020 01 day) 36000
      let end = RecurrenceEndDate $ Date $ fromGregorian 2020 01 03
      let original day =
            Occurrence
              { occurrenceComponent = (),
                occurrenceStart = Just $ dateTimeStart day,
                occurrenceEnd = Nothing
              }
      let override =
            Recurring
              { recurringComponent = (),
                recurringUID = UID "test",
                recurringSequenceNumber = SequenceNumber 0,
                recurringRecurrenceIdentifier = Nothing,
                recurringStart = Just $ dateTimeStart 2,
                recurringEnd = Just $ Left end,
                recurringRecurrence =
                  Recurrence
                    { recurrenceExceptionDateTimes = S.empty,
                      recurrenceRecurrenceDateTimes = S.empty,
                      recurrenceRecurrenceRules = S.empty
                    }
              }
      runConformLenient (runRWithoutZones (rescheduleThisAndFuture [original 2] (dateTimeStart 2) override (original 3)))
        `shouldBe` Left (RecurrenceErrorStartEndMismatch (dateTimeStart 2) end)
  describe "lastOverrideUpTo" $ do
    let dayKey = InstanceKeyMoment . TimestampDay . fromGregorian 2020 01
    let utcTime = WholeUTCTime . fromGregorian 2020 01
    let utcKey day = InstanceKeyMoment . TimestampUTCTime . utcTime day
    let utcStart day = DateTimeStartDateTime . DateTimeUTC . utcTime day
    let floatingStart day = DateTimeStartDateTime $ DateTimeFloating $ WholeLocalTime (fromGregorian 2020 01 day) (WholeTimeOfDay 10 0 0)
    let dayStart = DateTimeStartDate . Date . fromGregorian 2020 01
    let ofDays = M.fromList [(dayKey 2, (dayStart 2, "second" :: String)), (dayKey 4, (dayStart 4, "fourth"))]
    it "finds the last override of a day for an instance in UTC" $ do
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofDays (utcKey 1 36000) (utcStart 1 36000))) `shouldReturn` Nothing
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofDays (utcKey 3 36000) (utcStart 3 36000))) `shouldReturn` Just "second"
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofDays (utcKey 5 36000) (utcStart 5 36000))) `shouldReturn` Just "fourth"
    it "finds the last override of a day for a floating instance" $ do
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofDays (InstanceKeyAsWritten (floatingStart 1)) (floatingStart 1))) `shouldReturn` Nothing
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofDays (InstanceKeyAsWritten (floatingStart 3)) (floatingStart 3))) `shouldReturn` Just "second"
    it "finds the override of a day for an instance at the start of that day" $
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofDays (utcKey 2 0) (utcStart 2 0))) `shouldReturn` Just "second"
    it "finds the last override of a day for an instance of a whole day" $
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofDays (dayKey 3) (dayStart 3))) `shouldReturn` Just "second"
    it "finds the last override of a time by the time" $ do
      let ofTimes = M.fromList [(utcKey 2 36000, (utcStart 2 36000, "second" :: String)), (utcKey 4 36000, (utcStart 4 36000, "fourth"))]
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofTimes (utcKey 4 35999) (utcStart 4 35999))) `shouldReturn` Just "second"
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofTimes (utcKey 4 36000) (utcStart 4 36000))) `shouldReturn` Just "fourth"
    -- Parsing never gives both kinds of overrides in one series.
    it "finds a floating override before one in UTC" $ do
      let ofBoth = M.fromList [(InstanceKeyAsWritten (floatingStart 2), (floatingStart 2, "floating" :: String)), (utcKey 3 36000, (utcStart 3 36000, "UTC"))]
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofBoth (utcKey 4 36000) (utcStart 4 36000))) `shouldReturn` Just "floating"
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofBoth (InstanceKeyAsWritten (floatingStart 4)) (floatingStart 4))) `shouldReturn` Just "floating"
    it "finds no override of a time for an instance of a whole day" $ do
      let ofTimes = M.fromList [(utcKey 2 36000, (utcStart 2 36000, "UTC" :: String)), (InstanceKeyAsWritten (floatingStart 2), (floatingStart 2, "floating"))]
      shouldConformStrict (runRWithoutZones (fmap (snd . snd) <$> lastOverrideUpTo ofTimes (dayKey 4) (dayStart 4))) `shouldReturn` Nothing
  describe "shiftDateTimeStart" $ do
    it "moves any date-time by the days between two dates" $
      forAllValid $ \named ->
        forAll (choose (-1000, 1000)) $ \days ->
          forAllValid $ \dateTime -> do
            shifted <-
              shouldConformStrict $
                runRWithoutZones $
                  shiftDateTimeStart
                    (DateTimeStartDate named)
                    (DateTimeStartDate (dateAddDays days named))
                    (DateTimeStartDateTime dateTime)
            moved <- shouldConformStrict $ runRWithoutZones $ addCalendarDays days dateTime
            shifted `shouldBe` DateTimeStartDateTime moved
    -- [check:tag RecurrenceErrorThisAndFutureMismatch] Make sure that this still reaches the error.
    it "refuses starts of different value types" $ do
      let date = DateTimeStartDate (Date (fromGregorian 2020 01 05))
      let dateTime day = DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2020 01 day) 36000))
      runConformLenient (runRWithoutZones (shiftDateTimeStart (dateTime 2) date (dateTime 3)))
        `shouldBe` Left (RecurrenceErrorThisAndFutureMismatch (dateTime 2) date (dateTime 3))
      runConformLenient (runRWithoutZones (shiftDateTimeStart date (dateTime 2) (dateTime 6)))
        `shouldBe` Left (RecurrenceErrorThisAndFutureMismatch date (dateTime 2) (dateTime 6))
  describe "addCalendarDays" $ do
    let localTime d hour minute = WholeLocalTime (fromGregorian 2007 03 d) . WholeTimeOfDay hour minute
    it "keeps the time of day, in either direction" $ do
      shouldConformStrict (runRWithoutZones (addCalendarDays 2 (DateTimeFloating (localTime 10 10 30 15)))) `shouldReturn` DateTimeFloating (localTime 12 10 30 15)
      shouldConformStrict (runRWithoutZones (addCalendarDays (-2) (DateTimeUTC (WholeUTCTime (fromGregorian 2007 03 10) 36000))))
        `shouldReturn` DateTimeUTC (WholeUTCTime (fromGregorian 2007 03 08) 36000)
    it "gives the other day no leap second" $ do
      shouldConformStrict (runRWithoutZones (addCalendarDays 1 (DateTimeFloating (localTime 10 23 59 60)))) `shouldReturn` DateTimeFloating (localTime 11 23 59 59)
      shouldConformStrict (runRWithoutZones (addCalendarDays 1 (DateTimeUTC (WholeUTCTime (fromGregorian 2007 03 10) 86400))))
        `shouldReturn` DateTimeUTC (WholeUTCTime (fromGregorian 2007 03 11) 86399)
    it "leaves a date-time as it is written when there are no days to move by" $ do
      let leapSecond = DateTimeUTC (WholeUTCTime (fromGregorian 2007 03 10) 86400)
      shouldConformStrict (runRWithoutZones (addCalendarDays 0 leapSecond)) `shouldReturn` leapSecond
    it "counts from the local time that a skipped one refers to" $ do
      calendar <- do
        contents <- TE.decodeUtf8 <$> SB.readFile "test_resources/calendar/this-and-future-all-day-moved.ics"
        shouldConform $ parseVCalendar contents
      moved <-
        shouldConform $
          runCalendarR limit calendar $
            addCalendarDays 1 (DateTimeZoned "America/New_York" (localTime 11 2 30 0))
      moved `shouldBe` DateTimeZoned "America/New_York" (localTime 12 3 30 0)
  describe "recurRecurrenceRules" $ do
    let start = DateTimeStartDate (Date (fromGregorian 2020 01 01))
    -- [check:tag RecurrenceFixableErrorMultipleRecurrenceRules] Make sure that this still reaches the error.
    it "reports multiple recurrence rules" $ do
      let ruleWithCount frequency count = (makeRecurrenceRule frequency) {recurrenceRuleUntilCount = Just (Right (Count count))}
      let rules = S.fromList [ruleWithCount FrequencyDaily 2, ruleWithCount FrequencyWeekly 3]
      fmap (notesFixableErrors . snd) (runConformLenient (runRWithoutZones (recurRecurrenceRules () limit start Nothing rules)))
        `shouldBe` Right [RecurrenceFixableErrorMultipleRecurrenceRules rules]
    -- [check:tag RecurrenceFixableErrorByDayNumeric] Make sure that this still reaches the error.
    it "reports a numbered week day in a weekly rule" $ do
      let byDay = ByDaySpecific 2 Monday
      let rule =
            (makeRecurrenceRule FrequencyWeekly)
              { recurrenceRuleUntilCount = Just (Right (Count 2)),
                recurrenceRuleByDay = S.singleton byDay
              }
      fmap (notesFixableErrors . snd) (runConformLenient (runRWithoutZones (recurRecurrenceRules () limit start Nothing (S.singleton rule))))
        `shouldBe` Right [RecurrenceFixableErrorByDayNumeric byDay]
  describe "computeNewEnd" $
    -- [check:tag RecurrenceErrorStartEndMismatch] Make sure that this still reaches the error.
    it "refuses an end of another value type than the start" $ do
      let start = DateTimeStartDate (Date (fromGregorian 2020 01 01))
      let end = RecurrenceEndDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2020 01 02) 36000))
      runConformLenient (runRWithoutZones (computeNewEnd start end start))
        `shouldBe` Left (RecurrenceErrorStartEndMismatch start end)
  describe "dateTimeExactDuration" $ do
    it "gives no seconds from any date-time to itself, without its time zone" $
      forAllValid $ \dateTime ->
        shouldConformStrict (runRWithoutZones (dateTimeExactDuration dateTime dateTime)) `shouldReturn` 0
    -- [check:tag RecurrenceErrorExactDurationMismatch] Make sure that this still reaches the error.
    it "refuses a floating time beside a UTC time" $ do
      let start = DateTimeUTC (WholeUTCTime (fromGregorian 2020 01 01) 36000)
      let end = DateTimeFloating (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 0 0))
      runConformLenient (runRWithoutZones (dateTimeExactDuration start end))
        `shouldBe` Left (RecurrenceErrorExactDurationMismatch start end)
  describe "addExactDuration" $
    it "leaves any date-time as it is written when there are no seconds to move by" $
      forAllValid $ \dateTime ->
        shouldConformStrict (runRWithoutZones (addExactDuration 0 dateTime)) `shouldReturn` dateTime
  describe "resolveLocalTimeR" $
    -- [check:tag RecurrenceErrorTimeZoneNotFound] Make sure that this still reaches the error.
    it "refuses a time zone that is not in the context" $
      runConformLenient (runRWithoutZones (resolveLocalTimeR "Nowhere" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 0 0))))
        `shouldBe` Left (RecurrenceErrorTimeZoneNotFound "Nowhere")

  describe "runCalendarR" $
    it "supplies the VTIMEZONE that a quoted TZID refers to" $ do
      calendar <-
        shouldConform $
          parseVCalendar $
            T.intercalate "\r\n" $
              concat
                [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                  [ "BEGIN:VTIMEZONE",
                    "TZID:Test/PlusOne",
                    "BEGIN:STANDARD",
                    "DTSTART:19700101T000000",
                    "TZOFFSETFROM:+0100",
                    "TZOFFSETTO:+0100",
                    "TZNAME:P1",
                    "END:STANDARD",
                    "END:VTIMEZONE"
                  ],
                  [ "BEGIN:VEVENT",
                    "DTSTAMP:20200101T000000Z",
                    "UID:quoted",
                    "DTSTART;TZID=\"Test/PlusOne\":20200101T010000",
                    "END:VEVENT"
                  ],
                  ["END:VCALENDAR", ""]
                ]
      starts <-
        shouldConform $
          runCalendarR limit calendar $ do
            recurrence <- recurCalendar limit calendar
            traverse
              (fmap (S.fromList . map resolvedStart) . mapM resolveOccurrence . S.toList)
              (calendarRecurrenceEvents recurrence)
      starts `shouldBe` M.singleton (UID "quoted") (S.singleton (Just (TimestampUTCTime (WholeUTCTime (fromGregorian 2020 01 01) 0))))
  describe "recurCalendar" $
    it "recurs the events, to-dos and journals of one UID as three recurrence sets" $ do
      -- [section 3.8.4.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.4.4)
      --
      -- @
      -- The full range of calendar components specified by a
      -- recurrence set is referenced by referring to just the "UID"
      -- property value corresponding to the calendar component.
      -- @
      --
      -- A UID names a recurrence set within one kind of component, so the same
      -- UID on a VEVENT, a VTODO and a VJOURNAL is three recurrence sets and
      -- not one.
      --
      -- The starts are zoned and resolved afterwards, which is what shows that
      -- 'runCalendarR' supplied the time zone that the calendar defines: 01:00
      -- at +0100 is midnight UTC.
      calendar <-
        shouldConform $
          parseVCalendar $
            T.intercalate "\r\n" $
              concat
                [ ["BEGIN:VCALENDAR", "PRODID:test", "VERSION:2.0"],
                  [ "BEGIN:VTIMEZONE",
                    "TZID:Test/PlusOne",
                    "BEGIN:STANDARD",
                    "DTSTART:19700101T000000",
                    "TZOFFSETFROM:+0100",
                    "TZOFFSETTO:+0100",
                    "TZNAME:P1",
                    "END:STANDARD",
                    "END:VTIMEZONE"
                  ],
                  [ "BEGIN:VEVENT",
                    "DTSTAMP:20200101T000000Z",
                    "UID:shared",
                    "DTSTART;TZID=Test/PlusOne:20200101T010000",
                    "RRULE:FREQ=DAILY;COUNT=2",
                    "END:VEVENT"
                  ],
                  [ "BEGIN:VTODO",
                    "DTSTAMP:20200101T000000Z",
                    "UID:shared",
                    "DTSTART;TZID=Test/PlusOne:20200201T010000",
                    "RRULE:FREQ=DAILY;COUNT=2",
                    "END:VTODO"
                  ],
                  [ "BEGIN:VJOURNAL",
                    "DTSTAMP:20200101T000000Z",
                    "UID:shared",
                    "DTSTART;TZID=Test/PlusOne:20200301T010000",
                    "RRULE:FREQ=DAILY;COUNT=2",
                    "END:VJOURNAL"
                  ],
                  ["END:VCALENDAR", ""]
                ]
      starts <-
        shouldConform $
          runCalendarR limit calendar $ do
            recurrence <- recurCalendar limit calendar
            let resolveStarts :: Set (Occurrence component) -> R (Set (Maybe Timestamp))
                resolveStarts occurrences =
                  S.fromList . map resolvedStart <$> mapM resolveOccurrence (S.toList occurrences)
            events <- traverse resolveStarts (calendarRecurrenceEvents recurrence)
            todos <- traverse resolveStarts (calendarRecurrenceTodos recurrence)
            journals <- traverse resolveStarts (calendarRecurrenceJournals recurrence)
            pure (events, todos, journals)
      let midnightUTC :: Integer -> Int -> Int -> Maybe Timestamp
          midnightUTC y m d = Just $ TimestampUTCTime $ WholeUTCTime (fromGregorian y m d) 0
      starts
        `shouldBe` ( M.singleton (UID "shared") (S.fromList [midnightUTC 2020 01 01, midnightUTC 2020 01 02]),
                     M.singleton (UID "shared") (S.fromList [midnightUTC 2020 02 01, midnightUTC 2020 02 02]),
                     M.singleton (UID "shared") (S.fromList [midnightUTC 2020 03 01, midnightUTC 2020 03 02])
                   )

  -- A VTODO ends at its DUE where a VEVENT ends at its DTEND, and the two
  -- properties agree on their value type and on what recurrence does with
  -- them, so an occurrence carries whichever of them the component spelled as
  -- one 'RecurrenceEnd'.  The golden format writes that back out as a DTEND
  -- line whatever the component called it.
  let eventDir = [reldir|test_resources/event|]
  scenarioDir eventDir $ \rf -> do
    let eventFile = eventDir </> rf
    when (fileExtension eventFile == Just ".ics") $ do
      it "recurs this file correctly" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile eventFile)
        event <- shouldConform $ parseComponentFromText contents
        goldenFile <- replaceExtension ".occ" eventFile
        pure $ pureGoldenEventRecurrenceFile goldenFile limit event
  let todoDir = [reldir|test_resources/todo|]
  scenarioDir todoDir $ \rf -> do
    let todoFile = todoDir </> rf
    when (fileExtension todoFile == Just ".ics") $ do
      it "recurs this file correctly" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile todoFile)
        todo <- shouldConform $ parseComponentFromText contents
        goldenFile <- replaceExtension ".occ" todoFile
        pure $
          goldenOccurrenceFile goldenFile $
            shouldConform $
              runRWithoutZones (expandRecurring limit (todoRecurring todo))

  -- A VJOURNAL has no property for the end of an instance at all, so its
  -- occurrences never have one and the golden writes an empty line where the
  -- end would go.
  let journalDir = [reldir|test_resources/journal|]
  scenarioDir journalDir $ \rf -> do
    let journalFile = journalDir </> rf
    when (fileExtension journalFile == Just ".ics") $ do
      it "recurs this file correctly" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile journalFile)
        journal <- shouldConform $ parseComponentFromText contents
        goldenFile <- replaceExtension ".occ" journalFile
        pure $
          goldenOccurrenceFile goldenFile $
            shouldConform $
              runRWithoutZones (expandRecurring limit (journalRecurring journal))

  -- Events that a conforming implementation must refuse to recur, and what
  -- recurring them anyway produces.
  --
  -- 'scenarioDir' does not recur into subdirectories, so these are not also
  -- picked up by the block above, which requires recurring without any fixable
  -- error at all.
  let eventFixableDir = [reldir|test_resources/event/fixable|]
  scenarioDir eventFixableDir $ \rf -> do
    let eventFile = eventFixableDir </> rf
    when (fileExtension eventFile == Just ".ics") $ do
      it "cannot recur this event without fixing something" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile eventFile)
        event <- shouldConform $ parseComponentFromText contents
        let recurring = eventRecurring (event :: Event)
        -- 'runConform' fixes nothing, so it halts on the first fixable error.
        -- The warning type here is 'Void', so this and 'runConformStrict'
        -- cannot disagree.
        errorFile <- replaceExtension ".error" eventFile
        case runConform $ runRWithoutZones $ expandRecurring limit recurring of
          Left err -> pure $ pureGoldenStringFile (fromRelFile errorFile) (ppShow err)
          Right (occurrences, _) ->
            expectationFailure $
              unlines
                [ "Should have needed fixing but recurred cleanly into:",
                  ppShow (S.toList occurrences)
                ]

      it "recurs this event leniently" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile eventFile)
        event <- shouldConform $ parseComponentFromText contents
        let recurring = eventRecurring (event :: Event)
        goldenFile <- replaceExtension ".occ" eventFile
        pure $
          goldenOccurrenceFile goldenFile $
            shouldConformLenient $
              runRWithoutZones $
                expandRecurring limit recurring

  let calendarDir = [reldir|test_resources/calendar|]
  scenarioDir calendarDir $ \rf -> do
    let eventFile = calendarDir </> rf
    when (fileExtension eventFile == Just ".ics") $ do
      it "recurs this file correctly" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile eventFile)
        cal <- shouldConform $ parseVCalendar contents
        goldenFile <- replaceExtension ".occ" eventFile
        pure $ pureGoldenCalendarRecurrenceFile goldenFile limit cal
      it "resolves this file correctly" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile eventFile)
        calendar <- shouldConform $ parseVCalendar contents
        resolvedEvents <- shouldConform $ do
          runCalendarR limit calendar $ do
            occurrences <- allOccurrences <$> recurEvents limit (calendarEvents calendar)
            S.fromList <$> mapM resolveOccurrence (S.toList occurrences)
        goldenFile <- replaceExtension ".res" eventFile
        pure $ goldenResolvedFile goldenFile $ pure resolvedEvents

  -- Calendars that a conforming implementation must refuse to recur, and what
  -- recurring them anyway produces.
  --
  -- These are the fixable errors that only a group of components sharing a UID
  -- can have, so unlike test_resources/event/fixable they need a whole
  -- calendar rather than a single component.
  --
  -- 'scenarioDir' does not recur into subdirectories, so these are not also
  -- picked up by the block above, which requires recurring without any fixable
  -- error at all.
  let calendarFixableDir = [reldir|test_resources/calendar/fixable|]
  scenarioDir calendarFixableDir $ \rf -> do
    let calendarFile = calendarFixableDir </> rf
    when (fileExtension calendarFile == Just ".ics") $ do
      it "cannot recur this calendar without fixing something" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile calendarFile)
        calendar <- shouldConform $ parseVCalendar contents
        -- 'runConform' fixes nothing, so it halts on the first fixable error.
        -- The warning type here is 'Void', so this and 'runConformStrict'
        -- cannot disagree.
        case runConform $ runCalendarR limit calendar $ recurEvents limit (calendarEvents calendar) of
          Left _ -> pure ()
          Right (occurrences, _) ->
            expectationFailure $
              unlines
                [ "Should have needed fixing but recurred cleanly into:",
                  ppShow (M.toList (M.map S.toList occurrences))
                ]

      it "recurs this calendar leniently" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile calendarFile)
        calendar <- shouldConform $ parseVCalendar contents
        goldenFile <- replaceExtension ".occ" calendarFile
        pure $
          goldenOccurrenceFile goldenFile $
            shouldConformLenient $
              runCalendarR limit calendar $
                allOccurrences <$> recurEvents limit (calendarEvents calendar)

  let calendarTodosDir = [reldir|test_resources/calendar/todos|]
  scenarioDir calendarTodosDir $ \rf -> do
    let calendarFile = calendarTodosDir </> rf
    when (fileExtension calendarFile == Just ".ics") $ do
      it "recurs the to-dos of this calendar correctly" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile calendarFile)
        calendar <- shouldConform $ parseVCalendar contents
        goldenFile <- replaceExtension ".occ" calendarFile
        pure $
          goldenOccurrenceFile goldenFile $
            shouldConform $
              runCalendarR limit calendar $
                allOccurrences <$> recurTodos limit (calendarTodos calendar)
      it "resolves the to-dos of this calendar correctly" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile calendarFile)
        calendar <- shouldConform $ parseVCalendar contents
        resolvedTodos <- shouldConform $
          runCalendarR limit calendar $ do
            occurrences <- allOccurrences <$> recurTodos limit (calendarTodos calendar)
            S.fromList <$> mapM resolveOccurrence (S.toList occurrences)
        goldenFile <- replaceExtension ".res" calendarFile
        pure $ goldenResolvedFile goldenFile $ pure resolvedTodos

  let calendarJournalsDir = [reldir|test_resources/calendar/journals|]
  scenarioDir calendarJournalsDir $ \rf -> do
    let calendarFile = calendarJournalsDir </> rf
    when (fileExtension calendarFile == Just ".ics") $
      it "recurs the journal entries of this calendar correctly" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile calendarFile)
        calendar <- shouldConform $ parseVCalendar contents
        goldenFile <- replaceExtension ".occ" calendarFile
        pure $
          goldenOccurrenceFile goldenFile $
            shouldConform $
              runCalendarR limit calendar $
                allOccurrences <$> recurJournals limit (calendarJournals calendar)

  let calendarErrorDir = [reldir|test_resources/calendar/error|]
  scenarioDir calendarErrorDir $ \rf -> do
    let calendarFile = calendarErrorDir </> rf
    when (fileExtension calendarFile == Just ".ics") $
      it "cannot recur this calendar at all" $ do
        contents <- TE.decodeUtf8 <$> SB.readFile (fromRelFile calendarFile)
        calendar <- shouldConform $ parseVCalendar contents
        errorFile <- replaceExtension ".error" calendarFile
        err <- case runConformLenient $ runCalendarR limit calendar $ recurEvents limit (calendarEvents calendar) of
          Left err -> pure err
          Right (occurrences, _) ->
            expectationFailure $
              unlines
                [ "Should have failed but recurred into:",
                  ppShow (M.toList (M.map S.toList occurrences))
                ]
        pure $ pureGoldenStringFile (fromRelFile errorFile) (ppShow err)
