{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.FreeBusySpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Monad (forM_)
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text.Encoding as TE
import Data.Time (fromGregorian)
import ICal
import ICal.Component.FreeBusy (freeBusyTimeInWritableYearsP)
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "FreeBusy" $ do
    genValidSpec @FreeBusy
    componentSpec @FreeBusy

    it "reads a time with a TZID as if it were in UTC when its calendar is not known" $ do
      let zoned = DateTimeZoned "Europe/Zurich" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00))
      let ut = WholeUTCTime (fromGregorian 2020 01 01) 36000
      let freeBusy = makeFreeBusy (UID "a") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
      let component = componentB freeBusy
      let zonedComponent =
            component
              { componentProperties =
                  M.insert "DTSTART" (propertyB (DateTimeStartDateTime zoned) :| []) (componentProperties component)
              }
      runConformLenient (componentP zonedComponent)
        `shouldBe` Right
          ( freeBusy {freebusyDateTimeStart = Just ut},
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorFreeBusyTimeNotUTC "DTSTART" (Right zoned) ut],
                notesWarnings = []
              }
          )

    it "reads a floating end as if it were in UTC when the TZID of the start has no VTIMEZONE" $ do
      let zonedStart = DateTimeZoned "Nowhere" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00))
      let floatingEnd = DateTimeFloating (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00))
      let start = WholeUTCTime (fromGregorian 2020 01 01) 36000
      let end = WholeUTCTime (fromGregorian 2020 01 01) 39600
      let freeBusy = makeFreeBusy (UID "a") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
      let component = componentB freeBusy
      let zonedComponent =
            component
              { componentProperties =
                  M.insert "DTSTART" (propertyB (DateTimeStartDateTime zonedStart) :| []) $
                    M.insert "DTEND" (propertyB (DateTimeEndDateTime floatingEnd) :| []) $
                      componentProperties component
              }
      runConformLenient (vFreeBusyP (CalendarTimeZones []) zonedComponent)
        `shouldBe` Right
          ( freeBusy
              { freebusyDateTimeStart = Just start,
                freebusyDateTimeEnd = Just end
              },
            Notes
              { notesFixableErrors =
                  [ CalendarParseFixableErrorFreeBusyTimeNotUTC "DTSTART" (Right zonedStart) start,
                    CalendarParseFixableErrorFreeBusyTimeNotUTC "DTEND" (Right floatingEnd) end
                  ],
                notesWarnings = []
              }
          )

    it "reads a floating start as if it were in UTC when the TZID of the end has no VTIMEZONE" $ do
      let floatingStart = DateTimeFloating (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00))
      let zonedEnd = DateTimeZoned "Nowhere" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00))
      let start = WholeUTCTime (fromGregorian 2020 01 01) 36000
      let end = WholeUTCTime (fromGregorian 2020 01 01) 39600
      let freeBusy = makeFreeBusy (UID "a") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
      let component = componentB freeBusy
      let zonedComponent =
            component
              { componentProperties =
                  M.insert "DTSTART" (propertyB (DateTimeStartDateTime floatingStart) :| []) $
                    M.insert "DTEND" (propertyB (DateTimeEndDateTime zonedEnd) :| []) $
                      componentProperties component
              }
      runConformLenient (vFreeBusyP (CalendarTimeZones []) zonedComponent)
        `shouldBe` Right
          ( freeBusy
              { freebusyDateTimeStart = Just start,
                freebusyDateTimeEnd = Just end
              },
            Notes
              { notesFixableErrors =
                  [ CalendarParseFixableErrorFreeBusyTimeNotUTC "DTSTART" (Right floatingStart) start,
                    CalendarParseFixableErrorFreeBusyTimeNotUTC "DTEND" (Right zonedEnd) end
                  ],
                notesWarnings = []
              }
          )

    it "converts each time by its own time zone when both have a VTIMEZONE" $ do
      let zonedStart = DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00))
      let zonedEnd = DateTimeZoned "America/Chicago" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00))
      let start = WholeUTCTime (fromGregorian 2020 01 01) 54000
      let end = WholeUTCTime (fromGregorian 2020 01 01) 61200
      let freeBusy = makeFreeBusy (UID "a") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
      let component = componentB freeBusy
      let zonedComponent =
            component
              { componentProperties =
                  M.insert "DTSTART" (propertyB (DateTimeStartDateTime zonedStart) :| []) $
                    M.insert "DTEND" (propertyB (DateTimeEndDateTime zonedEnd) :| []) $
                      componentProperties component
              }
      let timeZones =
            CalendarTimeZones
              [ (TimeZoneIdentifier "America/New_York", [UTCOffset (-18000)]),
                (TimeZoneIdentifier "America/Chicago", [UTCOffset (-21600)])
              ]
      runConformLenient (vFreeBusyP timeZones zonedComponent)
        `shouldBe` Right
          ( freeBusy
              { freebusyDateTimeStart = Just start,
                freebusyDateTimeEnd = Just end
              },
            Notes
              { notesFixableErrors =
                  [ CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess "DTSTART" (UTCOffset (-18000)) zonedStart start,
                    CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess "DTEND" (UTCOffset (-21600)) zonedEnd end
                  ],
                notesWarnings = []
              }
          )

    it "leaves a start in UTC alone when the end is in a time zone" $ do
      let zonedEnd = DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00))
      let start = WholeUTCTime (fromGregorian 2020 01 01) 36000
      let end = WholeUTCTime (fromGregorian 2020 01 01) 57600
      let freeBusy =
            (makeFreeBusy (UID "a") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0)))
              { freebusyDateTimeStart = Just start
              }
      let component = componentB freeBusy
      let zonedComponent =
            component
              { componentProperties =
                  M.insert "DTEND" (propertyB (DateTimeEndDateTime zonedEnd) :| []) (componentProperties component)
              }
      let timeZones = CalendarTimeZones [(TimeZoneIdentifier "America/New_York", [UTCOffset (-18000)])]
      runConformLenient (vFreeBusyP timeZones zonedComponent)
        `shouldBe` Right
          ( freeBusy {freebusyDateTimeEnd = Just end},
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess "DTEND" (UTCOffset (-18000)) zonedEnd end],
                notesWarnings = []
              }
          )

    it "omits a floating end that is not later than the start in the time zone of the start" $ do
      let lt = WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00)
      let zoned = DateTimeZoned "America/New_York" lt
      let start = WholeUTCTime (fromGregorian 2020 01 01) 50400
      let freeBusy = makeFreeBusy (UID "a") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0))
      let component = componentB freeBusy
      let zonedComponent =
            component
              { componentProperties =
                  M.insert "DTSTART" (propertyB (DateTimeStartDateTime zoned) :| []) $
                    M.insert "DTEND" (propertyB (DateTimeEndDateTime (DateTimeFloating lt)) :| []) $
                      componentProperties component
              }
      let timeZones = CalendarTimeZones [(TimeZoneIdentifier "America/New_York", [UTCOffset (-18000), UTCOffset (-14400)])]
      runConformLenient (vFreeBusyP timeZones zonedComponent)
        `shouldBe` Right
          ( freeBusy {freebusyDateTimeStart = Just start},
            Notes
              { notesFixableErrors =
                  [ CalendarParseFixableErrorFreeBusyFloatingTimeInTimeZoneGuess "DTEND" lt "America/New_York",
                    CalendarParseFixableErrorEndNotLaterOmitted "DTEND" (DateTimeStartDateTime zoned) (Right zoned),
                    CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess "DTSTART" (UTCOffset (-14400)) zoned start
                  ],
                notesWarnings = []
              }
          )

    it "omits an end that turns out not to be later than the start once both are in UTC" $ do
      let floatingEnd = DateTimeFloating (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00))
      let end = WholeUTCTime (fromGregorian 2020 01 01) 36000
      let later = WholeUTCTime (fromGregorian 2020 01 01) 43200
      forM_ [later, end] $ \start -> do
        let freeBusy =
              (makeFreeBusy (UID "a") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 01 01) 0)))
                { freebusyDateTimeStart = Just start
                }
        let component = componentB freeBusy
        let floatingComponent =
              component
                { componentProperties =
                    M.insert "DTEND" (propertyB (DateTimeEndDateTime floatingEnd) :| []) (componentProperties component)
                }
        runConformLenient (componentP floatingComponent)
          `shouldBe` Right
            ( freeBusy,
              Notes
                { notesFixableErrors =
                    [ CalendarParseFixableErrorFreeBusyTimeNotUTC "DTEND" (Right floatingEnd) end,
                      CalendarParseFixableErrorEndNotLaterOmitted "DTEND" (DateTimeStartDateTime (DateTimeUTC start)) (Right (DateTimeUTC end))
                    ],
                  notesWarnings = []
                }
            )

    it "gives the widest time window, as far as it can be written, whichever offsets the VTIMEZONE has" $
      forAllValid $ \timeZone ->
        forAllValid $ \freeBusy ->
          forAllValid $ \start ->
            forAllValid $ \end -> do
              let tzid = TimeZoneIdentifierParam (ParamValueQuoted (unTimeZoneIdentifier (timeZoneId timeZone)))
              let component = componentB (freeBusy :: FreeBusy)
              let offsets = timeZoneUTCOffsets timeZone
              let timeZones = CalendarTimeZones [(timeZoneId timeZone, offsets)]
              let clamp time
                    | isValid time = time
                    | otherwise = max (WholeUTCTime (fromGregorian 0 01 01) 0) (min (WholeUTCTime (fromGregorian 9999 12 31) 86399) time)
              let widestStart = clamp $ minimum $ map (\offset -> utcOffsetLocalTimeToUTC offset start) offsets
              let widestEnd = clamp $ maximum $ map (\offset -> utcOffsetLocalTimeToUTC offset end) offsets
              forM_
                [ (DateTimeZoned tzid start, DateTimeZoned tzid end),
                  (DateTimeZoned tzid start, DateTimeFloating end),
                  (DateTimeFloating start, DateTimeZoned tzid end),
                  (DateTimeZoned tzid start, DateTimeZoned "Nowhere" end),
                  (DateTimeZoned "Nowhere" start, DateTimeZoned tzid end)
                ]
                $ \(writtenStart, writtenEnd) -> do
                  let zonedComponent =
                        component
                          { componentProperties =
                              M.insert "DTSTART" (propertyB (DateTimeStartDateTime writtenStart) :| []) $
                                M.insert "DTEND" (propertyB (DateTimeEndDateTime writtenEnd) :| []) $
                                  componentProperties component
                          }
                  parsed <- shouldConformLenient $ vFreeBusyP timeZones zonedComponent
                  shouldBeValid parsed
                  parsed
                    `shouldBe` freeBusy
                      { freebusyDateTimeStart = Just widestStart,
                        freebusyDateTimeEnd =
                          if end > start && widestEnd > widestStart
                            then Just widestEnd
                            else Nothing
                      }

  describe "freeBusyTimeInWritableYearsP" $ do
    it "leaves a valid time alone" $
      forAllValid $ \ut ->
        runConformLenient (freeBusyTimeInWritableYearsP "DTEND" ut)
          `shouldBe` Right
            ( ut,
              Notes
                { notesFixableErrors = [],
                  notesWarnings = []
                }
            )

    it "leaves the first and the last day that can be written alone" $
      forM_ [WholeUTCTime (fromGregorian 0 01 01) 1, WholeUTCTime (fromGregorian 9999 12 31) 1] $ \ut ->
        runConformLenient (freeBusyTimeInWritableYearsP "DTEND" ut)
          `shouldBe` Right
            ( ut,
              Notes
                { notesFixableErrors = [],
                  notesWarnings = []
                }
            )

    it "gives the first time that can be written for an earlier one" $ do
      let early = WholeUTCTime (fromGregorian (-1) 12 31) 82800
      let first = WholeUTCTime (fromGregorian 0 01 01) 0
      runConformLenient (freeBusyTimeInWritableYearsP "DTSTART" early)
        `shouldBe` Right
          ( first,
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorFreeBusyTimeOutsideWritableYears "DTSTART" early first],
                notesWarnings = []
              }
          )

    it "gives the last time that can be written for a later one" $ do
      let late = WholeUTCTime (fromGregorian 10000 01 01) 3600
      let final = WholeUTCTime (fromGregorian 9999 12 31) 86399
      runConformLenient (freeBusyTimeInWritableYearsP "DTEND" late)
        `shouldBe` Right
          ( final,
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorFreeBusyTimeOutsideWritableYears "DTEND" late final],
                notesWarnings = []
              }
          )

  describe "examples of section 3.6.4" $ do
    -- [section 3.6.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.4)
    --
    -- @
    -- Example:  The following is an example of a "VFREEBUSY" calendar
    --    component used to request free or busy time information:
    --
    --     BEGIN:VFREEBUSY
    --     UID:19970901T082949Z-FA43EF@example.com
    --     ORGANIZER:mailto:jane_doe@example.com
    --     ATTENDEE:mailto:john_public@example.com
    --     DTSTART:19971015T050000Z
    --     DTEND:19971016T050000Z
    --     DTSTAMP:19970901T083000Z
    --     END:VFREEBUSY
    -- @
    it "parses a request for free or busy time" $ do
      contents <- SB.readFile "test_resources/free-busy/spec-3.6.4-1"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeFreeBusy (UID "19970901T082949Z-FA43EF@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 09 01) (8 * 3600 + 30 * 60))))
          { freebusyOrganizer = Just (makeOrganizer "mailto:jane_doe@example.com"),
            freebusyAttendees = S.singleton (makeBareAttendee "mailto:john_public@example.com"),
            freebusyDateTimeStart = Just (WholeUTCTime (fromGregorian 1997 10 15) (5 * 3600)),
            freebusyDateTimeEnd = Just (WholeUTCTime (fromGregorian 1997 10 16) (5 * 3600))
          }

    -- [section 3.6.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.4)
    --
    -- @
    -- The following is an example of a "VFREEBUSY" calendar component
    -- used to reply to the request with busy time information:
    --
    --  BEGIN:VFREEBUSY
    --  UID:19970901T095957Z-76A912@example.com
    --  ORGANIZER:mailto:jane_doe@example.com
    --  ATTENDEE:mailto:john_public@example.com
    --  DTSTAMP:19970901T100000Z
    --  FREEBUSY:19971015T050000Z/PT8H30M,
    --   19971015T160000Z/PT5H30M,19971015T223000Z/PT6H30M
    --  URL:http://example.com/pub/busy/jpublic-01.ifb
    --  COMMENT:This iCalendar file contains busy time information for
    --    the next three months.
    --  END:VFREEBUSY
    -- @
    it "parses a reply with busy time" $ do
      contents <- SB.readFile "test_resources/free-busy/spec-3.6.4-2"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeFreeBusy (UID "19970901T095957Z-76A912@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 09 01) (10 * 3600))))
          { freebusyOrganizer = Just (makeOrganizer "mailto:jane_doe@example.com"),
            freebusyAttendees = S.singleton (makeBareAttendee "mailto:john_public@example.com"),
            freebusyFreeBusyIntervals =
              S.singleton
                ( makeFreeBusyIntervals
                    ( UTCPeriodStartDuration
                        (WholeUTCTime (fromGregorian 1997 10 15) (5 * 3600))
                        ( DurationTime
                            ( DurTime
                                { durTimeSign = SignPositive,
                                  durTimeHour = 8,
                                  durTimeMinute = 30,
                                  durTimeSecond = 0
                                }
                            )
                        )
                        :| [ UTCPeriodStartDuration
                               (WholeUTCTime (fromGregorian 1997 10 15) (16 * 3600))
                               ( DurationTime
                                   ( DurTime
                                       { durTimeSign = SignPositive,
                                         durTimeHour = 5,
                                         durTimeMinute = 30,
                                         durTimeSecond = 0
                                       }
                                   )
                               ),
                             UTCPeriodStartDuration
                               (WholeUTCTime (fromGregorian 1997 10 15) (22 * 3600 + 30 * 60))
                               ( DurationTime
                                   ( DurTime
                                       { durTimeSign = SignPositive,
                                         durTimeHour = 6,
                                         durTimeMinute = 30,
                                         durTimeSecond = 0
                                       }
                                   )
                               )
                           ]
                    )
                ),
            freebusyURL = Just (URL "http://example.com/pub/busy/jpublic-01.ifb"),
            freebusyComments = S.singleton "This iCalendar file contains busy time information for the next three months."
          }

    -- [section 3.6.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.4)
    --
    -- @
    -- The following is an example of a "VFREEBUSY" calendar component
    -- used to publish busy time information:
    --
    --  BEGIN:VFREEBUSY
    --  UID:19970901T115957Z-76A912@example.com
    --  DTSTAMP:19970901T120000Z
    --  ORGANIZER:jsmith@example.com
    --  DTSTART:19980313T141711Z
    --  DTEND:19980410T141711Z
    --  FREEBUSY:19980314T233000Z/19980315T003000Z
    --  FREEBUSY:19980316T153000Z/19980316T163000Z
    --  FREEBUSY:19980318T030000Z/19980318T040000Z
    --  URL:http://www.example.com/calendar/busytime/jsmith.ifb
    --  END:VFREEBUSY
    -- @
    --
    -- [Erratum 1916](https://www.rfc-editor.org/errata/eid1916)
    --
    -- @
    -- It should say:
    --
    -- BEGIN:VFREEBUSY
    -- UID:19970901T115957Z-76A912@example.com
    -- DTSTAMP:19970901T120000Z
    -- ORGANIZER:mailto:jsmith@example.com
    --           ^^^^^^^
    -- @
    it "parses published busy time" $ do
      contents <- SB.readFile "test_resources/free-busy/spec-3.6.4-3"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` (makeFreeBusy (UID "19970901T115957Z-76A912@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 09 01) (12 * 3600))))
          { freebusyOrganizer = Just (makeOrganizer "mailto:jsmith@example.com"),
            freebusyDateTimeStart = Just (WholeUTCTime (fromGregorian 1998 03 13) (14 * 3600 + 17 * 60 + 11)),
            freebusyDateTimeEnd = Just (WholeUTCTime (fromGregorian 1998 04 10) (14 * 3600 + 17 * 60 + 11)),
            freebusyFreeBusyIntervals =
              S.fromList
                [ makeFreeBusyIntervals (UTCPeriodStartEnd (WholeUTCTime (fromGregorian 1998 03 14) (23 * 3600 + 30 * 60)) (WholeUTCTime (fromGregorian 1998 03 15) (30 * 60)) :| []),
                  makeFreeBusyIntervals (UTCPeriodStartEnd (WholeUTCTime (fromGregorian 1998 03 16) (15 * 3600 + 30 * 60)) (WholeUTCTime (fromGregorian 1998 03 16) (16 * 3600 + 30 * 60)) :| []),
                  makeFreeBusyIntervals (UTCPeriodStartEnd (WholeUTCTime (fromGregorian 1998 03 18) (3 * 3600)) (WholeUTCTime (fromGregorian 1998 03 18) (4 * 3600)) :| [])
                ],
            freebusyURL = Just (URL "http://www.example.com/calendar/busytime/jsmith.ifb")
          }

  componentScenarioDir @FreeBusy [reldir|test_resources/free-busy|]
