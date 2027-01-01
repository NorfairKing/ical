{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.FreeBusySpec (spec) where

import Conformance.TestUtils
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import qualified Data.Text.Encoding as TE
import Data.Time (fromGregorian)
import ICal
import ICal.Component.Gen
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "FreeBusy" $ do
    genValidSpec @FreeBusy
    componentSpec @FreeBusy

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
            freebusyDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 10 15) (5 * 3600)))),
            freebusyDateTimeEnd = Just (DateTimeEndDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 10 16) (5 * 3600))))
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
            freebusyDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1998 03 13) (14 * 3600 + 17 * 60 + 11)))),
            freebusyDateTimeEnd = Just (DateTimeEndDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1998 04 10) (14 * 3600 + 17 * 60 + 11)))),
            freebusyFreeBusyIntervals =
              S.fromList
                [ makeFreeBusyIntervals (UTCPeriodStartEnd (WholeUTCTime (fromGregorian 1998 03 14) (23 * 3600 + 30 * 60)) (WholeUTCTime (fromGregorian 1998 03 15) (30 * 60)) :| []),
                  makeFreeBusyIntervals (UTCPeriodStartEnd (WholeUTCTime (fromGregorian 1998 03 16) (15 * 3600 + 30 * 60)) (WholeUTCTime (fromGregorian 1998 03 16) (16 * 3600 + 30 * 60)) :| []),
                  makeFreeBusyIntervals (UTCPeriodStartEnd (WholeUTCTime (fromGregorian 1998 03 18) (3 * 3600)) (WholeUTCTime (fromGregorian 1998 03 18) (4 * 3600)) :| [])
                ],
            freebusyURL = Just (URL "http://www.example.com/calendar/busytime/jsmith.ifb")
          }

  componentScenarioDir @FreeBusy [reldir|test_resources/free-busy|]
