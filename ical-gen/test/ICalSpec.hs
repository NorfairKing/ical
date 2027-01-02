{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module ICalSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Exception
import Control.Monad
import qualified Data.ByteString as SB
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (UnicodeException (..))
import Data.Time
import ICal
import ICal.Component.Gen ()
import Path
import Test.QuickCheck (elements, forAll, oneof)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  -- From the spec:
  --
  -- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
  --
  -- @
  -- The following is a simple example of an iCalendar object:
  --
  --     BEGIN:VCALENDAR
  --     VERSION:2.0
  --     PRODID:-//hacksw/handcal//NONSGML v1.0//EN
  --     BEGIN:VEVENT
  --     UID:19970610T172345Z-AF23B2@example.com
  --     DTSTAMP:19970610T172345Z
  --     DTSTART:19970714T170000Z
  --     DTEND:19970715T040000Z
  --     SUMMARY:Bastille Day Party
  --     END:VEVENT
  --     END:VCALENDAR
  -- @
  let readExample = SB.readFile "test_resources/calendar/valid/spec-3.4.ics"
  let expectedICal =
        NE.singleton
          (makeCalendar (ProductIdentifier "-//hacksw/handcal//NONSGML v1.0//EN"))
            { calendarEvents =
                [ ( makeEvent
                      (UID "19970610T172345Z-AF23B2@example.com")
                      ( DateTimeStamp
                          ( wholeLocalTimeToUTC
                              utc
                              ( WholeLocalTime
                                  (fromGregorian 1997 06 10)
                                  (WholeTimeOfDay 17 23 45)
                              )
                          )
                      )
                  )
                    { eventDateTimeStart =
                        Just
                          ( DateTimeStartDateTime
                              ( DateTimeUTC
                                  ( wholeLocalTimeToUTC
                                      utc
                                      ( WholeLocalTime
                                          (fromGregorian 1997 07 14)
                                          (WholeTimeOfDay 17 00 00)
                                      )
                                  )
                              )
                          ),
                      eventSummary =
                        Just $
                          Summary
                            { summaryContents = "Bastille Day Party",
                              summaryAlternateTextRepresentation = Nothing,
                              summaryLanguage = Nothing
                            },
                      eventDateTimeEndDuration =
                        Just
                          ( Left
                              ( DateTimeEndDateTime
                                  ( DateTimeUTC
                                      ( wholeLocalTimeToUTC
                                          utc
                                          ( WholeLocalTime
                                              (fromGregorian 1997 07 15)
                                              (WholeTimeOfDay 04 00 00)
                                          )
                                      )
                                  )
                              )
                          )
                    }
                ]
            }
  it "renders this example from the spec correctly" $ do
    actual <- shouldConformStrict $ parseICalendar (renderICalendar expectedICal)
    expected <- readExample >>= shouldConformStrict . parseICalendarByteString
    actual `shouldBe` expected

  it "parses this example from the spec correctly" $ do
    iCalendar <- readExample >>= shouldConformStrict . parseICalendarByteString
    iCalendar `shouldBe` expectedICal

  describe "examples from section 4" $ do
    -- [section 4](https://datatracker.ietf.org/doc/html/rfc5545#section-4)
    --
    -- @
    -- The following examples are provided as an informational source of
    -- illustrative iCalendar objects consistent with this content type.
    --
    -- The following example specifies a three-day conference that begins at
    -- 2:30 P.M. UTC, September 18, 1996 and ends at 10:00 P.M. UTC,
    -- September 20, 1996.
    --
    --     BEGIN:VCALENDAR
    --     PRODID:-//xyz Corp//NONSGML PDA Calendar Version 1.0//EN
    --     VERSION:2.0
    --     BEGIN:VEVENT
    --     DTSTAMP:19960704T120000Z
    --     UID:uid1@example.com
    --     ORGANIZER:mailto:jsmith@example.com
    --     DTSTART:19960918T143000Z
    --     DTEND:19960920T220000Z
    --     STATUS:CONFIRMED
    --     CATEGORIES:CONFERENCE
    --     SUMMARY:Networld+Interop Conference
    --     DESCRIPTION:Networld+Interop Conference
    --       and Exhibit\nAtlanta World Congress Center\n
    --      Atlanta\, Georgia
    --     END:VEVENT
    --     END:VCALENDAR
    -- @
    it "parses example 1" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-1.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      calendars
        `shouldBe` NE.singleton
          (makeCalendar (ProductIdentifier "-//xyz Corp//NONSGML PDA Calendar Version 1.0//EN"))
            { calendarEvents =
                [ (makeEvent (UID "uid1@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1996 07 04) (12 * 3600))))
                    { eventOrganizer = Just (makeOrganizer "mailto:jsmith@example.com"),
                      eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1996 09 18) (14 * 3600 + 30 * 60)))),
                      eventDateTimeEndDuration = Just (Left (DateTimeEndDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1996 09 20) (22 * 3600))))),
                      eventStatus = Just EventStatusConfirmed,
                      eventCategories = S.singleton (makeCategories ("CONFERENCE" :| [])),
                      eventSummary = Just "Networld+Interop Conference",
                      eventDescription = Just "Networld+Interop Conference and Exhibit\nAtlanta World Congress Center\nAtlanta, Georgia"
                    }
                ]
            }

    -- [section 4](https://datatracker.ietf.org/doc/html/rfc5545#section-4)
    --
    -- @
    -- The following example specifies a group-scheduled meeting that begins
    -- at 8:30 AM EST on March 12, 1998 and ends at 9:30 AM EST on March 12,
    -- 1998.  The "Organizer" has scheduled the meeting with one or more
    -- calendar users in a group.  A time zone specification for Eastern
    -- United States has been specified.
    --
    --     BEGIN:VCALENDAR
    --     PRODID:-//RDU Software//NONSGML HandCal//EN
    --     VERSION:2.0
    --     BEGIN:VTIMEZONE
    --     TZID:America/New_York
    --     BEGIN:STANDARD
    --     DTSTART:19981025T020000
    --     TZOFFSETFROM:-0400
    --     TZOFFSETTO:-0500
    --     TZNAME:EST
    --     END:STANDARD
    --     BEGIN:DAYLIGHT
    --     DTSTART:19990404T020000
    --     TZOFFSETFROM:-0500
    --     TZOFFSETTO:-0400
    --     TZNAME:EDT
    --     END:DAYLIGHT
    --     END:VTIMEZONE
    --     BEGIN:VEVENT
    --     DTSTAMP:19980309T231000Z
    --     UID:guid-1.example.com
    --     ORGANIZER:mailto:mrbig@example.com
    --     ATTENDEE;RSVP=TRUE;ROLE=REQ-PARTICIPANT;CUTYPE=GROUP:
    --      mailto:employee-A@example.com
    --     DESCRIPTION:Project XYZ Review Meeting
    --     CATEGORIES:MEETING
    --     CLASS:PUBLIC
    --     CREATED:19980309T130000Z
    --     SUMMARY:XYZ Project Review
    --     DTSTART;TZID=America/New_York:19980312T083000
    --     DTEND;TZID=America/New_York:19980312T093000
    --     LOCATION:1CP Conference Room 4350
    --     END:VEVENT
    --     END:VCALENDAR
    -- @
    --
    -- [Erratum 3740](https://www.rfc-editor.org/errata/eid3740)
    --
    -- @
    -- It should say:
    --
    --        BEGIN:VTIMEZONE
    --        TZID:America/New_York
    --        BEGIN:STANDARD
    --        DTSTART:19671029T020000
    --        RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU;UNTIL=20061029T060000Z
    --        TZOFFSETFROM:-0400
    --        TZOFFSETTO:-0500
    --        TZNAME:EST
    --        END:STANDARD
    --        BEGIN:DAYLIGHT
    --        DTSTART:19870405T020000
    --        RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=1SU;UNTIL=20060402T070000Z
    --        TZOFFSETFROM:-0500
    --        TZOFFSETTO:-0400
    --        TZNAME:EDT
    --        END:DAYLIGHT
    --        END:VTIMEZONE
    -- @
    it "parses example 2" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-2.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      calendars
        `shouldBe` NE.singleton
          (makeCalendar (ProductIdentifier "-//RDU Software//NONSGML HandCal//EN"))
            { calendarTimeZones =
                [ makeTimeZone
                    (TimeZoneIdentifier "America/New_York")
                    ( S.fromList
                        [ TimeZoneObservanceStandard $
                            Standard $
                              (makeObservance (WholeLocalTime (fromGregorian 1967 10 29) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-14400))) (TimeZoneOffsetTo (UTCOffset (-18000))))
                                { observanceRecurrenceRules =
                                    S.singleton
                                      (makeRecurrenceRule FrequencyYearly)
                                        { recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 2006 10 29) (6 * 3600)))),
                                          recurrenceRuleByMonth = S.singleton (ByMonth MonthOctober),
                                          recurrenceRuleByDay = S.singleton (ByDaySpecific (-1) Sunday)
                                        },
                                  observanceTimeZoneName = S.singleton "EST"
                                },
                          TimeZoneObservanceDaylight $
                            Daylight $
                              (makeObservance (WholeLocalTime (fromGregorian 1987 04 05) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                { observanceRecurrenceRules =
                                    S.singleton
                                      (makeRecurrenceRule FrequencyYearly)
                                        { recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 2006 04 02) (7 * 3600)))),
                                          recurrenceRuleByMonth = S.singleton (ByMonth MonthApril),
                                          recurrenceRuleByDay = S.singleton (ByDaySpecific 1 Sunday)
                                        },
                                  observanceTimeZoneName = S.singleton "EDT"
                                }
                        ]
                    )
                ],
              calendarEvents =
                [ (makeEvent (UID "guid-1.example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1998 03 09) (23 * 3600 + 10 * 60))))
                    { eventOrganizer = Just (makeOrganizer "mailto:mrbig@example.com"),
                      eventAttendees =
                        S.singleton $
                          makeEventAttendee
                            (makeAttendee "mailto:employee-A@example.com")
                              { attendeeRSVPExpectation = RSVPExpectationTrue,
                                attendeeParticipationRole = ParticipationRoleRequiredParticipant,
                                attendeeCalendarUserType = CalendarUserTypeGroup
                              },
                      eventDescription = Just "Project XYZ Review Meeting",
                      eventCategories = S.singleton (makeCategories ("MEETING" :| [])),
                      eventClassification = ClassificationPublic,
                      eventCreated = Just (Created (WholeUTCTime (fromGregorian 1998 03 09) (13 * 3600))),
                      eventSummary = Just "XYZ Project Review",
                      eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 1998 03 12) (WholeTimeOfDay 08 30 00)))),
                      eventDateTimeEndDuration = Just (Left (DateTimeEndDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 1998 03 12) (WholeTimeOfDay 09 30 00))))),
                      eventLocation = Just "1CP Conference Room 4350"
                    }
                ]
            }

    -- [section 4](https://datatracker.ietf.org/doc/html/rfc5545#section-4)
    --
    -- @
    -- The following is an example of an iCalendar object passed in a MIME
    -- message with a single body part consisting of a "text/calendar"
    -- Content Type.
    --
    --     TO:jsmith@example.com
    --     FROM:jdoe@example.com
    --     MIME-VERSION:1.0
    --     MESSAGE-ID:<id3@example.com>
    --     CONTENT-TYPE:text/calendar; method="xyz"; component="VEVENT"
    --
    --     BEGIN:VCALENDAR
    --     METHOD:xyz
    --     VERSION:2.0
    --     PRODID:-//ABC Corporation//NONSGML My Product//EN
    --     BEGIN:VEVENT
    --     DTSTAMP:19970324T120000Z
    --     SEQUENCE:0
    --     UID:uid3@example.com
    --     ORGANIZER:mailto:jdoe@example.com
    --     ATTENDEE;RSVP=TRUE:mailto:jsmith@example.com
    --     DTSTART:19970324T123000Z
    --     DTEND:19970324T210000Z
    --     CATEGORIES:MEETING,PROJECT
    --     CLASS:PUBLIC
    --     SUMMARY:Calendaring Interoperability Planning Meeting
    --     DESCRIPTION:Discuss how we can test c&s interoperability\n
    --      using iCalendar and other IETF standards.
    --     LOCATION:LDB Lobby
    --     ATTACH;FMTTYPE=application/postscript:ftp://example.com/pub/
    --      conf/bkgrnd.ps
    --     END:VEVENT
    --     END:VCALENDAR
    -- @
    it "parses example 3" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-3.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      calendars
        `shouldBe` NE.singleton
          (makeCalendar (ProductIdentifier "-//ABC Corporation//NONSGML My Product//EN"))
            { calendarMethod = Just (Method "xyz"),
              calendarEvents =
                [ (makeEvent (UID "uid3@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 03 24) (12 * 3600))))
                    { eventSequenceNumber = SequenceNumber 0,
                      eventOrganizer = Just (makeOrganizer "mailto:jdoe@example.com"),
                      eventAttendees = S.singleton (makeEventAttendee (makeAttendee "mailto:jsmith@example.com") {attendeeRSVPExpectation = RSVPExpectationTrue}),
                      eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 03 24) (12 * 3600 + 30 * 60)))),
                      eventDateTimeEndDuration = Just (Left (DateTimeEndDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 03 24) (21 * 3600))))),
                      eventCategories = S.singleton (makeCategories ("MEETING" :| ["PROJECT"])),
                      eventClassification = ClassificationPublic,
                      eventSummary = Just "Calendaring Interoperability Planning Meeting",
                      eventDescription = Just "Discuss how we can test c&s interoperability\nusing iCalendar and other IETF standards.",
                      eventLocation = Just "LDB Lobby",
                      eventAttachments = S.singleton (AttachmentURI (Just (FormatType (RegName "application") (RegName "postscript"))) "ftp://example.com/pub/conf/bkgrnd.ps")
                    }
                ]
            }

    -- [section 4](https://datatracker.ietf.org/doc/html/rfc5545#section-4)
    --
    -- @
    -- The following is an example of a to-do due on April 15, 1998.  An
    -- audio alarm has been specified to remind the calendar user at noon,
    -- the day before the to-do is expected to be completed and repeat
    -- hourly, four additional times.  The to-do definition has been
    -- modified twice since it was initially created.
    --
    --     BEGIN:VCALENDAR
    --     VERSION:2.0
    --     PRODID:-//ABC Corporation//NONSGML My Product//EN
    --     BEGIN:VTODO
    --     DTSTAMP:19980130T134500Z
    --     SEQUENCE:2
    --     UID:uid4@example.com
    --     ORGANIZER:mailto:unclesam@example.com
    --     ATTENDEE;PARTSTAT=ACCEPTED:mailto:jqpublic@example.com
    --     DUE:19980415T000000
    --     STATUS:NEEDS-ACTION
    --     SUMMARY:Submit Income Taxes
    --     BEGIN:VALARM
    --     ACTION:AUDIO
    --     TRIGGER:19980403T120000Z
    --     ATTACH;FMTTYPE=audio/basic:http://example.com/pub/audio-
    --      files/ssbanner.aud
    --     REPEAT:4
    --     DURATION:PT1H
    --     END:VALARM
    --     END:VTODO
    --     END:VCALENDAR
    -- @
    --
    -- [Erratum 2039](https://www.rfc-editor.org/errata/eid2039)
    --
    -- @
    -- It should say:
    --
    -- BEGIN:VALARM
    -- ACTION:AUDIO
    -- TRIGGER;VALUE=DATE-TIME:19980403T120000Z
    -- ATTACH;FMTTYPE=audio/basic:http://example.com/pub/audio-
    --  files/ssbanner.aud
    -- REPEAT:4
    -- DURATION:PT1H
    -- END:VALARM
    -- @
    it "parses example 4" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-4.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      calendars
        `shouldBe` NE.singleton
          (makeCalendar (ProductIdentifier "-//ABC Corporation//NONSGML My Product//EN"))
            { calendarTodos =
                [ (makeTodo (UID "uid4@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1998 01 30) (13 * 3600 + 45 * 60))))
                    { todoSequenceNumber = SequenceNumber 2,
                      todoOrganizer = Just (makeOrganizer "mailto:unclesam@example.com"),
                      todoAttendees = S.singleton (makeTodoAttendee (makeAttendee "mailto:jqpublic@example.com")) {todoAttendeeParticipationStatus = TodoParticipationStatusAccepted},
                      todoDateTimeDueDuration = Just (Left (DateTimeDueDateTime (DateTimeFloating (WholeLocalTime (fromGregorian 1998 04 15) (WholeTimeOfDay 00 00 00))))),
                      todoStatus = Just TodoStatusNeedsAction,
                      todoSummary = Just "Submit Income Taxes",
                      todoAlarms =
                        [ (makeAudioAlarm (TriggerDateTime (WholeUTCTime (fromGregorian 1998 04 03) (12 * 3600))))
                            { alarmAttachments = S.singleton (AttachmentURI (Just (FormatType (RegName "audio") (RegName "basic"))) "http://example.com/pub/audio-files/ssbanner.aud"),
                              alarmRepeatDuration =
                                Just
                                  ( Repeat 4,
                                    DurationTime
                                      ( DurTime
                                          { durTimeSign = SignPositive,
                                            durTimeHour = 1,
                                            durTimeMinute = 0,
                                            durTimeSecond = 0
                                          }
                                      )
                                  )
                            }
                        ]
                    }
                ]
            }

    -- [section 4](https://datatracker.ietf.org/doc/html/rfc5545#section-4)
    --
    -- @
    -- The following is an example of a journal entry:
    --
    --     BEGIN:VCALENDAR
    --     VERSION:2.0
    --     PRODID:-//ABC Corporation//NONSGML My Product//EN
    --     BEGIN:VJOURNAL
    --     DTSTAMP:19970324T120000Z
    --     UID:uid5@example.com
    --     ORGANIZER:mailto:jsmith@example.com
    --     STATUS:DRAFT
    --     CLASS:PUBLIC
    --     CATEGORIES:Project Report,XYZ,Weekly Meeting
    --     DESCRIPTION:Project xyz Review Meeting Minutes\n
    --      Agenda\n1. Review of project version 1.0 requirements.\n2.
    --       Definition
    --      of project processes.\n3. Review of project schedule.\n
    --      Participants: John Smith\, Jane Doe\, Jim Dandy\n-It was
    --       decided that the requirements need to be signed off by
    --       product marketing.\n-Project processes were accepted.\n
    --      -Project schedule needs to account for scheduled holidays
    --       and employee vacation time. Check with HR for specific
    --       dates.\n-New schedule will be distributed by Friday.\n-
    --      Next weeks meeting is cancelled. No meeting until 3/23.
    --     END:VJOURNAL
    --     END:VCALENDAR
    -- @
    it "parses example 5" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-5.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      calendars
        `shouldBe` NE.singleton
          (makeCalendar (ProductIdentifier "-//ABC Corporation//NONSGML My Product//EN"))
            { calendarJournals =
                [ (makeJournal (UID "uid5@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 03 24) (12 * 3600))))
                    { journalOrganizer = Just (makeOrganizer "mailto:jsmith@example.com"),
                      journalStatus = Just JournalStatusDraft,
                      journalClassification = ClassificationPublic,
                      journalCategories = S.singleton (makeCategories ("Project Report" :| ["XYZ", "Weekly Meeting"])),
                      journalDescriptions = S.singleton "Project xyz Review Meeting Minutes\nAgenda\n1. Review of project version 1.0 requirements.\n2. Definitionof project processes.\n3. Review of project schedule.\nParticipants: John Smith, Jane Doe, Jim Dandy\n-It was decided that the requirements need to be signed off by product marketing.\n-Project processes were accepted.\n-Project schedule needs to account for scheduled holidays and employee vacation time. Check with HR for specific dates.\n-New schedule will be distributed by Friday.\n-Next weeks meeting is cancelled. No meeting until 3/23."
                    }
                ]
            }

    -- [section 4](https://datatracker.ietf.org/doc/html/rfc5545#section-4)
    --
    -- @
    -- The following is an example of published busy time information.  The
    -- iCalendar object might be placed in the network resource
    -- http://www.example.com/calendar/busytime/jsmith.ifb.
    --
    --     BEGIN:VCALENDAR
    --     VERSION:2.0
    --     PRODID:-//RDU Software//NONSGML HandCal//EN
    --     BEGIN:VFREEBUSY
    --     ORGANIZER:mailto:jsmith@example.com
    --     DTSTART:19980313T141711Z
    --     DTEND:19980410T141711Z
    --     FREEBUSY:19980314T233000Z/19980315T003000Z
    --     FREEBUSY:19980316T153000Z/19980316T163000Z
    --     FREEBUSY:19980318T030000Z/19980318T040000Z
    --     URL:http://www.example.com/calendar/busytime/jsmith.ifb
    --     END:VFREEBUSY
    --     END:VCALENDAR
    -- @
    --
    -- [Erratum 4149](https://www.rfc-editor.org/errata/eid4149)
    --
    -- @
    -- It should say:
    --
    -- BEGIN:VCALENDAR
    -- VERSION:2.0
    -- PRODID:-//RDU Software//NONSGML HandCal//EN
    -- BEGIN:VFREEBUSY
    -- UID:19970901T115957Z-76A912@example.com
    -- DTSTAMP:19970901T120000Z
    -- ORGANIZER:mailto:jsmith@example.com
    -- DTSTART:19980313T141711Z
    -- DTEND:19980410T141711Z
    -- @
    --
    -- The test file also has a COMMENT, which says that its UID and DTSTAMP
    -- come from erratum 4149.
    it "parses example 6" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-6.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      calendars
        `shouldBe` NE.singleton
          (makeCalendar (ProductIdentifier "-//RDU Software//NONSGML HandCal//EN"))
            { calendarFreeBusys =
                [ (makeFreeBusy (UID "19970901T115957Z-76A912@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 09 01) (12 * 3600))))
                    { freebusyComments = S.singleton " Note that the above two lines have been added based on erratum 4149",
                      freebusyOrganizer = Just (makeOrganizer "mailto:jsmith@example.com"),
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
                ]
            }

  -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
  --
  -- @
  -- For example, the calendar
  -- component can specify an event, a to-do, a journal entry, time zone
  -- information, free/busy time information, or an alarm.
  -- @
  it "keeps a calendar component of every kind" $ do
    let rendered =
          T.concat
            [ "BEGIN:VCALENDAR\r\n",
              "PRODID:-//Example//EN\r\n",
              "VERSION:2.0\r\n",
              "BEGIN:VTIMEZONE\r\n",
              "TZID:Europe/Zurich\r\n",
              "BEGIN:STANDARD\r\n",
              "DTSTART:19961027T030000\r\n",
              "TZOFFSETFROM:+0200\r\n",
              "TZOFFSETTO:+0100\r\n",
              "END:STANDARD\r\n",
              "END:VTIMEZONE\r\n",
              "BEGIN:VEVENT\r\n",
              "DTSTAMP:19970610T172345Z\r\n",
              "DTSTART:19970611T090000Z\r\n",
              "UID:event@example.com\r\n",
              "BEGIN:VALARM\r\n",
              "ACTION:AUDIO\r\n",
              "TRIGGER;VALUE=DATE-TIME:19970611T080000Z\r\n",
              "END:VALARM\r\n",
              "END:VEVENT\r\n",
              "BEGIN:VTODO\r\n",
              "DTSTAMP:19970610T172345Z\r\n",
              "UID:todo@example.com\r\n",
              "END:VTODO\r\n",
              "BEGIN:VJOURNAL\r\n",
              "DTSTAMP:19970610T172345Z\r\n",
              "UID:journal@example.com\r\n",
              "END:VJOURNAL\r\n",
              "BEGIN:VFREEBUSY\r\n",
              "DTSTAMP:19970610T172345Z\r\n",
              "UID:free-busy@example.com\r\n",
              "END:VFREEBUSY\r\n",
              "END:VCALENDAR\r\n"
            ]
    let stamp = DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))
    let expected =
          NE.singleton
            (makeCalendar (ProductIdentifier "-//Example//EN"))
              { calendarTimeZones =
                  [ makeTimeZone
                      (TimeZoneIdentifier "Europe/Zurich")
                      ( S.singleton
                          ( TimeZoneObservanceStandard
                              ( Standard
                                  ( makeObservance
                                      (WholeLocalTime (fromGregorian 1996 10 27) (WholeTimeOfDay 03 00 00))
                                      (TimeZoneOffsetFrom (UTCOffset 7200))
                                      (TimeZoneOffsetTo (UTCOffset 3600))
                                  )
                              )
                          )
                      )
                  ],
                calendarEvents =
                  [ (makeEvent (UID "event@example.com") stamp)
                      { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 06 11) (9 * 3600)))),
                        eventAlarms = [makeAudioAlarm (TriggerDateTime (WholeUTCTime (fromGregorian 1997 06 11) (8 * 3600)))]
                      }
                  ],
                calendarTodos = [makeTodo (UID "todo@example.com") stamp],
                calendarJournals = [makeJournal (UID "journal@example.com") stamp],
                calendarFreeBusys = [makeFreeBusy (UID "free-busy@example.com") stamp]
              }
    calendars <- shouldConformStrict $ parseICalendar rendered
    calendars `shouldBe` expected
    reparsed <- shouldConformStrict $ parseICalendar (renderICalendar calendars)
    reparsed `shouldBe` expected

  -- [RFC 7986 section 5.10](https://datatracker.ietf.org/doc/html/rfc7986#section-5.10)
  --
  -- @
  -- Multiple properties MAY be used to
  -- specify alternative sets of images with, for example, varying
  -- media subtypes, resolutions, or sizes.
  -- @
  it "keeps alternative images of varying media subtypes" $ do
    let rendered =
          T.concat
            [ "BEGIN:VCALENDAR\r\n",
              "IMAGE;VALUE=URI;FMTTYPE=image/png:https://example.com/party.png\r\n",
              "IMAGE;VALUE=URI;FMTTYPE=image/svg+xml:https://example.com/party.svg\r\n",
              "PRODID:-//Example//EN\r\n",
              "VERSION:2.0\r\n",
              "BEGIN:VEVENT\r\n",
              "DTSTAMP:19970610T172345Z\r\n",
              "DTSTART:19970611T090000Z\r\n",
              "UID:event@example.com\r\n",
              "END:VEVENT\r\n",
              "END:VCALENDAR\r\n"
            ]
    let expected =
          NE.singleton
            (makeCalendar (ProductIdentifier "-//Example//EN"))
              { calendarImages =
                  [ (makeURIImage "https://example.com/party.png") {imageFormatType = Just (FormatType (RegName "image") (RegName "png"))},
                    (makeURIImage "https://example.com/party.svg") {imageFormatType = Just (FormatType (RegName "image") (RegName "svg+xml"))}
                  ],
                calendarEvents =
                  [ (makeEvent (UID "event@example.com") (DateTimeStamp (WholeUTCTime (fromGregorian 1997 06 10) (17 * 3600 + 23 * 60 + 45))))
                      { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1997 06 11) (9 * 3600))))
                      }
                  ]
              }
    calendars <- shouldConformStrict $ parseICalendar rendered
    calendars `shouldBe` expected
    reparsed <- shouldConformStrict $ parseICalendar (renderICalendar calendars)
    reparsed `shouldBe` expected

  -- Tests based on example calendars
  let calendarValidDir = [reldir|test_resources/calendar/valid|]
  scenarioDirRecur calendarValidDir $ \rf -> do
    let relCalFile = calendarValidDir </> rf
    when (fileExtension relCalFile == Just ".ics") $ do
      it "can parse this calendar" $ do
        contents <- SB.readFile $ fromRelFile relCalFile
        ical <- shouldConformStrict $ parseICalendarByteString contents
        shouldBeValid ical
        let rendered = renderICalendarByteString ical
        context (show rendered) $ do
          ical' <- shouldConformStrict $ parseICalendarByteString rendered
          ical' `shouldBe` ical

      it "renders this calendar the same way as before" $ do
        contents <- SB.readFile $ fromRelFile relCalFile
        renderedFile <- replaceExtension ".rendered" relCalFile
        ical <- shouldConformStrict $ parseICalendarByteString contents
        pure $ pureGoldenByteStringFile (fromRelFile renderedFile) (renderICalendarByteString ical)

  let calendarFixableDir = [reldir|test_resources/calendar/fixable|]
  scenarioDirRecur calendarFixableDir $ \rf -> do
    let relCalFile = calendarFixableDir </> rf
    when (fileExtension relCalFile == Just ".ics") $ do
      it "cannot parse this calendar strictly" $ do
        contents <- SB.readFile $ fromRelFile relCalFile
        case runConformStrict $ parseICalendarByteString contents of
          Left _ -> pure ()
          Right ical -> expectationFailure $ unlines ["Should have failed but succeeded in parsing this ical:", ppShow ical]

      it "can parse this calendar leniently and turn it into something valid that can be parsed strictly" $ do
        contents <- SB.readFile $ fromRelFile relCalFile
        ical <- shouldConformLenient $ parseICalendarByteString contents
        shouldBeValid ical
        let rendered = renderICalendarByteString ical
        ical' <- shouldConformStrict $ parseICalendarByteString rendered
        ical' `shouldBe` ical

      it "makes the same fixes to this calendar as before" $ do
        contents <- SB.readFile $ fromRelFile relCalFile
        fixesFile <- replaceExtension ".fixes" relCalFile
        case runConformLenient $ parseICalendarByteString contents of
          Left err -> expectationFailure $ displayException err
          Right (_, Notes fixableErrors warnings) ->
            pure $
              pureGoldenStringFile (fromRelFile fixesFile) $
                unlines $
                  concat [map displayException fixableErrors, map displayException warnings]

      it "turns this calendar into the same calendar as before" $ do
        contents <- SB.readFile $ fromRelFile relCalFile
        fixedFile <- replaceExtension ".fixed" relCalFile
        ical <- shouldConformLenient $ parseICalendarByteString contents
        pure $ pureGoldenByteStringFile (fromRelFile fixedFile) (renderICalendarByteString ical)

  let calendarWarningDir = [reldir|test_resources/calendar/warning|]
  scenarioDirRecur calendarWarningDir $ \rf -> do
    let relCalFile = calendarWarningDir </> rf
    when (fileExtension relCalFile == Just ".ics") $
      it "gives the same warnings about this calendar as before" $ do
        contents <- SB.readFile $ fromRelFile relCalFile
        warningsFile <- replaceExtension ".warnings" relCalFile
        case runConform $ parseICalendarByteString contents of
          Left err -> expectationFailure $ displayException err
          Right (_, warnings) ->
            pure $ pureGoldenStringFile (fromRelFile warningsFile) $ unlines $ map displayException warnings

  let calendarErrorDir = [reldir|test_resources/calendar/error|]
  scenarioDirRecur calendarErrorDir $ \rf -> do
    let relCalFile = calendarErrorDir </> rf
    when (fileExtension relCalFile == Just ".ics") $ do
      it "fails to parse this calendar" $ do
        contents <- SB.readFile $ fromRelFile relCalFile
        err <- case runConform $ parseICalendarByteString contents of
          Left err -> pure $ displayException err
          Right ical -> expectationFailure $ unlines ["Should have failed but succeeded in parsing this ical:", ppShow ical]
        errorFile <- replaceExtension ".error" relCalFile
        pure $ pureGoldenStringFile (fromRelFile errorFile) err

  -- The golden files of these calendars hold the messages of the errors, which
  -- do not name their constructors.
  -- These tests assert the errors themselves, down to the innermost one.
  describe "parseICalendarByteString" $ do
    let fixableCalendars :: [(Path Rel File, [ICalParseFixableError])]
        fixableCalendars =
          [ -- [check:tag ICalParseFixableErrorUnfolding] Make sure that this still reaches the error.
            -- [check:tag UnfoldingFixableErrorNoCRLFAtEnd] Make sure that this still reaches the error.
            ([relfile|without-crlf.ics|], [ICalParseFixableErrorUnfolding UnfoldingFixableErrorNoCRLFAtEnd]),
            -- [check:tag UnfoldingFixableErrorLFOnlyLineEndings] Make sure that this still reaches the error.
            ([relfile|lf-only.ics|], [ICalParseFixableErrorUnfolding UnfoldingFixableErrorLFOnlyLineEndings]),
            ([relfile|folded-inside-a-character.ics|], [ICalParseFixableErrorUnfolding UnfoldingFixableErrorFoldedInsideCharacter]),
            -- [check:tag ICalParseFixableErrorContentLine] Make sure that this still reaches the error.
            -- [check:tag ContentLineFixableErrorControlCharacters] Make sure that this still reaches the error.
            ([relfile|control-character.ics|], [ICalParseFixableErrorContentLine (ContentLineFixableErrorControlCharacters "\a")]),
            -- [check:tag ContentLineFixableErrorNonAsciiPropertyName] Make sure that this still reaches the error.
            ([relfile|non-ascii-name.ics|], [ICalParseFixableErrorContentLine (ContentLineFixableErrorNonAsciiPropertyName "X-\196RGER")]),
            -- [check:tag ContentLineFixableErrorNonAsciiParameterName] Make sure that this still reaches the error.
            ([relfile|non-ascii-parameter-name.ics|], [ICalParseFixableErrorContentLine (ContentLineFixableErrorNonAsciiParameterName "X-\196RGER")]),
            -- [check:tag PropertyFixableErrorDuplicateParameter] Make sure that this still reaches the error.
            ([relfile|duplicate-parameter.ics|], [ICalParseFixableErrorCalendar (CalendarParseFixableErrorProperty (PropertyFixableErrorDuplicateParameter "LANGUAGE"))]),
            -- [check:tag ParameterParseFixableErrorConflictingOccurrences] Make sure that this still reaches the error.
            ( [relfile|conflicting-value-types.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      ( PropertyFixableErrorPropertyType
                          ( PropertyTypeFixableErrorParameter
                              ( ParameterParseFixableErrorConflictingOccurrences
                                  "VALUE"
                                  ((ParamValueUnquoted "DATE" :| []) :| [ParamValueUnquoted "TEXT" :| []])
                              )
                          )
                      )
                  )
              ]
            ),
            -- [check:tag PropertyFixableErrorListParameterRepeated] Make sure that this still reaches the error.
            ( [relfile|repeated-list-parameter.ics|],
              map
                (ICalParseFixableErrorCalendar . CalendarParseFixableErrorProperty)
                [ PropertyFixableErrorListParameterRepeated "MEMBER" ((ParamValueQuoted "mailto:a@example.com" :| []) :| [ParamValueQuoted "mailto:b@example.com" :| []]),
                  PropertyFixableErrorListParameterRepeated "FEATURE" ((ParamValueUnquoted "AUDIO" :| []) :| [ParamValueUnquoted "VIDEO" :| []]),
                  PropertyFixableErrorListParameterRepeated "DISPLAY" ((ParamValueUnquoted "BADGE" :| []) :| [ParamValueUnquoted "THUMBNAIL" :| []])
                ]
            ),
            -- [check:tag ParameterParseFixableErrorListInsteadOfOccurrences] Make sure that this still reaches the error.
            ( [relfile|link-relation-list.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      ( PropertyFixableErrorPropertyType
                          (PropertyTypeFixableErrorParameter (ParameterParseFixableErrorListInsteadOfOccurrences "LINKREL" (ParamValueUnquoted "about" :| [ParamValueUnquoted "related"])))
                      )
                  )
              ]
            ),
            -- [check:tag ParameterParseFixableErrorUnparsableOccurrenceOmitted] Make sure that this still reaches the error.
            ( [relfile|unreadable-parameter-occurrence.ics|],
              map
                (ICalParseFixableErrorCalendar . CalendarParseFixableErrorProperty . PropertyFixableErrorPropertyType . PropertyTypeFixableErrorParameter)
                [ ParameterParseFixableErrorUnparsableOccurrenceOmitted "RSVP" (ParamValueUnquoted "maybe" :| []) (ParameterParseErrorUnknownRSVPExpectation (ParamValueUnquoted "maybe")),
                  ParameterParseFixableErrorUnparsableOccurrenceOmitted "RSVP" (ParamValueUnquoted "maybe" :| []) (ParameterParseErrorUnknownRSVPExpectation (ParamValueUnquoted "maybe")),
                  ParameterParseFixableErrorUnparsableOccurrenceOmitted "ALTREP" (ParamValueUnquoted "foo" :| []) (ParameterParseErrorUnquotedParameterFound "foo")
                ]
            ),
            -- [check:tag ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted] Make sure that this still reaches the error.
            ( [relfile|partstat-of-another-component-event.ics|],
              map
                (ICalParseFixableErrorCalendar . CalendarParseFixableErrorProperty . PropertyFixableErrorPropertyType . PropertyTypeFixableErrorParameter)
                [ ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted "COMPLETED",
                  ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted "IN-PROCESS"
                ]
            ),
            ( [relfile|partstat-of-another-component-journal.ics|],
              map
                (ICalParseFixableErrorCalendar . CalendarParseFixableErrorProperty . PropertyFixableErrorPropertyType . PropertyTypeFixableErrorParameter)
                [ ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted "COMPLETED",
                  ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted "TENTATIVE",
                  ParameterParseFixableErrorParticipationStatusOfAnotherComponentOmitted "DELEGATED"
                ]
            ),
            -- [check:tag PropertyTypeFixableErrorParameter] Make sure that this still reaches the error.
            -- [check:tag ParameterParseFixableErrorMultipleParametersFound] Make sure that this still reaches the error.
            ( [relfile|multiple-tzids.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      ( PropertyFixableErrorPropertyType
                          ( PropertyTypeFixableErrorParameter
                              (ParameterParseFixableErrorMultipleParametersFound (ParamValueUnquoted "Example" :| [ParamValueUnquoted "Other"]))
                          )
                      )
                  )
              ]
            ),
            -- [check:tag ParameterParseFixableErrorNotMailtoURIOmitted] Make sure that this still reaches the error.
            ( [relfile|sent-by-not-mailto.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      ( PropertyFixableErrorPropertyType
                          ( PropertyTypeFixableErrorParameter
                              (ParameterParseFixableErrorNotMailtoURIOmitted "SENT-BY" "http://example.com/a")
                          )
                      )
                  )
              ]
            ),
            ( [relfile|sent-by-not-mailto-on-unknown-property.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      ( PropertyFixableErrorPropertyType
                          ( PropertyTypeFixableErrorParameter
                              (ParameterParseFixableErrorNotMailtoURIOmitted "SENT-BY" "http://example.com/a")
                          )
                      )
                  )
              ]
            ),
            -- [check:tag PropertyTypeFixableErrorRecurrenceRuleHasBothUntilAndCount] Make sure that this still reaches the error.
            ( [relfile|until-and-count.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorRecurrenceRuleHasBothUntilAndCount "20200201T000000Z" "3"))
                  )
              ]
            ),
            -- [check:tag PropertyTypeFixableErrorNotLeapSecond] Make sure that this still reaches the error.
            ( [relfile|second-60-in-utc.ics|],
              map
                (ICalParseFixableErrorCalendar . CalendarParseFixableErrorProperty . PropertyFixableErrorPropertyType . PropertyTypeFixableErrorNotLeapSecond)
                [ "20200101T120060Z",
                  "20200101T120060Z",
                  "20200110T120060Z",
                  "20200101T120060Z",
                  "20200102T120060Z",
                  "20200102T130060Z",
                  "20200101T120060Z",
                  "120060Z"
                ]
            ),
            -- [check:tag PropertyTypeFixableErrorRecurrenceRulePartRepeated] Make sure that this still reaches the error.
            ( [relfile|repeated-rule-part.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorRecurrenceRulePartRepeated "COUNT" ("3" :| ["5"])))
                  )
              ]
            ),
            -- [check:tag PropertyTypeFixableErrorRecurrenceRuleListPartRepeated] Make sure that this still reaches the error.
            ( [relfile|repeated-list-rule-part.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorRecurrenceRuleListPartRepeated "BYDAY" ("MO" :| ["TU"])))
                  )
              ]
            ),
            -- [check:tag PropertyTypeFixableErrorRecurrenceRulePartUnknown] Make sure that this still reaches the error.
            ( [relfile|unknown-rule-part.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorRecurrenceRulePartUnknown "X-A" "b"))
                  )
              ]
            ),
            ( [relfile|whitespace-around-periods.ics|],
              [ ICalParseFixableErrorCalendar (CalendarParseFixableErrorProperty (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorWhitespaceAroundValue " 20000102T000000Z"))),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorProperty (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorWhitespaceAroundValue " 20000104T000000Z")))
              ]
            ),
            ( [relfile|integer-not-in-grammar.ics|],
              [ ICalParseFixableErrorCalendar (CalendarParseFixableErrorProperty (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorIntegerNotInGrammar "0x10"))),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorProperty (PropertyFixableErrorPropertyType (PropertyTypeFixableErrorIntegerNotInGrammar "+3")))
              ]
            ),
            -- [check:tag ICalParseFixableErrorCalendar] Make sure that this still reaches the error.
            -- [check:tag CalendarParseFixableErrorProperty] Make sure that this still reaches the error.
            -- [check:tag PropertyFixableErrorDateTimeNotUTC] Make sure that this still reaches the error.
            ( [relfile|dtstamp-floating.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorProperty
                      (PropertyFixableErrorDateTimeNotUTC (DateTimeFloating (WholeLocalTime (fromGregorian 1996 7 4) (WholeTimeOfDay 12 0 0))))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorComponentOutsideCalendarOmitted] Make sure that this still reaches the error.
            ([relfile|component-outside-calendar.ics|], [ICalParseFixableErrorCalendar (CalendarParseFixableErrorComponentOutsideCalendarOmitted (ComponentName "VEVENT"))]),
            -- [check:tag CalendarParseFixableErrorMissingProductIdentifier] Make sure that this still reaches the error.
            ( [relfile|missing-prodid.ics|],
              [ ICalParseFixableErrorCalendar
                  (CalendarParseFixableErrorMissingProductIdentifier (ProductIdentifier "-//CompanyThatOutputsInvalidIcal/AppThatOutputsInvalidIcal//EN"))
              ]
            ),
            -- [check:tag CalendarParseFixableErrorObservanceUntilNotUTC] Make sure that this still reaches the error.
            ( [relfile|until-date-timezone.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorObservanceUntilNotUTC
                      (TimeZoneOffsetFrom (UTCOffset 3600))
                      (UntilDate (Date (fromGregorian 1980 1 1)))
                      (UntilDateTimeUTC (WholeUTCTime (fromGregorian 1979 12 31) 82800))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorUntilTypeGuess] Make sure that this still reaches the error.
            ( [relfile|until-utc-date-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorUntilTypeGuess
                      (DateTimeStartDate (Date (fromGregorian 2020 1 1)))
                      (UntilDateTimeUTC (WholeUTCTime (fromGregorian 2020 1 3) 36000))
                      (UntilDate (Date (fromGregorian 2020 1 3)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorUntilInTimeZoneGuess] Make sure that this still reaches the error.
            ( [relfile|invalid-until.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorUntilInTimeZoneGuess
                      (DateTimeStartDateTime (DateTimeZoned "Europe/Kiev" (WholeLocalTime (fromGregorian 2022 7 5) (WholeTimeOfDay 18 0 0))))
                      (UTCOffset 7200)
                      (UntilDate (Date (fromGregorian 2022 7 17)))
                      (UntilDateTimeUTC (WholeUTCTime (fromGregorian 2022 7 17) 57600))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorUntilWithoutTimeZoneGuess] Make sure that this still reaches the error.
            ( [relfile|until-utc-no-timezone-ahead.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorUntilWithoutTimeZoneGuess
                      (DateTimeStartDateTime (DateTimeZoned "Europe/Berlin" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 10 0 0))))
                      (UntilDateTimeUTC (WholeUTCTime (fromGregorian 2020 1 3) 32400))
                      (UntilDateTimeFloating (WholeLocalTime (fromGregorian 2020 1 3) (WholeTimeOfDay 23 0 0)))
                  ),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone "Europe/Berlin")
              ]
            ),
            -- [check:tag CalendarParseFixableErrorMoreThanOneRequiredPropertyValue] Make sure that this still reaches the error.
            ( [relfile|multiple-of-required-property.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorMoreThanOneRequiredPropertyValue
                      "VERSION"
                      (mkSimpleContentLineValue "2.0")
                      (mkSimpleContentLineValue "3.0")
                      [mkSimpleContentLineValue "4.0"]
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorInvalidPropertyOmitted] Make sure that this still reaches the error.
            ([relfile|method-not-iana-token.ics|], [ICalParseFixableErrorCalendar (CalendarParseFixableErrorInvalidPropertyOmitted "METHOD:not a token")]),
            -- [check:tag CalendarParseFixableErrorPropertyNotInComponent] Make sure that this still reaches the error.
            ([relfile|journal-with-geo.ics|], [ICalParseFixableErrorCalendar (CalendarParseFixableErrorPropertyNotInComponent "GEO:1.0;2.0")]),
            -- [check:tag CalendarParseFixableErrorDurationOmittedBesideEnd] Make sure that this still reaches the error.
            ( [relfile|due-and-duration.ics|],
              [ICalParseFixableErrorCalendar (CalendarParseFixableErrorDurationOmittedBesideEnd "DUE" (DurationTime (DurTime SignPositive 1 0 0)))]
            ),
            -- [check:tag CalendarParseFixableErrorEventWithoutStartOmitted] Make sure that this still reaches the error.
            ( [relfile|event-without-start.ics|],
              [ ICalParseFixableErrorCalendar (CalendarParseFixableErrorEventWithoutStartOmitted (UID "0") Nothing),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorEventWithoutStartOmitted
                      (UID "1")
                      (Just (RecurrenceIdentifierDateTime Nothing (DateTimeUTC (WholeUTCTime (fromGregorian 2020 1 2) 36000))))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorCopyOmitted] Make sure that this still reaches the error.
            -- [check:tag CalendarParseFixableErrorDuplicateUIDReplaced] Make sure that this still reaches the error.
            ( [relfile|uid-exact-copies.ics|],
              [ ICalParseFixableErrorCalendar (CalendarParseFixableErrorCopyOmitted (UID "0")),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorCopyOmitted (UID "0")),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorCopyOmitted (UID "0")),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorCopyOmitted (UID "0")),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorCopyOmitted (UID "0")),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorDuplicateUIDReplaced (UID "0") (UID "0-2"))
              ]
            ),
            -- [check:tag CalendarParseFixableErrorRecurrenceIdentifierGuess] Make sure that this still reaches the error.
            ( [relfile|recurrence-id-date-timed-series.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorRecurrenceIdentifierGuess
                      (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2020 1 1) 36000)))
                      (RecurrenceIdentifierDate Nothing (Date (fromGregorian 2020 1 3)))
                      (RecurrenceIdentifierDateTime Nothing (DateTimeUTC (WholeUTCTime (fromGregorian 2020 1 3) 36000)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorRecurrenceRuleOmittedWithoutStart] Make sure that this still reaches the error.
            ( [relfile|rrule-without-start-todo.ics|],
              [ICalParseFixableErrorCalendar (CalendarParseFixableErrorRecurrenceRuleOmittedWithoutStart (makeRecurrenceRule FrequencyDaily))]
            ),
            -- [check:tag CalendarParseFixableErrorEndValueTypeFixed] Make sure that this still reaches the error.
            ( [relfile|dtend-midnight-with-date-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorEndValueTypeFixed
                      "DTEND"
                      (DateTimeStartDate (Date (fromGregorian 2020 1 1)))
                      (Right (DateTimeUTC (WholeUTCTime (fromGregorian 2020 1 2) 0)))
                      (Left (Date (fromGregorian 2020 1 2)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorEndUTCReadAsFloating] Make sure that this still reaches the error.
            ( [relfile|dtend-utc-with-floating-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorEndUTCReadAsFloating
                      "DTEND"
                      (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 10 0 0))))
                      (DateTimeUTC (WholeUTCTime (fromGregorian 2020 1 1) 39600))
                      (DateTimeFloating (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 11 0 0)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorEndTimeZoneDropped] Make sure that this still reaches the error.
            ( [relfile|dtend-zoned-with-floating-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorEndTimeZoneDropped
                      "DTEND"
                      (DateTimeStartDateTime (DateTimeFloating (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 10 0 0))))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 11 0 0)))
                      (DateTimeFloating (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 11 0 0)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorEndFloatingReadLikeStart] Make sure that this still reaches the error.
            ( [relfile|dtend-floating-with-zoned-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorEndFloatingReadLikeStart
                      "DTEND"
                      (DateTimeStartDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 10 0 0))))
                      (DateTimeFloating (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 11 0 0)))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 11 0 0)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorEndReadInTimeZoneOfStart] Make sure that this still reaches the error.
            ( [relfile|tzid-without-vtimezone-dtend-with-zoned-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorEndReadInTimeZoneOfStart
                      "DTEND"
                      (DateTimeStartDateTime (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 10 0 0))))
                      (DateTimeZoned "Nowhere" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 11 0 0)))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 11 0 0)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorEndWithoutTimeZoneOmitted] Make sure that this still reaches the error.
            ( [relfile|tzid-without-vtimezone-due-utc.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorEndWithoutTimeZoneOmitted
                      "DUE"
                      (DateTimeStartDateTime (DateTimeZoned "Nowhere" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 10 0 0))))
                      (DateTimeUTC (WholeUTCTime (fromGregorian 2020 1 1) 57600))
                  ),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone "Nowhere")
              ]
            ),
            -- [check:tag CalendarParseFixableErrorDurationTimeWithDateStart] Make sure that this still reaches the error.
            ( [relfile|event-duration-zero-time-with-date-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorDurationTimeWithDateStart
                      (DateTimeStartDate (Date (fromGregorian 2020 1 1)))
                      (mkSimpleContentLineValue "P1DT0H")
                      durationOneDay
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorEndNotLaterOmitted] Make sure that this still reaches the error.
            ( [relfile|dtend-date-before-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorEndNotLaterOmitted
                      "DTEND"
                      (DateTimeStartDate (Date (fromGregorian 2020 1 2)))
                      (Left (Date (fromGregorian 2020 1 1)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorAlarmRepeatWithoutDurationOmitted] Make sure that this still reaches the error.
            ([relfile|alarm-repeat-without-duration.ics|], [ICalParseFixableErrorCalendar (CalendarParseFixableErrorAlarmRepeatWithoutDurationOmitted (Repeat 4))]),
            -- [check:tag CalendarParseFixableErrorAlarmDurationWithoutRepeatOmitted] Make sure that this still reaches the error.
            ( [relfile|alarm-duration-without-repeat.ics|],
              [ICalParseFixableErrorCalendar (CalendarParseFixableErrorAlarmDurationWithoutRepeatOmitted (DurationTime (DurTime SignPositive 0 15 0)))]
            ),
            -- [check:tag CalendarParseFixableErrorTriggerWithoutEndRelatedToStart] Make sure that this still reaches the error.
            ( [relfile|alarm-end-event-with-date-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorTriggerWithoutEndRelatedToStart
                      (DateTimeStartDate (Date (fromGregorian 2020 1 2)))
                      (TriggerDuration AlarmTriggerRelationshipEnd (DurationTime (DurTime SignNegative 0 15 0)))
                      (TriggerDuration AlarmTriggerRelationshipStart (DurationTime (DurTime SignPositive 23 45 0)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorTriggerWithoutStartRelatedToDueGuess] Make sure that this still reaches the error.
            ( [relfile|alarm-start-todo-with-due.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorTriggerWithoutStartRelatedToDueGuess
                      (DateTimeDueDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2020 1 2) 0)))
                      (TriggerDuration AlarmTriggerRelationshipStart (DurationTime (DurTime SignNegative 0 15 0)))
                      (TriggerDuration AlarmTriggerRelationshipEnd (DurationTime (DurTime SignNegative 0 15 0)))
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorAlarmWithoutAnchorOmitted] Make sure that this still reaches the error.
            ( [relfile|alarm-end-todo-with-duration.ics|],
              [ICalParseFixableErrorCalendar (CalendarParseFixableErrorAlarmWithoutAnchorOmitted (TriggerDuration AlarmTriggerRelationshipEnd (DurationTime (DurTime SignNegative 0 15 0))))]
            ),
            -- [check:tag CalendarParseFixableErrorAudioAlarmAttachmentOmitted] Make sure that this still reaches the error.
            ( [relfile|audio-alarm-attachments.ics|],
              [ICalParseFixableErrorCalendar (CalendarParseFixableErrorAudioAlarmAttachmentOmitted (AttachmentURI Nothing "http://example.com/a.aud"))]
            ),
            -- [check:tag CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone] Make sure that this still reaches the error.
            ([relfile|tzid-without-vtimezone-range.ics|], [ICalParseFixableErrorCalendar (CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone "Nowhere")]),
            -- [check:tag CalendarParseFixableErrorFreeBusyTimeNotUTC] Make sure that this still reaches the error.
            ( [relfile|freebusy-date.ics|],
              [ ICalParseFixableErrorCalendar (CalendarParseFixableErrorFreeBusyTimeNotUTC "DTSTART" (Left (Date (fromGregorian 2020 01 01))) (WholeUTCTime (fromGregorian 2020 01 01) 0)),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorFreeBusyTimeNotUTC "DTEND" (Left (Date (fromGregorian 2020 01 02))) (WholeUTCTime (fromGregorian 2020 01 02) 0))
              ]
            ),
            -- [check:tag CalendarParseFixableErrorFreeBusyFloatingTimeInTimeZoneGuess] Make sure that this still reaches the error.
            ( [relfile|freebusy-floating-end.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyFloatingTimeInTimeZoneGuess
                      "DTEND"
                      (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00))
                      "America/New_York"
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTSTART"
                      (UTCOffset (-14400))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00)))
                      (WholeUTCTime (fromGregorian 2020 01 01) 50400)
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTEND"
                      (UTCOffset (-18000))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00)))
                      (WholeUTCTime (fromGregorian 2020 01 01) 57600)
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorFreeBusyUnknownTimeZoneInTimeZoneGuess] Make sure that this still reaches the error.
            ( [relfile|tzid-without-vtimezone-freebusy-end.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyUnknownTimeZoneInTimeZoneGuess
                      "DTEND"
                      (DateTimeZoned "Nowhere" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00)))
                      "America/New_York"
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTSTART"
                      (UTCOffset (-14400))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00)))
                      (WholeUTCTime (fromGregorian 2020 01 01) 50400)
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTEND"
                      (UTCOffset (-18000))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00)))
                      (WholeUTCTime (fromGregorian 2020 01 01) 57600)
                  )
              ]
            ),
            ( [relfile|tzid-without-vtimezone-freebusy-start.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyUnknownTimeZoneInTimeZoneGuess
                      "DTSTART"
                      (DateTimeZoned "Nowhere" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00)))
                      "America/New_York"
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTSTART"
                      (UTCOffset (-14400))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00)))
                      (WholeUTCTime (fromGregorian 2020 01 01) 50400)
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTEND"
                      (UTCOffset (-18000))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00)))
                      (WholeUTCTime (fromGregorian 2020 01 01) 57600)
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess] Make sure that this still reaches the error.
            ( [relfile|freebusy-zoned.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTSTART"
                      (UTCOffset 7200)
                      (DateTimeZoned "Europe/Zurich" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 10 00 00)))
                      (WholeUTCTime (fromGregorian 2020 01 01) 28800)
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTEND"
                      (UTCOffset 3600)
                      (DateTimeZoned "Europe/Zurich" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 11 00 00)))
                      (WholeUTCTime (fromGregorian 2020 01 01) 36000)
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorFreeBusyTimeOutsideWritableYears] Make sure that this still reaches the error.
            ( [relfile|freebusy-zoned-year-9999.ics|],
              [ ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTSTART"
                      (UTCOffset (-14400))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 9999 12 31) (WholeTimeOfDay 10 00 00)))
                      (WholeUTCTime (fromGregorian 9999 12 31) 50400)
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
                      "DTEND"
                      (UTCOffset (-18000))
                      (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 9999 12 31) (WholeTimeOfDay 23 00 00)))
                      (WholeUTCTime (fromGregorian 10000 01 01) 14400)
                  ),
                ICalParseFixableErrorCalendar
                  ( CalendarParseFixableErrorFreeBusyTimeOutsideWritableYears
                      "DTEND"
                      (WholeUTCTime (fromGregorian 10000 01 01) 14400)
                      (WholeUTCTime (fromGregorian 9999 12 31) 86399)
                  )
              ]
            ),
            -- [check:tag CalendarParseFixableErrorDuplicateTimeZoneOmitted] Make sure that this still reaches the error.
            ( [relfile|duplicate-timezones.ics|],
              [ ICalParseFixableErrorCalendar (CalendarParseFixableErrorDuplicateTimeZoneOmitted "a"),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorDuplicateTimeZoneOmitted "B")
              ]
            ),
            -- [check:tag CalendarParseFixableErrorDuplicateLanguageOmitted] Make sure that this still reaches the error.
            ( [relfile|names-in-the-same-language.ics|],
              [ ICalParseFixableErrorCalendar (CalendarParseFixableErrorDuplicateLanguageOmitted "NAME:Vacations"),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorDuplicateLanguageOmitted "NAME;LANGUAGE=EN:Free days"),
                ICalParseFixableErrorCalendar (CalendarParseFixableErrorDuplicateLanguageOmitted "NAME;LANGUAGE=\"en\":Leave")
              ]
            )
          ]
    forM_ fixableCalendars $ \(file, expected) ->
      it (unwords ["makes exactly the expected fixes to", fromRelFile file]) $ do
        contents <- SB.readFile (fromRelFile (calendarFixableDir </> file))
        fmap (notesFixableErrors . snd) (runConformLenient (parseICalendarByteString contents))
          `shouldBe` Right expected
    let errorCalendars :: [(Path Rel File, ICalParseError)]
        errorCalendars =
          [ -- [check:tag ICalParseErrorTextDecoding] Make sure that this still reaches the error.
            ([relfile|not-utf-8.ics|], ICalParseErrorTextDecoding (DecodeError "Data.Text.Encoding: Invalid UTF-8 stream" (Just 0xff))),
            -- [check:tag ICalParseErrorUnfolding] Make sure that this still reaches the error.
            -- [check:tag UnfoldingErrorNoCRLFAtEnd] Make sure that this still reaches the error.
            ([relfile|missing-line-break-at-the-end.ics|], ICalParseErrorUnfolding UnfoldingErrorNoCRLFAtEnd),
            -- [check:tag CalendarParseErrorMissingRequiredProperty] Make sure that this still reaches the error.
            ([relfile|alarm-display-without-description.ics|], ICalParseErrorCalendar (CalendarParseErrorMissingRequiredProperty "DESCRIPTION")),
            -- [check:tag CalendarParseErrorAlarm] Make sure that this still reaches the error.
            -- [check:tag AlarmParseErrorMissingAttendees] Make sure that this still reaches the error.
            ([relfile|alarm-email-without-attendees.ics|], ICalParseErrorCalendar (CalendarParseErrorAlarm AlarmParseErrorMissingAttendees)),
            -- [check:tag CalendarParseErrorTimeZone] Make sure that this still reaches the error.
            -- [check:tag TimeZoneParseErrorNoObservances] Make sure that this still reaches the error.
            ([relfile|timezone-without-observances.ics|], ICalParseErrorCalendar (CalendarParseErrorTimeZone TimeZoneParseErrorNoObservances)),
            -- [check:tag TimeZoneParseErrorDTStartNotDateTime] Make sure that this still reaches the error.
            ( [relfile|timezone-dtstart-date.ics|],
              ICalParseErrorCalendar (CalendarParseErrorTimeZone (TimeZoneParseErrorDTStartNotDateTime (DateTimeStartDate (Date (fromGregorian 1970 1 1)))))
            ),
            -- [check:tag CalendarParseErrorProperty] Make sure that this still reaches the error.
            ([relfile|missing-begin.ics|], ICalParseErrorCalendar (CalendarParseErrorProperty (PropertyParseErrorMismatchedPropertyName "BEGIN" "PRODID"))),
            -- [check:tag CalendarParseErrorCalendarWithoutComponents] Make sure that this still reaches the error.
            ([relfile|without-components.ics|], ICalParseErrorCalendar CalendarParseErrorCalendarWithoutComponents),
            -- [check:tag CalendarParseErrorStreamWithoutCalendars] Make sure that this still reaches the error.
            ([relfile|stream-without-calendars.ics|], ICalParseErrorCalendar CalendarParseErrorStreamWithoutCalendars),
            -- [check:tag CalendarParseErrorObservanceUntilUnfixable] Make sure that this still reaches the error.
            ( [relfile|observance-until-before-year-0.ics|],
              ICalParseErrorCalendar
                ( CalendarParseErrorObservanceUntilUnfixable
                    (TimeZoneOffsetFrom (UTCOffset 3600))
                    (UntilDateTimeFloating (WholeLocalTime (fromGregorian 0 1 1) (WholeTimeOfDay 0 0 0)))
                )
            ),
            -- [check:tag ComponentParseErrorMissingEnd] Make sure that this still reaches the error.
            ([relfile|missing-end.ics|], ICalParseErrorCalendar (CalendarParseErrorGeneralComponent (ComponentParseErrorMissingEnd (ComponentName "VCALENDAR")))),
            -- [check:tag ComponentParseErrorIncorrectEnd] Make sure that this still reaches the error.
            ( [relfile|missing-end-event.ics|],
              ICalParseErrorCalendar (CalendarParseErrorGeneralComponent (ComponentParseErrorIncorrectEnd (ComponentName "VEVENT") (ComponentName "VCALENDAR")))
            )
          ]
    forM_ errorCalendars $ \(file, expected) ->
      it (unwords ["refuses", fromRelFile file, "with exactly the expected error"]) $ do
        contents <- SB.readFile (fromRelFile (calendarErrorDir </> file))
        runConformLenient (parseICalendarByteString contents) `shouldBe` Left expected

  describe "parseICalendar" $
    -- [RFC 7986 section 5.3](https://datatracker.ietf.org/doc/html/rfc7986#section-5.3)
    --
    -- @
    -- Purpose:  This property specifies the persistent, globally unique
    --    identifier for the iCalendar object.  This can be used, for
    --    example, to identify duplicate calendar streams that a client may
    --    have been given access to.  It can be used in conjunction with the
    --    "LAST-MODIFIED" property also specified on the "VCALENDAR" object
    --    to identify the most recent version of a calendar.
    -- @
    it "gives what identifies the versions of a calendar and the most recent one" $ do
      let calendarText :: T.Text -> T.Text -> T.Text
          calendarText uid lastModified =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                T.concat ["LAST-MODIFIED:", lastModified, "\r\n"],
                "PRODID:Example\r\n",
                T.concat ["UID:", uid, "\r\n"],
                "VERSION:2.0\r\n",
                "BEGIN:VEVENT\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "DTSTART:19960918T143000Z\r\n",
                "UID:event\r\n",
                "END:VEVENT\r\n",
                "END:VCALENDAR\r\n"
              ]
      let calendarValue :: UID -> Day -> Calendar
          calendarValue uid lastModified =
            (makeCalendar (ProductIdentifier "Example"))
              { calendarUID = Just uid,
                calendarLastModified = Just (LastModified (WholeUTCTime lastModified 0)),
                calendarEvents =
                  [ (makeEvent (UID "event") (DateTimeStamp (WholeUTCTime (fromGregorian 1996 07 04) (12 * 3600))))
                      { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1996 09 18) (14 * 3600 + 30 * 60))))
                      }
                  ]
              }
      let older = calendarValue (UID "versioned") (fromGregorian 2020 01 01)
      let other = calendarValue (UID "other") (fromGregorian 2020 03 01)
      let newer = calendarValue (UID "versioned") (fromGregorian 2020 02 01)
      calendars <-
        shouldConformStrict $
          parseICalendar $
            T.concat
              [ calendarText "versioned" "20200101T000000Z",
                calendarText "other" "20200301T000000Z",
                calendarText "versioned" "20200201T000000Z"
              ]
      calendars `shouldBe` older :| [other, newer]
      let versions = NE.filter ((== Just (UID "versioned")) . calendarUID) calendars
      sortOn (Down . calendarLastModified) versions `shouldBe` [newer, older]

  describe "parseVCalendar" $ do
    -- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    --     component  = 1*(eventc / todoc / journalc / freebusyc /
    --                  timezonec / iana-comp / x-comp)
    -- @
    it "is not valid without components" $
      shouldBeInvalid (makeCalendar (ProductIdentifier "Example"))
    it "refuses a calendar without components" $
      case runConformLenient (parseVCalendar "BEGIN:VCALENDAR\r\nPRODID:Example\r\nVERSION:2.0\r\nEND:VCALENDAR\r\n") of
        Left _ -> pure ()
        Right calendar -> expectationFailure $ show calendar
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    --                ; The following is REQUIRED if the component
    --                ; appears in an iCalendar object that doesn't
    --                ; specify the "METHOD" property; otherwise, it
    --                ; is OPTIONAL; in any case, it MUST NOT occur
    --                ; more than once.
    --                ;
    --                dtstart /
    -- @
    describe "an event without a DTSTART" $ do
      let calendarOf :: [T.Text] -> T.Text
          calendarOf contents =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                "PRODID:Example\r\n",
                "VERSION:2.0\r\n",
                T.concat contents,
                "END:VCALENDAR\r\n"
              ]
      let withoutStart =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:20200101T000000Z\r\n",
                "UID:0\r\n",
                "END:VEVENT\r\n"
              ]
      let withStart =
            T.concat
              [ "BEGIN:VEVENT\r\n",
                "DTSTAMP:20200101T000000Z\r\n",
                "UID:1\r\n",
                "DTSTART:20200101T100000Z\r\n",
                "RRULE:FREQ=DAILY;COUNT=3\r\n",
                "END:VEVENT\r\n"
              ]
      it "is refused in a calendar without a METHOD, when parsing strictly" $
        case runConformStrict $ parseVCalendar (calendarOf [withoutStart]) of
          Left _ -> pure ()
          Right calendar -> expectationFailure $ ppShow calendar
      it "is accepted in a calendar with a METHOD, when parsing strictly" $ do
        calendar <- shouldConformStrict $ parseVCalendar (calendarOf ["METHOD:PUBLISH\r\n", withoutStart])
        shouldBeValid calendar
        map eventDateTimeStart (calendarEvents calendar) `shouldBe` [Nothing]
      it "is not valid in a calendar without a METHOD" $
        shouldBeInvalid $
          (makeCalendar (ProductIdentifier "Example"))
            { calendarEvents = [makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 1 1) 0))]
            }
      it "is omitted from a calendar without a METHOD, when parsing leniently" $ do
        calendar <- shouldConformLenient $ parseVCalendar (calendarOf [withoutStart, withStart])
        expected <- shouldConformStrict $ parseVCalendar (calendarOf [withStart])
        calendar `shouldBe` expected
      it "leaves a calendar without a METHOD without components if it is the only one, when parsing leniently" $
        runConformLenient (parseVCalendar (calendarOf [withoutStart]))
          `shouldBe` Left (ICalParseErrorCalendar CalendarParseErrorCalendarWithoutComponents)
      it "is omitted from a calendar without a METHOD if it overrides an instance, when parsing leniently" $ do
        let override =
              T.concat
                [ "BEGIN:VEVENT\r\n",
                  "DTSTAMP:20200101T000000Z\r\n",
                  "UID:1\r\n",
                  "RECURRENCE-ID:20200102T100000Z\r\n",
                  "END:VEVENT\r\n"
                ]
        calendar <- shouldConformLenient $ parseVCalendar (calendarOf [withStart, override])
        expected <- shouldConformStrict $ parseVCalendar (calendarOf [withStart])
        calendar `shouldBe` expected
    let readTwoCalendars = TE.decodeUtf8 <$> SB.readFile "test_resources/calendar/valid/two-calendars.ics"
    it "parses a calendar whatever the case of the names of its components" $
      forAllValid $ \calendar -> do
        let lowercaseNames :: T.Text -> T.Text
            lowercaseNames line =
              if any (`T.isPrefixOf` line) ["BEGIN:", "END:"]
                then T.toLower line
                else line
        let rendered = T.intercalate "\r\n" (map lowercaseNames (T.splitOn "\r\n" (renderVCalendar calendar)))
        parsed <- shouldConform $ parseVCalendar rendered
        parsed `shouldBe` calendar
    it "parses a component of which the names at the start and the end differ in case" $ do
      let render :: T.Text -> T.Text -> T.Text
          render begin end =
            T.intercalate
              "\r\n"
              [ T.concat ["BEGIN:", begin],
                "PRODID:-//Example//Example//EN",
                "VERSION:2.0",
                "BEGIN:VEVENT",
                "UID:0",
                "DTSTAMP:19960704T120000Z",
                "DTSTART:19960918T143000Z",
                "END:VEVENT",
                T.concat ["END:", end],
                ""
              ]
      parsed <- shouldConform $ parseICalendar (render "vCalendar" "VCALENDAR")
      expected <- shouldConform $ parseICalendar (render "VCALENDAR" "VCALENDAR")
      parsed `shouldBe` expected
      length parsed `shouldBe` 1
    it "refuses content lines after the calendar when parsing strictly" $ do
      contents <- readTwoCalendars
      case runConformStrict $ parseVCalendar contents of
        Left _ -> pure ()
        Right calendar -> expectationFailure $ ppShow calendar
    it "omits content lines after the calendar when parsing leniently" $ do
      contents <- readTwoCalendars
      calendar <- shouldConformLenient $ parseVCalendar contents
      calendar
        `shouldBe` (makeCalendar (ProductIdentifier "Example"))
          { calendarEvents =
              [ (makeEvent (UID "1") (DateTimeStamp (WholeUTCTime (fromGregorian 2020 1 1) 0)))
                  { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 2020 1 1) 0)))
                  }
              ]
          }
    -- [check:tag CalendarParseFixableErrorTrailingContentLinesOmitted] Make sure that this still reaches the error.
    it "reports the content lines that it omits after the calendar" $
      fmap
        (notesFixableErrors . snd)
        ( runConformLenient $
            parseVCalendar $
              T.concat
                [ "BEGIN:VCALENDAR\r\n",
                  "PRODID:Example\r\n",
                  "VERSION:2.0\r\n",
                  "BEGIN:VEVENT\r\n",
                  "DTSTAMP:20200101T000000Z\r\n",
                  "UID:0\r\n",
                  "DTSTART:20200101T100000Z\r\n",
                  "END:VEVENT\r\n",
                  "END:VCALENDAR\r\n",
                  "SUMMARY:after the end\r\n"
                ]
        )
        `shouldBe` Right [ICalParseFixableErrorCalendar (CalendarParseFixableErrorTrailingContentLinesOmitted (NE.singleton "SUMMARY:after the end"))]
    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- An individual "VTIMEZONE" calendar component MUST be specified for
    -- each unique "TZID" parameter value specified in the iCalendar
    -- object.
    -- @
    it "is not valid with a TZID without a VTIMEZONE" $
      shouldBeInvalid $
        (makeCalendar (ProductIdentifier "Example"))
          { calendarEvents =
              [ (makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (fromGregorian 1996 7 4) 43200)))
                  { eventDateTimeStart =
                      Just $
                        DateTimeStartDateTime $
                          DateTimeZoned
                            (TimeZoneIdentifierParam "Europe/Zurich")
                            (WholeLocalTime (fromGregorian 1996 9 18) (WholeTimeOfDay 14 30 0))
                  }
              ]
          }
    let calendarWithStart start =
          T.concat
            [ "BEGIN:VCALENDAR\r\n",
              "PRODID:Example\r\n",
              "VERSION:2.0\r\n",
              "BEGIN:VEVENT\r\n",
              "DTSTAMP:19960704T120000Z\r\n",
              "UID:0\r\n",
              start,
              "END:VEVENT\r\n",
              "END:VCALENDAR\r\n"
            ]
    it "refuses a TZID without a VTIMEZONE when parsing strictly" $
      case runConformStrict $ parseVCalendar (calendarWithStart "DTSTART;TZID=Europe/Zurich:19960918T143000\r\n") of
        Left _ -> pure ()
        Right calendar -> expectationFailure $ ppShow calendar
    it "makes a date-time floating when its TZID has no VTIMEZONE, when parsing leniently" $ do
      calendar <- shouldConformLenient $ parseVCalendar (calendarWithStart "DTSTART;TZID=Europe/Zurich:19960918T143000\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\n")
      calendar `shouldBe` expected
    it "keeps the quotes of a TZID that refers to its VTIMEZONE" $ do
      let calendarWithZoneAndStart start =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                "PRODID:Example\r\n",
                "VERSION:2.0\r\n",
                "BEGIN:VEVENT\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "UID:0\r\n",
                start,
                "END:VEVENT\r\n",
                "BEGIN:VTIMEZONE\r\n",
                "TZID:Europe/Zurich\r\n",
                "BEGIN:STANDARD\r\n",
                "DTSTART:19700101T000000\r\n",
                "TZOFFSETFROM:+0100\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n",
                "END:VTIMEZONE\r\n",
                "END:VCALENDAR\r\n"
              ]
      calendar <- shouldConformStrict $ parseVCalendar (calendarWithZoneAndStart "DTSTART;TZID=\"Europe/Zurich\":19960918T143000\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithZoneAndStart "DTSTART;TZID=Europe/Zurich:19960918T143000\r\n")
      shouldBeValid calendar
      renderVCalendar calendar `shouldBe` T.replace "DTSTART;TZID=Europe/Zurich" "DTSTART;TZID=\"Europe/Zurich\"" (renderVCalendar expected)
    it "refers to a VTIMEZONE whose TZID differs only in case, unquoted" $ do
      let calendarWithZoneAndStart start =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                "PRODID:Example\r\n",
                "VERSION:2.0\r\n",
                "BEGIN:VEVENT\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "UID:0\r\n",
                start,
                "END:VEVENT\r\n",
                "BEGIN:VTIMEZONE\r\n",
                "TZID:Europe/Zurich\r\n",
                "BEGIN:STANDARD\r\n",
                "DTSTART:19700101T000000\r\n",
                "TZOFFSETFROM:+0100\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n",
                "END:VTIMEZONE\r\n",
                "END:VCALENDAR\r\n"
              ]
      calendar <- shouldConformStrict $ parseVCalendar (calendarWithZoneAndStart "DTSTART;TZID=europe/zurich:19960918T143000\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithZoneAndStart "DTSTART;TZID=Europe/Zurich:19960918T143000\r\n")
      calendar `shouldBe` expected
    it "keeps the case of a TZID that differs from its VTIMEZONE only in case, unquoted" $ do
      let calendarWithZoneAndStart start =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                "PRODID:Example\r\n",
                "VERSION:2.0\r\n",
                "BEGIN:VEVENT\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "UID:0\r\n",
                start,
                "END:VEVENT\r\n",
                "BEGIN:VTIMEZONE\r\n",
                "TZID:Europe/Zurich\r\n",
                "BEGIN:STANDARD\r\n",
                "DTSTART:19700101T000000\r\n",
                "TZOFFSETFROM:+0100\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n",
                "END:VTIMEZONE\r\n",
                "END:VCALENDAR\r\n"
              ]
      calendar <- shouldConformStrict $ parseVCalendar (calendarWithZoneAndStart "DTSTART;TZID=europe/zurich:19960918T143000\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithZoneAndStart "DTSTART;TZID=Europe/Zurich:19960918T143000\r\n")
      renderVCalendar calendar `shouldBe` T.replace "DTSTART;TZID=Europe/Zurich" "DTSTART;TZID=europe/zurich" (renderVCalendar expected)
    it "does not refer to a VTIMEZONE whose TZID differs in case, quoted" $ do
      let calendarWithZoneAndStart start =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                "PRODID:Example\r\n",
                "VERSION:2.0\r\n",
                "BEGIN:VEVENT\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "UID:0\r\n",
                start,
                "END:VEVENT\r\n",
                "BEGIN:VTIMEZONE\r\n",
                "TZID:Europe/Zurich\r\n",
                "BEGIN:STANDARD\r\n",
                "DTSTART:19700101T000000\r\n",
                "TZOFFSETFROM:+0100\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n",
                "END:VTIMEZONE\r\n",
                "END:VCALENDAR\r\n"
              ]
      case runConformStrict $ parseVCalendar (calendarWithZoneAndStart "DTSTART;TZID=\"europe/zurich\":19960918T143000\r\n") of
        Left _ -> pure ()
        Right calendar -> expectationFailure $ ppShow calendar
      calendar <- shouldConformLenient $ parseVCalendar (calendarWithZoneAndStart "DTSTART;TZID=\"europe/zurich\":19960918T143000\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithZoneAndStart "DTSTART:19960918T143000\r\n")
      calendar `shouldBe` expected
    -- [section 3.7.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.7.3)
    --
    -- @
    -- This property SHOULD NOT be used to alter the interpretation of an
    -- iCalendar object beyond the semantics specified in this memo.  For
    -- example, it is not to be used to further the understanding of non-
    -- standard properties.
    -- @
    it "parses a calendar with non-standard properties in the same way whatever its PRODID" $ do
      -- The time zone without a VTIMEZONE needs fixes, and the second
      -- X-WR-TIMEZONE gives a warning.
      let calendarFrom :: ProductIdentifier -> T.Text
          calendarFrom productIdentifier =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                renderPropertyText productIdentifier,
                "VERSION:2.0\r\n",
                "X-WR-CALNAME:Example\r\n",
                "X-WR-TIMEZONE:America/New_York\r\n",
                "X-WR-TIMEZONE:Europe/Zurich\r\n",
                "BEGIN:VEVENT\r\n",
                "DTSTAMP:20200101T000000Z\r\n",
                "DTSTART;TZID=America/New_York:20200102T000000\r\n",
                "DTEND;TZID=America/New_York:20200103T000000\r\n",
                "UID:0\r\n",
                "X-MICROSOFT-CDO-ALLDAYEVENT:TRUE\r\n",
                "END:VEVENT\r\n",
                "END:VCALENDAR\r\n"
              ]
      -- A workaround for one producer would look for an identifier that is in
      -- use, which a generator does not come up with.
      let genProductIdentifier =
            oneof
              [ genValid,
                elements
                  [ ProductIdentifier "-//Apple Inc.//macOS 15.0//EN",
                    ProductIdentifier "-//Google Inc//Google Calendar 70.9054//EN",
                    ProductIdentifier "-//Microsoft Corporation//Outlook 16.0 MIMEDIR//EN"
                  ]
              ]
      forAll genProductIdentifier $ \productIdentifier ->
        case runConformLenient $ parseVCalendar $ calendarFrom $ ProductIdentifier "Example" of
          Left err -> expectationFailure $ displayException err
          Right (calendar, notes) -> do
            notesFixableErrors notes
              `shouldBe` [ ICalParseFixableErrorCalendar (CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone "America/New_York"),
                           ICalParseFixableErrorCalendar (CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone "America/New_York")
                         ]
            length (notesWarnings notes) `shouldBe` 1
            runConformLenient (parseVCalendar (calendarFrom productIdentifier))
              `shouldBe` Right (calendar {calendarProductIdentifier = productIdentifier}, notes)
    -- [RFC 9253 section 9.1](https://datatracker.ietf.org/doc/html/rfc9253#section-9.1)
    --
    -- @
    -- Deletion of the target component, for example, the target of a
    -- FIRST, NEXT, or temporal relationship, can result in broken links.
    -- @
    it "keeps the relationships to a component that is not in the calendar" $ do
      let input =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                "PRODID:Example\r\n",
                "VERSION:2.0\r\n",
                "BEGIN:VEVENT\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "DTSTART:19960918T143000Z\r\n",
                "RELATED-TO;RELTYPE=FINISHTOSTART:deleted\r\n",
                "RELATED-TO;RELTYPE=FIRST:deleted\r\n",
                "RELATED-TO;RELTYPE=NEXT:deleted\r\n",
                "UID:kept\r\n",
                "END:VEVENT\r\n",
                "END:VCALENDAR\r\n"
              ]
      calendar <- shouldConformStrict $ parseVCalendar input
      shouldBeValid calendar
      calendar
        `shouldBe` (makeCalendar (ProductIdentifier "Example"))
          { calendarEvents =
              [ (makeEvent (UID "kept") (DateTimeStamp (WholeUTCTime (fromGregorian 1996 07 04) (12 * 3600))))
                  { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeUTC (WholeUTCTime (fromGregorian 1996 09 18) (14 * 3600 + 30 * 60)))),
                    eventRelatedTos =
                      S.fromList
                        [ (makeRelatedTo (UID "deleted")) {relatedToRelationshipType = RelationshipTypeFirst},
                          (makeRelatedTo (UID "deleted")) {relatedToRelationshipType = RelationshipTypeNext},
                          (makeRelatedTo (UID "deleted")) {relatedToRelationshipType = RelationshipTypeFinishToStart}
                        ]
                  }
              ]
          }
      renderVCalendar calendar `textShouldBe` input
    it "keeps the properties that it has no field for" $ do
      let input =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                "PRODID:Example\r\n",
                "VERSION:2.0\r\n",
                "X-WR-CALNAME:Example\r\n",
                "BEGIN:VEVENT\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "DTSTART:19960918T143000Z\r\n",
                "FOO;X-PARAM=a,\"b\":bar\r\n",
                "UID:0\r\n",
                "X-EVENT:a\\,b\r\n",
                "X-EVENT:c\r\n",
                "BEGIN:VALARM\r\n",
                "ACTION:AUDIO\r\n",
                "TRIGGER:-PT5M\r\n",
                "X-ALARM:a\r\n",
                "END:VALARM\r\n",
                "END:VEVENT\r\n",
                "BEGIN:VFREEBUSY\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "UID:2\r\n",
                "X-FREEBUSY:a\r\n",
                "END:VFREEBUSY\r\n",
                "BEGIN:VJOURNAL\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "UID:3\r\n",
                "X-JOURNAL:a\r\n",
                "END:VJOURNAL\r\n",
                "BEGIN:VTIMEZONE\r\n",
                "TZID:Example\r\n",
                "X-TIMEZONE:a\r\n",
                "BEGIN:STANDARD\r\n",
                "DTSTART:19700101T000000\r\n",
                "TZOFFSETFROM:+0100\r\n",
                "TZOFFSETTO:+0100\r\n",
                "X-OBSERVANCE:a\r\n",
                "END:STANDARD\r\n",
                "END:VTIMEZONE\r\n",
                "BEGIN:VTODO\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                "UID:4\r\n",
                "X-TODO:a\r\n",
                "END:VTODO\r\n",
                "END:VCALENDAR\r\n"
              ]
      calendar <- shouldConformStrict $ parseVCalendar input
      renderVCalendar calendar `textShouldBe` input
    it "refuses a property that ical knows in a component that does not allow it, when parsing strictly" $
      case runConformStrict $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\nTZOFFSETFROM:+0100\r\n") of
        Left _ -> pure ()
        Right calendar -> expectationFailure $ ppShow calendar
    it "omits a property that ical knows from a component that does not allow it, when parsing leniently" $ do
      let journal property =
            T.concat
              [ "BEGIN:VCALENDAR\r\n",
                "PRODID:Example\r\n",
                "VERSION:2.0\r\n",
                "BEGIN:VJOURNAL\r\n",
                "DTSTAMP:19960704T120000Z\r\n",
                property,
                "UID:0\r\n",
                "END:VJOURNAL\r\n",
                "END:VCALENDAR\r\n"
              ]
      calendar <- shouldConformLenient $ parseVCalendar (journal "GEO:1.0;2.0\r\n")
      expected <- shouldConformStrict $ parseVCalendar (journal "")
      calendar `shouldBe` expected
    it "parses a property that it has no field for by the value type that its VALUE parameter gives" $ do
      calendar <- shouldConformStrict $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\nX-A;VALUE=DATE;X-B=c:20000101\r\n")
      map eventOtherProperties (calendarEvents calendar)
        `shouldBe` [ M.singleton
                       "X-A"
                       ( OtherProperty
                           { otherPropertyValue = OtherPropertyValueDate (pure (Date (fromGregorian 2000 1 1))),
                             otherPropertyParameters = M.singleton "X-B" ((ParamValueUnquoted "c" :| []) :| [])
                           }
                           :| []
                       )
                   ]
    it "omits a property that it has no field for whose value does not fit its value type, when parsing leniently" $ do
      calendar <- shouldConformLenient $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\nX-A;VALUE=DATE:a\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\n")
      calendar `shouldBe` expected
    it "omits a property that it has no field for whose value type is not a token, when parsing leniently" $ do
      calendar <- shouldConformLenient $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\nX-A;VALUE=\"A B\":a\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\n")
      calendar `shouldBe` expected
    it "makes a date-time floating in a property that it has no field for, when its TZID has no VTIMEZONE" $ do
      calendar <- shouldConformLenient $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\nX-A;VALUE=DATE-TIME;TZID=Europe/Zurich:19960918T143000\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithStart "DTSTART:19960918T143000\r\nX-A;VALUE=DATE-TIME:19960918T143000\r\n")
      calendar `shouldBe` expected
    -- [section 3.8.3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.3.1)
    --
    -- @
    -- This property specifies the text value that uniquely
    -- identifies the "VTIMEZONE" calendar component in the scope of an
    -- iCalendar object.
    -- @
    let calendarWithTimeZones tzids start =
          T.concat
            [ "BEGIN:VCALENDAR\r\n",
              "PRODID:Example\r\n",
              "VERSION:2.0\r\n",
              T.concat
                [ T.concat
                    [ "BEGIN:VTIMEZONE\r\n",
                      "TZID:",
                      tzid,
                      "\r\n",
                      "BEGIN:STANDARD\r\n",
                      "DTSTART:19671029T020000\r\n",
                      "TZOFFSETFROM:-0400\r\n",
                      "TZOFFSETTO:-0500\r\n",
                      "END:STANDARD\r\n",
                      "END:VTIMEZONE\r\n"
                    ]
                | tzid <- tzids
                ],
              "BEGIN:VEVENT\r\n",
              "DTSTAMP:19960704T120000Z\r\n",
              "UID:0\r\n",
              start,
              "END:VEVENT\r\n",
              "END:VCALENDAR\r\n"
            ]
    it "is not valid with two VTIMEZONEs with the same TZID" $ do
      calendar <- shouldConformStrict $ parseVCalendar (calendarWithTimeZones ["A"] "DTSTART:19960918T143000\r\n")
      shouldBeInvalid calendar {calendarTimeZones = calendarTimeZones calendar ++ calendarTimeZones calendar}
    it "refuses two VTIMEZONEs with the same TZID, when parsing strictly" $
      case runConformStrict $ parseVCalendar (calendarWithTimeZones ["A", "A"] "DTSTART:19960918T143000\r\n") of
        Left _ -> pure ()
        Right calendar -> expectationFailure $ ppShow calendar
    it "omits a VTIMEZONE whose TZID another one has, when parsing leniently" $ do
      calendar <- shouldConformLenient $ parseVCalendar (calendarWithTimeZones ["A", "A"] "DTSTART:19960918T143000\r\n")
      expected <- shouldConformStrict $ parseVCalendar (calendarWithTimeZones ["A"] "DTSTART:19960918T143000\r\n")
      calendar `shouldBe` expected
    -- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
    --
    -- @
    -- Property parameter values that are not in quoted-strings are case-
    -- insensitive.
    -- @
    it "refuses two VTIMEZONEs whose TZIDs differ in case only, when parsing strictly" $
      case runConformStrict $ parseVCalendar (calendarWithTimeZones ["a", "A"] "DTSTART:19960918T143000\r\n") of
        Left _ -> pure ()
        Right calendar -> expectationFailure $ ppShow calendar

  describe "renderVCalendar" $
    it "roundtrips with parseVCalendar" $
      forAllValid $ \vCalendar -> do
        let rendered = renderVCalendar vCalendar
        let ctx = unlines ["Rendered VCALENDAR:", T.unpack rendered]
        context ctx $ do
          vCalendar' <- shouldConform $ parseVCalendar rendered
          vCalendar' `shouldBe` vCalendar

  describe "renderICalendar" $
    it "roundtrips with parseICalendar" $
      forAllValid $ \iCalendar ->
        let rendered = renderICalendar iCalendar
            ctx = unlines ["Rendered VCALENDAR stream:", T.unpack rendered]
         in context ctx $ do
              iCalendar' <- shouldConform $ parseICalendar rendered
              iCalendar' `shouldBe` iCalendar

  describe "renderICalendarByteString" $
    it "roundtrips with parseICalendarByteString" $
      forAllValid $ \iCalendar -> do
        let rendered = renderICalendarByteString iCalendar
        context (show rendered) $ do
          iCalendar' <- shouldConform $ parseICalendarByteString rendered
          iCalendar' `shouldBe` iCalendar

  describe "parsePropertyFromText" $ do
    it "parses a property" $ do
      actual <- shouldConformStrict $ parsePropertyFromText "SUMMARY:Example\r\n"
      actual `shouldBe` makeSummary "Example"
    -- [check:tag ICalParseErrorContentLine] Make sure that this still reaches the error.
    it "refuses an empty text" $
      runConformLenient (parsePropertyFromText "" :: Conform ICalParseError ICalParseFixableError ICalParseWarning Summary)
        `shouldBe` Left (ICalParseErrorContentLine "No unfolded lines.")
    it "refuses two properties" $
      runConformLenient (parsePropertyFromText "SUMMARY:a\r\nSUMMARY:b\r\n" :: Conform ICalParseError ICalParseFixableError ICalParseWarning Summary)
        `shouldBe` Left (ICalParseErrorContentLine "More than one unfolded line.")
    it "refuses a property name outside of ASCII" $
      runConformLenient (parsePropertyFromText "X-\196RGER:a\r\n" :: Conform ICalParseError ICalParseFixableError ICalParseWarning Summary)
        `shouldBe` Left (ICalParseErrorContentLine "The property name contains letters outside of ASCII.")

  describe "renderPropertyText" $
    it "renders a property" $
      renderPropertyText (makeSummary "Example") `shouldBe` "SUMMARY:Example\r\n"
