{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module ICalSpec (spec) where

import Conformance
import Conformance.TestUtils
import Control.Exception
import Control.Monad
import qualified Data.ByteString as SB
import qualified Data.Text as T
import Data.Time
import ICal
import ICal.Component.Gen ()
import Path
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
  let exampleText =
        T.pack $
          concatMap
            (<> "\r\n")
            [ "BEGIN:VCALENDAR",
              "VERSION:2.0",
              "PRODID:-//hacksw/handcal//NONSGML v1.0//EN",
              "BEGIN:VEVENT",
              "UID:19970610T172345Z-AF23B2@example.com",
              "DTSTAMP:19970610T172345Z",
              "DTSTART:19970714T170000Z",
              "DTEND:19970715T040000Z",
              "SUMMARY:Bastille Day Party",
              "END:VEVENT",
              "END:VCALENDAR"
            ]
  let expectedICal =
        [ (makeCalendar (ProductIdentifier "-//hacksw/handcal//NONSGML v1.0//EN"))
            { calendarEvents =
                [ ( makeEvent
                      (UID "19970610T172345Z-AF23B2@example.com")
                      ( DateTimeStamp
                          ( DateTimeUTC
                              ( localTimeToUTC
                                  utc
                                  ( LocalTime
                                      (fromGregorian 1997 06 10)
                                      (TimeOfDay 17 23 45)
                                  )
                              )
                          )
                      )
                  )
                    { eventDateTimeStart =
                        Just
                          ( DateTimeStartDateTime
                              ( DateTimeUTC
                                  ( localTimeToUTC
                                      utc
                                      ( LocalTime
                                          (fromGregorian 1997 07 14)
                                          (TimeOfDay 17 00 00)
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
                                      ( localTimeToUTC
                                          utc
                                          ( LocalTime
                                              (fromGregorian 1997 07 15)
                                              (TimeOfDay 04 00 00)
                                          )
                                      )
                                  )
                              )
                          )
                    }
                ]
            }
        ]
  it "renders this example from the spec correctly" $ do
    actual <- shouldConformStrict $ parseICalendar (renderICalendar expectedICal)
    expected <- shouldConformStrict $ parseICalendar exampleText
    actual `shouldBe` expected

  it "parses this example from the spec correctly" $ do
    iCalendar <- shouldConformStrict $ parseICalendar exampleText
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
      map (\c -> (length (calendarEvents c), length (calendarTodos c), length (calendarJournals c), length (calendarFreeBusys c), length (calendarTimeZones c))) calendars `shouldBe` [(1, 0, 0, 0, 0)]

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
    --     DTSTART:19671029T020000
    --     RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU;UNTIL=20061029T060000Z
    --     TZOFFSETFROM:-0400
    --     TZOFFSETTO:-0500
    --     TZNAME:EST
    --     END:STANDARD
    --     BEGIN:DAYLIGHT
    --     DTSTART:19870405T020000
    --     RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=1SU;UNTIL=20060402T070000Z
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
    it "parses example 2" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-2.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      map (\c -> (length (calendarEvents c), length (calendarTodos c), length (calendarJournals c), length (calendarFreeBusys c), length (calendarTimeZones c))) calendars `shouldBe` [(1, 0, 0, 0, 1)]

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
      map (\c -> (length (calendarEvents c), length (calendarTodos c), length (calendarJournals c), length (calendarFreeBusys c), length (calendarTimeZones c))) calendars `shouldBe` [(1, 0, 0, 0, 0)]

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
    --     TRIGGER;VALUE=DATE-TIME:19980403T120000Z
    --     ATTACH;FMTTYPE=audio/basic:http://example.com/pub/audio-
    --      files/ssbanner.aud
    --     REPEAT:4
    --     DURATION:PT1H
    --     END:VALARM
    --     END:VTODO
    --     END:VCALENDAR
    -- @
    it "parses example 4" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-4.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      map (\c -> (length (calendarEvents c), length (calendarTodos c), length (calendarJournals c), length (calendarFreeBusys c), length (calendarTimeZones c))) calendars `shouldBe` [(0, 1, 0, 0, 0)]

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
    --             Definition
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
      map (\c -> (length (calendarEvents c), length (calendarTodos c), length (calendarJournals c), length (calendarFreeBusys c), length (calendarTimeZones c))) calendars `shouldBe` [(0, 0, 1, 0, 0)]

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
    --     UID:19970901T115957Z-76A912@example.com
    --     DTSTAMP:19970901T120000Z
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
    -- The test file also has a COMMENT, which says that its UID and DTSTAMP
    -- come from erratum 4149.
    it "parses example 6" $ do
      contents <- SB.readFile "test_resources/calendar/valid/spec-4-6.ics"
      calendars <- shouldConformStrict $ parseICalendarByteString contents
      map (\c -> (length (calendarEvents c), length (calendarTodos c), length (calendarJournals c), length (calendarFreeBusys c), length (calendarTimeZones c))) calendars `shouldBe` [(0, 0, 0, 1, 0)]

  -- Tests based on example calendars
  let calendarValidDir = [reldir|test_resources/calendar/valid|]
  scenarioDirRecur calendarValidDir $ \rf -> do
    let calFile = fromRelFile (calendarValidDir </> rf)
    it "can parse this calendar" $ do
      contents <- SB.readFile calFile
      ical <- shouldConformStrict $ parseICalendarByteString contents
      shouldBeValid ical
      let rendered = renderICalendarByteString ical
      context (show rendered) $ do
        ical' <- shouldConformStrict $ parseICalendarByteString rendered
        ical' `shouldBe` ical

  let calendarFixableDir = [reldir|test_resources/calendar/fixable|]
  scenarioDirRecur calendarFixableDir $ \rf -> do
    let calFile = fromRelFile (calendarFixableDir </> rf)
    it "cannot parse this calendar strictly" $ do
      contents <- SB.readFile calFile
      case runConformStrict $ parseICalendarByteString contents of
        Left _ -> pure ()
        Right ical -> expectationFailure $ unlines ["Should have failed but succeeded in parsing this ical:", ppShow ical]

    it "can parse this calendar leniently and turn it into something valid that can be parsed strictly" $ do
      contents <- SB.readFile calFile
      ical <- shouldConformLenient $ parseICalendarByteString contents
      shouldBeValid ical
      let rendered = renderICalendarByteString ical
      ical' <- shouldConformStrict $ parseICalendarByteString rendered
      ical' `shouldBe` ical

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

  describe "parseVCalendar" $ do
    let calendarText =
          T.concat
            [ "BEGIN:VCALENDAR\r\n",
              "PRODID:Example\r\n",
              "VERSION:2.0\r\n",
              "END:VCALENDAR\r\n"
            ]
    it "refuses content lines after the calendar when parsing strictly" $
      case runConformStrict $ parseVCalendar (T.concat [calendarText, calendarText]) of
        Left _ -> pure ()
        Right calendar -> expectationFailure $ ppShow calendar
    it "omits content lines after the calendar when parsing leniently" $ do
      calendar <- shouldConformLenient $ parseVCalendar (T.concat [calendarText, calendarText])
      expected <- shouldConformStrict $ parseVCalendar calendarText
      calendar `shouldBe` expected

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
