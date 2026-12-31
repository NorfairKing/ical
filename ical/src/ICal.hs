{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-duplicate-exports #-}

-- | An implementation of iCalendar, as specified in RFC 5545 and extended by
-- RFC 6868, RFC 7986 and RFC 9253.
--
-- Other applications may not support the extensions, so you may want to decide
-- for each of them whether to use it.
-- Types, fields and constructors come from RFC 5545, unless their documentation
-- says that they come from another RFC or from none.
--
-- The comments quote these specifications verbatim, next to the code that
-- implements what they quote.
--
-- [RFC 6868 section 1](https://datatracker.ietf.org/doc/html/rfc6868#section-1)
--
-- @
-- As more and more extensions are being developed for these data
-- formats, there is a need to allow at least double-quotes and line
-- feeds to be included in parameter values.  The \-escaping mechanism
-- used for property text values is not defined for use with parameter
-- values and cannot be easily used in a backwards-compatible manner.
-- This specification defines a new character escaping mechanism,
-- compatible with existing parsers and chosen to minimize any impact on
-- existing data.
-- @
--
-- [RFC 7986 section 1](https://datatracker.ietf.org/doc/html/rfc7986#section-1)
--
-- @
-- order to support and enhance capabilities.  This specification
-- collects a number of these ad hoc extensions and uses the new IANA
-- registry capability defined in [RFC5545] to register standard
-- variants with clearly defined definitions and semantics.  In
-- addition, some new elements are introduced for features that vendors
-- have recently been requesting.
-- @
--
-- [RFC 9253 section 1.1](https://datatracker.ietf.org/doc/html/rfc9253#section-1.1)
--
-- @
-- The RELTYPE parameter is extended to take new values defining
-- temporal relationships, a GAP parameter is defined to provide lead
-- and lag values, and RELATED-TO is extended to allow URI values.
-- These changes allow the RELATED-TO property to define a richer set of
-- relationships useful for project management.
-- @
--
-- [RFC 5545 section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
--
-- @
-- The key words "MUST", "MUST NOT", "REQUIRED", "SHALL", "SHALL NOT",
-- "SHOULD", "SHOULD NOT", "RECOMMENDED", "MAY", and "OPTIONAL" in this
-- document are to be interpreted as described in [RFC2119].
--
-- This memo makes use of both a descriptive prose and a more formal
-- notation for defining the calendaring and scheduling format.
--
-- The notation used in this memo is the ABNF notation of [RFC5234].
-- Readers intending on implementing the format defined in this memo
-- should be familiar with this notation in order to properly interpret
-- the specifications of this memo.
--
-- All numeric values used in this memo are given in decimal notation.
--
-- All names of properties, property parameters, enumerated property
-- values, and property parameter values are case-insensitive.  However,
-- all other property values are case-sensitive, unless otherwise
-- stated.
--
--    Note: All indented editorial notes, such as this one, are intended
--    to provide the reader with additional information.  The
--    information is not essential to the building of an implementation
--    conformant with this memo.  The information is provided to
--    highlight a particular feature or characteristic of the memo.
--
-- The format for the iCalendar object is based on the syntax of the
-- text/directory media type [RFC2425].  While the iCalendar object is
-- not a profile of the text/directory media type [RFC2425], it does
-- reuse a number of the elements from the [RFC2425] specification.
-- @
--
-- [RFC 5545 section 3](https://datatracker.ietf.org/doc/html/rfc5545#section-3)
--
-- @
-- The following sections define the details of a Calendaring and
-- Scheduling Core Object Specification.  The Calendaring and Scheduling
-- Core Object is a collection of calendaring and scheduling
-- information.  Typically, this information will consist of an
-- iCalendar stream with one or more iCalendar objects.  The body of the
-- iCalendar object consists of a sequence of calendar properties and
-- one or more calendar components.
--
-- Section 3.1 defines the content line format; Section 3.2 defines the
-- property parameter format; Section 3.3 defines the data types for
-- property values; Section 3.4 defines the iCalendar object format;
-- Section 3.5 defines the iCalendar property format; Section 3.6
-- defines the calendar component format; Section 3.7 defines calendar
-- properties; and Section 3.8 defines calendar component properties.
--
-- This information is intended to be an integral part of the MIME
-- content type registration.  In addition, this information can be used
-- independent of such content registration.  In particular, this memo
-- has direct applicability for use as a calendaring and scheduling
-- exchange format in file-, memory-, or network-based transport
-- mechanisms.
-- @
--
-- [section 5](https://datatracker.ietf.org/doc/html/rfc5545#section-5)
--
-- @
-- 3.  When a calendar user receives multiple requests for the same
--     calendar component (e.g., REQUEST for a "VEVENT" calendar
--     component) as a result of being on multiple mailing lists
--     specified by "ATTENDEE" properties in the request, they SHOULD
--     respond to only one of the requests.  The calendar user SHOULD
--     also specify (using the "MEMBER" parameter of the "ATTENDEE"
--     property) of which mailing list they are a member.
-- @
--
-- This library reads and writes calendars, and leaves responding to
-- requests to the applications that use it.
module ICal
  ( -- * Calendar
    ICalendar,
    Calendar (..),

    -- ** Rendering
    renderICalendarByteString,
    renderICalendar,

    -- ** Parsing
    parseICalendarByteString,
    parseICalendar,

    -- *** Errors
    ICalParseError (..),
    ICalParseFixableError (..),
    ICalParseWarning (..),

    -- *** Running a 'Conform'
    runConformStrict,
    runConform,
    runConformLenient,
    runConformFlexible,

    -- * Helpers

    -- ** Components
    parseComponentFromText,
    renderComponentText,

    -- ** Properties
    parsePropertyFromText,
    renderPropertyText,

    -- * Reexports
    module ICal,
    module ICal.PropertyType,
    module ICal.WholeTime,
    module ICal.Property,
    module ICal.Property.Other,
    module ICal.Component,
    module ICal.Parameter,
    module ICal.UnfoldedLine,
    module ICal.ContentLine,
  )
where

import Conformance
import Control.Exception
import Data.ByteString (ByteString)
import qualified Data.DList as DList
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Void
import ICal.Component
import ICal.ContentLine
import ICal.Parameter
import ICal.Property
import ICal.Property.Other
import ICal.PropertyType
import ICal.UnfoldedLine
import ICal.WholeTime

-- | MIME Content type
--
-- [section 1](https://datatracker.ietf.org/doc/html/rfc5545#section-1)
--
-- @
-- The iCalendar format is suitable as an exchange format between
-- applications or systems.  The format is defined in terms of a MIME
-- content type.
-- @
--
-- [section 3.1.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.4)
--
-- @
-- The "charset" Content-Type parameter MUST be used in MIME transports
-- to specify the charset being used.
-- @
--
-- > icalContentType = "text/calendar; charset=utf-8"
icalContentType :: ByteString
icalContentType = "text/calendar; charset=utf-8"

-- | An iCalendar stream, which has at least one calendar.
type ICalendar = NonEmpty Calendar

-- | Unfixable parse error
--
-- Use 'displayException'@ :: ICalParseError -> String@ to display this error nicely.
data ICalParseError
  = ICalParseErrorTextDecoding !TE.UnicodeException
  | ICalParseErrorUnfolding !UnfoldingError
  | ICalParseErrorContentLine !String
  | ICalParseErrorCalendar !CalendarParseError
  deriving (Show, Eq)

instance Exception ICalParseError where
  displayException = \case
    -- [check:ref ICalParseErrorTextDecoding]
    ICalParseErrorTextDecoding e -> displayException e
    -- [check:ref ICalParseErrorUnfolding]
    ICalParseErrorUnfolding ue -> displayException ue
    -- [check:ref ICalParseErrorContentLine]
    ICalParseErrorContentLine s -> s
    -- [check:ref ICalParseErrorCalendar]
    ICalParseErrorCalendar peb -> displayException peb

-- | Fixable parse error
--
-- Use 'displayException'@ :: ICalParseFixableError -> String@ to display this error nicely.
data ICalParseFixableError
  = ICalParseFixableErrorUnfolding !UnfoldingFixableError
  | ICalParseFixableErrorContentLine !ContentLineFixableError
  | ICalParseFixableErrorCalendar !CalendarParseFixableError
  deriving (Show, Eq)

instance Exception ICalParseFixableError where
  displayException = \case
    -- [check:ref ICalParseFixableErrorUnfolding]
    ICalParseFixableErrorUnfolding fe -> displayException fe
    -- [check:ref ICalParseFixableErrorContentLine]
    ICalParseFixableErrorContentLine fe -> displayException fe
    -- [check:ref ICalParseFixableErrorCalendar]
    ICalParseFixableErrorCalendar fe -> displayException fe

-- | Parse warning
--
-- Use 'displayException'@ :: ICalParseWarning -> String@ to display this error nicely.
data ICalParseWarning = ICalParseWarningCalendar !CalendarParseWarning
  deriving (Show, Eq)

instance Exception ICalParseWarning where
  displayException = \case
    ICalParseWarningCalendar pw -> displayException pw

-- | Parse an ICalendar from a ByteString, assuming UTF8 encoding
--
-- UTF8 is the default character encoding according to the spec:
--
-- [section 3.1.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.4)
--
-- @
-- 3.1.4.  Character Set
--
-- There is not a property parameter to declare the charset used in a
-- property value.  The default charset for an iCalendar stream is UTF-8
-- as defined in [RFC3629].
--
-- The "charset" Content-Type parameter MUST be used in MIME transports
-- to specify the charset being used.
-- @
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
parseICalendarByteString ::
  ByteString ->
  Conform
    ICalParseError
    ICalParseFixableError
    ICalParseWarning
    ICalendar
parseICalendarByteString contents = do
  textContents <- conformMapAll ICalParseErrorTextDecoding ICalParseFixableErrorUnfolding absurd $ decodeFoldedText contents
  parseICalendar textContents

-- | Parse a @VCALENDAR@ stream
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
--
-- Prefer 'parseICalendarByteString' if you have the octets: decoding them
-- yourself fails on a line that is folded in the middle of a character.
parseICalendar ::
  Text ->
  Conform
    ICalParseError
    ICalParseFixableError
    ICalParseWarning
    ICalendar
parseICalendar contents = do
  unfoldedLines <- conformMapAll ICalParseErrorUnfolding ICalParseFixableErrorUnfolding absurd $ parseUnfoldedLines contents
  contentLines <- fmap catMaybes $ conformMapAll ICalParseErrorContentLine ICalParseFixableErrorContentLine absurd $ mapM conformContentLineFromUnfoldedLine unfoldedLines
  conformMapAll ICalParseErrorCalendar ICalParseFixableErrorCalendar ICalParseWarningCalendar $ parseICalendarFromContentLines contentLines

-- | Parse a single @VCALENDAR@
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
--              icalbody
--              "END" ":" "VCALENDAR" CRLF
-- @
parseVCalendar ::
  Text ->
  Conform
    ICalParseError
    ICalParseFixableError
    ICalParseWarning
    Calendar
parseVCalendar contents = do
  unfoldedLines <- conformMapAll ICalParseErrorUnfolding ICalParseFixableErrorUnfolding absurd $ parseUnfoldedLines contents
  contentLines <- fmap catMaybes $ conformMapAll ICalParseErrorContentLine ICalParseFixableErrorContentLine absurd $ mapM conformContentLineFromUnfoldedLine unfoldedLines
  conformMapAll ICalParseErrorCalendar ICalParseFixableErrorCalendar ICalParseWarningCalendar $ parseVCalendarFromContentLines contentLines

-- | Render an ICalendar as a ByteString using the UTF8 encoding.
--
-- UTF8 is the default character encoding according to the spec:
--
-- [section 3.1.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.4)
--
-- @
-- 3.1.4.  Character Set
--
-- There is not a property parameter to declare the charset used in a
-- property value.  The default charset for an iCalendar stream is UTF-8
-- as defined in [RFC3629].
--
-- The "charset" Content-Type parameter MUST be used in MIME transports
-- to specify the charset being used.
-- @
--
-- [section 6](https://datatracker.ietf.org/doc/html/rfc5545#section-6)
--
-- @
-- Applications MUST generate iCalendar streams in the UTF-8 charset and
-- MUST accept an iCalendar stream in the UTF-8 or US-ASCII charset.
-- @
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
renderICalendarByteString :: ICalendar -> ByteString
renderICalendarByteString = TE.encodeUtf8 . renderICalendar

-- | Render a @VCALENDAR@ stream
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
renderICalendar :: ICalendar -> Text
renderICalendar =
  renderUnfoldedLines
    . map renderContentLineToUnfoldedLine
    . DList.toList
    . iCalendarB

-- | Render a single @VCALENDAR@
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalobject = "BEGIN" ":" "VCALENDAR" CRLF
--              icalbody
--              "END" ":" "VCALENDAR" CRLF
-- @
renderVCalendar :: Calendar -> Text
renderVCalendar = renderICalendar . NE.singleton

-- | Parse an individual component from Text directly
--
-- You probably don't want to use this.
-- The spec defines what a whole stream looks like as text, and an individual
-- component is not one.
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
parseComponentFromText ::
  (IsComponent component) =>
  Text ->
  Conform
    ICalParseError
    ICalParseFixableError
    ICalParseWarning
    component
parseComponentFromText contents = do
  unfoldedLines <- conformMapAll ICalParseErrorUnfolding ICalParseFixableErrorUnfolding absurd $ parseUnfoldedLines contents
  contentLines <- fmap catMaybes $ conformMapAll ICalParseErrorContentLine ICalParseFixableErrorContentLine absurd $ mapM conformContentLineFromUnfoldedLine unfoldedLines
  conformMapAll ICalParseErrorCalendar ICalParseFixableErrorCalendar ICalParseWarningCalendar $ parseComponentFromContentLines contentLines

-- | Render an individual component from Text directly
--
-- You probably don't want to use this.
-- The spec defines what a whole stream looks like as text, and an individual
-- component is not one.
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
renderComponentText :: (IsComponent component) => component -> Text
renderComponentText =
  renderUnfoldedLines
    . map renderContentLineToUnfoldedLine
    . DList.toList
    . uncurry renderGeneralComponent
    . namedComponentB

-- | Parse an individual property from Text directly
--
-- You probably don't want to use this.
-- The spec defines what a whole stream looks like as text, and an individual
-- property is not one.
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
parsePropertyFromText ::
  (IsProperty property) =>
  Text ->
  Conform
    ICalParseError
    ICalParseFixableError
    ICalParseWarning
    property
parsePropertyFromText contents = do
  unfoldedLines <- conformMapAll ICalParseErrorUnfolding ICalParseFixableErrorUnfolding absurd $ parseUnfoldedLines contents
  case unfoldedLines of
    [] -> unfixableError $ ICalParseErrorContentLine "No unfolded lines."
    [unfoldedLine] -> do
      mContentLine <- conformMapAll ICalParseErrorContentLine ICalParseFixableErrorContentLine absurd $ conformContentLineFromUnfoldedLine unfoldedLine
      contentLine <- maybe (unfixableError $ ICalParseErrorContentLine "The property name contains letters outside of ASCII.") pure mContentLine
      conformMapAll (ICalParseErrorContentLine . show @PropertyParseError) (ICalParseFixableErrorCalendar . CalendarParseFixableErrorProperty) absurd $ propertyContentLineP contentLine
    _ -> unfixableError $ ICalParseErrorContentLine "More than one unfolded line."

-- | Render an individual property from Text directly
--
-- You probably don't want to use this.
-- The spec defines what a whole stream looks like as text, and an individual
-- property is not one.
--
-- [section 3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.4)
--
-- @
-- icalstream = 1*icalobject
-- @
renderPropertyText :: (IsProperty property) => property -> Text
renderPropertyText =
  renderUnfoldedLines
    . (: [])
    . renderContentLineToUnfoldedLine
    . propertyContentLineB
