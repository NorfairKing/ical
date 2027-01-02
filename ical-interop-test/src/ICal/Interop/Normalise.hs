{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

-- | Map the different representations of the same value to one of them,
-- so that an implementation that renders a value in another, equivalent,
-- form does not count as a failure.
module ICal.Interop.Normalise
  ( normalise,
    normaliseContentOrder,
    normaliseDuration,
    normaliseFreeBusyIntervals,
    normaliseParamValue,
    normaliseExceptionDateTimes,
    normaliseRecurrenceDateTimes,
  )
where

import Data.Bits (toIntegralSized)
import qualified Data.CaseInsensitive as CI
import qualified Data.Char as Char
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Text as T
import ICal
import ICal.Interop.Everywhere
import qualified Network.URI as Network

normalise :: Calendar -> Calendar
normalise =
  normaliseComponentOrder
    . everywhere normaliseFreeBusyIntervals
    . everywhere normaliseUTCPeriod
    . everywhere normaliseCategories
    . everywhere normaliseResources
    . everywhere normaliseExceptionDateTimes
    . everywhere normaliseRecurrenceDateTimes
    . everywhere normaliseOtherPropertyValueType
    . everywhere normaliseParamValue
    . everywhere normaliseContentLineName
    . everywhere normaliseComponentName
    . everywhere normaliseParamName
    . everywhere normaliseDuration
    . everywhere (URI . normaliseURIScheme . unURI)
    . everywhere (CalAddress . normaliseURIScheme . unCalAddress)
    . everywhere normaliseFloatingPoint
    . everywhere normaliseGeographicPosition

-- | A FLOAT is a decimal number, so -0.0 is the same number as 0.0.
normaliseFloatingPoint :: FloatingPoint -> FloatingPoint
normaliseFloatingPoint (FloatingPoint d) = FloatingPoint (if d == 0 then 0 else d)

-- | The numbers of GEO are FLOATs too.
normaliseGeographicPosition :: GeographicPosition -> GeographicPosition
normaliseGeographicPosition (GeographicPosition latitude longitude) =
  GeographicPosition
    (if latitude == 0 then 0 else latitude)
    (if longitude == 0 then 0 else longitude)

-- | [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- All names of properties, property parameters, enumerated property
-- values and property parameter values are case-insensitive.  However,
-- all other property values are case-sensitive, unless otherwise
-- stated.
-- @
normaliseContentLineName :: ContentLineName -> ContentLineName
normaliseContentLineName = ContentLineName . CI.map T.toUpper . unContentLineName

-- | The names of components match in any case, because the grammar has them as
-- strings.
--
-- [RFC 5234 section 2.3](https://datatracker.ietf.org/doc/html/rfc5234#section-2.3)
--
-- @
-- NOTE:
--
--    ABNF strings are case insensitive and the character set for these
--    strings is US-ASCII.
-- @
normaliseComponentName :: ComponentName -> ComponentName
normaliseComponentName = ComponentName . CI.map T.toUpper . unComponentName

-- | A value type is a parameter value, which is case-insensitive by the same
-- sentence of section 3.1 as the names of properties.
--
-- [RFC 5545 section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- All names of properties, property parameters, enumerated property
-- values and property parameter values are case-insensitive.  However,
-- all other property values are case-sensitive, unless otherwise
-- stated.
-- @
normaliseOtherPropertyValueType :: OtherPropertyValue -> OtherPropertyValue
normaliseOtherPropertyValueType = \case
  OtherPropertyValueOther valueType raw -> OtherPropertyValueOther (ciToParamValue (CI.map T.toUpper (paramValueCI valueType))) raw
  OtherPropertyValueBinary v -> OtherPropertyValueBinary v
  OtherPropertyValueBoolean v -> OtherPropertyValueBoolean v
  OtherPropertyValueCalendarAddress v -> OtherPropertyValueCalendarAddress v
  OtherPropertyValueDate v -> OtherPropertyValueDate v
  OtherPropertyValueDateTime v -> OtherPropertyValueDateTime v
  OtherPropertyValueDuration v -> OtherPropertyValueDuration v
  OtherPropertyValueFloat v -> OtherPropertyValueFloat v
  OtherPropertyValueInteger v -> OtherPropertyValueInteger v
  OtherPropertyValuePeriod v -> OtherPropertyValuePeriod v
  OtherPropertyValueRecur v -> OtherPropertyValueRecur v
  OtherPropertyValueText v -> OtherPropertyValueText v
  OtherPropertyValueTime v -> OtherPropertyValueTime v
  OtherPropertyValueURI v -> OtherPropertyValueURI v
  OtherPropertyValueUTCOffset v -> OtherPropertyValueUTCOffset v
  OtherPropertyValueUID v -> OtherPropertyValueUID v
  OtherPropertyValueXMLReference v -> OtherPropertyValueXMLReference v

-- | The names of parameters are case-insensitive.
--
-- [RFC 5545 section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
-- All names of properties, property parameters, enumerated property
-- values and property parameter values are case-insensitive.  However,
-- all other property values are case-sensitive, unless otherwise
-- stated.
-- @
normaliseParamName :: ParamName -> ParamName
normaliseParamName = ParamName . CI.map T.toUpper . unParamName

-- | Nothing in RFC 5545 gives the order of the components of a calendar a
-- meaning, so implementations may reorder them.
--
-- [RFC 5545 section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
-- @
normaliseComponentOrder :: Calendar -> Calendar
normaliseComponentOrder c =
  c
    { calendarEvents = sort (calendarEvents c),
      calendarTodos = sort (calendarTodos c),
      calendarJournals = sort (calendarJournals c),
      calendarFreeBusys = sort (calendarFreeBusys c),
      calendarTimeZones = sort (calendarTimeZones c)
    }

-- | [section 3.8.2.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.6)
--
-- @
-- The "FREEBUSY" property can specify more than one value, separated
-- by the COMMA character.  In such cases, the "FREEBUSY" property
-- values MUST all be of the same "FBTYPE" property parameter type
-- (e.g., all values of a particular "FBTYPE" listed together in a
-- single property).
-- @
--
-- So a property with multiple periods means the same as one property per
-- period, each of the same type.
normaliseFreeBusyIntervals :: Set FreeBusyIntervals -> Set FreeBusyIntervals
normaliseFreeBusyIntervals =
  S.fromList
    . concatMap (\intervals -> map (\period -> intervals {freeBusyIntervals = period :| []}) (NE.toList (freeBusyIntervals intervals)))
    . S.toList

-- | [section 3.1.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1.2)
--
-- @
-- Some properties defined in the iCalendar object can have multiple
-- values.  The general rule for encoding multi-valued items is to
-- simply create a new content line for each value, including the
-- property name.  However, it should be noted that some properties
-- support encoding multiple values in a single property by separating
-- the values with a COMMA character.  Individual property definitions
-- should be consulted for determining whether a specific property
-- allows multiple values and in which of these two forms.  Multi-valued
-- properties MUST NOT be used to specify multiple language variants of
-- the same value.  Calendar applications SHOULD display all values.
-- @
--
-- So a property with multiple values means the same as one property per
-- value.
normaliseCategories :: Set Categories -> Set Categories
normaliseCategories =
  S.fromList
    . concatMap (\cs -> map (\c -> cs {categories = c :| []}) (NE.toList (categories cs)))
    . S.toList

-- | Splits like 'normaliseCategories'.
normaliseResources :: Set Resources -> Set Resources
normaliseResources =
  S.fromList
    . concatMap (\rs -> map (\r -> rs {resources = r :| []}) (NE.toList (resources rs)))
    . S.toList

-- | Splits like 'normaliseCategories'.
normaliseExceptionDateTimes :: Set ExceptionDateTimes -> Set ExceptionDateTimes
normaliseExceptionDateTimes =
  S.fromList
    . concatMap
      ( \case
          ExceptionDateTimes dts -> map ExceptionDateTimes (splitDateTimes dts)
          ExceptionDateTimesDates ds -> map (ExceptionDateTimesDates . NES.singleton) (NE.toList (NES.toList ds))
      )
    . S.toList

-- | Splits like 'normaliseCategories'.
normaliseRecurrenceDateTimes :: Set RecurrenceDateTimes -> Set RecurrenceDateTimes
normaliseRecurrenceDateTimes =
  S.fromList
    . concatMap
      ( \case
          RecurrenceDateTimes dts -> map RecurrenceDateTimes (splitDateTimes dts)
          RecurrenceDateTimesDates ds -> map (RecurrenceDateTimesDates . NES.singleton) (NE.toList (NES.toList ds))
          RecurrenceDateTimesPeriods ps -> map (RecurrenceDateTimesPeriods . NES.singleton) (NE.toList (NES.toList ps))
      )
    . S.toList

splitDateTimes :: DateTimes -> [DateTimes]
splitDateTimes = map (DateTimes . NES.singleton) . NE.toList . NES.toList . unDateTimes

-- | [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
--
-- @
-- Description:  If the property permits, multiple "period" values are
--    specified by a COMMA-separated list of values.  There are two
--    forms of a period of time.  First, a period of time is identified
--    by its start and its end.  This format is based on the
--    [ISO.8601.2004] complete representation, basic format for "DATE-
--    TIME" start of the period, followed by a SOLIDUS character
--    followed by the "DATE-TIME" of the end of the period.  The start
--    of the period MUST be before the end of the period.  Second, a
--    period of time can also be defined by a start and a positive
--    duration of time.
-- @
--
-- In UTC, a nominal day is exactly a day, so both forms describe the same
-- period.
normaliseUTCPeriod :: UTCPeriod -> UTCPeriod
normaliseUTCPeriod = \case
  UTCPeriodStartEnd start end -> UTCPeriodStartEnd start end
  UTCPeriodStartDuration start duration -> UTCPeriodStartEnd start (addSecondsToUTCTime (durationSeconds duration) start)

-- | [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
--
-- @
-- Property parameter values that contain the COLON, SEMICOLON, or COMMA
-- character separators MUST be specified as quoted-string text values.
-- @
--
-- Any other value may be quoted or not, with the same meaning.
normaliseParamValue :: ParamValue -> ParamValue
normaliseParamValue = ciToParamValue . paramValueCI

-- | [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- The duration of a week or a day depends on its position in the
-- calendar.  In the case of discontinuities in the time scale, such as
-- the change from standard time to daylight time and back, the
-- computation of the exact duration requires the subtraction or
-- addition of the change of duration of the discontinuity.
-- @
--
-- A week is seven nominal days, so a duration in weeks has the same meaning
-- as the same duration in days.
-- Nominal days are not exact hours, so days are never traded for hours.
normaliseDuration :: Duration -> Duration
normaliseDuration duration =
  let (sign, days, seconds) = case duration of
        DurationDate DurDate {..} ->
          ( durDateSign,
            toInteger durDateDay,
            toInteger durDateHour * 3600 + toInteger durDateMinute * 60 + toInteger durDateSecond
          )
        DurationTime DurTime {..} ->
          ( durTimeSign,
            0,
            toInteger durTimeHour * 3600 + toInteger durTimeMinute * 60 + toInteger durTimeSecond
          )
        DurationWeek DurWeek {..} ->
          ( durWeekSign,
            7 * toInteger durWeekWeek,
            0
          )
      -- A zero duration has no direction.
      sign' = if days == 0 && seconds == 0 then SignPositive else sign
      (hours, minutesAndSeconds) = seconds `quotRem` 3600
      (minutes, seconds') = minutesAndSeconds `quotRem` 60
   in if days == 0
        then
          DurationTime
            DurTime
              { durTimeSign = sign',
                durTimeHour = integerToWordClamped hours,
                durTimeMinute = integerToWordClamped minutes,
                durTimeSecond = integerToWordClamped seconds'
              }
        else
          DurationDate
            DurDate
              { durDateSign = sign',
                durDateDay = integerToWordClamped days,
                durDateHour = integerToWordClamped hours,
                durDateMinute = integerToWordClamped minutes,
                durDateSecond = integerToWordClamped seconds'
              }

-- | Clamped, because a duration that does not fit stays out of range either
-- way, and only needs to compare equal to itself.
integerToWordClamped :: Integer -> Word
integerToWordClamped = fromMaybe maxBound . toIntegralSized

-- | Section 3.1 of RFC 3986 makes URI schemes case-insensitive, with
-- lowercase as the canonical form.
--
-- [RFC 3986 section 3.1](https://datatracker.ietf.org/doc/html/rfc3986#section-3.1)
--
-- @
-- Scheme names consist of a sequence of characters beginning with a
-- letter and followed by any combination of letters, digits, plus
-- ("+"), period ("."), or hyphen ("-").  Although schemes are case-
-- insensitive, the canonical form is lowercase and documents that
-- specify schemes must do so with lowercase letters.
-- @
normaliseURIScheme :: Network.URI -> Network.URI
normaliseURIScheme u = u {Network.uriScheme = map Char.toLower (Network.uriScheme u)}

-- | Puts the properties and components within each component of rendered
-- iCalendar text in a fixed order, and unfolds its lines.
--
-- The grammar of every component in section 3.6 of RFC 5545 is a repetition
-- of alternatives, so the order of its properties and components carries no
-- meaning.
-- Text that does not nest properly stays as it is, as far as it goes, so
-- that a comparison still shows the problem.
--
-- [RFC 5545 section 3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.5)
--
-- @
-- This memo imposes no ordering of properties within an iCalendar
-- object.
-- @
--
-- [RFC 5545 section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
-- @
normaliseContentOrder :: Text -> Text
normaliseContentOrder text =
  let unfolded = T.replace (T.pack "\r\n\t") T.empty (T.replace (T.pack "\r\n ") T.empty text)
      lines' = case reverse (T.splitOn (T.pack "\r\n") unfolded) of
        lastLine : rest | T.null lastLine -> reverse rest
        reversed -> reverse reversed
      (contents, _, _) = parseRenderedContents Nothing lines'
   in T.concat (map renderRenderedContent (sort contents))

data RenderedContent
  = RenderedContentLine !Text
  | RenderedContentComponent !Text ![RenderedContent] !RenderedClosing
  deriving (Eq, Ord)

data RenderedClosing
  = RenderedClosingEnd
  | RenderedClosingMissing
  deriving (Eq, Ord)

-- | The contents up to the end of the named component, whether that end
-- was there, and the lines after it.
parseRenderedContents :: Maybe Text -> [Text] -> ([RenderedContent], RenderedClosing, [Text])
parseRenderedContents name = \case
  [] -> ([], RenderedClosingMissing, [])
  line : rest
    | Just line == fmap (T.append (T.pack "END:")) name -> ([], RenderedClosingEnd, rest)
    | Just renderedName <- T.stripPrefix (T.pack "BEGIN:") line ->
        let (children, closing, afterComponent) = parseRenderedContents (Just renderedName) rest
            (siblings, closing', afterSiblings) = parseRenderedContents name afterComponent
         in (RenderedContentComponent renderedName (sort children) closing : siblings, closing', afterSiblings)
    | otherwise ->
        let (siblings, closing, afterSiblings) = parseRenderedContents name rest
         in (RenderedContentLine line : siblings, closing, afterSiblings)

renderRenderedContent :: RenderedContent -> Text
renderRenderedContent = \case
  RenderedContentLine line -> T.concat [line, T.pack "\r\n"]
  RenderedContentComponent renderedName children closing ->
    T.concat
      ( concat
          [ [T.pack "BEGIN:", renderedName, T.pack "\r\n"],
            map renderRenderedContent children,
            case closing of
              RenderedClosingEnd -> [T.pack "END:", renderedName, T.pack "\r\n"]
              RenderedClosingMissing -> []
          ]
      )
