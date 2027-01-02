{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module ICal.Component.Class
  ( ComponentName (..),
    Component (..),
    IsComponent (..),
    CP,
    CalendarParseError (..),
    ComponentParseError (..),
    AlarmParseError (..),
    TimeZoneParseError (..),
    CalendarParseFixableError (..),
    CalendarParseWarning (..),
    parseGeneralComponent,
    parseGeneralComponents,
    renderGeneralComponent,
    renderGeneralComponents,
    parseComponentFromContentLines,
    namedComponentP,
    namedComponentB,
    namedComponentMapB,

    -- * Helper functions for writing the parser
    requiredPropertyP,
    optionalPropertyP,
    optionalPropertyWithDefaultP,
    listOfPropertiesP,
    setOfPropertiesP,
    subComponentsP,
    subComponentsWithP,
    otherPropertiesP,
    otherPropertiesTimeZoneIdentifierParams,
    validateOtherProperties,
    knownPropertyNames,
    OtherComponentsAllowed (..),
    otherComponentsP,
    omitComponentsNotInComponent,
    validateOtherComponents,
    componentHasContentLines,
    componentDelimiterNames,
    extensionComponentNames,
    knownComponentNames,

    -- * Helper functions for writing the builder
    otherPropertiesB,
    requiredPropertyB,
    optionalPropertyB,
    optionalPropertyWithDefaultB,
    listOfPropertiesB,
    setOfPropertiesB,
    subComponentsB,

    -- * Parsers that fit a property to the start of its component
    CalendarTimeZones (..),
    TimeZoneOffsets (..),
    lookupTimeZoneOffsets,
    recurrenceRulesBesideStartP,
    dateTimeEndBesideStartP,
    dateTimeDueBesideStartP,
    dateTimeEndLaterThanStartP,
    dateTimeDueLaterThanStartP,
    omitDurationBesideEnd,
    durationBesideStartP,

    -- * Ends
    endIsLaterThanStartInCalendar,
    endIsLaterThanStart,
    dateTimeIsFloating,
    dateTimeEndToEither,
    dateTimeEndFromEither,
    dateTimeDueToEither,
    dateTimeDueFromEither,

    -- * Helper functions for validation
    validateMDateTimeStartRRule,
    validateMDateTimeStartEndValueType,
    validateMDateTimeStartEndForm,
    validateMDateTimeStartEndLater,
    validateMDateTimeStartDuration,
    validateDateTimeStartRRule,
  )
where

import Conformance
import Control.DeepSeq
import Control.Exception
import Control.Monad (filterM, forM, forM_, join, unless)
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import Data.DList (DList (..))
import qualified Data.DList as DList
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Proxy
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Validity
import Data.Validity.CaseInsensitive ()
import Data.Validity.Text (decorateText)
import Data.Validity.Time ()
import Data.Void
import GHC.Generics (Generic)
import ICal.ContentLine
import ICal.Number
import ICal.Parameter (TimeZoneIdentifierParam)
import ICal.Property
import ICal.Property.Other
import ICal.PropertyType
import ICal.Repair
import ICal.UnfoldedLine
import ICal.WholeTime

-- | The name of a component, which is case-insensitive.
--
-- The grammar has the names as string literals, like "VCALENDAR", and those
-- match any case in ABNF.
--
-- [RFC 5545 section 2](https://datatracker.ietf.org/doc/html/rfc5545#section-2)
--
-- @
-- The notation used in this memo is the ABNF notation of [RFC5234].
-- @
newtype ComponentName = ComponentName {unComponentName :: CI Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity ComponentName where
  validate = validateComponentName

-- | Every name of a component is an @iana-token@ or an @x-name@.
--
-- [section 3.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.1)
--
-- @
--   iana-token    = 1*(ALPHA / DIGIT / "-")
--   ; iCalendar identifier registered with IANA
--
--   x-name        = "X-" [vendorid "-"] 1*(ALPHA / DIGIT / "-")
--   ; Reserved for experimental use.
-- @
{-# ANN validateComponentName ("DisableMutations" :: String) #-}
validateComponentName :: ComponentName -> Validation
validateComponentName cn@(ComponentName t) =
  mconcat
    [ genericValidate cn,
      declare "The name is not empty" $ not $ T.null $ CI.original t,
      decorateText (CI.original t) validateNameChar
    ]

instance NFData ComponentName

-- | A component with all of its properties, whether this library knows them
-- or not.
--
-- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- Property Name:  An IANA-registered property name
--
-- Value Type:  The default value type is TEXT.  The value type can be
--    set to any value type.
--
-- Property Parameters:  Any parameter can be specified on this
--    property.
--
-- Description:  This specification allows other properties registered
--    with IANA to be specified in any calendar components.  Compliant
--    applications are expected to be able to parse these other IANA-
--    registered properties but can ignore them.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     iana-prop = iana-token *(";" icalparameter) ":" value CRLF
--
-- Example:  The following are examples of properties that might be
--    registered to IANA:
--
--     DRESSCODE:CASUAL
--
--     NON-SMOKING;VALUE=BOOLEAN:TRUE
-- @
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- Property Name:  Any property name with a "X-" prefix
--
-- Purpose:  This class of property provides a framework for defining
--    non-standard properties.
--
-- Value Type:  The default value type is TEXT.  The value type can be
--    set to any value type.
--
-- Property Parameters:  IANA, non-standard, and language property
--    parameters can be specified on this property.
--
-- Conformance:  This property can be specified in any calendar
--    component.
--
-- Description:  The MIME Calendaring and Scheduling Content Type
--    provides a "standard mechanism for doing non-standard things".
--    This extension support is provided for implementers to "push the
--    envelope" on the existing version of the memo.  Extension
--    properties are specified by property and/or property parameter
--    names that have the prefix text of "X-" (the two-character
--    sequence: LATIN CAPITAL LETTER X character followed by the HYPHEN-
--    MINUS character).  It is recommended that vendors concatenate onto
--    this sentinel another short prefix text to identify the vendor.
--    This will facilitate readability of the extensions and minimize
--    possible collision of names between different vendors.  User
--    agents that support this content type are expected to be able to
--    parse the extension properties and property parameters but can
--    ignore them.
--
--    At present, there is no registration authority for names of
--    extension properties and property parameters.  The value type for
--    this property is TEXT.  Optionally, the value type can be any of
--    the other valid value types.
--
-- Format Definition:  This property is defined by the following
--    notation:
--
--     x-prop = x-name *(";" icalparameter) ":" value CRLF
--
-- Example:  The following might be the ABC vendor's extension for an
--    audio-clip form of subject property:
--
--     X-ABC-MMSUBJ;VALUE=URI;FMTTYPE=audio/basic:http://www.example.
--      org/mysubj.au
-- @
data Component = Component
  { componentProperties :: !(Map ContentLineName (NonEmpty ContentLineValue)),
    componentSubcomponents :: !(Map ComponentName (NonEmpty Component))
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Component where
  validate = validateComponent

{-# ANN validateComponent ("DisableMutations" :: String) #-}
validateComponent :: Component -> Validation
validateComponent c@Component {..} =
  mconcat
    [ genericValidate c,
      decorateList (M.keys componentProperties) $ \name ->
        declare "The property does not start or end a component" $
          S.notMember name componentDelimiterNames
    ]

-- | The names of the properties that start and end a component, which would
-- make another component of the properties around them.
componentDelimiterNames :: Set ContentLineName
componentDelimiterNames =
  S.fromList
    [ propertyName (Proxy @Begin),
      propertyName (Proxy @End)
    ]

instance NFData Component

-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
--
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- @
--
-- The components that ical knows come first, because the grammar of a VEVENT
-- has its alarms before the components that later RFCs added.
--
-- [RFC 9073 section 4](https://datatracker.ietf.org/doc/html/rfc9073#section-4)
--
-- @
-- eventc     = "BEGIN" ":" "VEVENT" CRLF
--              eventprop *alarmc *participantc *locationc *resourcec
--              "END" ":" "VEVENT" CRLF
-- @
renderGeneralComponents :: Map ComponentName (NonEmpty Component) -> DList ContentLine
renderGeneralComponents components =
  let (known, others) = M.partitionWithKey (\name _ -> S.member name knownComponentNames) components
      renderByName :: Map ComponentName (NonEmpty Component) -> DList ContentLine
      renderByName = foldMap (\(name, named) -> foldMap (renderGeneralComponent name) named) . M.toList
   in mconcat [renderByName known, renderByName others]

-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
--
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- @
renderGeneralComponent :: ComponentName -> Component -> DList ContentLine
renderGeneralComponent name Component {..} =
  mconcat
    [ DList.singleton $ propertyContentLineB (Begin (CI.original (unComponentName name))),
      DList.fromList $
        concatMap
          ( \(n, values) ->
              map (ContentLine n) (NE.toList values)
          )
          (M.toList componentProperties),
      renderGeneralComponents componentSubcomponents,
      DList.singleton $ propertyContentLineB (End (CI.original (unComponentName name)))
    ]

-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
--
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- @
parseGeneralComponents ::
  [ContentLine] ->
  Conform
    CalendarParseError
    CalendarParseFixableError
    CalendarParseWarning
    (Map ComponentName (NonEmpty Component))
parseGeneralComponents = go
  where
    go ::
      [ContentLine] ->
      Conform
        CalendarParseError
        CalendarParseFixableError
        CalendarParseWarning
        (Map ComponentName (NonEmpty Component))
    go = \case
      [] -> pure M.empty
      cls -> do
        ((name, component), leftovers) <- parseGeneralComponentHelper cls
        namedComponents <- infallible $ omitComponentUnlessNameIsToken name component
        restComponents <- go leftovers
        pure (M.unionWith (<>) namedComponents restComponents)

-- | Leave out a component whose name is not a token.
--
-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- Applications MUST ignore
-- x-comp and iana-comp values they don't recognize.
-- @
--
-- A name that is not a token is not one that this library recognizes.
omitComponentUnlessNameIsToken ::
  ComponentName ->
  Component ->
  Conform Void CalendarParseFixableError Void (Map ComponentName (NonEmpty Component))
omitComponentUnlessNameIsToken name component =
  if isValid name
    then pure $ M.singleton name (component :| [])
    else do
      emitFixableError $ CalendarParseFixableErrorComponentNameNotTokenOmitted name
      pure M.empty

-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
--
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- @
parseGeneralComponent ::
  [ContentLine] ->
  Conform
    CalendarParseError
    CalendarParseFixableError
    CalendarParseWarning
    (ComponentName, Component)
parseGeneralComponent cls = do
  ((name, component), rest) <- parseGeneralComponentHelper cls
  unless (isValid name) $
    unfixableError $
      CalendarParseErrorGeneralComponent $
        ComponentParseErrorNameNotToken name
  infallible $ omitTrailingContentLines rest
  pure (name, component)

-- | Leave out the content lines after the end of a component.
omitTrailingContentLines :: [ContentLine] -> Conform Void CalendarParseFixableError Void ()
omitTrailingContentLines =
  mapM_ (emitFixableError . CalendarParseFixableErrorTrailingContentLinesOmitted) . NE.nonEmpty

-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
--
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- @
parseGeneralComponentHelper ::
  [ContentLine] ->
  Conform
    CalendarParseError
    CalendarParseFixableError
    CalendarParseWarning
    ((ComponentName, Component), [ContentLine])
parseGeneralComponentHelper = \case
  [] -> unfixableError $ CalendarParseErrorGeneralComponent ComponentParseErrorMissingBegin
  (firstCL : restCLs) -> do
    Begin beginName <- delimiterContentLineP firstCL
    go (ComponentName (CI.mk beginName)) M.empty M.empty restCLs
  where
    delimiterContentLineP ::
      (IsProperty delimiter) =>
      ContentLine ->
      CP delimiter
    delimiterContentLineP =
      conformMapAll CalendarParseErrorProperty CalendarParseFixableErrorProperty absurd
        . propertyContentLineP

    go ::
      ComponentName ->
      Map ContentLineName (NonEmpty ContentLineValue) ->
      Map ComponentName (NonEmpty Component) ->
      [ContentLine] ->
      Conform
        CalendarParseError
        CalendarParseFixableError
        CalendarParseWarning
        ((ComponentName, Component), [ContentLine])
    go name properties subComponents = \case
      [] -> unfixableError $ CalendarParseErrorGeneralComponent $ ComponentParseErrorMissingEnd name
      (cl : rest) ->
        case contentLineName cl of
          "END" -> do
            End name' <- delimiterContentLineP cl
            if asciiToUpper name' == asciiToUpper (CI.original (unComponentName name))
              then
                pure
                  ( ( name,
                      Component
                        { componentProperties = properties,
                          componentSubcomponents = subComponents
                        }
                    ),
                    rest
                  )
              else unfixableError $ CalendarParseErrorGeneralComponent $ ComponentParseErrorIncorrectEnd name (ComponentName (CI.mk name'))
          "BEGIN" -> do
            ((name', subComponent), leftovers) <- parseGeneralComponentHelper (cl : rest)
            namedSubComponents <- infallible $ omitComponentUnlessNameIsToken name' subComponent
            go
              name
              properties
              (M.unionWith (<>) subComponents namedSubComponents)
              leftovers
          _ ->
            go
              name
              (M.insertWith (flip (<>)) (contentLineName cl) (contentLineValue cl :| []) properties)
              subComponents
              rest

data CalendarParseError
  = CalendarParseErrorComponentIncorrectName !ComponentName !ComponentName
  | CalendarParseErrorMissingRequiredProperty !ContentLineName
  | CalendarParseErrorGeneralComponent !ComponentParseError
  | CalendarParseErrorAlarm !AlarmParseError
  | CalendarParseErrorTimeZone !TimeZoneParseError
  | CalendarParseErrorProperty !PropertyParseError
  | -- | A VCALENDAR without any of the components that may be in it
    CalendarParseErrorCalendarWithoutComponents
  | -- | A stream without a VCALENDAR
    CalendarParseErrorStreamWithoutCalendars
  | -- | An end that cannot get the value type of its start without excluding
    -- time that it included
    CalendarParseErrorEndValueTypeUnfixable !ContentLineName !DateTimeStart !(Either Date DateTime)
  | -- | The UNTIL of an observance that is not in UTC, and that is in a year
    -- without four digits once it is
    CalendarParseErrorObservanceUntilUnfixable !TimeZoneOffsetFrom !Until
  deriving (Show, Eq, Ord)

instance Exception CalendarParseError where
  displayException = \case
    -- [check:ref CalendarParseErrorComponentIncorrectName]
    CalendarParseErrorComponentIncorrectName actual expected ->
      unwords
        [ "Tried to parse a component with name",
          show @Text (CI.original (unComponentName expected)),
          "but found a component with name",
          show @Text (CI.original (unComponentName actual)),
          "instead"
        ]
    -- [check:ref CalendarParseErrorMissingRequiredProperty]
    CalendarParseErrorMissingRequiredProperty name ->
      unwords
        [ "Missing required property:",
          show @Text (renderContentLineName name)
        ]
    -- [check:ref CalendarParseErrorGeneralComponent]
    CalendarParseErrorGeneralComponent cpe -> displayException cpe
    -- [check:ref CalendarParseErrorCalendarWithoutComponents]
    CalendarParseErrorCalendarWithoutComponents -> "The calendar has no components, but needs at least one."
    -- [check:ref CalendarParseErrorStreamWithoutCalendars]
    CalendarParseErrorStreamWithoutCalendars -> "The stream has no calendars, but needs at least one."
    -- [check:ref CalendarParseErrorEndValueTypeUnfixable]
    CalendarParseErrorEndValueTypeUnfixable name start end ->
      unlines
        [ unwords
            [ "The value type of",
              show @Text (renderContentLineName name),
              "must match that of DTSTART, but the next day cannot be written, so it cannot be fixed:"
            ],
          show @DateTimeStart start,
          show @(Either Date DateTime) end
        ]
    -- [check:ref CalendarParseErrorObservanceUntilUnfixable]
    CalendarParseErrorObservanceUntilUnfixable offsetFrom until1 ->
      unlines
        [ "The UNTIL of a STANDARD or DAYLIGHT rule must be in UTC, but converting it using TZOFFSETFROM gives a year that cannot be written:",
          show @TimeZoneOffsetFrom offsetFrom,
          show @Until until1
        ]
    -- [check:ref CalendarParseErrorAlarm]
    CalendarParseErrorAlarm ape -> displayException ape
    -- [check:ref CalendarParseErrorTimeZone]
    CalendarParseErrorTimeZone tzpe -> displayException tzpe
    -- [check:ref CalendarParseErrorProperty]
    CalendarParseErrorProperty ppe -> displayException ppe

data ComponentParseError
  = ComponentParseErrorMissingBegin
  | ComponentParseErrorMissingEnd !ComponentName
  | ComponentParseErrorIncorrectEnd !ComponentName !ComponentName
  | -- | A name that is not an @iana-token@ or @x-name@
    ComponentParseErrorNameNotToken !ComponentName
  deriving (Show, Eq, Ord)

instance Exception ComponentParseError where
  displayException = \case
    -- [check:ref ComponentParseErrorMissingBegin]
    ComponentParseErrorMissingBegin -> "Tried to parse a component, but didn't find a BEGIN property."
    -- [check:ref ComponentParseErrorMissingEnd]
    ComponentParseErrorMissingEnd n ->
      unwords
        [ "Missing END property for component with name",
          show @Text (CI.original (unComponentName n))
        ]
    -- [check:ref ComponentParseErrorIncorrectEnd]
    ComponentParseErrorIncorrectEnd expected actual ->
      unwords
        [ unwords ["Missing END property for component with name", show @Text (CI.original (unComponentName expected))],
          unwords ["found an END property for component with name", show @Text (CI.original (unComponentName actual)), "instead."]
        ]
    -- [check:ref ComponentParseErrorNameNotToken]
    ComponentParseErrorNameNotToken name ->
      unwords ["The name of a component is not a token:", show @Text (CI.original (unComponentName name))]

data AlarmParseError
  = AlarmParseErrorMissingAttendees
  deriving (Show, Eq, Ord, Generic)

instance Exception AlarmParseError where
  displayException = \case
    -- [check:ref AlarmParseErrorMissingAttendees]
    AlarmParseErrorMissingAttendees ->
      "Missing ATTENDEE for alarm with EMAIL ACTION"

data TimeZoneParseError
  = TimeZoneParseErrorNoObservances
  | TimeZoneParseErrorDTStartNotDateTime !DateTimeStart
  deriving (Show, Eq, Ord, Generic)

instance Exception TimeZoneParseError where
  displayException = \case
    -- [check:ref TimeZoneParseErrorNoObservances]
    TimeZoneParseErrorNoObservances -> "Time zone had no observances but must have at least one standard or daylight observance."
    -- [check:ref TimeZoneParseErrorDTStartNotDateTime]
    TimeZoneParseErrorDTStartNotDateTime dtstart ->
      unwords
        [ "Time zone DTSTART must be specified as a datetime, but found:",
          show @DateTimeStart dtstart
        ]

data CalendarParseFixableError
  = CalendarParseFixableErrorProperty !PropertyFixableError
  | -- | Components in a stream that are not in a calendar
    CalendarParseFixableErrorComponentOutsideCalendarOmitted !ComponentName
  | -- | A component whose name is not an @iana-token@ or @x-name@
    CalendarParseFixableErrorComponentNameNotTokenOmitted !ComponentName
  | -- | A component inside of one that does not allow it, which is omitted
    CalendarParseFixableErrorComponentNotInComponent !ComponentName !Component
  | -- | A component without a content line between its BEGIN and its END, which
    -- is omitted
    CalendarParseFixableErrorComponentWithoutContentLinesOmitted !ComponentName
  | CalendarParseFixableErrorMissingProductIdentifier !ProductIdentifier
  | -- | The UNTIL of an observance in local time, converted to UTC by its
    -- TZOFFSETFROM
    CalendarParseFixableErrorObservanceUntilNotUTC !TimeZoneOffsetFrom !Until !Until
  | CalendarParseFixableErrorUntilTypeGuess
      !DateTimeStart
      -- Old 'UNTIL'
      !Until
      -- New guessed 'UNTIL
      !Until
  | -- | An UNTIL that is not in UTC, beside a DTSTART with a TZID
    CalendarParseFixableErrorUntilInTimeZoneGuess
      !DateTimeStart
      -- The offset from UTC that the UNTIL was converted with
      !UTCOffset
      -- Old 'UNTIL'
      !Until
      -- New guessed 'UNTIL'
      !Until
  | -- | A UTC UNTIL, beside a DTSTART with a TZID that has no VTIMEZONE
    CalendarParseFixableErrorUntilWithoutTimeZoneGuess
      !DateTimeStart
      -- Old 'UNTIL'
      !Until
      -- New guessed 'UNTIL'
      !Until
  | -- | The DTSTART or DTEND of a free/busy component that is not in UTC, read as
    -- if it were
    CalendarParseFixableErrorFreeBusyTimeNotUTC
      !ContentLineName
      -- Old value
      !(Either Date DateTime)
      -- New guessed value
      !WholeUTCTime
  | -- | A floating DTSTART or DTEND of a free/busy component, read in the time
    -- zone of the other
    CalendarParseFixableErrorFreeBusyFloatingTimeInTimeZoneGuess
      !ContentLineName
      !WholeLocalTime
      -- The time zone of the other
      !TimeZoneIdentifierParam
  | -- | The DTSTART or DTEND of a free/busy component that is in a time zone,
    -- converted to UTC
    CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess
      !ContentLineName
      -- The offset from UTC that the value was converted with
      !UTCOffset
      -- Old value
      !DateTime
      -- New guessed value
      !WholeUTCTime
  | -- | The DTSTART or DTEND of a free/busy component that is in a year that four
    -- digits cannot write once it is in UTC
    CalendarParseFixableErrorFreeBusyTimeOutsideWritableYears
      !ContentLineName
      -- Old value
      !WholeUTCTime
      -- New value
      !WholeUTCTime
  | CalendarParseFixableErrorMoreThanOneRequiredPropertyValue !ContentLineName !ContentLineValue !ContentLineValue ![ContentLineValue]
  | CalendarParseFixableErrorInvalidPropertyOmitted !ContentLine
  | -- | A property that did not parse, which is omitted, with the reason why
    CalendarParseFixableErrorUnparsablePropertyOmitted !ContentLine !(Either PropertyParseError PropertyFixableError)
  | CalendarParseFixableErrorPropertyNotInComponent !ContentLine
  | -- | A DURATION beside the end that it may not occur with, which is omitted
    CalendarParseFixableErrorDurationOmittedBesideEnd
      !ContentLineName
      !Duration
  | -- | An event without a DTSTART in a calendar without a METHOD, which is
    -- omitted
    CalendarParseFixableErrorEventWithoutStartOmitted !UID !(Maybe RecurrenceIdentifier)
  | -- | A component that equals an earlier one, which is omitted
    CalendarParseFixableErrorCopyOmitted !UID
  | -- | A component without a RECURRENCE-ID that has the UID of an earlier one
    CalendarParseFixableErrorDuplicateUIDReplaced
      -- Old UID
      !UID
      -- New UID
      !UID
  | -- | A RECURRENCE-ID in another form than the DTSTART of its series
    CalendarParseFixableErrorRecurrenceIdentifierGuess
      -- The DTSTART of the series
      !DateTimeStart
      -- Old RECURRENCE-ID
      !RecurrenceIdentifier
      -- New guessed RECURRENCE-ID
      !RecurrenceIdentifier
  | -- | A recurrence rule of a component without a DTSTART, which is omitted
    CalendarParseFixableErrorRecurrenceRuleOmittedWithoutStart !RecurrenceRule
  | CalendarParseFixableErrorEndValueTypeFixed
      !ContentLineName
      !DateTimeStart
      -- Old end
      !(Either Date DateTime)
      -- New end, with the value type of the start
      !(Either Date DateTime)
  | -- | An end in UTC beside a floating start, which was read as floating
    CalendarParseFixableErrorEndUTCReadAsFloating
      !ContentLineName
      !DateTimeStart
      -- Old end
      !DateTime
      -- New end
      !DateTime
  | -- | An end with a time zone, which became floating because the start is
    -- floating, or becomes so because its TZID has no VTIMEZONE
    CalendarParseFixableErrorEndTimeZoneDropped
      !ContentLineName
      !DateTimeStart
      -- Old end
      !DateTime
      -- New end
      !DateTime
  | -- | A floating end beside a start in UTC or with a time zone, which was
    -- read in the form of the start
    CalendarParseFixableErrorEndFloatingReadLikeStart
      !ContentLineName
      !DateTimeStart
      -- Old end
      !DateTime
      -- New end
      !DateTime
  | -- | An end with a TZID without a VTIMEZONE, which was read in the time zone
    -- of the start
    CalendarParseFixableErrorEndReadInTimeZoneOfStart
      !ContentLineName
      !DateTimeStart
      -- Old end
      !DateTime
      -- New end
      !DateTime
  | -- | An end that is omitted because either it or the start is in UTC, and the
    -- other has a TZID without a VTIMEZONE
    CalendarParseFixableErrorEndWithoutTimeZoneOmitted
      !ContentLineName
      !DateTimeStart
      !DateTime
  | -- | A DURATION with a time beside a DTSTART that is a date
    CalendarParseFixableErrorDurationTimeWithDateStart
      !DateTimeStart
      -- Old DURATION, as it was written, because a time of zero is not in the
      -- parsed one
      !ContentLineValue
      -- New DURATION, in whole days
      !Duration
  | -- | An end that is not later than the start, which is omitted
    CalendarParseFixableErrorEndNotLaterOmitted
      !ContentLineName
      !DateTimeStart
      !(Either Date DateTime)
  | -- | A REPEAT in an alarm without the DURATION it needs, which is omitted
    CalendarParseFixableErrorAlarmRepeatWithoutDurationOmitted !Repeat
  | -- | A DURATION in an alarm without the REPEAT it needs, which is omitted
    CalendarParseFixableErrorAlarmDurationWithoutRepeatOmitted !Duration
  | -- | A trigger relative to the end of an event that has only a DTSTART, which
    -- became relative to the start
    --
    -- [section 3.6.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.1)
    --
    -- @
    -- For cases where a "VEVENT" calendar component
    -- specifies a "DTSTART" property with a DATE value type but no
    -- "DTEND" nor "DURATION" property, the event's duration is taken to
    -- be one day.  For cases where a "VEVENT" calendar component
    -- specifies a "DTSTART" property with a DATE-TIME value type but no
    -- "DTEND" property, the event ends on the same calendar date and
    -- time of day specified by the "DTSTART" property.
    -- @
    CalendarParseFixableErrorTriggerWithoutEndRelatedToStart
      !DateTimeStart
      -- | The trigger before the fix
      !Trigger
      -- | The trigger after the fix
      !Trigger
  | -- | A trigger relative to the start of a to-do that has a DUE but no
    -- DTSTART, which became relative to the end
    CalendarParseFixableErrorTriggerWithoutStartRelatedToDueGuess
      !DateTimeDue
      -- | The trigger before the fix
      !Trigger
      -- | The trigger after the fix
      !Trigger
  | -- | A trigger relative to a start or an end that the component does not have,
    -- whose alarm is omitted
    CalendarParseFixableErrorAlarmWithoutAnchorOmitted !Trigger
  | -- | An ATTACH in an AUDIO alarm after its first one, which is omitted
    CalendarParseFixableErrorAudioAlarmAttachmentOmitted !Attachment
  | -- | Content lines after the end of the component, which are omitted
    CalendarParseFixableErrorTrailingContentLinesOmitted !(NonEmpty ContentLine)
  | -- | A TZID without a VTIMEZONE in the calendar, whose date-times became
    -- floating
    CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone !TimeZoneIdentifierParam
  | -- | A VTIMEZONE whose TZID refers to the same VTIMEZONE as an earlier
    -- one's, which is omitted
    CalendarParseFixableErrorDuplicateTimeZoneOmitted !TimeZoneIdentifierParam
  | -- | A property in the same language as an earlier one, which is omitted
    CalendarParseFixableErrorDuplicateLanguageOmitted !ContentLine
  deriving (Show, Eq, Ord)

instance Exception CalendarParseFixableError where
  displayException = \case
    -- [check:ref CalendarParseFixableErrorComponentOutsideCalendarOmitted]
    CalendarParseFixableErrorComponentOutsideCalendarOmitted name ->
      unwords ["Components outside of a calendar were omitted:", show @Text (CI.original (unComponentName name))]
    -- [check:ref CalendarParseFixableErrorComponentNameNotTokenOmitted]
    CalendarParseFixableErrorComponentNameNotTokenOmitted name ->
      unwords ["A component was omitted because its name is not a token:", show @Text (CI.original (unComponentName name))]
    -- [check:ref CalendarParseFixableErrorComponentNotInComponent]
    CalendarParseFixableErrorComponentNotInComponent name component ->
      unlines $
        "A component was omitted because the component that it was in does not allow it:"
          : map
            (T.unpack . unUnfoldedLine . renderContentLineToUnfoldedLine)
            (DList.toList (renderGeneralComponent name component))
    -- [check:ref CalendarParseFixableErrorComponentWithoutContentLinesOmitted]
    CalendarParseFixableErrorComponentWithoutContentLinesOmitted name ->
      unwords ["A component was omitted because there was nothing between its BEGIN and its END:", show @Text (CI.original (unComponentName name))]
    -- [check:ref CalendarParseFixableErrorProperty]
    CalendarParseFixableErrorProperty fe -> displayException fe
    -- [check:ref CalendarParseFixableErrorMissingProductIdentifier]
    CalendarParseFixableErrorMissingProductIdentifier prodid -> unwords ["Missing PRODID, added", show @ProductIdentifier prodid]
    -- [check:ref CalendarParseFixableErrorObservanceUntilNotUTC]
    CalendarParseFixableErrorObservanceUntilNotUTC offsetFrom until1 until2 ->
      unlines
        [ "The UNTIL of a STANDARD or DAYLIGHT rule must be in UTC, so it was converted using TZOFFSETFROM:",
          show @TimeZoneOffsetFrom offsetFrom,
          show @Until until1,
          show @Until until2
        ]
    -- [check:ref CalendarParseFixableErrorUntilTypeGuess]
    CalendarParseFixableErrorUntilTypeGuess dateTimeStart until1 until2 ->
      let caveat = case (dateTimeStart, until1) of
            (DateTimeStartDate _, UntilDateTimeUTC _) ->
              ["This is the date in UTC, so the last instance is lost if the UNTIL was meant as a later date in a time zone ahead of UTC."]
            _ -> []
       in unlines $
            concat
              [ ["The value type of the UNTIL of a recurrence rule did not match its DTSTART, so it was replaced by a guess:"],
                caveat,
                [ show @DateTimeStart dateTimeStart,
                  show @Until until1,
                  show @Until until2
                ]
              ]
    -- [check:ref CalendarParseFixableErrorUntilWithoutTimeZoneGuess]
    CalendarParseFixableErrorUntilWithoutTimeZoneGuess dateTimeStart until1 until2 ->
      unlines
        [ "The DTSTART beside this UNTIL has a TZID without a VTIMEZONE, so both became floating, but the offset to convert the UNTIL with is unknown.",
          "It was read as a time in the time zone that is the furthest ahead of UTC, which is a guess.",
          "That keeps the last instance, but it can also keep instances shortly after the UNTIL:",
          show @DateTimeStart dateTimeStart,
          show @Until until1,
          show @Until until2
        ]
    -- [check:ref CalendarParseFixableErrorUntilInTimeZoneGuess]
    CalendarParseFixableErrorUntilInTimeZoneGuess dateTimeStart offset until1 until2 ->
      unlines
        [ "The UNTIL of a recurrence rule must be in UTC when its DTSTART has a TZID.",
          "This one was not, so it was read as a time in the time zone of DTSTART, which is a guess.",
          "It was converted using the offset in the VTIMEZONE that gives the latest time in UTC.",
          "That keeps the last instance, but it can also keep instances shortly after the UNTIL:",
          show @DateTimeStart dateTimeStart,
          show @UTCOffset offset,
          show @Until until1,
          show @Until until2
        ]
    -- [check:ref CalendarParseFixableErrorFreeBusyTimeNotUTC]
    CalendarParseFixableErrorFreeBusyTimeNotUTC name value ut ->
      unlines
        [ unwords ["The", show @ContentLineName name, "of a VFREEBUSY must be in UTC, but is not, so it was read as if it were in UTC, which is a guess:"],
          show @(Either Date DateTime) value,
          show @WholeUTCTime ut
        ]
    -- [check:ref CalendarParseFixableErrorFreeBusyFloatingTimeInTimeZoneGuess]
    CalendarParseFixableErrorFreeBusyFloatingTimeInTimeZoneGuess name lt tzid ->
      unlines
        [ unwords ["The", show @ContentLineName name, "of a VFREEBUSY must be in UTC, but is floating."],
          "The other end of the time window has a TZID, so this was read in the same time zone, which is a guess:",
          show @WholeLocalTime lt,
          show @TimeZoneIdentifierParam tzid
        ]
    -- [check:ref CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess]
    CalendarParseFixableErrorFreeBusyTimeInTimeZoneGuess name offset dateTime ut ->
      unlines
        [ unwords ["The", show @ContentLineName name, "of a VFREEBUSY must be in UTC, but is in a time zone."],
          "It was converted using the offset in the VTIMEZONE that makes the time window the widest, which is a guess.",
          "The window then contains the one that was meant, but it can also be longer:",
          show @UTCOffset offset,
          show @DateTime dateTime,
          show @WholeUTCTime ut
        ]
    -- [check:ref CalendarParseFixableErrorFreeBusyTimeOutsideWritableYears]
    CalendarParseFixableErrorFreeBusyTimeOutsideWritableYears name old new ->
      unlines
        [ unwords ["The", show @ContentLineName name, "of a VFREEBUSY is in a year that four digits cannot write once it is in UTC."],
          "It was moved to the closest time that they can write, which can make the time window shorter:",
          show @WholeUTCTime old,
          show @WholeUTCTime new
        ]
    -- [check:ref CalendarParseFixableErrorMoreThanOneRequiredPropertyValue]
    CalendarParseFixableErrorMoreThanOneRequiredPropertyValue name v1 v2 vRest ->
      unlines $ unwords ["Multiple values of required property, guessing the first:", show @ContentLineName name] : map (show @ContentLineValue) (v1 : v2 : vRest)
    -- [check:ref CalendarParseFixableErrorInvalidPropertyOmitted]
    CalendarParseFixableErrorInvalidPropertyOmitted cl -> unwords ["Invalid property omitted:", show @ContentLine cl]
    -- [check:ref CalendarParseFixableErrorUnparsablePropertyOmitted]
    CalendarParseFixableErrorUnparsablePropertyOmitted cl reason ->
      unwords ["Property omitted because it did not parse:", show @ContentLine cl, either displayException displayException reason]
    -- [check:ref CalendarParseFixableErrorPropertyNotInComponent]
    CalendarParseFixableErrorPropertyNotInComponent cl -> unwords ["Property that the component does not allow omitted:", show @ContentLine cl]
    -- [check:ref CalendarParseFixableErrorDurationOmittedBesideEnd]
    CalendarParseFixableErrorDurationOmittedBesideEnd name duration ->
      unwords ["DURATION may not occur together with", show @ContentLineName name, "so it was omitted:", show @Duration duration]
    -- [check:ref CalendarParseFixableErrorEventWithoutStartOmitted]
    CalendarParseFixableErrorEventWithoutStartOmitted uid mRecurrenceIdentifier ->
      unwords
        [ "An event needs a DTSTART in a calendar without a METHOD, but there was none, so the event was omitted:",
          show @UID uid,
          show @(Maybe RecurrenceIdentifier) mRecurrenceIdentifier
        ]
    -- [check:ref CalendarParseFixableErrorCopyOmitted]
    CalendarParseFixableErrorCopyOmitted uid ->
      unwords ["A calendar must not have the same component twice, so the copy was omitted:", show @UID uid]
    -- [check:ref CalendarParseFixableErrorDuplicateUIDReplaced]
    CalendarParseFixableErrorDuplicateUIDReplaced old new ->
      unlines
        [ "A UID must be unique, except that a recurring component shares it with the components that have a RECURRENCE-ID for one of its instances.",
          "This one was not, so the later component got a new UID, which other systems will not know it by:",
          show @UID old,
          show @UID new
        ]
    -- [check:ref CalendarParseFixableErrorRecurrenceIdentifierGuess]
    CalendarParseFixableErrorRecurrenceIdentifierGuess seriesStart old new ->
      unlines
        [ "A RECURRENCE-ID must have the same form as the DTSTART of the series that it identifies an instance of.",
          "This one did not, so it was replaced by a guess at the instance that it was meant to identify:",
          show @DateTimeStart seriesStart,
          show @RecurrenceIdentifier old,
          show @RecurrenceIdentifier new
        ]
    -- [check:ref CalendarParseFixableErrorRecurrenceRuleOmittedWithoutStart]
    CalendarParseFixableErrorRecurrenceRuleOmittedWithoutStart rrule ->
      unwords ["An RRULE needs a DTSTART, but there was none, so the RRULE was omitted:", show @RecurrenceRule rrule]
    -- [check:ref CalendarParseFixableErrorEndValueTypeFixed]
    CalendarParseFixableErrorEndValueTypeFixed name start old new ->
      unwords ["The value type of", show @ContentLineName name, "did not match the value type of DTSTART, so it was changed:", show @DateTimeStart start, show @(Either Date DateTime) old, show @(Either Date DateTime) new]
    -- [check:ref CalendarParseFixableErrorEndUTCReadAsFloating]
    CalendarParseFixableErrorEndUTCReadAsFloating name start old new ->
      unlines
        [ unwords ["The", show @ContentLineName name, "was in UTC, but the DTSTART beside it is floating, so the end must be floating too."],
          "Its Z was ignored, which is a guess:",
          show @DateTimeStart start,
          show @DateTime old,
          show @DateTime new
        ]
    -- [check:ref CalendarParseFixableErrorEndTimeZoneDropped]
    CalendarParseFixableErrorEndTimeZoneDropped name start old new ->
      unlines
        [ unwords ["The", show @ContentLineName name, "had a time zone, but the DTSTART beside it is floating or has a TZID without a VTIMEZONE, so the end must be floating too."],
          "Its time zone was dropped, which is a guess:",
          show @DateTimeStart start,
          show @DateTime old,
          show @DateTime new
        ]
    -- [check:ref CalendarParseFixableErrorEndFloatingReadLikeStart]
    CalendarParseFixableErrorEndFloatingReadLikeStart name start old new ->
      unlines
        [ unwords ["The", show @ContentLineName name, "was floating, but the DTSTART beside it is not, so the end must not be floating either."],
          "It was read in UTC or in the time zone of the DTSTART, whichever the DTSTART has, which is a guess:",
          show @DateTimeStart start,
          show @DateTime old,
          show @DateTime new
        ]
    -- [check:ref CalendarParseFixableErrorEndReadInTimeZoneOfStart]
    CalendarParseFixableErrorEndReadInTimeZoneOfStart name start old new ->
      unlines
        [ unwords ["The", show @ContentLineName name, "had a TZID without a VTIMEZONE, so its time zone is unknown."],
          "It was read in the time zone of the DTSTART, which is a guess:",
          show @DateTimeStart start,
          show @DateTime old,
          show @DateTime new
        ]
    -- [check:ref CalendarParseFixableErrorEndWithoutTimeZoneOmitted]
    CalendarParseFixableErrorEndWithoutTimeZoneOmitted name start end ->
      unlines
        [ unwords ["Of the DTSTART and the", show @ContentLineName name, "beside it, one was in UTC and the other had a TZID without a VTIMEZONE."],
          "The time between them is unknown, so the end was omitted:",
          show @DateTimeStart start,
          show @DateTime end
        ]
    -- [check:ref CalendarParseFixableErrorDurationTimeWithDateStart]
    CalendarParseFixableErrorDurationTimeWithDateStart start old new ->
      unwords ["A DURATION beside a DTSTART that is a date must be in whole days or weeks, but this one had a time, so it was rounded up to whole days:", show @DateTimeStart start, show @ContentLineValue old, show @Duration new]
    -- [check:ref CalendarParseFixableErrorEndNotLaterOmitted]
    CalendarParseFixableErrorEndNotLaterOmitted name start end ->
      unwords ["The", show @ContentLineName name, "was not later than the DTSTART, so it was omitted:", show @DateTimeStart start, show @(Either Date DateTime) end]
    -- [check:ref CalendarParseFixableErrorAlarmRepeatWithoutDurationOmitted]
    CalendarParseFixableErrorAlarmRepeatWithoutDurationOmitted r ->
      unwords ["An alarm had a REPEAT without a DURATION, so the REPEAT was omitted:", show @Repeat r]
    -- [check:ref CalendarParseFixableErrorAlarmDurationWithoutRepeatOmitted]
    CalendarParseFixableErrorAlarmDurationWithoutRepeatOmitted d ->
      unwords ["An alarm had a DURATION without a REPEAT, so the DURATION was omitted:", show @Duration d]
    -- [check:ref CalendarParseFixableErrorTriggerWithoutEndRelatedToStart]
    CalendarParseFixableErrorTriggerWithoutEndRelatedToStart start old new ->
      let caveat = case (start, old) of
            (DateTimeStartDate _, TriggerDuration _ duration) ->
              ["The event lasts one day, which was added as 24 hours, so the alarm goes off at another time of day if the clocks change on that day." | oneDayCountsAs24Hours duration]
            (DateTimeStartDate _, TriggerDateTime _) -> []
            (DateTimeStartDateTime _, _) -> []
       in unlines $
            concat
              [ ["A TRIGGER relative to the end of an event needs a DTEND or a DURATION, but there was none, so it became relative to the DTSTART:"],
                caveat,
                [ show @DateTimeStart start,
                  show @Trigger old,
                  show @Trigger new
                ]
              ]
    -- [check:ref CalendarParseFixableErrorTriggerWithoutStartRelatedToDueGuess]
    CalendarParseFixableErrorTriggerWithoutStartRelatedToDueGuess due old new ->
      unlines
        [ "A TRIGGER relative to the start of a to-do needs a DTSTART, but there was none.",
          "It became relative to the DUE instead, which is a guess:",
          show @DateTimeDue due,
          show @Trigger old,
          show @Trigger new
        ]
    -- [check:ref CalendarParseFixableErrorAlarmWithoutAnchorOmitted]
    CalendarParseFixableErrorAlarmWithoutAnchorOmitted trigger ->
      unwords ["The start or end that a TRIGGER is relative to was missing, so the alarm was omitted:", show @Trigger trigger]
    -- [check:ref CalendarParseFixableErrorAudioAlarmAttachmentOmitted]
    CalendarParseFixableErrorAudioAlarmAttachmentOmitted attachment ->
      unwords ["An AUDIO alarm must not have more than one ATTACH, so all but the first were omitted. This one was omitted:", show @Attachment attachment]
    -- [check:ref CalendarParseFixableErrorTrailingContentLinesOmitted]
    CalendarParseFixableErrorTrailingContentLinesOmitted cls ->
      unwords ["There were content lines after the end of the component, so they were omitted:", show @(NonEmpty ContentLine) cls]
    -- [check:ref CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone]
    CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid ->
      unwords ["There was no VTIMEZONE for a TZID, so its date-times became floating:", show @TimeZoneIdentifierParam tzid]
    -- [check:ref CalendarParseFixableErrorDuplicateTimeZoneOmitted]
    CalendarParseFixableErrorDuplicateTimeZoneOmitted tzid ->
      unwords ["There was more than one VTIMEZONE for a TZID, so all but the first were omitted:", show @TimeZoneIdentifierParam tzid]
    -- [check:ref CalendarParseFixableErrorDuplicateLanguageOmitted]
    CalendarParseFixableErrorDuplicateLanguageOmitted cl ->
      unwords ["There was an earlier property with the same name in the same language, so this one was omitted:", show @ContentLine cl]

data CalendarParseWarning
  = CalendarParseWarningMultipleRecurrenceRules !(Set RecurrenceRule)
  | CalendarParseWarningMoreThanOneOptionalPropertyValue !ContentLineName !ContentLineValue !ContentLineValue ![ContentLineValue]
  deriving (Show, Eq, Ord)

instance Exception CalendarParseWarning where
  displayException = \case
    CalendarParseWarningMultipleRecurrenceRules rrs -> unwords ["Component has multiple recurrence rules:", show @(Set RecurrenceRule) rrs]
    CalendarParseWarningMoreThanOneOptionalPropertyValue name v1 v2 vRest ->
      unlines $ unwords ["Multiple values of optional property:", show @ContentLineName name] : map (show @ContentLineValue) (v1 : v2 : vRest)

-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
--
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- @
parseComponentFromContentLines ::
  (IsComponent component) =>
  [ContentLine] ->
  CP component
parseComponentFromContentLines cls = do
  parseGeneralComponent cls >>= uncurry namedComponentP

type CP a =
  Conform
    CalendarParseError
    CalendarParseFixableError
    CalendarParseWarning
    a

-- |
--
-- === Laws
--
-- * The '[ContentLine]' that is built is valid:
--
-- >>> forAllValid $ \component -> isValid (componentB component)
--
-- * Anything parsed is valid:
--
-- >>> forAllValid $ \contentLines -> isValid (parse componentP "" contentLines)
--
-- * The property roundtrips through '[ContentLine]'.
--
-- >>> forAllValid $ \component -> parse componentP "" (DList.toList (componentB component)) == Right component
class IsComponent component where
  -- | Name for this component
  --
  -- [check:ref KnownComponentNames]
  componentName :: Proxy component -> ComponentName

  -- | Parser for this component
  componentP :: Component -> CP component

  -- | Builder for this component
  componentB :: component -> Component

-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
--
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- @
namedComponentP ::
  forall component.
  (IsComponent component) =>
  ComponentName ->
  Component ->
  CP component
namedComponentP actualName component =
  let expectedName = componentName (Proxy :: Proxy component)
   in if actualName == expectedName
        then componentP component
        else unfixableError $ CalendarParseErrorComponentIncorrectName actualName expectedName

-- [section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- component  = 1*(eventc / todoc / journalc / freebusyc /
--              timezonec / iana-comp / x-comp)
--
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- @
namedComponentB ::
  forall component.
  (IsComponent component) =>
  component ->
  (ComponentName, Component)
namedComponentB component =
  ( componentName (Proxy :: Proxy component),
    componentB component
  )

namedComponentMapB ::
  forall component.
  (IsComponent component) =>
  component ->
  Map ComponentName (NonEmpty Component)
namedComponentMapB component =
  let (name, generalComponent) = namedComponentB component
   in M.singleton name (generalComponent :| [])

requiredPropertyP :: forall a. (IsProperty a) => Map ContentLineName (NonEmpty ContentLineValue) -> CP a
requiredPropertyP m = case M.lookup name m of
  Nothing -> unfixableError $ CalendarParseErrorMissingRequiredProperty name
  Just values -> do
    value <- infallible $ firstRequiredPropertyValue name values
    conformMapAll CalendarParseErrorProperty CalendarParseFixableErrorProperty absurd $ propertyContentLineP (ContentLine name value)
  where
    name = propertyName (Proxy :: Proxy a)

-- | Use only the first value of a property that must not occur more than once.
firstRequiredPropertyValue ::
  ContentLineName ->
  NonEmpty ContentLineValue ->
  Conform Void CalendarParseFixableError Void ContentLineValue
firstRequiredPropertyValue name (value :| restValues) = do
  case NE.nonEmpty restValues of
    Nothing -> pure ()
    Just (secondValue :| lastValues) ->
      emitFixableError $ CalendarParseFixableErrorMoreThanOneRequiredPropertyValue name value secondValue lastValues
  pure value

requiredPropertyB :: (IsProperty property) => property -> Map ContentLineName (NonEmpty ContentLineValue)
requiredPropertyB property =
  let cl = propertyContentLineB property
   in M.singleton (contentLineName cl) (contentLineValue cl :| [])

optionalPropertyB :: (IsProperty property) => Maybe property -> Map ContentLineName (NonEmpty ContentLineValue)
optionalPropertyB = maybe M.empty requiredPropertyB

optionalPropertyWithDefaultB ::
  (Eq property, IsProperty property) =>
  property ->
  property ->
  Map ContentLineName (NonEmpty ContentLineValue)
optionalPropertyWithDefaultB defaultValue value =
  if value == defaultValue
    then mempty
    else requiredPropertyB value

-- | Run a parser for a content line, or omit the content line as a fixable
-- error that says why when it does not parse.
--
-- The errors of the parser are caught before they are mapped, so nothing can
-- tell which error the mapping would give.
{-# ANN parsedPropertyP ("DisableMutation: ConstConstructor" :: String) #-}
parsedPropertyP ::
  ContentLine ->
  Conform PropertyParseError PropertyFixableError Void a ->
  CP (Maybe a)
parsedPropertyP contentLine parser = do
  errOrProperty <-
    conformMapAll CalendarParseErrorProperty CalendarParseFixableErrorProperty absurd $
      tryConformDetailed parser
  infallible $ omitUnparsableProperty contentLine errOrProperty

-- | Leave out a property that did not parse.
omitUnparsableProperty ::
  ContentLine ->
  Either (HaltReason PropertyParseError PropertyFixableError) a ->
  Conform Void CalendarParseFixableError Void (Maybe a)
omitUnparsableProperty contentLine = \case
  Left haltReason -> do
    let reason = case haltReason of
          HaltedBecauseOfUnfixableError err -> Left err
          HaltedBecauseOfStrictness err -> Right err
    emitFixableError $ CalendarParseFixableErrorUnparsablePropertyOmitted contentLine reason
    pure Nothing
  Right property -> pure (Just property)

-- | Leave out a property that parsed, but into an invalid value.
omitInvalidProperty ::
  (Validity a) =>
  ContentLine ->
  a ->
  Conform Void CalendarParseFixableError Void (Maybe a)
omitInvalidProperty contentLine property =
  if isValid property
    then pure (Just property)
    else do
      emitFixableError $ CalendarParseFixableErrorInvalidPropertyOmitted contentLine
      pure Nothing

optionalPropertyP ::
  forall a.
  ( Validity a,
    IsProperty a
  ) =>
  Map ContentLineName (NonEmpty ContentLineValue) ->
  CP (Maybe a)
optionalPropertyP m = case M.lookup name m of
  Nothing -> pure Nothing
  Just (value :| restValues) -> do
    case NE.nonEmpty restValues of
      Nothing -> pure ()
      Just (secondValue :| lastValues) ->
        emitWarning $ CalendarParseWarningMoreThanOneOptionalPropertyValue name value secondValue lastValues
    let contentLine = ContentLine name value
    mProperty <- parsedPropertyP contentLine (propertyContentLineP contentLine)
    infallible $ join <$> traverse (omitInvalidProperty contentLine) mProperty
  where
    name = propertyName (Proxy :: Proxy a)

optionalPropertyWithDefaultP ::
  forall a.
  (Validity a, IsProperty a) =>
  a ->
  Map ContentLineName (NonEmpty ContentLineValue) ->
  CP a
optionalPropertyWithDefaultP defaultValue m = fromMaybe defaultValue <$> optionalPropertyP m

listOfPropertiesB ::
  (IsProperty property) =>
  [property] ->
  Map ContentLineName (NonEmpty ContentLineValue)
listOfPropertiesB = M.unionsWith (<>) . map requiredPropertyB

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
-- Nothing checks that multiple values are not language variants of the
-- same value.
listOfPropertiesP ::
  forall a.
  (IsProperty a) =>
  Map ContentLineName (NonEmpty ContentLineValue) ->
  CP [a]
listOfPropertiesP m = do
  let values = maybe [] NE.toList $ M.lookup name m
  fmap catMaybes $ forM values $ \value -> do
    let contentLine = ContentLine name value
    parsedPropertyP contentLine (propertyContentLineP contentLine)
  where
    name = propertyName (Proxy :: Proxy a)

setOfPropertiesB ::
  (IsProperty property) =>
  Set property ->
  Map ContentLineName (NonEmpty ContentLineValue)
setOfPropertiesB = listOfPropertiesB . S.toList

setOfPropertiesP ::
  forall a.
  (Ord a, IsProperty a) =>
  Map ContentLineName (NonEmpty ContentLineValue) ->
  CP (Set a)
setOfPropertiesP = fmap S.fromList . listOfPropertiesP

subComponentsP ::
  forall component.
  (IsComponent component) =>
  Map ComponentName (NonEmpty Component) ->
  CP [component]
subComponentsP = subComponentsWithP componentP

subComponentsWithP ::
  forall component.
  (IsComponent component) =>
  (Component -> CP component) ->
  Map ComponentName (NonEmpty Component) ->
  CP [component]
subComponentsWithP parser =
  mapM parser
    . maybe [] NE.toList
    . M.lookup (componentName (Proxy :: Proxy component))

subComponentsB ::
  forall component.
  (IsComponent component) =>
  [component] ->
  Map ComponentName (NonEmpty Component)
subComponentsB = M.unionsWith (<>) . map namedComponentMapB

{-# ANN validateMDateTimeStartRRule ("DisableMutations" :: String) #-}
validateMDateTimeStartRRule :: Maybe DateTimeStart -> Set RecurrenceRule -> Validation
validateMDateTimeStartRRule mDateTimeStart recurrenceRules =
  case mDateTimeStart of
    Nothing ->
      -- [section 3.8.2.4. Date-Time Start](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.4)
      --
      -- @
      -- This property is
      -- REQUIRED in all types of recurring calendar components that
      -- specify the "RRULE" property.
      -- @
      declare "If there is no DTSTART, then there are no recurrence rules" $
        S.null recurrenceRules
    Just dateTimeStart -> validateDateTimeStartRRule dateTimeStart recurrenceRules

{-# ANN validateDateTimeStartRRule ("DisableMutations" :: String) #-}
validateDateTimeStartRRule :: DateTimeStart -> Set RecurrenceRule -> Validation
validateDateTimeStartRRule dateTimeStart recurrenceRules =
  decorateList (S.toList recurrenceRules) $ \recurrenceRule ->
    case recurrenceRuleUntilCount recurrenceRule of
      Just (Left u) ->
        let msg =
              unlines
                [ "The value type of the UNTIL rule part has the same value type as the DTSTART property.",
                  show @DateTimeStart dateTimeStart,
                  show @Until u
                ]
         in declare msg $
              -- [section 3.3.10.  Recurrence Rule](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
              -- @
              -- The value of the UNTIL rule part MUST have the same
              -- value type as the "DTSTART" property.
              -- @
              case dateTimeStart of
                DateTimeStartDate _ -> case u of
                  UntilDate _ -> True
                  UntilDateTimeFloating _ -> False
                  UntilDateTimeUTC _ -> False
                DateTimeStartDateTime dateTime -> case (dateTime, u) of
                  -- [section 3.3.10.  Recurrence Rule](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
                  -- @
                  -- "DTSTART" property is specified as a date with local time, then
                  -- the UNTIL rule part MUST also be specified as a date with local
                  -- time.
                  -- @
                  (_, UntilDate _) -> False
                  -- [section 3.3.10.  Recurrence Rule](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
                  -- @
                  -- If the "DTSTART" property is specified as a date with UTC
                  -- time or a date with local time and time zone reference, then the
                  -- UNTIL rule part MUST be specified as a date with UTC time.
                  -- @
                  (DateTimeFloating _, UntilDateTimeFloating _) -> True
                  (DateTimeUTC _, UntilDateTimeFloating _) -> False
                  (DateTimeZoned _ _, UntilDateTimeFloating _) -> False
                  (DateTimeFloating _, UntilDateTimeUTC _) -> False
                  (DateTimeUTC _, UntilDateTimeUTC _) -> True
                  (DateTimeZoned _ _, UntilDateTimeUTC _) -> True
      _ -> mempty

-- | Make recurrence rules fit the DTSTART that they are beside, if any.
--
-- [section 3.8.2.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.4)
--
-- @
-- This property is
-- REQUIRED in all types of recurring calendar components that
-- specify the "RRULE" property.
-- @
recurrenceRulesBesideStartP ::
  CalendarTimeZones ->
  Maybe DateTimeStart ->
  [RecurrenceRule] ->
  Conform Void CalendarParseFixableError Void (Set RecurrenceRule)
recurrenceRulesBesideStartP timeZones mDateTimeStart recurrenceRules =
  case mDateTimeStart of
    Just dateTimeStart -> S.fromList <$> traverse (untilBesideStartP timeZones dateTimeStart) recurrenceRules
    Nothing -> do
      mapM_ (emitFixableError . CalendarParseFixableErrorRecurrenceRuleOmittedWithoutStart) recurrenceRules
      pure S.empty

-- | What is known about the time zones that a component refers to
data CalendarTimeZones
  = -- | The component is parsed by itself, so its calendar is not known.
    CalendarTimeZonesUnknown
  | -- | The offsets from UTC in each VTIMEZONE of the calendar
    CalendarTimeZones ![(TimeZoneIdentifier, [UTCOffset])]

data TimeZoneOffsets
  = -- | The calendar has no VTIMEZONE for this time zone.
    TimeZoneOffsetsMissing
  | -- | These are the offsets that are known, if any.
    TimeZoneOffsets ![UTCOffset]

lookupTimeZoneOffsets :: TimeZoneIdentifierParam -> CalendarTimeZones -> TimeZoneOffsets
lookupTimeZoneOffsets tzid = \case
  CalendarTimeZonesUnknown -> TimeZoneOffsets []
  CalendarTimeZones timeZones ->
    case filter (timeZoneIdentifierParamRefersTo tzid . fst) timeZones of
      [] -> TimeZoneOffsetsMissing
      found -> TimeZoneOffsets (concatMap snd found)

-- | Whether the calendar has a VTIMEZONE for this time zone, as far as is known
--
-- Date-times in one that it does not have become floating.
hasTimeZone :: CalendarTimeZones -> TimeZoneIdentifierParam -> Bool
hasTimeZone timeZones tzid = case lookupTimeZoneOffsets tzid timeZones of
  TimeZoneOffsetsMissing -> False
  TimeZoneOffsets _ -> True

-- It turns out that certain ical providers such as Google Calendar may output invalid
-- ICal that we still have to be able to deal with somehow.
-- For example, on 2022-06-26, google outputted an event with these properties:
--
-- > BEGIN:VEVENT
-- > UID:18jktp1kl13aov1ku35sf8i40b_R20220705T150000@google.com
-- > DTSTART;TZID=Europe/Kiev:20220705T180000
-- > DTEND;TZID=Europe/Kiev:20220705T183000
-- > RRULE:FREQ=WEEKLY;WKST=SU;UNTIL=20220717;BYDAY=TU
-- > DTSTAMP:20220726T130525Z
--
-- However, the spec says:
--
-- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
--
-- @
-- The value of the UNTIL rule part MUST have the same
-- value type as the "DTSTART" property.
-- @
--
-- This means that the UNTIL part must be specified as date WITH TIME.
-- The spec also says:
--
-- @
-- If the value
-- specified by UNTIL is synchronized with the specified recurrence,
-- this DATE or DATE-TIME becomes the last instance of the
-- recurrence.
-- @
--
-- So when the UNTIL has a date without time, we will guess the time that is
-- specified in DTSTART.
--
-- The spec also says:
--
-- @
-- If the "DTSTART" property is specified as a date with UTC
-- time or a date with local time and time zone reference, then the
-- UNTIL rule part MUST be specified as a date with UTC time.
-- @
--
-- When DTSTART has a time zone reference, we guess that an UNTIL without one is
-- in the same time zone.
-- Finding the offset that applies at that time takes expanding the recurrence
-- of the VTIMEZONE, which this library does not do.
-- Instead, we use whichever of its offsets gives the latest time, because
-- keeping an instance too many is better than losing the last one.
--
-- When the calendar has no VTIMEZONE for the time zone reference, the DTSTART
-- will become floating, so this already makes the UNTIL floating too.
-- An UNTIL in UTC then becomes the latest local time that it is in any time zone
-- in use, for the same reason.
untilBesideStartP ::
  CalendarTimeZones ->
  DateTimeStart ->
  RecurrenceRule ->
  Conform Void CalendarParseFixableError Void RecurrenceRule
untilBesideStartP timeZones dateTimeStart rrule =
  case recurrenceRuleUntilCount rrule of
    Just (Left u) -> do
      let withUntil :: Until -> RecurrenceRule
          withUntil newUntil = rrule {recurrenceRuleUntilCount = Just $ Left newUntil}
      let guess :: Until -> Conform Void CalendarParseFixableError Void RecurrenceRule
          guess newUntil = do
            emitFixableError $ CalendarParseFixableErrorUntilTypeGuess dateTimeStart u newUntil
            pure $ withUntil newUntil
      let guessInTimeZone :: [UTCOffset] -> WholeLocalTime -> Conform Void CalendarParseFixableError Void RecurrenceRule
          guessInTimeZone offsets lt = do
            -- An offset that gives a time in a year that cannot be written
            -- does not count.
            -- An UNTIL at the very end of the year 9999 is a way to write
            -- "forever", so that is not as unlikely as it looks.
            let candidates :: [(WholeUTCTime, UTCOffset)]
                candidates = filter (isValid . fst) $ map (\offset -> (utcOffsetLocalTimeToUTC offset lt, offset)) offsets
            case fst <$> S.maxView (S.fromList candidates) of
              -- There is nothing to convert with, so this reads the local
              -- clock time as UTC.
              Nothing -> guess $ UntilDateTimeUTC $ wholeLocalTimeToUTC Time.utc lt
              Just (ut, offset) -> do
                let newUntil = UntilDateTimeUTC ut
                emitFixableError $ CalendarParseFixableErrorUntilInTimeZoneGuess dateTimeStart offset u newUntil
                pure $ withUntil newUntil
      case dateTimeStart of
        DateTimeStartDate _ -> case u of
          UntilDate _ -> pure rrule
          UntilDateTimeFloating lt -> guess $ UntilDate $ Date $ wholeLocalTimeDay lt
          UntilDateTimeUTC ut -> guess $ UntilDate $ Date $ wholeUTCTimeDay ut
        DateTimeStartDateTime (DateTimeFloating (WholeLocalTime _ tod)) -> case u of
          UntilDate (Date ud) -> guess $ UntilDateTimeFloating $ WholeLocalTime ud tod
          UntilDateTimeFloating _ -> pure rrule
          -- A floating time has no zone to convert to, so this reads the UTC
          -- clock time as the floating time it most likely meant.
          UntilDateTimeUTC ut -> guess $ UntilDateTimeFloating $ wholeUTCToLocalTime Time.utc ut
        DateTimeStartDateTime (DateTimeUTC (WholeUTCTime _ sdt)) -> case u of
          UntilDate (Date ud) -> guess $ UntilDateTimeUTC $ WholeUTCTime ud sdt
          UntilDateTimeFloating lt -> guess $ UntilDateTimeUTC $ wholeLocalTimeToUTC Time.utc lt
          UntilDateTimeUTC _ -> pure rrule
        DateTimeStartDateTime (DateTimeZoned tzid (WholeLocalTime _ tod)) -> case lookupTimeZoneOffsets tzid timeZones of
          TimeZoneOffsets offsets -> case u of
            UntilDate (Date ud) -> guessInTimeZone offsets $ WholeLocalTime ud tod
            UntilDateTimeFloating lt -> guessInTimeZone offsets lt
            UntilDateTimeUTC _ -> pure rrule
          TimeZoneOffsetsMissing -> case u of
            UntilDate (Date ud) -> guess $ UntilDateTimeFloating $ WholeLocalTime ud tod
            UntilDateTimeFloating _ -> pure rrule
            UntilDateTimeUTC ut -> do
              let furthestAhead :: WholeLocalTime
                  furthestAhead = utcOffsetUTCToLocalTime (UTCOffset (14 * 60 * 60)) ut
              -- If that is in a year that cannot be written, this uses the
              -- clock time in UTC.
              let newUntil =
                    UntilDateTimeFloating $
                      if isValid furthestAhead
                        then furthestAhead
                        else wholeUTCToLocalTime Time.utc ut
              emitFixableError $ CalendarParseFixableErrorUntilWithoutTimeZoneGuess dateTimeStart u newUntil
              pure $ withUntil newUntil
    Just (Right _) -> pure rrule
    Nothing -> pure rrule

-- [Appendix A.1](https://datatracker.ietf.org/doc/html/rfc5545#appendix-A.1)
--
-- @
-- 4.  The value type of the "DTEND" or "DUE" properties MUST match the
--     value type of "DTSTART" property.
-- @
{-# ANN validateMDateTimeStartEndValueType ("DisableMutations" :: String) #-}
validateMDateTimeStartEndValueType :: Maybe DateTimeStart -> Maybe (Either Date DateTime) -> Validation
validateMDateTimeStartEndValueType mStart mEnd =
  case (mStart, mEnd) of
    (Just start, Just end) ->
      declare "The end has the same value type as the start" $
        case (start, end) of
          (DateTimeStartDate _, Left _) -> True
          (DateTimeStartDateTime _, Right _) -> True
          (DateTimeStartDate _, Right _) -> False
          (DateTimeStartDateTime _, Left _) -> False
    _ -> valid

-- | An end is floating exactly when its start is
--
-- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
--
-- @
-- Furthermore, this property MUST be specified as a date
-- with local time if and only if the "DTSTART" property is also
-- specified as a date with local time.
-- @
--
-- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
--
-- @
-- Furthermore, this property MUST be specified as a date with local
-- time if and only if the "DTSTART" property is also specified as a
-- date with local time.
-- @
--
-- That form excludes local times with a time zone:
--
-- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
--
-- @
-- The date with local time form is simply a DATE-TIME value that
-- does not contain the UTC designator nor does it reference a time
-- zone.
-- @
{-# ANN validateMDateTimeStartEndForm ("DisableMutations" :: String) #-}
validateMDateTimeStartEndForm :: Maybe DateTimeStart -> Maybe (Either Date DateTime) -> Validation
validateMDateTimeStartEndForm mStart mEnd =
  case (mStart, mEnd) of
    (Just (DateTimeStartDateTime start), Just (Right end)) ->
      declare "The end is floating exactly when the start is" $
        dateTimeIsFloating start == dateTimeIsFloating end
    _ -> valid

{-# ANN dateTimeIsFloating ("DisableMutations" :: String) #-}
dateTimeIsFloating :: DateTime -> Bool
dateTimeIsFloating = \case
  DateTimeFloating _ -> True
  DateTimeUTC _ -> False
  DateTimeZoned _ _ -> False

{-# ANN validateMDateTimeStartEndLater ("DisableMutations" :: String) #-}
validateMDateTimeStartEndLater :: Maybe DateTimeStart -> Maybe (Either Date DateTime) -> Validation
validateMDateTimeStartEndLater mStart mEnd =
  case (mStart, mEnd) of
    (Just start, Just end) ->
      declare "The end is later than the start" $
        endIsLaterThanStart start end
    _ -> valid

-- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
--
-- @
-- When the "DURATION" property relates to a
-- "DTSTART" property that is specified as a DATE value, then the
-- "DURATION" property MUST be specified as a "dur-day" or "dur-week"
-- value.
-- @
{-# ANN validateMDateTimeStartDuration ("DisableMutations" :: String) #-}
validateMDateTimeStartDuration :: Maybe DateTimeStart -> Maybe Duration -> Validation
validateMDateTimeStartDuration mStart mDuration =
  case (mStart, mDuration) of
    (Just start, Just duration) ->
      declare "The duration is in whole days or weeks if the start is a date" $
        case start of
          DateTimeStartDate _ -> durationIsWholeDays duration
          DateTimeStartDateTime _ -> True
    _ -> valid

-- | Whether an end is later than a start, as far as the two can be compared
--
-- [section 3.8.2.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.2)
--
-- @
-- The value type
-- of this property MUST be the same as the "DTSTART" property, and
-- its value MUST be later in time than the value of the "DTSTART"
-- property.
-- @
--
-- [section 3.8.2.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.3)
--
-- @
-- the value type of this property MUST be the
-- same as the "DTSTART" property, and the value of this property
-- MUST be later in time than the value of the "DTSTART" property.
-- @
--
-- [Erratum 4626](https://www.rfc-editor.org/errata/eid4626)
--
-- @
-- It should say:
--
-- 6.  The value of the "DUE" property MUST be strictly later in time than
--     the value of the "DTSTART" property (as opposed to only "equal or
--     later in time").
-- @
--
-- Comparing date-times in two different time zones takes the definitions of
-- those time zones, which a component does not have, so any end passes then.
-- Within one time zone, this compares the local times as written.
endIsLaterThanStart :: DateTimeStart -> Either Date DateTime -> Bool
endIsLaterThanStart start end = case (start, end) of
  (DateTimeStartDate startDate, Left endDate) -> endDate > startDate
  (DateTimeStartDateTime startDateTime, Right endDateTime) -> case (startDateTime, endDateTime) of
    (DateTimeFloating startTime, DateTimeFloating endTime) -> endTime > startTime
    (DateTimeUTC startTime, DateTimeUTC endTime) -> endTime > startTime
    (DateTimeZoned startZone startTime, DateTimeZoned endZone endTime) -> not (timeZoneIdentifierParamsReferToSame startZone endZone) || endTime > startTime
    (DateTimeFloating _, _) -> True
    (DateTimeUTC _, _) -> True
    (DateTimeZoned _ _, _) -> True
  (DateTimeStartDate _, Right _) -> True
  (DateTimeStartDateTime _, Left _) -> True

-- | Whether an end will be later than a start once the calendar has made the
-- date-times in a time zone without a VTIMEZONE floating
endIsLaterThanStartInCalendar :: CalendarTimeZones -> DateTimeStart -> Either Date DateTime -> Bool
endIsLaterThanStartInCalendar timeZones start end =
  let floatingTime :: DateTime -> Maybe WholeLocalTime
      floatingTime = \case
        DateTimeFloating lt -> Just lt
        DateTimeUTC _ -> Nothing
        DateTimeZoned tzid lt -> if hasTimeZone timeZones tzid then Nothing else Just lt
      floatingStart :: Maybe WholeLocalTime
      floatingStart = case start of
        DateTimeStartDate _ -> Nothing
        DateTimeStartDateTime dateTime -> floatingTime dateTime
      floatingEnd :: Maybe WholeLocalTime
      floatingEnd = case end of
        Left _ -> Nothing
        Right dateTime -> floatingTime dateTime
   in fromMaybe (endIsLaterThanStart start end) $ (<) <$> floatingStart <*> floatingEnd

dateTimeEndBesideStartP :: CalendarTimeZones -> Maybe DateTimeStart -> DateTimeEnd -> Conform CalendarParseError CalendarParseFixableError Void (Maybe DateTimeEnd)
dateTimeEndBesideStartP timeZones mStart end =
  fmap dateTimeEndFromEither <$> endBesideStartP timeZones "DTEND" mStart (dateTimeEndToEither end)

dateTimeDueBesideStartP :: CalendarTimeZones -> Maybe DateTimeStart -> DateTimeDue -> Conform CalendarParseError CalendarParseFixableError Void (Maybe DateTimeDue)
dateTimeDueBesideStartP timeZones mStart due =
  fmap dateTimeDueFromEither <$> endBesideStartP timeZones "DUE" mStart (dateTimeDueToEither due)

-- | Make an end fit the start that it is beside, if any, or leave it out.
--
-- An end that gets the value type of its start still includes the time that it
-- included.
endBesideStartP :: CalendarTimeZones -> ContentLineName -> Maybe DateTimeStart -> Either Date DateTime -> Conform CalendarParseError CalendarParseFixableError Void (Maybe (Either Date DateTime))
endBesideStartP timeZones name mStart end = case mStart of
  Nothing -> pure (Just end)
  Just start ->
    let replaceWith :: Either Date DateTime -> Conform CalendarParseError CalendarParseFixableError Void (Maybe (Either Date DateTime))
        replaceWith new = do
          emitFixableError $ CalendarParseFixableErrorEndValueTypeFixed name start end new
          pure (Just new)
     in case (start, end) of
          (DateTimeStartDate _, Left _) -> pure (Just end)
          (DateTimeStartDateTime startDateTime, Right endDateTime) -> fmap Right <$> infallible (endFormBesideStartP timeZones name startDateTime endDateTime)
          (DateTimeStartDate _, Right dateTime) -> do
            let WholeLocalTime day timeOfDay = case dateTime of
                  DateTimeFloating lt -> lt
                  DateTimeUTC ut -> wholeUTCToLocalTime Time.utc ut
                  DateTimeZoned _ lt -> lt
            let nextDay = succ day
            if timeOfDay == wholeMidnight
              then replaceWith $ Left $ Date day
              else
                -- The day after the last one that four digits can write cannot
                -- be written.
                if validationIsValid (validateDay nextDay)
                  then replaceWith $ Left $ Date nextDay
                  else unfixableError $ CalendarParseErrorEndValueTypeUnfixable name start end
          (DateTimeStartDateTime startDateTime, Left (Date day)) ->
            replaceWith $ Right $ case startDateTime of
              DateTimeFloating _ -> DateTimeFloating (WholeLocalTime day wholeMidnight)
              DateTimeUTC _ -> DateTimeUTC (WholeUTCTime day 0)
              DateTimeZoned tzid _ -> DateTimeZoned tzid (WholeLocalTime day wholeMidnight)

-- | Make an end floating exactly when its start is, or leave it out.
--
-- This changes only the end, because the recurrence of a component is relative
-- to its start.
--
-- A date-time becomes floating when the calendar has no VTIMEZONE for its
-- TZID.
-- This has to anticipate that, because afterwards a time in an unknown time
-- zone looks like one that was written as floating.
-- Beside an end that was written in UTC, a floating start suggests that the Z
-- is a mistake.
-- A start in an unknown time zone does not, so using the clock time could give
-- an event of any length.
endFormBesideStartP :: CalendarTimeZones -> ContentLineName -> DateTime -> DateTime -> Conform Void CalendarParseFixableError Void (Maybe DateTime)
endFormBesideStartP timeZones name start end =
  let dateTimeStart :: DateTimeStart
      dateTimeStart = DateTimeStartDateTime start
      keep :: Conform Void CalendarParseFixableError Void (Maybe DateTime)
      keep = pure (Just end)
      replaceWith ::
        (ContentLineName -> DateTimeStart -> DateTime -> DateTime -> CalendarParseFixableError) ->
        DateTime ->
        Conform Void CalendarParseFixableError Void (Maybe DateTime)
      replaceWith toError new = do
        emitFixableError $ toError name dateTimeStart end new
        pure (Just new)
      omit :: Conform Void CalendarParseFixableError Void (Maybe DateTime)
      omit = do
        emitFixableError $ CalendarParseFixableErrorEndWithoutTimeZoneOmitted name dateTimeStart end
        pure Nothing
      dropTimeZone :: TimeZoneIdentifierParam -> WholeLocalTime -> Conform Void CalendarParseFixableError Void (Maybe DateTime)
      dropTimeZone tzid lt =
        if hasTimeZone timeZones tzid
          then replaceWith CalendarParseFixableErrorEndTimeZoneDropped (DateTimeFloating lt)
          else keep
   in case start of
        DateTimeFloating _ -> case end of
          DateTimeFloating _ -> keep
          DateTimeUTC ut -> replaceWith CalendarParseFixableErrorEndUTCReadAsFloating $ DateTimeFloating $ wholeUTCToLocalTime Time.utc ut
          DateTimeZoned tzid lt -> dropTimeZone tzid lt
        DateTimeUTC _ -> case end of
          DateTimeFloating lt -> replaceWith CalendarParseFixableErrorEndFloatingReadLikeStart $ DateTimeUTC $ wholeLocalTimeToUTC Time.utc lt
          DateTimeUTC _ -> keep
          DateTimeZoned tzid _ -> if hasTimeZone timeZones tzid then keep else omit
        DateTimeZoned startZone _ ->
          if hasTimeZone timeZones startZone
            then case end of
              DateTimeFloating lt -> replaceWith CalendarParseFixableErrorEndFloatingReadLikeStart $ DateTimeZoned startZone lt
              DateTimeUTC _ -> keep
              DateTimeZoned endZone lt ->
                if hasTimeZone timeZones endZone
                  then keep
                  else replaceWith CalendarParseFixableErrorEndReadInTimeZoneOfStart $ DateTimeZoned startZone lt
            else case end of
              DateTimeFloating _ -> keep
              DateTimeUTC _ -> omit
              DateTimeZoned tzid lt -> dropTimeZone tzid lt

-- | Leave out a DTEND that is not later than the DTSTART.
dateTimeEndLaterThanStartP :: Maybe DateTimeStart -> DateTimeEnd -> Conform Void CalendarParseFixableError Void (Maybe DateTimeEnd)
dateTimeEndLaterThanStartP mStart end =
  fmap dateTimeEndFromEither <$> endLaterThanStartP "DTEND" mStart (dateTimeEndToEither end)

-- | Leave out a DUE that is not later than the DTSTART.
dateTimeDueLaterThanStartP :: Maybe DateTimeStart -> DateTimeDue -> Conform Void CalendarParseFixableError Void (Maybe DateTimeDue)
dateTimeDueLaterThanStartP mStart due =
  fmap dateTimeDueFromEither <$> endLaterThanStartP "DUE" mStart (dateTimeDueToEither due)

endLaterThanStartP :: ContentLineName -> Maybe DateTimeStart -> Either Date DateTime -> Conform Void CalendarParseFixableError Void (Maybe (Either Date DateTime))
endLaterThanStartP name mStart end = case mStart of
  Just start
    | not (endIsLaterThanStart start end) -> do
        emitFixableError $ CalendarParseFixableErrorEndNotLaterOmitted name start end
        pure Nothing
  _ -> pure (Just end)

-- | Leave out a DURATION beside an end, because only one of the two can occur.
omitDurationBesideEnd ::
  -- | The name of the end
  ContentLineName ->
  Maybe end ->
  Maybe Duration ->
  Conform Void CalendarParseFixableError Void (Maybe (Either end Duration))
omitDurationBesideEnd name mEnd mDuration = case (mEnd, mDuration) of
  (Nothing, Nothing) -> pure Nothing
  (Nothing, Just duration) -> pure $ Just (Right duration)
  (Just end, Nothing) -> pure $ Just (Left end)
  (Just end, Just duration) -> do
    emitFixableError $ CalendarParseFixableErrorDurationOmittedBesideEnd name duration
    pure $ Just (Left end)

-- | Round a DURATION with a time up to whole days beside a DTSTART that is a date.
--
-- That way the component ends on the day that it would end on if it had an end
-- with a time instead.
-- A number of days that does not fit becomes the largest one that does.
--
-- This looks at the DURATION as it was written, because P1DT0H is not a
-- "dur-day" either, but it parses into the same value as P1D.
--
-- [section 3.8.2.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.2.5)
--
-- @
-- When the "DURATION" property relates to a
-- "DTSTART" property that is specified as a DATE value, then the
-- "DURATION" property MUST be specified as a "dur-day" or "dur-week"
-- value.
-- @
--
-- [section 3.3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.6)
--
-- @
-- dur-date   = dur-day [dur-time]
-- dur-time   = "T" (dur-hour / dur-minute / dur-second)
-- dur-week   = 1*DIGIT "W"
-- @
durationBesideStartP ::
  Maybe DateTimeStart ->
  -- | The properties of the component, which the DURATION was parsed from
  Map ContentLineName (NonEmpty ContentLineValue) ->
  -- | The parsed DURATION, which is positive because the property parser refuses
  -- any other
  Duration ->
  Conform Void CalendarParseFixableError Void Duration
durationBesideStartP mStart properties duration =
  case (mStart, M.lookup (propertyName (Proxy @Duration)) properties) of
    (Just start@(DateTimeStartDate _), Just (written :| _))
      | T.any (`elem` ['T', 't']) (contentLineValueRaw written) -> do
          let (days, rest) = durationSeconds duration `quotRem` secondsPerDay
          let fixed =
                DurationDate
                  DurDate
                    { durDateSign = SignPositive,
                      durDateDay = integerToWordClamped (if rest > 0 then days + 1 else days),
                      durDateHour = 0,
                      durDateMinute = 0,
                      durDateSecond = 0
                    }
          emitFixableError $ CalendarParseFixableErrorDurationTimeWithDateStart start written fixed
          pure fixed
    _ -> pure duration

dateTimeEndToEither :: DateTimeEnd -> Either Date DateTime
dateTimeEndToEither = \case
  DateTimeEndDate d -> Left d
  DateTimeEndDateTime dt -> Right dt

dateTimeEndFromEither :: Either Date DateTime -> DateTimeEnd
dateTimeEndFromEither = either DateTimeEndDate DateTimeEndDateTime

dateTimeDueToEither :: DateTimeDue -> Either Date DateTime
dateTimeDueToEither = \case
  DateTimeDueDate d -> Left d
  DateTimeDueDateTime dt -> Right dt

dateTimeDueFromEither :: Either Date DateTime -> DateTimeDue
dateTimeDueFromEither = either DateTimeDueDate DateTimeDueDateTime

-- | The properties of a component that it has no field for.
--
-- Every component allows @iana-prop@ and @x-prop@, so a component keeps them.
-- A property that ical knows but that the component has no field for is not
-- one of them, so parsing leaves it out as a fixable error.
--
-- [RFC 5545 section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- Description:  This specification allows other properties registered
--    with IANA to be specified in any calendar components.  Compliant
--    applications are expected to be able to parse these other IANA-
--    registered properties but can ignore them.
-- @
--
-- [RFC 5545 section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- Conformance:  This property can be specified in any calendar
--    component.
-- @
--
-- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- iana-prop = iana-token *(";" icalparameter) ":" value CRLF
-- @
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
otherPropertiesP ::
  -- | The names of the properties that the component has fields for
  Set ContentLineName ->
  Map ContentLineName (NonEmpty ContentLineValue) ->
  CP (Map ContentLineName (NonEmpty OtherProperty))
otherPropertiesP fields properties =
  let otherP :: ContentLineName -> ContentLineValue -> CP (Maybe OtherProperty)
      otherP name value = do
        mContentLine <- infallible $ omitPropertyNotInComponent (ContentLine name value)
        fmap join $ forM mContentLine $ \contentLine -> do
          mOther <-
            parsedPropertyP contentLine $
              conformMapAll PropertyParseErrorPropertyType PropertyFixableErrorPropertyType id $
                otherPropertyP value
          infallible $ join <$> traverse (omitInvalidProperty contentLine) mOther
   in M.mapMaybe NE.nonEmpty
        <$> M.traverseWithKey
          (\name values -> catMaybes <$> mapM (otherP name) (NE.toList values))
          (M.withoutKeys properties fields)

-- | Leave out a property that ical knows, from a component that has no field
-- for it.
omitPropertyNotInComponent :: ContentLine -> Conform Void CalendarParseFixableError Void (Maybe ContentLine)
omitPropertyNotInComponent contentLine =
  if S.member (contentLineName contentLine) knownPropertyNames
    then do
      emitFixableError $ CalendarParseFixableErrorPropertyNotInComponent contentLine
      pure Nothing
    else pure (Just contentLine)

-- [section 3.8.8.1](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.1)
--
-- @
-- iana-prop = iana-token *(";" icalparameter) ":" value CRLF
-- @
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- x-prop = x-name *(";" icalparameter) ":" value CRLF
-- @
otherPropertiesB ::
  Map ContentLineName (NonEmpty OtherProperty) ->
  Map ContentLineName (NonEmpty ContentLineValue)
otherPropertiesB = M.map (NE.map otherPropertyB)

-- | Another property must not have the name of a property that ical knows,
-- because RFC 5545 gives each of those the components that it may occur in.
-- For example:
--
-- [section 3.8.1.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.1.6)
--
-- @
-- Conformance:  This property can be specified in "VEVENT" or "VTODO"
--    calendar components.
-- @
{-# ANN validateOtherProperties ("DisableMutations" :: String) #-}
validateOtherProperties :: Map ContentLineName (NonEmpty OtherProperty) -> Validation
validateOtherProperties others =
  decorateList (M.keys others) $ \name ->
    declare "The property is not one that ical knows" $
      S.notMember name knownPropertyNames

-- [check:tag KnownPropertyNames]
-- Name every property that ical has a type for, BEGIN and END included,
-- because a property of the same name is not an @iana-prop@.
knownPropertyNames :: Set ContentLineName
knownPropertyNames =
  S.fromList
    [ propertyName (Proxy @Begin),
      propertyName (Proxy @End),
      propertyName (Proxy @CalendarScale),
      propertyName (Proxy @Method),
      propertyName (Proxy @CalendarTimeZoneIdentifier),
      propertyName (Proxy @ProductIdentifier),
      propertyName (Proxy @Version),
      propertyName (Proxy @Attachment),
      propertyName (Proxy @Categories),
      propertyName (Proxy @Classification),
      propertyName (Proxy @Comment),
      propertyName (Proxy @Description),
      propertyName (Proxy @GeographicPosition),
      propertyName (Proxy @Location),
      propertyName (Proxy @PercentComplete),
      propertyName (Proxy @Priority),
      propertyName (Proxy @Resources),
      propertyName (Proxy @EventStatus),
      propertyName (Proxy @TodoStatus),
      propertyName (Proxy @JournalStatus),
      propertyName (Proxy @Summary),
      propertyName (Proxy @DateTimeCompleted),
      propertyName (Proxy @DateTimeEnd),
      propertyName (Proxy @DateTimeDue),
      propertyName (Proxy @DateTimeStart),
      propertyName (Proxy @Duration),
      propertyName (Proxy @FreeBusyIntervals),
      propertyName (Proxy @Transparency),
      propertyName (Proxy @TimeZoneIdentifier),
      propertyName (Proxy @TimeZoneName),
      propertyName (Proxy @TimeZoneOffsetFrom),
      propertyName (Proxy @TimeZoneOffsetTo),
      propertyName (Proxy @TimeZoneURL),
      propertyName (Proxy @Attendee),
      propertyName (Proxy @Contact),
      propertyName (Proxy @Organizer),
      propertyName (Proxy @RecurrenceIdentifier),
      propertyName (Proxy @RelatedTo),
      propertyName (Proxy @URL),
      propertyName (Proxy @UID),
      propertyName (Proxy @ExceptionDateTimes),
      propertyName (Proxy @RecurrenceDateTimes),
      propertyName (Proxy @RecurrenceRule),
      propertyName (Proxy @Action),
      propertyName (Proxy @Repeat),
      propertyName (Proxy @Trigger),
      propertyName (Proxy @Created),
      propertyName (Proxy @DateTimeStamp),
      propertyName (Proxy @LastModified),
      propertyName (Proxy @SequenceNumber),
      propertyName (Proxy @RequestStatus),
      propertyName (Proxy @Image),
      propertyName (Proxy @Name),
      propertyName (Proxy @RefreshInterval),
      propertyName (Proxy @Source),
      propertyName (Proxy @Color),
      propertyName (Proxy @Conference),
      propertyName (Proxy @Concept),
      propertyName (Proxy @Link),
      propertyName (Proxy @ReferenceIdentifier)
    ]

-- | Which components may be in a component that has no field for them.
data OtherComponentsAllowed
  = -- | Every component that ical does not know
    --
    -- [RFC 5545 section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
    --
    -- @
    -- component  = 1*(eventc / todoc / journalc / freebusyc /
    --              timezonec / iana-comp / x-comp)
    -- @
    --
    -- [RFC 9074 section 3](https://datatracker.ietf.org/doc/html/rfc9074#section-3)
    --
    -- @
    -- alarm-subcomp = (
    --                 ;
    --                 ; the following are OPTIONAL
    --                 ; and MAY occur more than once
    --                 ;
    --                 x-comp / iana-comp
    --                 ;
    --                 )
    -- @
    OtherComponentsAllowedUnknown
  | -- | Only the components that an extension of iCalendar adds to the grammars
    -- of the VEVENT, the VTODO, the VJOURNAL and the VFREEBUSY
    --
    -- Those grammars have no @iana-comp@ or @x-comp@.
    --
    -- [RFC 9073 section 4](https://datatracker.ietf.org/doc/html/rfc9073#section-4)
    --
    -- @
    -- ; Addition of PARTICIPANT, VLOCATION, and VRESOURCE
    -- ; as valid components
    -- eventc     = "BEGIN" ":" "VEVENT" CRLF
    --              eventprop *alarmc *participantc *locationc *resourcec
    --              "END" ":" "VEVENT" CRLF
    -- [...]
    -- todoc      = "BEGIN" ":" "VTODO" CRLF
    --              todoprop *alarmc *participantc *locationc *resourcec
    --              "END" ":" "VTODO" CRLF
    -- [...]
    -- journalc   = "BEGIN" ":" "VJOURNAL" CRLF
    --              jourprop *participantc *locationc *resourcec
    --              "END" ":" "VJOURNAL" CRLF
    -- [...]
    -- freebusyc  = "BEGIN" ":" "VFREEBUSY" CRLF
    --              fbprop *participantc *locationc *resourcec
    --              "END" ":" "VFREEBUSY" CRLF
    -- @
    --
    -- [RFC 10051 section 8](https://datatracker.ietf.org/doc/html/rfc10051#section-8)
    --
    -- @
    -- ; Addition of VSTATUS as a valid component for VEVENT
    -- eventc     = "BEGIN" ":" "VEVENT" CRLF
    --              eventprop *alarmc *participantc *locationc
    --                  *resourcec *statusc
    --              "END" ":" "VEVENT" CRLF
    --
    -- ; Addition of VSTATUS as a valid component for VTODO
    -- todoc      = "BEGIN" ":" "VTODO" CRLF
    --              todoprop *alarmc *participantc *locationc
    --                  *resourcec *statusc
    --              "END" ":" "VTODO" CRLF
    -- [...]
    -- ; Addition of VSTATUS as a valid component for VJOURNAL
    -- journalc   = "BEGIN" ":" "VJOURNAL" CRLF
    --              jourprop *statusc
    --              "END" ":" "VJOURNAL" CRLF
    --
    --
    -- ; Addition of VSTATUS as a valid component for VFREEBUSY
    -- freebusyc  = "BEGIN" ":" "VFREEBUSY" CRLF
    --              fbprop *participantc *locationc *resourcec *statusc
    --              "END" ":" "VFREEBUSY" CRLF
    -- @
    --
    -- The last grammar of the VJOURNAL leaves out what RFC 9073 added to it.
    -- RFC 10051 does not update RFC 9073, and its comment only speaks of an
    -- addition, so it does not withdraw those, and a VJOURNAL may have all four.
    OtherComponentsAllowedExtensions

isOtherComponentAllowed :: OtherComponentsAllowed -> ComponentName -> Bool
isOtherComponentAllowed allowed name =
  case allowed of
    OtherComponentsAllowedUnknown -> S.notMember name knownComponentNames
    OtherComponentsAllowedExtensions -> S.member name extensionComponentNames

-- | The names of the components that extensions of iCalendar add to the grammars
-- of other components
extensionComponentNames :: Set ComponentName
extensionComponentNames =
  S.fromList
    [ ComponentName "PARTICIPANT",
      ComponentName "VLOCATION",
      ComponentName "VRESOURCE",
      ComponentName "VSTATUS"
    ]

-- [check:tag KnownComponentNames]
-- Name every component that ical has a type for, because a component of the same
-- name is not an @iana-comp@.
knownComponentNames :: Set ComponentName
knownComponentNames =
  S.fromList
    [ ComponentName "VCALENDAR",
      ComponentName "VEVENT",
      ComponentName "VTODO",
      ComponentName "VJOURNAL",
      ComponentName "VFREEBUSY",
      ComponentName "VTIMEZONE",
      ComponentName "STANDARD",
      ComponentName "DAYLIGHT",
      ComponentName "VALARM"
    ]

-- | The components in a component that has no field for them.
--
-- [RFC 5545 section 3.6](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6)
--
-- @
-- iana-comp  = "BEGIN" ":" iana-token CRLF
--              1*contentline
--              "END" ":" iana-token CRLF
--
-- x-comp     = "BEGIN" ":" x-name CRLF
--              1*contentline
--              "END" ":" x-name CRLF
-- [...]
-- Applications that
-- support importing iCalendar objects SHOULD support all of the
-- component types defined in this document, and SHOULD NOT silently
-- drop any components as that can lead to user data loss.
-- @
otherComponentsP ::
  OtherComponentsAllowed ->
  -- | The names of the components that the component has fields for
  Set ComponentName ->
  Map ComponentName (NonEmpty Component) ->
  Conform Void CalendarParseFixableError Void (Map ComponentName (NonEmpty Component))
otherComponentsP allowed fields subcomponents = do
  let (others, notAllowed) =
        M.partitionWithKey
          (\name _ -> isOtherComponentAllowed allowed name)
          (M.withoutKeys subcomponents fields)
  omitComponentsNotInComponent notAllowed
  omitComponentsWithoutContentLines others

-- | Leave out every one of these components, because the component that they
-- are in does not allow them.
omitComponentsNotInComponent ::
  Map ComponentName (NonEmpty Component) ->
  Conform Void CalendarParseFixableError Void ()
omitComponentsNotInComponent notAllowed =
  forM_ (M.toList notAllowed) $ \(name, components) ->
    forM_ components $ \component ->
      emitFixableError $ CalendarParseFixableErrorComponentNotInComponent name component

-- | Leave out every component without a content line between its BEGIN and its
-- END.
omitComponentsWithoutContentLines ::
  Map ComponentName (NonEmpty Component) ->
  Conform Void CalendarParseFixableError Void (Map ComponentName (NonEmpty Component))
omitComponentsWithoutContentLines =
  let omitWithoutContentLines :: ComponentName -> Component -> Conform Void CalendarParseFixableError Void Bool
      omitWithoutContentLines name component = do
        let kept = componentHasContentLines component
        unless kept $
          emitFixableError $
            CalendarParseFixableErrorComponentWithoutContentLinesOmitted name
        pure kept
   in fmap (M.mapMaybe NE.nonEmpty)
        . M.traverseWithKey (\name -> filterM (omitWithoutContentLines name) . NE.toList)

-- | Whether there is a content line between the BEGIN and the END of a
-- component.
componentHasContentLines :: Component -> Bool
componentHasContentLines Component {..} =
  not (M.null componentProperties && M.null componentSubcomponents)

{-# ANN validateOtherComponents ("DisableMutations" :: String) #-}
validateOtherComponents :: OtherComponentsAllowed -> Map ComponentName (NonEmpty Component) -> Validation
validateOtherComponents allowed others =
  decorateList (M.toList others) $ \(name, components) ->
    mconcat
      [ declare "The component may be in this one, and this one has no field for it" $
          isOtherComponentAllowed allowed name,
        decorateList (NE.toList components) $ \component ->
          declare "The component has a content line" $
            componentHasContentLines component
      ]

-- | The time zones of the properties that a component has no field for
otherPropertiesTimeZoneIdentifierParams :: Map ContentLineName (NonEmpty OtherProperty) -> Set TimeZoneIdentifierParam
otherPropertiesTimeZoneIdentifierParams = foldMap (foldMap otherPropertyTimeZoneIdentifierParams)
