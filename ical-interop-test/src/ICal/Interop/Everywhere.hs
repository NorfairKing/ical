{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Change every value of one type, wherever it occurs in a calendar.
module ICal.Interop.Everywhere
  ( everywhere,
    Everywhere,
  )
where

import Data.Bifunctor (bimap)
import qualified Data.ByteString as SB
import Data.CaseInsensitive (CI)
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.Text (Text)
import qualified Data.Time as Time
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import Data.Word (Word8)
import GHC.Generics
import ICal
import qualified Network.URI as Network

-- | Apply the function to every value of type @t@ in the value, innermost
-- first.
everywhere :: forall t a. (Typeable t, Typeable a, Everywhere a) => (t -> t) -> a -> a
everywhere f a =
  let a' = everywhereBelow f a
   in case eqT @t @a of
        Just Refl -> f a'
        Nothing -> a'

-- | Every type that a calendar holds needs an instance, so that the
-- traversal reaches every value in it.
class Everywhere a where
  everywhereBelow :: (Typeable t) => (t -> t) -> a -> a
  default everywhereBelow :: (Typeable t, Generic a, GEverywhere (Rep a)) => (t -> t) -> a -> a
  everywhereBelow f = to . geverywhere f . from

class GEverywhere g where
  geverywhere :: (Typeable t) => (t -> t) -> g p -> g p

instance GEverywhere V1 where
  geverywhere _ = id

instance GEverywhere U1 where
  geverywhere _ = id

instance (Typeable c, Everywhere c) => GEverywhere (K1 i c) where
  geverywhere f (K1 c) = K1 (everywhere f c)

instance (GEverywhere g) => GEverywhere (M1 i m g) where
  geverywhere f (M1 g) = M1 (geverywhere f g)

instance (GEverywhere g, GEverywhere h) => GEverywhere (g :+: h) where
  geverywhere f = \case
    L1 g -> L1 (geverywhere f g)
    R1 h -> R1 (geverywhere f h)

instance (GEverywhere g, GEverywhere h) => GEverywhere (g :*: h) where
  geverywhere f (g :*: h) = geverywhere f g :*: geverywhere f h

instance (Typeable a, Everywhere a) => Everywhere (Maybe a)

instance (Typeable a, Everywhere a) => Everywhere [a]

instance (Typeable a, Everywhere a) => Everywhere (NonEmpty a)

instance (Typeable a, Everywhere a, Typeable b, Everywhere b) => Everywhere (Either a b)

instance (Typeable a, Everywhere a, Typeable b, Everywhere b) => Everywhere (a, b)

instance (Ord a, Typeable a, Everywhere a) => Everywhere (Set a) where
  everywhereBelow f = S.map (everywhere f)

instance (Ord a, Typeable a, Everywhere a) => Everywhere (NESet a) where
  everywhereBelow f = NES.map (everywhere f)

instance (Ord k, Typeable k, Everywhere k, Typeable v, Everywhere v) => Everywhere (Map k v) where
  everywhereBelow f = M.fromList . map (bimap (everywhere f) (everywhere f)) . M.toList

-- | Not traversed into: case-insensitive values only hold text.
instance Everywhere (CI a) where
  everywhereBelow _ = id

instance Everywhere Text where
  everywhereBelow _ = id

instance Everywhere SB.ByteString where
  everywhereBelow _ = id

instance Everywhere Char where
  everywhereBelow _ = id

instance Everywhere Bool where
  everywhereBelow _ = id

instance Everywhere Int where
  everywhereBelow _ = id

instance Everywhere Int32 where
  everywhereBelow _ = id

instance Everywhere Integer where
  everywhereBelow _ = id

instance Everywhere Word where
  everywhereBelow _ = id

instance Everywhere Word8 where
  everywhereBelow _ = id

instance Everywhere Double where
  everywhereBelow _ = id

instance Everywhere Time.Day where
  everywhereBelow _ = id

instance Everywhere WholeTimeOfDay where
  everywhereBelow _ = id

instance Everywhere WholeLocalTime where
  everywhereBelow _ = id

instance Everywhere WholeUTCTime where
  everywhereBelow _ = id

instance Everywhere Time.DayOfWeek where
  everywhereBelow _ = id

instance Everywhere Network.URI where
  everywhereBelow _ = id

instance Everywhere Action

instance Everywhere Alarm

instance Everywhere AlarmTriggerRelationship

instance Everywhere AlternateTextRepresentation

instance Everywhere Attachment

instance Everywhere Attendee

instance Everywhere BareAttendee

instance Everywhere Binary

instance Everywhere ByDay

instance Everywhere ByHour

instance Everywhere ByMinute

instance Everywhere ByMonth

instance Everywhere ByMonthDay

instance Everywhere BySecond

instance Everywhere BySetPos

instance Everywhere ByWeekNo

instance Everywhere ByYearDay

instance Everywhere CalAddress

instance Everywhere Calendar

instance Everywhere CalendarScale

instance Everywhere CalendarTimeZoneIdentifier

instance Everywhere CalendarUserType

instance Everywhere Categories

instance Everywhere Classification

instance Everywhere Color

instance Everywhere Comment

instance Everywhere CommonName

instance Everywhere Concept

instance Everywhere ContentLineName

instance Everywhere EventAttendee

instance Everywhere EventParticipationStatus

instance Everywhere JournalAttendee

instance Everywhere JournalParticipationStatus

instance Everywhere OtherProperty

instance Everywhere OtherPropertyValue

instance Everywhere Conference

instance Everywhere Contact

instance Everywhere Count

instance Everywhere Created

instance Everywhere Date

instance Everywhere DateTime

instance Everywhere DateTimeCompleted

instance Everywhere DateTimeDue

instance Everywhere DateTimeEnd

instance Everywhere DateTimes

instance Everywhere DateTimeStamp

instance Everywhere DateTimeStart

instance Everywhere Daylight

instance Everywhere Delegatee

instance Everywhere Delegator

instance Everywhere Description

instance Everywhere DirectoryEntryReference

instance Everywhere Display

instance Everywhere DurDate

instance Everywhere DurTime

instance Everywhere DurWeek

instance Everywhere Email

instance Everywhere Encoding

instance Everywhere Event

instance Everywhere ExceptionDateTimes

instance Everywhere Feature

instance Everywhere FormatType

instance Everywhere RegName

instance Everywhere FloatingPoint

instance Everywhere FreeBusy

instance Everywhere FreeBusyIntervals

instance Everywhere FreeBusyTimeType

instance Everywhere Gap

instance Everywhere Frequency

instance Everywhere GeographicPosition

instance Everywhere Image

instance Everywhere Interval

instance Everywhere Journal

instance Everywhere Label

instance Everywhere Language

instance Everywhere LastModified

instance Everywhere Link

instance Everywhere LinkRelation

instance Everywhere LinkTarget

instance Everywhere Location

instance Everywhere Membership

instance Everywhere Method

instance Everywhere Month

instance Everywhere Name

instance Everywhere Observance

instance Everywhere Organizer

instance Everywhere ParticipationRole

instance Everywhere PercentComplete

instance Everywhere Period

instance Everywhere TodoAttendee

instance Everywhere TodoParticipationStatus

instance Everywhere UTCPeriod

instance Everywhere LocalPeriod

instance Everywhere Priority

instance Everywhere ProductIdentifier

instance Everywhere RecurrenceDateTimes

instance Everywhere RecurrenceIdentifier

instance Everywhere RecurrenceIdentifierRange

instance Everywhere RecurrenceRule

instance Everywhere ReferenceIdentifier

instance Everywhere RefreshInterval

instance Everywhere RelatedTo

instance Everywhere RelationshipType

instance Everywhere Relative

instance Everywhere Repeat

instance Everywhere RequestStatus

instance Everywhere RequestStatusCode

instance Everywhere RequestStatusLevel

instance Everywhere Resources

instance Everywhere RSVPExpectation

instance Everywhere SentBy

instance Everywhere SequenceNumber

instance Everywhere Sign

instance Everywhere Source

instance Everywhere Standard

instance Everywhere Summary

instance Everywhere Time

instance Everywhere TimeZone

instance Everywhere TimeZoneIdentifier

instance Everywhere TimeZoneIdentifierParam

instance Everywhere TimeZoneName

instance Everywhere TimeZoneObservance

instance Everywhere TimeZoneOffsetFrom

instance Everywhere TimeZoneOffsetTo

instance Everywhere TimeZoneURL

instance Everywhere Todo

instance Everywhere Transparency

instance Everywhere Trigger

instance Everywhere UID

instance Everywhere Until

instance Everywhere URI

instance Everywhere URL

instance Everywhere UTCOffset

instance Everywhere ValueDataType

instance Everywhere Version

instance Everywhere VersionIdentifier

instance Everywhere WeekStart

instance Everywhere XMLReference

instance Everywhere Duration

instance Everywhere EventStatus

instance Everywhere JournalStatus

instance Everywhere ParamName

instance Everywhere ParamValue

instance Everywhere TodoStatus
