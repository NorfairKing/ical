{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | RFC 5545 lets an implementation drop the properties that it does not
-- know, which ical keeps as the other properties of a component, and their
-- parameters.
--
-- [section 3.8.8.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.8.2)
--
-- @
-- User
-- agents that support this content type are expected to be able to
-- parse the extension properties and property parameters but can
-- ignore them.
-- @
--
-- [section 3.2](https://datatracker.ietf.org/doc/html/rfc5545#section-3.2)
--
-- @
-- Applications MUST ignore x-param and iana-param values they don't
-- recognize.
-- @
module ICal.Interop.Dropped
  ( withoutDroppedOtherProperties,
    otherPropertyLines,
    traverseOtherProperties,
  )
where

import Control.Monad.Trans.State.Strict (State, evalState, gets, modify)
import Data.Functor.Const (Const (..))
import Data.List (delete)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Ord (Down (..))
import qualified Data.Set as S
import ICal

-- | Leave out what the implementation dropped of the other properties of a
-- calendar: the properties that the calendars it rendered do not have in the
-- same kind of component, and the parameters that they do not have.
--
-- Any other property that the implementation added or changed stays a
-- difference between the two calendars.
-- Components are told apart by what they have other than their other
-- properties, so a property that the implementation dropped from one of two
-- components that differ only in their other properties stays a difference.
withoutDroppedOtherProperties ::
  -- | What the implementation rendered
  [Calendar] ->
  -- | What it was given
  Calendar ->
  Calendar
withoutDroppedOtherProperties rendered given =
  let kept :: Kept
      kept =
        M.fromListWith
          (flip (++))
          [ ((path, name), [value])
          | (path, name, value) <- concatMap otherPropertyLines rendered
          ]
      keepIn :: [ComponentKey] -> Map ContentLineName (NonEmpty OtherProperty) -> State Kept (Map ContentLineName (NonEmpty OtherProperty))
      keepIn path =
        fmap (M.mapMaybe NE.nonEmpty)
          . M.traverseWithKey (\name values -> catMaybes <$> traverse (keptOf path name) (NE.toList values))
      -- Each property that the implementation rendered accounts for one
      -- that it was given, so that dropping one of two equal properties
      -- counts as dropping it.
      keptOf :: [ComponentKey] -> ContentLineName -> OtherProperty -> State Kept (Maybe OtherProperty)
      keptOf path name value = do
        remaining <- gets (M.findWithDefault [] (path, name))
        case keptAs remaining value of
          Nothing -> pure Nothing
          Just chosen -> do
            modify (M.insert (path, name) (delete chosen remaining))
            pure (Just chosen)
   in evalState (traverseOtherProperties keepIn given) kept

-- | The other properties that the implementation rendered, by the component
-- that they are in and their name.
type Kept = Map ([ComponentKey], ContentLineName) [OtherProperty]

-- | The property that the implementation rendered for one that it was given,
-- if it kept it.
keptAs ::
  -- | The properties of the same name that the implementation rendered
  [OtherProperty] ->
  OtherProperty ->
  Maybe OtherProperty
keptAs candidates value
  | value `elem` candidates = Just value
  | otherwise = case filter (`withoutDroppedParameters` value) candidates of
      [] -> Nothing
      matching : rest ->
        -- Another property of the same name may have kept fewer of the same
        -- parameters.
        Just (maximumOn (M.size . otherPropertyParameters) (matching :| rest))

-- | Whether a property is another with only some of its parameters.
withoutDroppedParameters :: OtherProperty -> OtherProperty -> Bool
withoutDroppedParameters rendered given =
  otherPropertyValue rendered == otherPropertyValue given
    && M.isSubmapOf (otherPropertyParameters rendered) (otherPropertyParameters given)

-- | Each other property of a calendar, with the names of the components
-- that it is in.
otherPropertyLines :: Calendar -> [([ComponentKey], ContentLineName, OtherProperty)]
otherPropertyLines =
  getConst
    . traverseOtherProperties
      ( \path properties ->
          Const
            [ (path, name, value)
            | (name, values) <- M.toList properties,
              value <- NE.toList values
            ]
      )

-- | A component that other properties are in, without any other properties,
-- so that a component that an implementation dropped other properties from
-- has the same key.
data ComponentKey
  = ComponentKeyCalendar
  | ComponentKeyEvent !Event
  | ComponentKeyTodo !Todo
  | ComponentKeyJournal !Journal
  | ComponentKeyFreeBusy !FreeBusy
  | ComponentKeyTimeZone !TimeZone
  | ComponentKeyObservance !TimeZoneObservance
  | ComponentKeyAlarm !Alarm
  deriving (Show, Eq, Ord)

-- | Visit the other properties of every component of a calendar, with the
-- components that they are in.
traverseOtherProperties ::
  forall f.
  (Applicative f) =>
  ([ComponentKey] -> Map ContentLineName (NonEmpty OtherProperty) -> f (Map ContentLineName (NonEmpty OtherProperty))) ->
  Calendar ->
  f Calendar
traverseOtherProperties visit calendar =
  let strippedAlarm a = a {alarmOtherProperties = M.empty}
      alarmKey a = ComponentKeyAlarm (strippedAlarm a)
      alarm :: ComponentKey -> Alarm -> f Alarm
      alarm parent a =
        (\others -> a {alarmOtherProperties = others})
          <$> visit [parent, alarmKey a] (alarmOtherProperties a)
      eventKey e =
        ComponentKeyEvent
          e
            { eventOtherProperties = M.empty,
              eventAlarms = map strippedAlarm (eventAlarms e)
            }
      event e =
        ( \others alarms ->
            e
              { eventOtherProperties = others,
                eventAlarms = alarms
              }
        )
          <$> visit [eventKey e] (eventOtherProperties e)
          <*> traverse (alarm (eventKey e)) (eventAlarms e)
      todoKey t =
        ComponentKeyTodo
          t
            { todoOtherProperties = M.empty,
              todoAlarms = map strippedAlarm (todoAlarms t)
            }
      todo t =
        ( \others alarms ->
            t
              { todoOtherProperties = others,
                todoAlarms = alarms
              }
        )
          <$> visit [todoKey t] (todoOtherProperties t)
          <*> traverse (alarm (todoKey t)) (todoAlarms t)
      journal j =
        (\others -> j {journalOtherProperties = others})
          <$> visit [ComponentKeyJournal j {journalOtherProperties = M.empty}] (journalOtherProperties j)
      freeBusy fb =
        (\others -> fb {freebusyOtherProperties = others})
          <$> visit [ComponentKeyFreeBusy fb {freebusyOtherProperties = M.empty}] (freebusyOtherProperties fb)
      strippedObservance o = o {observanceOtherProperties = M.empty}
      strippedTimeZoneObservance = \case
        TimeZoneObservanceStandard (Standard o) -> TimeZoneObservanceStandard (Standard (strippedObservance o))
        TimeZoneObservanceDaylight (Daylight o) -> TimeZoneObservanceDaylight (Daylight (strippedObservance o))
      timeZoneKey tz =
        ComponentKeyTimeZone
          tz
            { timeZoneOtherProperties = M.empty,
              timeZoneObservances = S.map strippedTimeZoneObservance (timeZoneObservances tz)
            }
      observance :: (Observance -> TimeZoneObservance) -> ComponentKey -> Observance -> f TimeZoneObservance
      observance wrap parent o =
        (\others -> wrap o {observanceOtherProperties = others})
          <$> visit [parent, ComponentKeyObservance (wrap (strippedObservance o))] (observanceOtherProperties o)
      timeZoneObservance parent = \case
        TimeZoneObservanceStandard (Standard o) -> observance (TimeZoneObservanceStandard . Standard) parent o
        TimeZoneObservanceDaylight (Daylight o) -> observance (TimeZoneObservanceDaylight . Daylight) parent o
      timeZone tz =
        ( \others observances ->
            tz
              { timeZoneOtherProperties = others,
                timeZoneObservances = S.fromList observances
              }
        )
          <$> visit [timeZoneKey tz] (timeZoneOtherProperties tz)
          <*> traverse (timeZoneObservance (timeZoneKey tz)) (S.toList (timeZoneObservances tz))
   in ( \others events todos journals freeBusys timeZones ->
          calendar
            { calendarOtherProperties = others,
              calendarEvents = events,
              calendarTodos = todos,
              calendarJournals = journals,
              calendarFreeBusys = freeBusys,
              calendarTimeZones = timeZones
            }
      )
        <$> visit [ComponentKeyCalendar] (calendarOtherProperties calendar)
        <*> traverse event (calendarEvents calendar)
        <*> traverse todo (calendarTodos calendar)
        <*> traverse journal (calendarJournals calendar)
        <*> traverse freeBusy (calendarFreeBusys calendar)
        <*> traverse timeZone (calendarTimeZones calendar)

maximumOn :: (Ord b) => (a -> b) -> NonEmpty a -> a
maximumOn f = NE.head . NE.sortWith (Down . f)
