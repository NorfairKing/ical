{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Golden files that pin the recurrence sets and resolved instants of the
-- recurrence scenarios
module ICal.Recurrence.Golden
  ( pureGoldenCalendarRecurrenceFile,
    pureGoldenEventRecurrenceFile,
    allOccurrences,
    goldenOccurrenceFile,
    goldenResolvedFile,
    parseOccurrences,
    renderOccurrences,
    parseResolveds,
    renderResolveds,
  )
where

import Conformance
import Conformance.TestUtils
import Control.Applicative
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
import ICal
import ICal.Recurrence
import Path
import Path.IO
import Test.Syd

pureGoldenCalendarRecurrenceFile :: Path Rel File -> Day -> Calendar -> GoldenTest (Set (Occurrence ()))
pureGoldenCalendarRecurrenceFile goldenFile limit calendar =
  goldenOccurrenceFile goldenFile $
    shouldConform $
      runCalendarR limit calendar $
        allOccurrences <$> recurEvents limit (calendarEvents calendar)

-- | Every instance of every recurrence set, with the UID that groups them
-- thrown away
--
-- The golden formats and the assertions that predate grouping are about the
-- instances themselves, and every one of those scenarios holds a single UID.
allOccurrences :: (Ord component) => Map UID (Set (Occurrence component)) -> Set (Occurrence component)
allOccurrences = S.unions . M.elems

pureGoldenEventRecurrenceFile :: Path Rel File -> Day -> Event -> GoldenTest (Set (Occurrence ()))
pureGoldenEventRecurrenceFile goldenFile limit event =
  goldenOccurrenceFile goldenFile $ shouldConform $ runRWithoutZones (expandRecurring limit (eventRecurring event))

-- | Pin the recurrence set that a scenario produces
--
-- The golden format records where each instance starts and ends, and not which
-- component it came from, so the component is dropped before the comparison.
goldenOccurrenceFile ::
  Path Rel File ->
  IO (Set (Occurrence component)) ->
  GoldenTest (Set (Occurrence ()))
goldenOccurrenceFile goldenFile produceOccurrences =
  GoldenTest
    { goldenTestRead = do
        mGoldenContents <- forgivingAbsence $ TE.decodeUtf8 <$> SB.readFile (fromRelFile goldenFile)
        pure $ parseOccurrences <$> mGoldenContents,
      goldenTestProduce = S.map void <$> produceOccurrences,
      goldenTestWrite = SB.writeFile (fromRelFile goldenFile) . TE.encodeUtf8 . renderOccurrences,
      goldenTestCompare = \actual expected ->
        if actual == expected
          then pure Nothing
          else do
            a <-
              stringsNotEqualButShouldHaveBeenEqual
                (ppShow (S.toList actual))
                (ppShow (S.toList expected))

            pure $
              Just $
                Context
                  a
                  (goldenContext (fromRelFile goldenFile))
    }

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs =
  let (ys, zs) = splitAt n xs
   in ys : chunksOf n zs

-- | Read a golden file back into the recurrence set it was rendered from.
--
-- The occurrences are chunked by unfolded line rather than by raw line,
-- because a property whose content line is longer than 75 octets is rendered
-- folded over several raw lines.
parseOccurrences :: Text -> Set (Occurrence ())
parseOccurrences contents = case runConform (parseUnfoldedLines contents) of
  Left _ -> S.empty
  Right (unfoldedLines, _) ->
    S.fromList $ mapMaybe parseOccurrence $ chunksOf 2 unfoldedLines

parseOccurrence :: [UnfoldedLine] -> Maybe (Occurrence ())
parseOccurrence = \case
  [UnfoldedLine startLine, UnfoldedLine endDurationLine] -> either (const Nothing) (Just . fst) $
    runConform $ do
      occurrenceStart <- case startLine of
        "" -> pure Nothing
        l -> Just <$> parsePropertyFromText (renderUnfoldedLines [UnfoldedLine l])
      occurrenceEnd <- case endDurationLine of
        "" -> pure Nothing
        l ->
          Just
            <$> (Left . dateTimeEndRecurrenceEnd <$> parsePropertyFromText (renderUnfoldedLines [UnfoldedLine l]))
              `altConform` (Right <$> parsePropertyFromText (renderUnfoldedLines [UnfoldedLine l]))
      pure
        Occurrence
          { occurrenceComponent = (),
            ..
          }
  _ -> Nothing

renderOccurrences :: Set (Occurrence ()) -> Text
renderOccurrences = foldMap renderOccurrence

-- | Render an occurrence as exactly two lines, so that an absent property
-- does not shift the occurrences after it in the file.
--
-- 'parseOccurrences' reads the file back in two-line chunks and reads an
-- empty line as an absent property, so both lines must always be written.
renderOccurrence :: Occurrence () -> Text
renderOccurrence Occurrence {..} =
  T.concat
    [ case occurrenceStart of
        Nothing -> "\r\n"
        Just dtstart -> renderPropertyText dtstart,
      case occurrenceEnd of
        Nothing -> "\r\n"
        Just (Left end) -> renderPropertyText (recurrenceEndDateTimeEnd end)
        Just (Right dur) -> renderPropertyText dur
    ]

-- | Pin the instants that a scenario resolves to
--
-- As with 'goldenOccurrenceFile', the component is not part of the format.
goldenResolvedFile ::
  Path Rel File ->
  IO (Set (Resolved component)) ->
  GoldenTest (Set (Resolved ()))
goldenResolvedFile goldenFile produceResolveds =
  GoldenTest
    { goldenTestRead = do
        mGoldenContents <- forgivingAbsence $ TE.decodeUtf8 <$> SB.readFile (fromRelFile goldenFile)
        pure $ parseResolveds <$> mGoldenContents,
      goldenTestProduce = S.map void <$> produceResolveds,
      goldenTestWrite = SB.writeFile (fromRelFile goldenFile) . TE.encodeUtf8 . renderResolveds,
      goldenTestCompare = \actual expected ->
        if actual == expected
          then pure Nothing
          else do
            a <-
              stringsNotEqualButShouldHaveBeenEqual
                (ppShow (S.toList actual))
                (ppShow (S.toList expected))

            pure $
              Just $
                Context
                  a
                  (goldenContext (fromRelFile goldenFile))
    }

parseResolveds :: Text -> Set (Resolved ())
parseResolveds =
  S.fromList
    . mapMaybe (parseResolved . T.intercalate "\n")
    . chunksOf 2
    . T.splitOn "\n"

parseResolved :: Text -> Maybe (Resolved ())
parseResolved t = case T.splitOn "\n" t of
  (startLine : endDurationLine : _) -> do
    resolvedStart <- goM startLine
    resolvedEnd <- goM endDurationLine
    pure
      Resolved
        { resolvedComponent = (),
          ..
        }
  _ -> Nothing
  where
    goM :: Text -> Maybe (Maybe Timestamp)
    goM = \case
      "" -> pure Nothing
      s -> Just <$> go (T.unpack s)
    go :: String -> Maybe Timestamp
    go s =
      (TimestampLocalTime . floorLocalTime <$> parseTimeM False defaultTimeLocale localTimeFormat s)
        <|> (TimestampUTCTime . floorUTCTime <$> parseTimeM False defaultTimeLocale utcTimeFormat s)
        <|> (TimestampDay <$> parseTimeM False defaultTimeLocale dayFormat s)

renderResolveds :: Set (Resolved ()) -> Text
renderResolveds = foldMap renderResolved . S.toAscList

renderResolved :: Resolved () -> Text
renderResolved Resolved {..} =
  T.pack $
    concat
      [ maybe "" go resolvedStart,
        "\n",
        maybe "" go resolvedEnd,
        "\n"
      ]
  where
    go = \case
      TimestampDay d -> formatTime defaultTimeLocale dayFormat d
      TimestampLocalTime lt -> formatTime defaultTimeLocale localTimeFormat (toLocalTime lt)
      TimestampUTCTime lt -> formatTime defaultTimeLocale utcTimeFormat (toUTCTime lt)

dayFormat :: String
dayFormat = "Day %F"

localTimeFormat :: String
localTimeFormat = "Local %F %T%Q"

utcTimeFormat :: String
utcTimeFormat = "UTC %F %T%Q"
