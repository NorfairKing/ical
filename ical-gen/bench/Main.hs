{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Criterion.Main as Criterion
import Data.GenValidity.Criterion
import Data.GenValidity.Vector ()
import ICal
import ICal.Component.Gen ()
import ICal.Property.Gen ()

main :: IO ()
main = do
  Criterion.defaultMain
    [ bgroup
        "generators"
        [ genValidBench @RecurrenceRule,
          genValidBench @Observance,
          genValidBench @TimeZone,
          genValidBench @Event,
          genValidBench @Calendar,
          genValidBench @ICalendar
        ],
      bgroup
        "shrinkers"
        [ --
          shrinkValidBench @WholeTimeOfDay,
          shrinkValidBench @WholeLocalTime,
          shrinkValidBench @WholeUTCTime,
          shrinkValidBench @FloatingPoint,
          shrinkValidBench @Time,
          shrinkValidBench @Date,
          shrinkValidBench @DateTime,
          shrinkValidBench @URI,
          shrinkValidBench @UTCOffset,
          shrinkValidBench @DateTimeStamp,
          shrinkValidBench @UID,
          shrinkValidBench @DateTimeStart,
          shrinkValidBench @Classification,
          shrinkValidBench @Created,
          shrinkValidBench @Description,
          shrinkValidBench @GeographicPosition,
          shrinkValidBench @LastModified,
          shrinkValidBench @Location,
          shrinkValidBench @EventStatus,
          shrinkValidBench @TodoStatus,
          shrinkValidBench @JournalStatus,
          shrinkValidBench @Summary,
          shrinkValidBench @Transparency,
          shrinkValidBench @URL,
          shrinkValidBench @DateTimeEnd,
          shrinkValidBench @Duration,
          shrinkValidBench @RecurrenceRule,
          shrinkValidBench @Event,
          shrinkValidBench @Observance,
          shrinkValidBench @TimeZone,
          shrinkValidBench @Calendar,
          shrinkValidBench @ICalendar
        ]
    ]
