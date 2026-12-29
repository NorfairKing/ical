{-# LANGUAGE OverloadedStrings #-}

-- | Repairs of rendered calendars, for bugs that more than one implementation
-- has.
module ICal.Interop.Repair
  ( withDroppedValueParameters,
  )
where

import qualified Data.ByteString as SB
import Data.Maybe (listToMaybe, mapMaybe)
import ICal.Interop.Bytes

-- | Puts back the VALUE parameter of properties of RFC 7986, for an
-- implementation that drops it.
--
-- [RFC 7986 section 3](https://datatracker.ietf.org/doc/html/rfc7986#section-3)
--
-- @
-- New properties defined in this specification use the term "no
-- default" in the "Value Type" definition to indicate that the "VALUE"
-- parameter has to be included.
-- @
--
-- This does not look for a VALUE parameter first, so that the tests fail on a
-- duplicate parameter once the implementation no longer drops it.
withDroppedValueParameters ::
  -- | The names of the properties, each with its value type
  [(SB.ByteString, SB.ByteString)] ->
  SB.ByteString ->
  SB.ByteString
withDroppedValueParameters valueTypes =
  let withParameter :: SB.ByteString -> SB.ByteString
      withParameter line =
        maybe line SB.concat $
          listToMaybe $
            mapMaybe
              ( \(name, valueType) -> do
                  rest <- SB.stripPrefix name line
                  if SB.take 1 rest `elem` [":", ";"]
                    then Just [name, ";VALUE=", valueType, rest]
                    else Nothing
              )
              valueTypes
   in SB.intercalate "\r\n" . map withParameter . splitOn "\r\n"
