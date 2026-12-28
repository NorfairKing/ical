module ICal.Interop.Bytes
  ( splitOn,
    replaceAll,
  )
where

import qualified Data.ByteString as SB

splitOn :: SB.ByteString -> SB.ByteString -> [SB.ByteString]
splitOn separator bytes =
  let (before, rest) = SB.breakSubstring separator bytes
   in if SB.null rest
        then [before]
        else before : splitOn separator (SB.drop (SB.length separator) rest)

replaceAll :: SB.ByteString -> SB.ByteString -> SB.ByteString -> SB.ByteString
replaceAll needle replacement = SB.intercalate replacement . splitOn needle
