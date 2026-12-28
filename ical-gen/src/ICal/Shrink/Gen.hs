{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeOperators #-}

module ICal.Shrink.Gen (shrinkValidFieldByField) where

import Data.GenValidity
import Data.GenValidity.Map
import Data.Map.Strict (Map)
import GHC.Generics

-- | Shrinks one field of a record at a time.
--
-- 'shrinkValidStructurally' starts with every combination of shrunk fields.
-- The number of those is exponential in the number of fields, and most of them
-- break the constraints between the fields, so for a large record it searches
-- for hours before it finds a smaller valid value.
shrinkValidFieldByField :: (Validity a, Generic a, GShrinkFields (Rep a)) => a -> [a]
shrinkValidFieldByField = filter isValid . map to . gShrinkFields . from

class GShrinkFields f where
  gShrinkFields :: f a -> [f a]

instance (GShrinkFields f, GShrinkFields g) => GShrinkFields (f :*: g) where
  gShrinkFields (x :*: y) =
    concat
      [ map (:*: y) (gShrinkFields x),
        map (x :*:) (gShrinkFields y)
      ]

instance (GShrinkFields f, GShrinkFields g) => GShrinkFields (f :+: g) where
  gShrinkFields = \case
    L1 x -> map L1 (gShrinkFields x)
    R1 x -> map R1 (gShrinkFields x)

instance GShrinkFields U1 where
  gShrinkFields U1 = []

instance (GShrinkFields f) => GShrinkFields (M1 i c f) where
  gShrinkFields (M1 x) = map M1 (gShrinkFields x)

instance (GenValid a) => GShrinkFields (K1 i a) where
  gShrinkFields (K1 x) = map K1 (shrinkValid x)

-- | Shrinks either the key or the value of an entry, for the same reason.
instance {-# OVERLAPPING #-} (Ord k, GenValid k, GenValid v) => GShrinkFields (K1 i (Map k v)) where
  gShrinkFields (K1 m) =
    map K1 $
      shrinkMapOf
        ( \(key, value) ->
            concat
              [ map (\key' -> (key', value)) (shrinkValid key),
                map (\value' -> (key, value')) (shrinkValid value)
              ]
        )
        m
