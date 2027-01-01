module ICal.Repair (infallible) where

import Conformance
import Data.Void

-- | Use a repair, which cannot fail or warn, in a parser that may.
infallible :: Conform Void fixable Void a -> Conform unfixable fixable warning a
infallible = conformMapAll absurd id absurd
