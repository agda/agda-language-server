{-# OPTIONS --guardedness #-}

-- Imported only by Middle, so its names are not in scope in OutOfScope.
module Hidden where

data D : Set where

record R : Set where

postulate P : Set

record S : Set where
  coinductive
  constructor cons
  field tail : S
