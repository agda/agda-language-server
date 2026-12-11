{-# OPTIONS --guardedness #-}

-- Names in printed expressions that are not in scope should carry their
-- real kinds too. Hidden is not imported here, so its names print fully
-- qualified and out of scope.
module OutOfScope where

open import Middle

goal : ∀ d r p s → g d r p s
goal = ?

goal2 : ∀ s → Set
goal2 s = q s ?
