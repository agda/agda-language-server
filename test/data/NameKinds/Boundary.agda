{-# OPTIONS --cubical #-}

-- Names in the boundary of a goal should carry their real kinds.
module Boundary where

open import Agda.Primitive.Cubical
open import Agda.Builtin.Cubical.Path

record R : Set where

p : R ≡ R
p i = ?
