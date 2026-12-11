{-# OPTIONS --guardedness #-}

-- Names in printed expressions should carry their real kinds.
module NameKinds where

open import Agda.Builtin.Equality

data D : Set where
  d0 : D

record R : Set where

postulate P : Set

record S : Set where
  coinductive
  constructor cons
  field tail : S

record Stream (A : Set) : Set where
  coinductive
  constructor _∷_
  field
    head : A
    rest : Stream A

goal : (s : S) (xs : Stream D) → D → R → P → cons s ≡ cons s → d0 ∷ xs ≡ d0 ∷ xs
goal = ?
