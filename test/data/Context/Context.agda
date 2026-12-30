{-# OPTIONS --cohesion --erasure #-}

-- A goal whose context has an entry of each kind that ALS marks: erased,
-- with a cohesion, irrelevant, an instance, shadowed, and a let.
module Context where

open import Agda.Builtin.Nat

record Point : Set where
  field
    x : Nat

test : (@0 e : Nat) (@♭ c : Nat) .(i : Nat) {{p : Point}} (n : Nat) → Nat → Nat
test e c i n = λ n → let m = suc n in {!!}
