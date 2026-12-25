-- Constraints blocked on a meta should name it as Agda does.
module BlockedOnMeta where

open import Agda.Builtin.Equality
open import Agda.Builtin.Nat

add : Nat → Nat → Nat
add zero    m = m
add (suc n) m = suc (add n m)

c : (h : Nat → Nat) → add _ {!!} ≡ suc (suc zero)
c h = refl
