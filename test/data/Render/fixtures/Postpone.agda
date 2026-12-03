{-# OPTIONS --polarity --guarded --erasure #-}
module Postpone where
open import Agda.Builtin.Nat
T : Set
T = ?
pending : T
pending = λ (x : Nat) → let y : Nat; y = x in y
extended : T
extended = λ { zero → let y : Nat; y = zero in y ; (suc n) → n }
module M (n : Nat) where
  a : Nat
  a = n
record R : Set where
  field value : Nat
postponedLets : T
postponedLets = λ { x@(suc n) →
  let open M n using () renaming (a to b)
      module N = M n
      instance z : Nat
               z = n
  in record { value = b }
  }
postponedPatterns : T
postponedPatterns = λ { 123 → zero ; record { value = x } → x ; () }
postponedHidden : T
postponedHidden = λ { {{x}} → x ; {x} → x }
postponedModal : T
postponedModal = λ { zero → λ (@unused x) (@+ y) (@- z) (@lock w) → zero }
postponedEmpty : T
postponedEmpty = λ { → zero }
