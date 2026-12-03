{-# OPTIONS --local-rewriting #-}
module RewriteBinders where
open import Agda.Builtin.Nat
open import Agda.Builtin.Equality

T : Set
T = ?

typed : T
typed = λ { zero → λ (@rewrite p : zero ≡ zero) → p }

hidden : T
hidden = λ { zero → λ {@rewrite p} → p }

visible : T
visible = λ { zero → λ (@rewrite p) → p }
