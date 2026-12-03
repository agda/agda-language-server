{-# OPTIONS --erasure --cohesion --polarity --local-rewriting #-}
module Modal where
open import Agda.Builtin.Nat
open import Agda.Builtin.Equality
postulate I : .Nat → Set
irrelevant : (@irrelevant x : Nat) → I x
irrelevant = ?
shirr : (@shirr x : Nat) → I x
shirr = ?
shape : (@shape-irrelevant x : Nat) → I x
shape = ?
erased : (@erased x : Nat) → I x
erased = ?
plenty : (@plenty x : Nat) → I x
plenty = ?
omega : (@ω x : Nat) → I x
omega = ?
unused : (@unused x : Nat) → Nat
unused = ?
positive : (@+ x : Nat) → Nat
positive = ?
negative : (@- x : Nat) → Nat
negative = ?
rw : (@rewrite p : zero ≡ zero) → Nat
rw = ?
