{-# OPTIONS --erasure --cohesion --quote-metas #-}
module Extra where
open import Agda.Builtin.Nat
open import Agda.Builtin.Float
open import Agda.Builtin.Char
open import Agda.Builtin.String
open import Agda.Builtin.Word
open import Agda.Builtin.Reflection using (Name; Term)

nat : Nat
nat = ?
float : Float
float = ?
char : Char
char = ?
string : String
string = ?
word : Word64
word = ?
qname : Name
qname = ?
term : Term
term = ?
fun : Nat → Nat
fun = ?

record R : Set where
  field value : Nat
rec : R
rec = ?

irrelevant : .(x : Nat) → Nat
irrelevant = ?
erased : (@0 x : Nat) → Nat
erased = ?
flat : (@♭ x : Nat) → Nat
flat x = ?
sharp : (@♯ x : Nat) → Nat
sharp x = ?

postulate P : Nat → Set
relevant : (@relevant x : Nat) → P x → Set
relevant = ?
irr : (@irr x : Nat) → Nat
irr = ?
irrelevantLong : (@irrelevant x : Nat) → Nat
irrelevantLong = ?
erasedLong : (@erased x : Nat) → Nat
erasedLong = ?
plenty : (@plenty x : Nat) → Nat
plenty = ?
omega : (@ω x : Nat) → Nat
omega = ?
postulate _plus_times_ : Nat → Nat → Nat → Nat
section : Nat → Nat
section = ?
