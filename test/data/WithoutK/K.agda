module K where

open import Agda.Builtin.Equality

-- Matching on refl here needs K, so --without-K rejects it
K : {A : Set} {x : A} (p : x ≡ x) → p ≡ refl
K refl = refl
