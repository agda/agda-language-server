-- Names in the constraints of a goal should carry their real kinds. The
-- hole leaves constraints that mention it unsolved, as in Agda's
-- test/interaction/Issue4982.
module GoalConstraints where

open import Agda.Builtin.Nat

postulate
  _≡_   : {A : Set} → A → A → Set
  refl  : (A : Set) (x : A) → x ≡ x
  cong  : (A B : Set) (x y : A) (f : A → B) (x≡y : x ≡ y) → f x ≡ f y
  subst : (A : Set) (x y : A) (P : A → Set) → x ≡ y → P x → P y

apply : (A : Set) (B : A → Set) → ((x : A) → B x) → ((x : A) → B x)
apply _ _ f x = f x

data D : Set where

record R (f : D → D) : Set where

postulate
  P : (f : D → D) → R f → Set

  _ :
    (f : D → D) (r : R f) →
    P f (subst (D → D) _ f R
           (cong _ _ _ _ (λ f → apply _ _ f 0) (refl _ (λ _ → {!!}))) r)
