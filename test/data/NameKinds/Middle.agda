{-# OPTIONS --guardedness #-}

module Middle where

open import Hidden

postulate
  g : D → R → P → S → Set
  Q : S → Set
  q : (s : S) → Q (cons s) → Set
