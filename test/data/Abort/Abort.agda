module Abort where

data Nat : Set where
  zero : Nat
  suc : Nat → Nat
{-# BUILTIN NATURAL Nat #-}

double : Nat → Nat
double zero = zero
double (suc n) = suc (suc (double n))

exp : Nat → Nat
exp zero = suc zero
exp (suc n) = double (exp n)

drain : Nat → Nat
drain zero = zero
drain (suc n) = drain n
