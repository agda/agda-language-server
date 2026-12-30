-- A warning (an unreachable clause) and an error that does not stop the
-- load (a missing case).
module Warnings where

data D : Set where
  a b : D

f : D → D
f a = a

g : D → D
g x = x
g a = a
