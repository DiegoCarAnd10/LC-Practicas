module Bools (MyBool,
            (.¬.),
            (.^.),
            (.|.),
            (.*.),
            (.~.),
            (.+.),
            (.->.),
            (.<->.),
            transform) where

import Compuertas

data MyBool = BTrue | BFalse deriving (Eq, Ord)

instance Show MyBool where
show BTrue  = "#t"
show BFalse = "#f"

instance Compuerta MyBool where

  (.!.) a = a -- identidad
  
  (.¬.) BTrue = BFalse
  (.¬.) BFalse = BTrue

  (.^.) BTrue BTrue = BTrue
  (.^.) _ _ = BFalse

  (.|.) BFalse BFalse = BFalse
  (.|.) _ _ = BTrue

  -- xor
  p .+. q | p == q = BFalse
          | otherwise = BTrue

  -- nand
  p .*. q = (.¬.) (p .^. q)

  -- nor
  p .~. q = (.¬.) (p .|. q)

(.->.) :: MyBool -> MyBool -> MyBool
BTrue .->. BFalse = BFalse
_ .->. _ = BTrue

(.<->.) :: MyBool -> MyBool -> MyBool
p .<->. q | p == q = BTrue
          | otherwise = BFalse

transform :: Bool -> MyBool
transform True = BTrue
transform False = BFalse