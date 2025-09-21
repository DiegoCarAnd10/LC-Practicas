module Formulas where

import Bools
import Data.List

data Prop =
  Var String
  | Neg Prop
  | Conj Prop Prop
  | Disy Prop Prop
  | Impl Prop Prop
  | Syss Prop Prop deriving(Show)

-- Todas las variables que se encuentren aquí, supondremos que son
-- verdaderas.
type Modelo = [String]

-- Variables
type Name = String

--------------------------------------------------------------------------------
--------                            FUNCIONES                           --------
--------------------------------------------------------------------------------

-- | numCon. Función que nos dice cuántos conectores lógicos tenemos.
numCon :: Prop -> Int
numCon (Var _) = 0
numCon (Neg p) = 1 + numCon p
numCon (Conj f1 f2) = 1 + numCon f1 + numCon f2
numCon (Disy f1 f2) = 1 + numCon f1 + numCon f2
numCon (Impl f1 f2) = 1 + numCon f1 + numCon f2
numCon (Syss f1 f2) = 1 + numCon f1 + numCon f2

-- | niegalo. Función que niega una proposición.
niegalo :: Prop -> Prop
niegalo (Neg p) = p
niegalo p = Neg p

-- | quitaImps. Función que quita las implicaciones de una
-- proposición, regresando una expresión equivalente.
quitaImps :: Prop -> Prop
quitaImps (Var x) = Var x
quitaImps (Neg p) = Neg (quitaImps p)
quitaImps (Conj f1 f2) = Conj (quitaImps f1) (quitaImps f2)
quitaImps (Disy f1 f2) = Disy (quitaImps f1) (quitaImps f2)
quitaImps (Impl f1 f2) = Disy (Neg (quitaImps f1)) (quitaImps f2)
quitaImps (Syss f1 f2) = Conj (Disy (Neg (quitaImps f1)) (quitaImps f2)) (Disy (Neg (quitaImps f2)) (quitaImps f1))

-- | interpreta. Función que interpreta una proposición dados sus
-- valores de verdad.
interpreta :: Modelo -> Prop -> MyBool
interpreta modelo (Var x) = if elem x modelo then BTrue else BFalse
interpreta modelo (Neg p) = (.¬.) (interpreta modelo p)
interpreta modelo (Conj f1 f2) = (interpreta modelo f1) .^. (interpreta modelo f2)
interpreta modelo (Disy f1 f2) = (interpreta modelo f1) .|. (interpreta modelo f2)
interpreta modelo (Impl f1 f2) = (interpreta modelo f1) .->. (interpreta modelo f2)
interpreta modelo (Syss f1 f2) = (interpreta modelo f1) .<->. (interpreta modelo f2)

{--
 --	B: Es un bebé.
 --	M: Puede manejar un cocodrilo.
 --	L: Es lógico.
 -- 	D: Es despistado.
 --
 --}

-- | e1. Función que representa el enunciado: Todos los bebé son ilógicos.
e1 :: Prop
e1 = Impl (Var"b") (Neg (Var"l"))

-- | e2. Función que representa el enunciado: Nadie que sea despistado puede manejar un cocodrilo.
e2 :: Prop
e2 = Impl (Neg (Var"d")) (Var"m")

-- | e3. Función que representa el enunciado: Las personas ilógicas son despistadas.
e3 :: Prop
e3 = Impl (Neg (Var "l")) (Var "d")

-- | e. Función que representa el enunciado: e1 /\ e2 /\ e3 -> (B -> ¬M)
e :: Prop
e = Impl (Conj e1 (Conj e2 e3)) ( Impl (Var "B") ((Neg (Var "M"))))

--------------------------------------------------------------------------------
--------                             EJEMPLOS                           --------
--------------------------------------------------------------------------------

niegalo1 = niegalo (Var "P")
-- Regresa: Neg (Var "P")

niegalo2 = niegalo (Impl (Var "P") (Var "Q"))
-- Regresa: Conj (Var "P") (Neg (Var "Q"))

quitaImps1 = quitaImps (Conj (Impl (Var "P") (Var "Q")) (Var "P"))
-- Regresa: Conj (Disy (Neg (Var "P")) (Var "Q")) (Var "P")

quitaImps2 = quitaImps (Syss (Var "P") (Var "Q"))
-- Regresa: Conj (Disy (Neg (Var "P")) (Var "Q")) (Disy (Neg (Var "Q")) (Var "P"))

interpreta1 = interpreta [] (Disy (Var "P") (Neg (Var "P")))
-- Regresa: #t

interpreta2 = interpreta ["Q"] (Conj (Var "Q") (Neg (Var "Q")))
-- Regresa: #f