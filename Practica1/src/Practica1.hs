module Practica1 where

-- ======================
-- 1. Listas Propias
-- ======================
data List a = Void | Cons a (List a) deriving (Show, Eq)

-- 1. Regresa tal vez la cabeza de la lista
myHead :: List a -> Maybe a
myHead Void        = Nothing
myHead (Cons x _)  = Just x

-- 2. Regresa tal vez la cola de la lista
myTail :: List a -> Maybe (List a)
myTail Void        = Nothing
myTail (Cons _ xs) = Just xs

-- 3. Regresa tal vez el último elemento de la lista
myLast :: List a -> Maybe a
myLast Void          = Nothing
myLast (Cons x Void) = Just x
myLast (Cons _ xs)   = myLast xs

-- 4. Longitud de la lista
myLen :: List a -> Int
myLen Void        = 0
myLen (Cons _ xs) = 1 + myLen xs

-- 5. Verifica si un elemento está en la lista
isElem :: (Eq a) => List a -> a -> Bool
isElem Void _        = False
isElem (Cons x xs) e = (x == e) || isElem xs e

-- 6. Reversa de una lista
myReverse :: List a -> List a
myReverse = revAux Void
  where
    revAux acc Void        = acc
    revAux acc (Cons x xs) = revAux (Cons x acc) xs

-- 7. Convierte a lista de Haskell
toHaskell :: List a -> [a]
toHaskell Void        = []
toHaskell (Cons x xs) = x : toHaskell xs

-- 8. Convierte desde lista de Haskell
fromHaskell :: [a] -> List a
fromHaskell []     = Void
fromHaskell (x:xs) = Cons x (fromHaskell xs)


-- ======================
-- 2. Árboles Binarios
-- ======================
data BTree a = VoidT | Node a (BTree a) (BTree a) deriving (Show, Eq)

-- 1. Número de nodos
nNodes :: BTree a -> Int
nNodes VoidT        = 0
nNodes (Node _ l r) = 1 + nNodes l + nNodes r

-- 2. Número de hojas
nLeaves :: BTree a -> Int
nLeaves VoidT                  = 0
nLeaves (Node _ VoidT VoidT)   = 1
nLeaves (Node _ l r)           = nLeaves l + nLeaves r

-- 3. Número de nodos internos
nni :: BTree a -> Int
nni VoidT                  = 0
nni (Node _ VoidT VoidT)   = 0
nni (Node _ l r)           = 1 + nni l + nni r

-- 4. Verifica si un elemento está en el árbol
contains :: (Ord a, Eq a) => a -> BTree a -> Bool
contains _ VoidT = False
contains e (Node x l r)
  | e == x    = True
  | e < x     = contains e l
  | otherwise = contains e r

-- 5. Recorrido inorder
inorder :: BTree a -> [a]
inorder VoidT        = []
inorder (Node x l r) = inorder l ++ [x] ++ inorder r

-- 6. Recorrido preorder
preorder :: BTree a -> [a]
preorder VoidT        = []
preorder (Node x l r) = [x] ++ preorder l ++ preorder r

-- 7. Recorrido postorder
postorder :: BTree a -> [a]
postorder VoidT        = []
postorder (Node x l r) = postorder l ++ postorder r ++ [x]

-- 8. Agregar un elemento al árbol
add :: (Ord a) => a -> BTree a -> BTree a
add e VoidT = Node e VoidT VoidT
add e (Node x l r)
  | e <= x    = Node x (add e l) r
  | otherwise = Node x l (add e r)

-- 9. Construir árbol desde lista
fromList :: (Ord a) => [a] -> BTree a -> BTree a
fromList [] t     = t
fromList (x:xs) t = fromList xs (add x t)
