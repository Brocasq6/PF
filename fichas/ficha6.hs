module Ficha6 where

data BTree a = Empty
            | Node a (BTree a) (BTree a)
    deriving Show

-- Exemplos para testar no ghci

-- árvore vazia
arv1 :: BTree Int
arv1 = Empty

-- só um nodo (folha)
arv2 :: BTree Int
arv2 = Node 5 Empty Empty

-- árvore de procura (ordenada), altura 3, 7 nodos
--         4
--       /   \
--      2     6
--     / \   / \
--    1   3 5   7
arv3 :: BTree Int
arv3 = Node 4
         (Node 2 (Node 1 Empty Empty) (Node 3 Empty Empty))
         (Node 6 (Node 5 Empty Empty) (Node 7 Empty Empty))

-- árvore desequilibrada (só para a direita), altura 4, 4 nodos
arv4 :: BTree Int
arv4 = Node 1 Empty (Node 2 Empty (Node 3 Empty (Node 4 Empty Empty)))

altura :: BTree a -> Int
altura Empty = 0
altura (Node r e d) = 1 + max (altura e) (altura d)

contaNodos :: BTree a -> Int
contaNodos Empty = 0 
contaNodos (Node r e d) = 1 + (contaNodos e) + (contaNodos d)

folhas :: BTree a -> Int
folhas Empty = 0
folhas (Node _ Empty Empty) =  1
folhas (Node _ e d) = folhas e + folhas d

prune :: Int -> BTree a -> BTree a
prune _ Empty = Empty
prune n (Node r e d) = Node r (prune (n-1) e) (prune (n-1) d)

path :: [Bool] -> BTree a -> [a]
path [] _ = []
path (h:t) Empty = []
path (h:t) (Node r e d)
    | h == True = r : path t d
    | otherwise = r : path t e

mirror :: BTree a -> BTree a
mirror Empty = Empty
mirror (Node r e d) = Node r (mirror d) (mirror e)

zipWithBT :: (a -> b -> c) -> BTree a -> BTree b -> BTree c
zipWithBT _ Empty Empty = Empty
zipWithBT _ _ Empty = Empty
zipWithBT f (Node r1 e1 d1) (Node r2 e2 d2) = Node (f r1 r2) (zipWithBT f e1 e2) (zipWithBT f d1 d2)

unzipBT ::  BTree (a,b,c) -> (BTree a,BTree b,BTree c)
unzipBT Empty = (Empty,Empty,Empty)
--unzipBT (Node (r1,r2,r3) (e1,e2,e3) (d1,d2,d3)) = ((Node r1 e1 d1),(Node r2 e2 d2),(Node r3 e3 d3))

unzipBT1 :: BTree (a,b,c) -> (BTree a, BTree b, BTree c)
unzipBT1 Empty = (Empty, Empty, Empty)
unzipBT1 (Node (r1,r2,r3) e d) =
    let (e1,e2,e3) = unzipBT e
        (d1,d2,d3) = unzipBT d
    in (Node r1 e1 d1, Node r2 e2 d2, Node r3 e3 d3)

minimo :: Ord a => BTree a -> a
minimo (Node r Empty Empty) = r
minimo (Node r e d)
    | minimo e < minimo d = minimo e
    | otherwise = minimo d

semMinimo :: Ord a => BTree a -> BTree a
semMinimo Empty = Empty
semMinimo (Node _ Empty d) = d
semMinimo (Node r e d) = Node r (semMinimo e) d

minSmin :: Ord a => BTree a -> BTree a
minSmin Empty = Empty
minSmin (Node r _ d) = d
minSmin (Node r e d) = Node r (minSmin e) d
-- function name
-- function empty case = ...
-- function normal tree case = Node r (apply left) (apply right)