module Ficha6 where

data BTree a = Empty
            | Node a (BTree a) (BTree a)
    deriving Show
    
altura :: BTree a -> Int
altura Empty = 0
altura (Node r e d) = 1 + max (altura e) (altura d)

contaNodos :: BTree a -> Int
contaNodos Empty = 0 
contaNodos (Node r e d) = 1 + (contaNodos e) + (contaNodos d)