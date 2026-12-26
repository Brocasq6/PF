module Ficha5 where



anyBino :: (a -> Bool) -> [a] -> Bool
anyBino _ [] = False
anyBino f (h:t)
    | f h           = True
    | otherwise     = anyBino f t

zipWithBino :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWithBino f (x:xs) (y:ys) = f x y : zipWithBino f xs ys
zipWithBino _ _ _ = []

takeWhileBino :: (a -> Bool) -> [a] -> [a]
takeWhileBino _ [] = []
takeWhileBino f (h:t)
    | f h           = h : takeWhileBino f t
    | otherwise     = takeWhileBino f t

dropWhileBino :: (a -> Bool) -> [a] -> [a]
dropWhileBino _ [] = []
dropWhileBino f (h:t)
    | f h           = dropWhileBino f t
    | otherwise     = (h:t)

spanBino :: (a -> Bool) -> [a] -> ([a],[a])
spanBino f [] = ([],[])
spanBino f (h:t)
    | f h           = (h:ls,ds)
    | otherwise     = ([],h:t)
    where (ls,ds) = spanBino f t

deleteBy :: (a -> a -> Bool) -> a -> [a] -> [a]
deleteBy _ _ [] = []
deleteBy f a (h:t)
    | f a h     = t
    | otherwise = h : deleteBy f a t

sortOn :: Ord b => (a -> b) -> [a] -> [a]
sortOn _ [] = []
sortOn f (h:t) = insertOn f h (sortOn f t)

insertOn :: Ord b => (a -> b) -> a -> [a] -> [a]
insertOn _ x [] = [x]
insertOn f x (h:t)
    | f x <= f h = x : h : t
    | otherwise  = h : insertOn f x t

type Monomio = (Int,Int)
type Polinomio = [Monomio]

selgrau :: Int -> Polinomio -> Polinomio
selgrau _ [] = []
selgrau x ((m,g):t)
    | x == g = (m,g) : selgrau x t
    | otherwise = selgrau x t

conta :: Int -> Polinomio -> Int
conta x l = aux x l 0
    where aux x [] acc = acc 
          aux x ((m,g):t) acc
            | x == g = aux x t (acc + 1)
            | otherwise = aux x t acc

grau :: Polinomio -> Int
grau = foldr (max . snd) 0

