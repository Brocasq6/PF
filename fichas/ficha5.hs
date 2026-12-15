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
sortOn f (f:t)
    | f h       = undefined
    | otherwise = undefined

