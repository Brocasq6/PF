module Ficha1 where
import Distribution.Simple.Utils (xargs)


perimetro :: Float -> Float
perimetro r = 2 * pi * r

dist :: (Float,Float) -> (Float,Float) -> Float
dist (x1,y1) (x2,y2) = sqrt(((x2-x1)^2)+((y2-y1)^2))

primUlt :: [Int] -> (Int,Int)
primUlt [] = (0,0)
primUlt (h:t) = (h,last t)

multiplo :: Int -> Int -> Bool
multiplo m n 
    | mod m n == 0 = True
    | otherwise = False

truncaImpar :: [Int] -> [Int]
truncaImpar [] = []
truncaImpar (h:t)
    | mod (length t) 2 == 0 = t
    | otherwise = (h:t)

max2 :: Int -> Int -> Int
max2 x y
    | x >= y = x
    | otherwise = y

max3 :: Int -> Int -> Int -> Int
max3 a b c = max2 (max2 a b) c

-- exercicio 2 

delta :: Double -> Double -> Double -> Double
delta a b c = b^2 - 4*a*c

-- calcula o numero de raizes de um polinomio de grau 2
nRaizes :: Int -> Int -> Int -> Int
nRaizes a b c 
    | delta a b c > 0 = 2
    | delta a b c == 0 = 1
    | otherwise = 0

-- A fun¸c˜ao raizes que, usando a fun¸c˜ao anterior, recebe os coeficientes do polin´omio
--e calcula a lista das suas ra´ızes reais

raizes :: Double -> Double -> Double -> [Double]
raizes a b c = case nRaizes a b c of
    2 -> [(-b + r) / (2*a), (-b - r) / (2*a)]
    1 -> [-b / (2*a)]
    _ -> []
  where r = sqrt (delta a b c)

-- exercicio 3 