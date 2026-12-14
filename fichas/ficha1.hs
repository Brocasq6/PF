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

nRaizes :: Double -> Double -> Double -> Int
nRaizes a b c
    | d > 0     = 2
    | d == 0    = 1
    | otherwise = 0
  where d = delta a b c

raizes :: Double -> Double -> Double -> [Double]
raizes a b c = case nRaizes a b c of
    2 -> [(-b + r) / (2*a), (-b - r) / (2*a)]
    1 -> [-b / (2*a)]
    _ -> []
  where r = sqrt (delta a b c)

-- calcula o numero de raizes de um polinomio de grau 2
-- A fun¸c˜ao raizes que, usando a fun¸c˜ao anterior, recebe os coeficientes do polin´omio
--e calcula a lista das suas ra´ızes reais

-- exercicio 3 
type Hora = (Int,Int)

-- (a) testar se um par de int representa uma hora valida

hora_val :: (Int,Int) -> Bool
hora_val (h,m)
    | h >= 0 && h <= 23 && m >= 0 && m <= 59 = True
    | otherwise = False

hora_apos :: (Int,Int) -> (Int,Int) -> Bool
hora_apos (h1,m1) (h2,m2)
    | h1 > h2 = True
    | h1 == h2 && m1 > m2 = True
    | otherwise = False

converter_em_min :: (Int,Int) -> Int
converter_em_min (h,m) = h*60 + m

converter_em_horas :: Int -> (Int,Int)
converter_em_horas m = (div m 60,mod m 60)

diferenca_horas :: (Int,Int) -> (Int,Int) -> Int
diferenca_horas (h1,m1) (h2,m2) =  ( h1 - h2 ) * 60 + ( m1 - m2 )

add_min :: Int -> (Int,Int) -> (Int,Int)
add_min min (h,m) = converter_em_horas ((converter_em_min (h,m) + min) `mod` 1440)
