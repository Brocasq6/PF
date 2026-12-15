module Ficha4 where
import Data.Char
import Data.Text.Internal.Fusion.Size (maxSize)

digitAlpha :: String -> (String,String)
digitAlpha [] = ([],[])
digitAlpha (h:t) 
    | isAlpha h = ( h : letras , digitos )
    | isDigit h = ( letras , h : digitos )
    | otherwise = ( letras , digitos )
    where ( letras , digitos ) = digitAlpha t

nzp :: [Int] -> (Int,Int,Int)
nzp [] = (0,0,0)
nzp (h:t)
    | h < 0 = ( negativos + 1 , zeros , positivos )
    | h == 0 = ( negativos , zeros + 1 , positivos )
    | otherwise = ( negativos , zeros , positivos + 1 )
    where ( negativos , zeros , positivos ) = nzp t

-- divMod

fromDigits :: [Int] -> Int
fromDigits [] = 0 
fromDigits l = aux l 0
    where aux [] acc = acc
          aux (h:t) acc = aux t (10 * acc + h)

maxSumInit :: (Num a , Ord a) => [a] -> a -- nao percebi
maxSumInit l = aux l 0 0
    where aux [] _ m = m
          aux (h:t) v m = aux t ( v + h ) (max m (v+h))

fib :: Int -> Int 
fib n = aux n 0 1
    where aux 0 a _ = a
          aux k a b = aux (k-1) b (a+b) -- ??

intToString :: Integer -> String
intToString 0 = "0"
intToString n
    | n < 0 = '-' : intToString n
    | otherwise = aux n ""
        where aux 0 acc = acc
              aux k acc = aux (div k 10) (intToDigit (fromIntegral (mod k 10)) : acc)
 
