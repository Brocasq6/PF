module C50_Q where

{-
1  Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) enumFromTo :: Int -> Int ->
[Int] que constr´oi a lista dos n´umeros inteiros compreendidos entre dois limites.
Por exemplo, enomFromTo 1 5 corresponde `a lista [1,2,3,4,5]) 
-}

enomFromTo :: Int -> Int -> [Int]
enomFromTo x y = x : enumFromTo (x+1) y

{-
2 Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) enumFromThenTo :: Int -> Int
-> Int -> [Int] que constr´oi a lista dos n´umeros inteiros compreendidos entre dois limites
e espa¸cados de um valor constante.
Por exemplo, enumFromThenTo2 1 3 10 corresponde `a lista [1,3,5,7,9].)
-}

enumFromThenTo2 :: Int -> Int -> Int -> [Int]
enumFromThenTo2 x y z = x : enumFromThenTo2 (x+y) y z

{-
3. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) (++) :: [a] -> [a] -> [a]
que concatena duas listas.
Por exemplo, (+++) [1,2,3] [10,20,30] corresponde `a lista [1,2,3,10,20,30].
-}

(+++) :: [a] -> [a] -> [a]
(+++) ys []     = ys
(+++) [] ys     = ys
(+++) (x:xs) ys = x : ( (+++) xs ys )

{-

Ignore os casos em que a fun¸c˜ao n˜ao se encontra definida (i.e., em que a posi¸c˜ao fornecida n˜ao
corresponde a nenhuma posi¸c˜ao v´alida da lista).
-}

(!!!) :: [a] -> Int -> a
(!!!) (h:t) n
    | n == 0 = h
    | otherwise = (!!!) t (n-1)

{-
5. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) reverse :: [a] -> [a] que
dada uma lista calcula uma lista com os elementos dessa lista pela ordem inversa.
Por exemplo, reverseBino [10,20,30] corresponde a [30,20,10].
-}

reverseBino :: [a] -> [a]
reverseBino [] = []
reverseBino (h:t) = reverseBino t ++ [h]

{-
6. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) take :: Int -> [a] -> [a] que
dado um inteiro n e uma lista l calcula a lista com os (no m´aximo) n primeiros elementos de
l.
A lista resultado s´o ter´a menos de que n elementos se a lista l tiver menos do que n elementos.
Nesse caso a lista calculada ´e igual `a lista fornecida.
Por exemplo, takeBino 2 [10,20,30] corresponde a [10,20].
-}

takeBino :: Int -> [a] -> [a]
takeBino _ [] = []
takeBino n (h:t)
    | n == 0 = t
    | otherwise = h : takeBino (n-1) t

{-
7. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) drop :: Int -> [a] -> [a] que
dado um inteiro n e uma lista l calcula a lista sem os (no m´aximo) n primeiros elementos de
l.
Se a lista fornecida tiver n elementos ou menos, a lista resultante ser´a vazia.
Por exemplo, dropBino 2 [10,20,30] corresponde a [30].
-}

dropBino :: Int -> [a] -> [a]
dropBino _ [] = []
dropBino n (h:t)
    | n == 1 = t
    | otherwise = dropBino (n-1) t
{-
8. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) zip :: [a] -> [b] -> [(a,b)]
const´oi uma lista de pares a partir de duas listas.
Por exemplo, zipBino [1,2,3] [10,20,30,40] corresponde a [(1,10),(2,20),(3,30)].
-}

zipBino :: [a] -> [b] -> [(a,b)]
zipBino [] _ = []
zipBino _ [] = []
zipBino (a:c) (b:d) = (a,b) : zipBino c d

{-
9. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) replicate :: Int -> a ->
[a] que dado um inteiro n e um elemento x const´oi uma lista com n elementos, todos iguais
a x.
Por exemplo, replicateBino 3 10 corresponde a [10,10,10].
-}

replicateBino :: Int -> a -> [a]
replicateBino 0 _ = []
replicateBino x n = n : replicateBino (x-1) n 

{-
10. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) intersperse :: a -> [a] ->
[a] que dado um elemento e uma lista, constr´oi uma lista em que o elemento fornecido ´e
intercalado entre os elementos da lista fornecida.
Por exemplo, intersperceBino 1 [10,20,30] corresponde a [10,1,20,1,30].
-}

intersperceBino :: a -> [a] -> [a]
intersperceBino x []     = []
intersperceBino x [h]    = [h]
intersperceBino x (h:t)  = h : x : intersperceBino x t 

{-
11. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) group :: Eq a => [a] -> [[a]] que
agrupa elementos iguais e consecutivos de uma lista.
Por exemplo, groupBinoOriginal [1,2,2,3,4,4,4,5,4] corresponde a [[1],[2,2],[3],[4,4,4],[5],[4]].
-}

groupBinoOriginal :: Eq a => [a] -> [[a]]
groupBinoOriginal [] =  []
groupBinoOriginal [x] = [[x]]
groupBinoOriginal (x:y:z) = undefined 

insereBino :: Eq a => a -> [[a]] -> [[a]]
insereBino = undefined

{-
12. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) concat :: [[a]] -> [a] que
concatena as listas de uma lista.
Por exemplo, concatBino [[1],[2,2],[3],[4,4,4],[5],[4]] corresponde a [1,2,2,3,4,4,4,5,4].
-}

concatBino :: [[a]] -> [a]
concatBino [] = []
concatBino ([]:z) = concatBino z
concatBino ((h:t):z) = h : concatBino (t:z)
{-
13. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) inits :: [a] -> [[a]] que
calcula a lista dos prefixos de uma lista.
Por exemplo, initsBino [11,21,13] corresponde a [[],[11],[11,21],[11,21,13]].
-}

-- nesta funcao e necessario recorrer á funcao init 
-- init [1,2,3,4] retorna [1,2,3]  

{-
initsBino :: [a] -> [[a]]
initsBino [] = []
initsBino (h:t) = [] ++ [h] ++ init (h:t) 
-}


{-
14. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) tails :: [a] -> [[a]] que
calcula a lista dos sufixos de uma lista.
Por exemplo, tailsBino [1,2,3] corresponde a [[1,2,3],[2,3],[3],[]].
-}

tailsBino :: [a] -> [[a]]
tailsBino [] = [[]]
tailsBino [a] = [[a]]
tailsBino l = l : tailsBino(takeBino 0 l)

{-
15. Defina a fun¸c˜ao heads :: [[a]] -> [a] que recebe uma lista de listas e produz a lista com
o primeiro elemento de cada lista.
Por exemplo, headsBino [[2,3,4],[1,7],[],[8,5,3]] corresponde a [2,1,8].
-}

headsBino :: [[a]] -> [a]
headsBino [] = []
headsBino ([]:z) = headsBino z
headsBino ((h:t):z) = h : headsBino z 
   

{-
16. Defina a fun¸c˜ao total :: [[a]] -> Int que recebe uma lista de listas e conta o total de
elementos (de todas as listas)
Por exemplo, totalBino [[2,3,4],[1,7],[],[8,5,3]] corresponde a 8.
-}

lengthBino :: [a] -> Int
lengthBino [] = 0
lengthBino (h:t) = 1 + lengthBino t 

totalBino :: [[a]] -> Int
totalBino [] = 0
totalBino (h:t) = lengthBino h + totalBino t

{-
17. Defina a fun¸c˜ao fun :: [(a,b,c)] -> [(a,c)] que recebe uma lista de triplos e produz a
lista de pares com o primeiro e o terceiro elemento de cada triplo.
Por exemplo, funBino [("rui",3,2), ("maria",5,2), ("ana",43,7)] corresponde a
[("rui",2), ("maria",2), ("ana",7)].
-}

funBino :: [(a,b,c)] -> [(a,c)]
funBino [] = []
funBino [(a,b,c)] = [(a,c)]
funBino ((a,b,c):t) = (a,c) : funBino t

{-
18. Defina a fun¸c˜ao cola :: [(String,b,c)] -> String que recebe uma lista de triplos e concatena as strings que est˜ao na primeira componente dos triplos.
Por exemplo, colaBino [("rui",3,2), ("maria",5,2), ("ana",43,7)] corresponde a "ruimariaana
-}

colaBino :: [(String,b,c)] -> String
colaBino [] = ""
colaBino [(s,b,c)] = s
colaBino ((s,b,c):t) = s ++ colaBino t

{-
19. Defina a fun¸c˜ao idade :: Int -> Int -> [(String,Int)] -> [String] que recebe o ano,
a idade e uma lista de pares com o nome e o ano de nascimento de cada pessoa, e devolve a
listas de nomes das pessoas que nesse ano atingir˜ao ou j´a ultrapassaram a idade indicada.
Por exemplo, idadeBino 2021 26 [("rui",1995), ("maria",2009), ("ana",1947)] corresponde
a ["rui","ana"].
-}

idadeBino :: Int -> Int -> [(String,Int)] -> [String]
idadeBino _ _ [] = []
idadeBino a i ((nome,ano):t)
    | a - ano < i = idadeBino a i t
    | otherwise = nome : idadeBino a i t 

{-
20. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao, 
powerEnumFrom :: Int -> Int -> [Int]
que dado um valor n e um valor m constr´oi a lista [n0, . . . , nm−1].
-}

powerEnumFrom :: Int -> Int -> [Int]
powerEnumFrom n 0 = [0]
-- powerEnumFrom n m = (n*m) : powerEnumFrom n (m-1)
powerEnumFrom n m = powerEnumFrom n (m-1) ++ [n*m]

{-
21. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao,
isPrime :: Int -> Bool
que dado um n´umero inteiro maior ou igual a 2 determina se esse n´umero ´e primo. Para
determinar se um n´umero n ´e primo, descubra se existe algum n´umero inteiro m tal que
2 ≤ m ≤√n e mod n m = 0. Se um tal n´umero n˜ao existir ent˜ao n ´e primo, e se existir ent˜ao n
n˜ao ´e primo.
-}

fatorial :: Int -> Int
fatorial 0 = 1
fatorial n = n * fatorial (n-1)

isPrime :: Int -> Bool
isPrime n
  | n <= 1    = False
  | otherwise = fatorial (n - 1) `mod` n == n - 1


primeCheckSofia :: Int -> Int -> Bool
primeCheckSofia = undefined

{-
22. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) isPrefixOf :: Eq a => [a] -> [a] -> Bool que testa se uma lista ´e prefixo de outra.
Por exemplo, isPrefixOfBino [10,20] [10,20,30] corresponde a True enquanto que isPrefixOfBino
[10,30] [10,20,30] corresponde a False.
-}

isPrefixOfBino :: Eq a => [a] -> [a] -> Bool
isPrefixOfBino [] [] = True
isPrefixOfBino _ [] = False
isPrefixOfBino [] _ = True
isPrefixOfBino (a:b) (c:d)
    | a == c && isPrefixOfBino b d = True
    | otherwise = False

{-
23. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) isSuffixOf :: Eq a => [a] -> [a] -> Bool que testa se uma lista ´e sufixo de outra.
Por exemplo, isSuffixOfBino [20,30] [10,20,30] corresponde a True enquanto que isSuffixOfBino
[10,30] [10,20,30] corresponde a False.
-}

isSuffixOfBino :: Eq a => [a] -> [a] -> Bool
isSuffixOfBino [] _ = True
isSuffixOfBino _ [] = False
isSuffixOfBino s (h:t) = s == (h:t) || isSuffixOfBino s t

{-
24. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) isSubsequenceOf :: Eq a => [a] -> [a] -> Bool que testa se os elementos de uma lista ocorrem noutra pela mesma
ordem relativa.
Por exemplo, isSubsequenceOf [20,40] [10,20,30,40] corresponde a True enquanto que
isSubsequenceOf [40,20] [10,20,30,40] corresponde a False.
-}

isSubsequenceOf :: Eq a => [a] -> [a] -> Bool
isSubsequenceOf [] _ = True
isSubsequenceOf _ [] = False
isSubsequenceOf s l
    | s == l || isSuffixOfBino s l || isPrefixOfBino s l = True
    | otherwise = False
{-
25. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) elemIndices :: Eq a => a ->
[a] -> [Int] que calcula a lista de posi¸c˜oes em que um dado elemento ocorre numa lista.
Por exemplo, elemIndicesBino 3 [1,2,3,4,3,2,3,4,5] corresponde a [2,4,6].
-}

elemIndicesBino :: Eq a => a -> [a] -> [Int]
elemIndicesBino _ [] = []
elemIndicesBino x (h:t)
    | x == h = 0 : map (+1) (elemIndicesBino x t)
    | otherwise = map (+1) (elemIndicesBino x t)

{-
26. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) nub :: Eq a => [a] -> [a] que
calcula uma lista com os mesmos elementos da recebida, sem repeti¸c˜oes.
Por exemplo, nubBino [1,2,1,2,3,1,2] corresponde a [1,2,3].
-}

nubBino :: Eq a => [a] -> [a]
nubBino [] = [] 
nubBino (h:t)
    | h `elem` t = nubBino t
    | otherwise = h : nubBino t

{-
27. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) delete :: Eq a => a -> [a]
-> [a] que retorna a lista resultante de remover (a primeira ocorrˆencia de) um dado elemento
de uma lista.
Por exemplo, deleteBino 2 [1,2,1,2,3,1,2] corresponde a [1,1,2,3,1,2]. Se n˜ao existir nenhuma ocorrˆencia a fun¸c˜ao dever´a retornar a lista recebida.
-}

deleteBino :: Eq a => a -> [a] -> [a]
deleteBino _ [] = []
deleteBino n (h:t)
    | n == h = t
    | otherwise = h : deleteBino n t

{-
28. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) (\\):: Eq a => [a] -> [a]
-> [a] que retorna a lista resultante de remover (as primeiras ocorrˆencias) dos elementos da
segunda lista da primeira.
Por exemplo, (\\\)[1,2,3,4,5,1] [1,5] corresponde a [2,3,4,1].
-}

(\\\) :: Eq a => [a] -> [a] -> [a]
(\\\) [] _ = []
(\\\) l [] = l
(\\\) (h:t) (y:z)
    | h == y = (\\\) t z
    | otherwise = h : (\\\) t (y:z)

{-
29. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) union :: Eq a => [a] -> [a]
-> [a] que retorna a lista resultante de acrescentar `a primeira lista os elementos da segunda
que n˜ao ocorrem na primeira.
Por exemplo, unionBino [1,1,2,3,4] [1,5] corresponde a [1,1,2,3,4,5].
-}

-- duvidas 

unionBino :: Eq a => [a] -> [a] -> [a]
unionBino [] l = l
unionBino l [] = l
unionBino (a:b) (c:d)
    | a == c = a : unionBino b (c:d)
    | otherwise = unionBino b (c:d) 
{-
30. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) intersect :: Eq a => [a] ->
[a] -> [a] que retorna a lista resultante de remover da primeira lista os elementos que n˜ao
pertencem `a segunda.
Por exemplo, intersectBino [1,1,2,3,4] [1,3,5] corresponde a [1,1,3].
-}

intersectBino :: Eq a => [a] -> [a] -> [a]
intersectBino [] _ = []
intersectBino l [] = []
intersectBino (a:b) (c:d)
    | a == c = a : intersectBino b (c:d)
    | otherwise = intersectBino b d


{-
31. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) insert :: Ord a => a -> [a]
-> [a] que dado um elemento e uma lista ordenada retorna a lista resultante de inserir
ordenadamente esse elemento na lista.
Por exemplo, insertBino 25 [1,20,30,40] corresponde a [1,20,25,30,40].
-}

insertBino :: Ord a => a -> [a] -> [a]
insertBino n [] = [n]
insertBino n (h:t)
    | n < h = n : (h:t)
    | n > h = h : insertBino n t
    | otherwise = n:h:t


{-
32. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) unwords :: [String] -> String que
junta todas as strings da lista numa s´o, separando-as por um espa¸co.
Por exemplo, unwordsBino ["Programacao", "Funcional"] corresponde a "Programacao Funcional".
-}

unwordsBino :: [String] -> String
unwordsBino [] = " "
unwordsBino [s] = s
unwordsBino (h:t) = h ++ "\n" ++ unwordsBino t


{-
33. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) unlines :: [String] -> String que
junta todas as strings da lista numa s´o, separando-as pelo caracter ’\n’.
Por exemplo, unlinesBino ["Prog", "Func"] corresponde a "Prog\nFunc\n".
-}

unlinesBino :: [String] -> String
unlinesBino [] = ""
unlinesBino [s] = s
unlinesBino (h:t) = h ++ "\n" ++ unlinesBino t 

{-
34. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao pMaior :: Ord a => [a] -> Int que dada
uma lista n˜ao vazia, retorna a posi¸c˜ao onde se encontra o maior elemento da lista. As posi¸c˜oes
da lista come¸cam em 0, i.e., a fun¸c˜ao dever´a retornar 0 se o primeiro elemento da lista for o
maior.
-}

pMaior :: Ord a => [a] -> Int
pMaior l = aux l 0
    where
        aux [] acc = acc
        aux [_] acc = acc
        aux (h:t:z) acc
            | t > h = aux (t:z) (acc+1)
            | otherwise = aux (t:z) acc

{-
35. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao (pr´e-definida) lookup :: Eq a => a -> [(a,b)]
-> Maybe b que retorna uma lista constru´ıda a partir de elementos de uma lista (o segundo
argumento) atendendo a uma condi¸c˜ao dada pelo primeiro argumento.
Por exemplo, lookupBino ’a’ [(’a’,1),(’b’,4),(’c’,5)] corresponde `a lista Just 1.
-}

lookupBino :: Eq a => a -> [(a,b)] -> Maybe b
lookupBino n [] = Nothing
lookupBino n ((a,b):t)
    | n == a = Just b
    | otherwise = lookupBino n t

{-
36. Defina a fun¸c˜ao preCrescente :: Ord a => [a] -> [a] calcula o maior prefixo crescente
de uma lista.
Por exemplo, preCrescente [3,7,9,6,10,22] corresponde a [3,7,9].
-}

preCrescente :: Ord a => [a] -> [a]
preCrescente [] = []
preCrescente (h:t:z)
    | h < t = h : preCrescente (t:z)
    | otherwise = [h]

{-
37. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao iSort :: Ord a => [a] -> [a] que calcula
o resultado de ordenar uma lista. Assuma, se precisar, que existe definida a fun¸c˜ao insert
:: Ord a => a -> [a] -> [a] que dado um elemento e uma lista ordenada retorna a lista
resultante de inserir ordenadamente esse elemento na lista.

iSort 
-}
-- por que e que o meu ghci fica bloqueado??

iSortBino :: Ord a => [a] -> [a]
iSortBino [] = []
iSortBino [n] = [n]
iSortBino (h:t:z)
    | h < t = insertBino h (iSortBino (t:z))
    | otherwise = insertBino t (iSortBino (h:z))
  
{-
38. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao menor :: String -> String -> Bool que
dadas duas strings, retorna True se e s´o se a primeira for menor do que a segunda, segundo
a ordem lexicogr´afica (i.e., do dicion´ario)
Por exemplo, menor "sai" "saiu" corresponde a True enquanto que menor "programacao"
"funcional" corresponde a False.
-}

menor :: String -> String -> Bool
menor s1 s2
    | length s1 < length s2 = True
    | otherwise = False

{-
39. Considere que se usa o tipo [(a,Int)] para representar multi-conjuntos de elementos de a.
Considere ainda que nestas listas n˜ao h´a pares cuja primeira componente coincida, nem cuja
segunda componente seja menor ou igual a zero.
Defina a fun¸c˜ao elemMSet :: Eq a => a -> [(a,Int)] -> Bool que testa se um elemento
pertence a um multi-conjunto.
Por exemplo, elemMSetBino ’a’ [(’b’,2), (’a’,4), (’c’,1)] corresponde a True enquanto
que elemMSetBino ’d’ [(’b’,2), (’a’,4), (’c’,1)] corresponde a False.
-}

elemMSetBino :: Eq a => a -> [(a,Int)] -> Bool
elemMSetBino s1 [] = False
elemMSetBino s1 ((s2,b):t) = s1 == s2 || elemMSetBino s1 t


{-
40. Considere que se usa o tipo [(a,Int)] para representar multi-conjuntos de elementos de a.
Considere ainda que nestas listas n˜ao h´a pares cuja primeira componente coincida, nem cuja
segunda componente seja menor ou igual a zero.
Defina a fun¸c˜ao converteMSet :: [(a,Int)] -> [a] que converte um multi-conjuto na
lista dos seus elementos
Por exemplo, converteMSetBino [(’b’,2), (’a’,4), (’c’,1)] corresponde a "bbaaaac".
-}

converteMSetBino :: [(a,Int)] -> [a]    
converteMSetBino [] = []
converteMSetBino ((s,0):t) = converteMSetBino t
converteMSetBino ((s,n):t) = s : converteMSetBino ((s,n-1):t)

{-
41. Considere que se usa o tipo [(a,Int)] para representar multi-conjuntos de elementos de a.
Considere ainda que nestas listas n˜ao h´a pares cuja primeira componente coincida, nem cuja
segunda componente seja menor ou igual a zero.
Defina a fun¸c˜ao insereMSet :: Eq a => a -> [(a,Int)] -> [(a,Int)] que acrescenta
um elemento a um multi-conjunto.
Por exemplo, insereMSetBino ’c’ [(’b’,2), (’a’,4), (’c’,1)] corresponde a [(’b’,2),
(’a’,4), (’c’,2)].
-}

insereMSetBino :: Eq a => a -> [(a,Int)] -> [(a,Int)]
insereMSetBino s1 [] = [(s1,1)]
insereMSetBino s1 ((s2,n):t)
    | s1 == s2      = (s2,n+1) : t 
    | otherwise     = (s2,n) : insereMSetBino s1 t

{-
42. Considere que se usa o tipo [(a,Int)] para representar multi-conjuntos de elementos de a.
Considere ainda que nest as listas n˜ao h´a pares cuja primeira componente coincida, nem cuja
segunda componente seja menor ou igual a zero.
Defina a fun¸c˜ao removeMSet :: Eq a => a -> [(a,Int)] -> [(a,Int)] que remove um
elemento a um multi-conjunto. Se o elemento n˜ao existir, deve ser retornado o multi-conjunto
recebido.
Por exemplo, removeMSet 'c' [('b',2), ('a',4), ('c',1)] corresponde a [(’b’,2),
(’a’,4)].
-}

removeMSet :: Eq a => a -> [(a,Int)] -> [(a,Int)]
removeMSet _ [] = []
removeMSet s1 [(s2,1)] = []
removeMSet s1 ((s2,n):t)
    | s1 == s2 = (s2,n-1):t
    | otherwise = (s2,n) : removeMSet s1 t

{-
43. Considere que se usa o tipo [(a,Int)] para representar multi-conjuntos de elementos de a.
Considere ainda que nestas listas n˜ao h´a pares cuja primeira componente coincida, nem cuja
segunda componente seja menor ou igual a zero.
-}

cardMSet :: [(a,Int)] -> Int
cardMSet = undefined

{-
44. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao pr´e-definida partitionEithers :: [Either
a b] -> ([a],[b]) que divide uma lista de Either s em duas listas.

> partitionEithers [Left 1, Right 2, Left 3, Right 4, Left 5]
([1,3,5],[2,4])

-}

partitionEithers :: [Either a b] -> ([a],[b])
partitionEithers = undefined


{-
45. Apresente uma defini¸c˜ao recursiva da fun¸c˜ao pr´e-definida catMaybes :: [Maybe a] -> [a]
que colecciona os elementos do tipo a de uma lista.

> catMaybes [Just 1, Just 2, Nothing, Just 3, Nothing, Just 4, Just 5, Nothing]
[1,2,3,4,5]
-}

catMaybes :: [Maybe a] -> [a]
catMaybes = undefined

{-
46. Considere o seguinte tipo para representar movimentos de um robot.
data Movimento = Norte | Sul | Este | Oeste
deriving Show
Defina a fun¸c˜ao caminho :: (Int,Int) -> (Int,Int) -> [Movimento] que, dadas as posi¸c˜oes
inicial e final (coordenadas) do robot, produz uma lista de movimentos suficientes para que o
robot passe de uma posi¸c˜ao para a outra.
-}
data Movimento 
    = Norte 
    | Sul 
    | Este 
    | Oeste
    deriving Show

caminho :: (Int,Int) -> (Int,Int) -> [Movimento]
caminho = undefined

{-
47. Consider o seguinte tipo de dados,
data Movimento = Norte | Sul | Este | Oeste
deriving Show
Defina a fun¸c˜ao hasLoops :: (Int,Int) -> [Movimento] -> Bool que dada uma posi¸c˜ao
inicial e uma lista de movimentos (correspondentes a um percurso) verifica se o robot alguma
vez volta a passar pela posi¸c˜ao inicial ao longo do percurso correspondente. Pode usar a
fun¸c˜ao posicao definida acima.
-}

-- FUNÇÃO RETIRADA DE https://pf.sofiars.xyz/50q/47/ PELA PROFESSORA Sofia DAS AULAS PRATICAS DE PF

posicaoSofia :: (Int,Int) -> [Movimento] -> (Int,Int)
posicaoSofia = undefined

hasLoopsSofia :: (Int,Int) -> [Movimento] -> Bool
hasLoopsSofia = undefined

{-
48. Considere os seguintes tipos para representar pontos e rectˆangulos, respectivamente. Assuma
que os rectˆangulos tˆem os lados paralelos aos eixos e s˜ao representados apenas por dois dos
pontos mais afastados.
type Ponto = (Float,Float)
data Rectangulo = Rect Ponto Ponto
Defina a fun¸c˜ao contaQuadrados :: [Rectangulo] -> Int que, dada uma lista com rectˆangulos,
conta quantos deles s˜ao quadrados.

> contaQuadrados [Rect (0,0) (2,2), Rect (1,3) (7,4), Rect (5,2) (8,5), Rect (1,2) (2,4)]
2

-}

type Ponto = (Float,Float)  
data Rectangulo = Rect Ponto Ponto
    deriving Show

contaQuadrados :: [Rectangulo] -> Int
contaQuadrados = undefined

{-
49. Considere os seguintes tipos para representar pontos e rectˆangulos, respectivamente. Assuma
que os rectˆangulos tˆem os lados paralelos aos eixos e s˜ao representados apenas por dois dos
pontos mais afastados.
type Ponto = (Float,Float)
data Rectangulo = Rect Ponto Ponto
Defini a fun¸c˜ao areaTotal :: [Rectangulo] -> Float que, dada uma lista com rectˆangulos,
determina a ´area total que eles ocupam.
-}

areaTotal :: [Rectangulo] -> Float  
areaTotal = undefined

{-
50. Considere o seguinte tipo para representar o estado de um equipamento.
data Equipamento = Bom | Razoavel | Avariado
deriving Show
Defina a fun¸c˜ao naoReparar :: [Equipamento] -> Int que determina a quantidade de
equipamentos que n˜ao est˜ao avariados.
-}

data Equipamento 
    = Bom 
    | Razoavel 
    | Avariado
    deriving Show

naoReparar :: [Equipamento] -> Int
naoReparar = undefined














--------------- possiveis exercicios que ja apareceram antes --------------- 
{-

Considere que se usa o tipo [(a,Int)] para representar multi-conjuntos de elementos de a. 
Considere ainda que nestas listas não há pares cuja primeira componente coincida, 
nem cuja segunda componente seja menor ou igual a zero.
Defina a função constroiMSet :: Ord a => [a] -> [(a,Int)] que,
dada uma lista ordenada por ordem crescente, calcula o multi-conjunto dos seus elementos.

exemplo : 

> constroiMSet "aaabccc"
[(’a’,3), (’b’,1), (’c’,3)]


-}



