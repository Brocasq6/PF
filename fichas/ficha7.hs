module Ficha7 where

-- ============================================================
--        PROGRAMAÇÃO FUNCIONAL - FICHA 7
--        Outros tipos de árvores
-- ============================================================
--
-- Como usar:
--   1. No terminal:   ghci fichas/ficha7.hs
--   2. Troca o "undefined" de uma função pela tua definição.
--   3. No ghci:       :r        (recarrega o ficheiro)
--   4. Corre os testes dessa alínea: copia o que está à frente
--      de "ghci>" e compara com a linha de baixo.
--
-- Enquanto uma função estiver com "undefined", o ficheiro
-- carrega na mesma, só dá erro se a chamares.


-- ============================================================
--                         EXERCICIO 1
-- ============================================================
-- Considere o seguinte tipo para representar expressões
-- inteiras.
--
-- Os termos deste tipo ExpInt podem ser vistos como árvores
-- cujas folhas são inteiros e cujos nodos (não folhas) são
-- operadores.

data ExpInt = Const Int
    | Simetrico ExpInt
    | Mais ExpInt ExpInt
    | Menos ExpInt ExpInt
    | Mult ExpInt ExpInt
    deriving Show

-- Exemplos -----------------------------------------------------

-- 3 + (2 - 5)          (é o exemplo do enunciado)
--
--        Mais
--       /    \
--      3    Menos
--           /   \
--          2     5
e1 :: ExpInt
e1 = Mais (Const 3) (Menos (Const 2) (Const 5))

-- (1 + 2) * (-4)
--
--            Mult
--          /      \
--       Mais    Simetrico
--       /  \        |
--      1    2       4
e2 :: ExpInt
e2 = Mult (Mais (Const 1) (Const 2)) (Simetrico (Const 4))

-- só uma constante (folha)
--
--      7
e3 :: ExpInt
e3 = Const 7

-- -(10 - (2 * 3))
--
--      Simetrico
--          |
--        Menos
--        /   \
--      10    Mult
--            /  \
--           2    3
e4 :: ExpInt
e4 = Simetrico (Menos (Const 10) (Mult (Const 2) (Const 3)))


-- 1 (a) --------------------------------------------------------
-- Defina uma função calcula :: ExpInt -> Int que, dada uma
-- destas expressões calcula o seu valor.

calcula :: ExpInt -> Int
calcula (Const a) = a
calcula (Simetrico e) = -(calcula e)
calcula (Mais e1 e2) = calcula e1 + calcula e2
calcula (Menos e1 e2) = calcula e1 - calcula e2
calcula (Mult e1 e2) = calcula e1 * calcula e2



-- ghci> calcula e1
-- 0
-- ghci> calcula e2
-- -12
-- ghci> calcula e3
-- 7
-- ghci> calcula e4
-- -4


-- 1 (b) --------------------------------------------------------
-- Defina uma função infixa :: ExpInt -> String de forma a que
-- infixa (Mais (Const 3) (Menos (Const 2) (Const 5))) dê como
-- resultado "(3 + (2 - 5))".
--
-- Nota: o enunciado não diz como escrever o Simetrico. Nestes
-- testes usa-se "(-x)".

infixa :: ExpInt -> String
infixa (Const a)        = show a
infixa (Simetrico e)    = "-" ++ infixa e
infixa (Mais e1 e2)     = "(" ++ (infixa e1) ++ ") + (" ++ (infixa e2) ++ ")"
infixa (Menos e1 e2)    = "(" ++ (infixa e1) ++ ") - (" ++ (infixa e2) ++ ")"
infixa (Mult e1 e2)     = "(" ++ (infixa e1) ++ ") x (" ++ (infixa e2) ++ ")"

-- ghci> infixa e1
-- "(3 + (2 - 5))"
-- ghci> infixa e2
-- "((1 + 2) * (-4))"
-- ghci> infixa e3
-- "7"
-- ghci> infixa e4
-- "(-(10 - (2 * 3)))"


-- 1 (c) --------------------------------------------------------
-- Defina uma outra função de conversão para strings
-- posfixa :: ExpInt -> String de forma a que quando aplicada à
-- expressão acima dê como resultado "3 2 5 - +".
--
-- Nota: o enunciado não diz como escrever o Simetrico. Nestes
-- testes usa-se "~" (para não se confundir com o Menos).

posfixa :: ExpInt -> String
posfixa (Const a) = " " ++ show a ++ " "
posfixa (Simetrico e) = posfixa e ++ " - "
posfixa (Mais e1 e2) = posfixa e1 ++ posfixa e2 ++ " + "
posfixa (Menos e1 e2) =posfixa e1 ++ posfixa e2 ++ " - "
posfixa (Mult e1 e2) =posfixa e1 ++ posfixa e2 ++ " * "

-- ghci> posfixa e1
-- "3 2 5 - +"
-- ghci> posfixa e2
-- "1 2 + 4 ~ *"
-- ghci> posfixa e3
-- "7"
-- ghci> posfixa e4
-- "10 2 3 * - ~"


-- ============================================================
--                         EXERCICIO 2
-- ============================================================
-- Considere o seguinte tipo para representar árvores
-- irregulares (rose trees).

data RTree a = R a [RTree a]
    deriving Show

-- Defina as seguintes funções sobre estas árvores.

-- Exemplos -----------------------------------------------------

-- só a raiz
--
--      5
r1 :: RTree Int
r1 = R 5 []

-- altura 4, 8 elementos
--
--             1
--          /  |  \
--         2   3   4
--        / \      |
--       5   6     7
--                 |
--                 8
r2 :: RTree Int
r2 = R 1 [ R 2 [R 5 [], R 6 []]
         , R 3 []
         , R 4 [R 7 [R 8 []]]
         ]


-- 2 (a) --------------------------------------------------------
-- soma :: Num a => RTree a -> a que soma os elementos da
-- árvore.

soma :: Num a => RTree a -> a
soma (R a filhos) = a + sum(map soma filhos)



-- ghci> soma r1
-- 5
-- ghci> soma r2
-- 36


-- 2 (b) --------------------------------------------------------
-- altura :: RTree a -> Int que calcula a altura da árvore.

altura :: RTree a -> Int
altura (R a f) = 1 + alturaRTree f

alturaRTree :: [RTree a] -> Int
alturaRTree [] = 0
alturaRTree (h:t) = max (altura h) (alturaRTree t)

-- ghci> altura r1
-- 1
-- ghci> altura r2
-- 4


-- 2 (c) --------------------------------------------------------
-- prune :: Int -> RTree a -> RTree a que remove de uma árvore
-- todos os elementos a partir de uma determinada profundidade.
--
-- Nota: prune n fica com os primeiros n níveis. Como uma RTree
-- nunca é vazia, assume-se n >= 1.
--
--   prune 2 r2 :      1
--                  /  |  \
--                 2   3   4

prune :: Int -> RTree a -> RTree a
prune n (R a l)
    | n <= 1 = R a []
    | otherwise = R a (map (prune (n-1)) l)

-- ghci> prune 1 r2
-- R 1 []
-- ghci> prune 2 r2
-- R 1 [R 2 [],R 3 [],R 4 []]
-- ghci> prune 3 r2
-- R 1 [R 2 [R 5 [],R 6 []],R 3 [],R 4 [R 7 []]]
-- ghci> prune 10 r1
-- R 5 []


-- 2 (d) --------------------------------------------------------
-- mirror :: RTree a -> RTree a que gera a árvore simétrica.
--
--   mirror r2 :       1
--                  /  |  \
--                 4   3   2
--                 |      / \
--                 7     6   5
--                 |
--                 8

mirror :: RTree a -> RTree a
mirror (R a l) = R a (reverse (map mirror l))

-- ghci> mirror r1
-- R 5 []
-- ghci> mirror r2
-- R 1 [R 4 [R 7 [R 8 []]],R 3 [],R 2 [R 6 [],R 5 []]]


-- 2 (e) --------------------------------------------------------
-- postorder :: RTree a -> [a] que corresponde à travessia
-- postorder da árvore.
--
-- (primeiro os filhos, da esquerda para a direita, e só depois
-- a raiz)

postorder :: RTree a -> [a]
postorder = undefined

-- ghci> postorder r1
-- [5]
-- ghci> postorder r2
-- [5,6,2,3,8,7,4,1]


-- ============================================================
--                         EXERCICIO 3
-- ============================================================
-- Relembre a definição de árvores binárias apresentada na
-- ficha anterior:

data BTree a = Empty
            | Node a (BTree a) (BTree a)
    deriving Show

-- Nestas árvores a informação está nos nodos (as extremidades
-- da árvore têm apenas uma marca - Empty). É também habitual
-- definirem-se árvores em que a informação está apenas nas
-- extremidades (leaf trees):

data LTree a = Tip a
            | Fork (LTree a) (LTree a)
    deriving Show

-- Defina sobre este tipo as seguintes funções.

-- Exemplos -----------------------------------------------------

-- só uma folha
--
--      5
t1 :: LTree Int
t1 = Tip 5

-- ( * é um Fork )
--
--         *
--        / \
--       *   3
--      / \
--     1   2
t2 :: LTree Int
t2 = Fork (Fork (Tip 1) (Tip 2)) (Tip 3)

--             *
--          /     \
--        *         *
--       / \       / \
--      4   *     7   8
--         / \
--        5   6
t3 :: LTree Int
t3 = Fork (Fork (Tip 4) (Fork (Tip 5) (Tip 6)))
          (Fork (Tip 7) (Tip 8))


-- 3 (a) --------------------------------------------------------
-- ltSum :: Num a => LTree a -> a que soma as folhas de uma
-- árvore.

ltSum :: Num a => LTree a -> a
ltSum = undefined

-- ghci> ltSum t1
-- 5
-- ghci> ltSum t2
-- 6
-- ghci> ltSum t3
-- 30


-- 3 (b) --------------------------------------------------------
-- listaLT :: LTree a -> [a] que lista as folhas de uma árvore
-- (da esquerda para a direita).

listaLT :: LTree a -> [a]
listaLT = undefined

-- ghci> listaLT t1
-- [5]
-- ghci> listaLT t2
-- [1,2,3]
-- ghci> listaLT t3
-- [4,5,6,7,8]


-- 3 (c) --------------------------------------------------------
-- ltHeight :: LTree a -> Int que calcula a altura de uma
-- árvore.
--
-- Nota: aqui conta-se que uma folha (Tip) tem altura 1.

ltHeight :: LTree a -> Int
ltHeight = undefined

-- ghci> ltHeight t1
-- 1
-- ghci> ltHeight t2
-- 3
-- ghci> ltHeight t3
-- 4


-- ============================================================
--                         EXERCICIO 4
-- ============================================================
-- Estes dois conceitos podem ser agrupados num só, definindo o
-- seguinte tipo:

data FTree a b = Leaf b
                | No a (FTree a b) (FTree a b)
    deriving Show

-- São as chamadas full trees onde a informação está não só nos
-- nodos, como também nas folhas (note que o tipo da informação
-- nos nodos e nas folhas não tem que ser o mesmo).

-- Exemplos -----------------------------------------------------

-- só uma folha
--
--      'a'
f1 :: FTree Int Char
f1 = Leaf 'a'

--         1
--        / \
--      'a' 'b'
f2 :: FTree Int Char
f2 = No 1 (Leaf 'a') (Leaf 'b')

--           1
--          / \
--         2  'c'
--        / \
--      'a' 'b'
f3 :: FTree Int Char
f3 = No 1 (No 2 (Leaf 'a') (Leaf 'b')) (Leaf 'c')

-- árvores para o joinTrees

--         1              (os "." são Empty)
--        / \
--       2   .
--      / \
--     .   .
b1 :: BTree Int
b1 = Node 1 (Node 2 Empty Empty) Empty

--           *
--          / \
--         *  'c'            compatível com b1
--        / \
--      'a' 'b'
l1 :: LTree Char
l1 = Fork (Fork (Tip 'a') (Tip 'b')) (Tip 'c')

--         *
--        / \                NÃO compatível com b1
--      'a' 'b'
l2 :: LTree Char
l2 = Fork (Tip 'a') (Tip 'b')


-- 4 (a) --------------------------------------------------------
-- Defina a função
-- splitFTree :: FTree a b -> (BTree a, LTree b)
-- que separa uma árvore com informação nos nodos e nas folhas
-- em duas árvores de tipos diferentes.
--
--   splitFTree f2 :      1          *
--                       / \        / \
--                      .   .     'a' 'b'

splitFTree :: FTree a b -> (BTree a, LTree b)
splitFTree = undefined

-- ghci> splitFTree f1
-- (Empty,Tip 'a')
-- ghci> splitFTree f2
-- (Node 1 Empty Empty,Fork (Tip 'a') (Tip 'b'))
-- ghci> splitFTree f3
-- (Node 1 (Node 2 Empty Empty) Empty,Fork (Fork (Tip 'a') (Tip 'b')) (Tip 'c'))


-- 4 (b) --------------------------------------------------------
-- Defina ainda a função
-- joinTrees :: BTree a -> LTree b -> Maybe (FTree a b)
-- que sempre que as árvores sejam compatíveis as junta numa só.
--
-- (compatíveis = têm a mesma forma: cada Node casa com um Fork
-- e cada Empty casa com um Tip)

joinTrees :: BTree a -> LTree b -> Maybe (FTree a b)
joinTrees = undefined

-- ghci> joinTrees Empty (Tip 'a')
-- Just (Leaf 'a')
-- ghci> joinTrees b1 l1
-- Just (No 1 (No 2 (Leaf 'a') (Leaf 'b')) (Leaf 'c'))
-- ghci> joinTrees b1 l2
-- Nothing
-- ghci> joinTrees Empty l2
-- Nothing

-- juntar o que o splitFTree separou dá a árvore original
-- ghci> uncurry joinTrees (splitFTree f3)
-- Just (No 1 (No 2 (Leaf 'a') (Leaf 'b')) (Leaf 'c'))
