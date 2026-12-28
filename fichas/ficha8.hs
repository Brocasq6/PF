module Ficha8 where

-- ============================================================
--        PROGRAMAÇÃO FUNCIONAL - FICHA 8
--        Classes de tipos
-- ============================================================
--
-- Como usar:
--   1. No terminal:   ghci fichas/ficha8.hs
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
-- Considere o seguinte tipo de dados para representar
-- fracções.

data Frac = F Integer Integer

-- Exemplos -----------------------------------------------------

l1 :: [Frac]
l1 = [F 1 3, F 1 2, F 3 4, F 2 4, F 1 1]

-- Auxiliar só para os testes da alínea (a), porque o Show das
-- fracções só é definido na alínea (d).
partes :: Frac -> (Integer, Integer)
partes (F n d) = (n, d)


-- 1 (a) --------------------------------------------------------
-- Defina a função normaliza :: Frac -> Frac, que dada uma
-- fracção calcula uma fracção equivalente, irredutível, e com o
-- denominador positivo. Por exemplo,
-- normaliza (F (-33) (-51)) deve retornar F 11 17 e
-- normaliza (F 50 (-5)) deve retornar F (-10) 1.
--
-- Sugere-se que comece por definir primeiro a função
-- mdc :: Integer -> Integer -> Integer que calcula o máximo
-- divisor comum entre dois números, baseada na seguinte
-- propriedade (atribuída a Euclides):
--
--      mdc x y == mdc (x+y) y == mdc x (y+x)

mdc :: Integer -> Integer -> Integer
mdc = undefined

normaliza :: Frac -> Frac
normaliza = undefined

-- ghci> mdc 12 18
-- 6
-- ghci> mdc 17 5
-- 1
-- ghci> partes (normaliza (F (-33) (-51)))
-- (11,17)
-- ghci> partes (normaliza (F 50 (-5)))
-- (-10,1)


-- 1 (b) --------------------------------------------------------
-- Defina Frac como instância da classe Eq.

instance Eq Frac where
    (==) = undefined

-- ghci> F 1 2 == F 2 4
-- True
-- ghci> F (-1) 2 == F 1 (-2)
-- True
-- ghci> F 1 2 == F 1 3
-- False


-- 1 (c) --------------------------------------------------------
-- Defina Frac como instância da classe Ord.

instance Ord Frac where
    compare = undefined

-- ghci> F 1 3 < F 1 2
-- True
-- ghci> F 1 (-2) < F 1 3
-- True
-- ghci> compare (F 3 6) (F 1 2)
-- EQ


-- 1 (d) --------------------------------------------------------
-- Defina Frac como instância da classe Show, de forma a que
-- cada fracção seja apresentada por (numerador/denominador).

instance Show Frac where
    show = undefined

-- ghci> F 11 17
-- (11/17)
-- ghci> F (-10) 1
-- (-10/1)


-- 1 (e) --------------------------------------------------------
-- Defina Frac como instância da classe Num. Relembre que a
-- classe Num tem a seguinte definição
--
--      class (Eq a, Show a) => Num a where
--        (+), (*), (-) :: a -> a -> a
--        negate, abs, signum :: a -> a
--        fromInteger :: Integer -> a

instance Num Frac where
    (+)         = undefined
    (*)         = undefined
    (-)         = undefined
    negate      = undefined
    abs         = undefined
    signum      = undefined
    fromInteger = undefined

-- (os resultados aparecem normalizados)
--
-- ghci> F 1 2 + F 1 3
-- (5/6)
-- ghci> F 1 2 - F 3 4
-- (-1/4)
-- ghci> F 2 3 * F 3 4
-- (1/2)
-- ghci> negate (F 1 2)
-- (-1/2)
-- ghci> abs (F 1 (-2))
-- (1/2)
-- ghci> signum (F (-3) 4)
-- (-1/1)
-- ghci> fromInteger 5 :: Frac
-- (5/1)


-- 1 (f) --------------------------------------------------------
-- Defina uma função que, dada uma fracção f e uma lista de
-- fracções l, selecciona de l os elementos que são maiores do
-- que o dobro de f.

maioresQueDobro :: Frac -> [Frac] -> [Frac]
maioresQueDobro = undefined

-- ghci> maioresQueDobro (F 1 4) l1
-- [(3/4),(1/1)]
-- ghci> maioresQueDobro (F 1 1) l1
-- []


-- ============================================================
--                         EXERCICIO 2
-- ============================================================
-- Relembre o tipo definido na Ficha 7 para representar
-- expressões inteiras. Uma possível generalização desse tipo de
-- dados, será considerar expressões cujas constantes são de um
-- qualquer tipo numérico (i.e., da classe Num).

data Exp a = Const a
    | Simetrico (Exp a)
    | Mais (Exp a) (Exp a)
    | Menos (Exp a) (Exp a)
    | Mult (Exp a) (Exp a)

-- Exemplos -----------------------------------------------------

-- 3 + (2 - 5)
x1 :: Exp Int
x1 = Mais (Const 3) (Menos (Const 2) (Const 5))

-- (1 + 2) * (-4)
x2 :: Exp Int
x2 = Mult (Mais (Const 1) (Const 2)) (Simetrico (Const 4))


-- 2 (a) --------------------------------------------------------
-- Declare Exp a como uma instância de Show.
--
-- Nota: o enunciado não diz o formato. Nestes testes usa-se a
-- notação infixa da Ficha 7, com "(-x)" para o Simetrico.

instance Show a => Show (Exp a) where
    show = undefined

-- ghci> x1
-- (3 + (2 - 5))
-- ghci> x2
-- ((1 + 2) * (-4))


-- 2 (b) --------------------------------------------------------
-- Declare Exp a como uma instância de Eq.
--
-- Nota: o enunciado não diz se a igualdade é entre as árvores
-- ou entre os valores das expressões. Os testes abaixo servem
-- para os dois casos.

instance (Num a, Eq a) => Eq (Exp a) where
    (==) = undefined

-- ghci> x1 == x1
-- True
-- ghci> x1 == x2
-- False


-- 2 (c) --------------------------------------------------------
-- Declare Exp a como instância da classe Num.

instance Num a => Num (Exp a) where
    (+)         = undefined
    (*)         = undefined
    (-)         = undefined
    negate      = undefined
    abs         = undefined
    signum      = undefined
    fromInteger = undefined

-- ghci> x1 + Const 1
-- ((3 + (2 - 5)) + 1)
-- ghci> Const 2 * Const 3 :: Exp Int
-- (2 * 3)
-- ghci> negate (Const 7 :: Exp Int)
-- (-7)
-- ghci> fromInteger 5 :: Exp Int
-- 5


-- ============================================================
--                         EXERCICIO 3
-- ============================================================
-- Relembre o exercício da Ficha 3 sobre contas bancárias, com a
-- seguinte declaração de tipos.

data Movimento = Credito Float | Debito Float

data Data = D Int Int Int

data Extracto = Ext Float [(Data, String, Movimento)]

-- Exemplos -----------------------------------------------------

-- Nota: nestes exemplos assume-se D ano mes dia.

-- movimentos fora de ordem, de propósito
ext1 :: Extracto
ext1 = Ext 300 [ (D 2010 9 1,  "LEV",      Debito 60)
               , (D 2011 1 22, "ANUIDADE", Debito 8)
               , (D 2010 4 5,  "DEPOSITO", Credito 2000)
               , (D 2011 1 7,  "JUROS",    Credito 100)
               , (D 2010 8 10, "COMPRA",   Debito 37.5)
               ]

-- Auxiliar só para os testes: as datas dos movimentos, pela
-- ordem em que aparecem no extracto.
datas :: Extracto -> [Data]
datas (Ext _ l) = [d | (d, _, _) <- l]


-- 3 (a) --------------------------------------------------------
-- Defina Data como instância da classe Ord.

-- (para ser instância de Ord tem de ser primeiro de Eq)
instance Eq Data where
    (==) = undefined

instance Ord Data where
    compare = undefined

-- ghci> D 2010 4 5 < D 2010 8 10
-- True
-- ghci> D 2011 1 7 < D 2010 9 1
-- False
-- ghci> compare (D 2011 1 7) (D 2011 1 7)
-- EQ


-- 3 (b) --------------------------------------------------------
-- Defina Data como instância da classe Show.

instance Show Data where
    show = undefined

-- ghci> D 2010 4 5
-- 2010/4/5


-- 3 (c) --------------------------------------------------------
-- Defina a função ordena :: Extracto -> Extracto, que
-- transforma um extracto de modo a que a lista de movimentos
-- apareça ordenada por ordem crescente de data.

ordena :: Extracto -> Extracto
ordena = undefined

-- ghci> datas (ordena ext1)
-- [2010/4/5,2010/8/10,2010/9/1,2011/1/7,2011/1/22]


-- 3 (d) --------------------------------------------------------
-- Defina Extracto como instância da classe Show, de forma a que
-- a apresentação do extracto seja por ordem de data do
-- movimento, e com o seguinte aspecto
--
--      Saldo anterior: 300
--      ---------------------------------------
--      Data       Descricao   Credito   Debito
--      ---------------------------------------
--      2010/4/5   DEPOSITO    2000
--      2010/8/10  COMPRA                37,5
--      2010/9/1   LEV                   60
--      2011/1/7   JUROS       100
--      2011/1/22  ANUIDADE              8
--      ---------------------------------------
--      Saldo actual: 2294,5

instance Show Extracto where
    show = undefined

-- ghci> ext1
-- (deve aparecer a tabela acima)
--
-- Nota: o show de um Float escreve "2000.0" e "37.5". Para ficar
-- exactamente como no enunciado é preciso formatar os números.
