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


-- ============================================================
--                         EXERCICIO 1
-- ============================================================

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


-- ============================================================
--                         EXERCICIO 2
-- ============================================================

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
minSmin (Node r Empty d) = d -- caso em que a direita é vazia
minSmin (Node r e d) = Node r (minSmin e) d

remove :: Ord a => a -> BTree a -> BTree a 
remove _ Empty = Empty
-- caso de remoção do nodo em si
remove x (Node r e d)
    | x < r = Node r (remove x e) d
    | otherwise = Node r e (remove x d)

-- ============================================================
--                         EXERCICIO 3
-- ============================================================

type Aluno = (Numero,Nome,Regime,Classificacao)
type Numero = Int
type Nome = String

data Regime = ORD | TE | MEL deriving (Show, Eq)

data Classificacao = Aprov Int
                    | Rep
                    | Faltou
    deriving Show

type Turma = BTree Aluno -- arvore binaria de procura (ordenada por numero)

-- Exemplos para testar no ghci

-- classificacoes
class1, class2, class3 :: Classificacao
class1 = Aprov 15
class2 = Rep
class3 = Faltou

-- alunos
al1, al2, al3, al4, al5, al6, al7 :: Aluno
al1 = (1000, "Ana",    ORD, Aprov 15)
al2 = (2000, "Bruno",  TE,  Rep)
al3 = (3000, "Carla",  ORD, Faltou)
al4 = (4000, "Daniel", MEL, Aprov 18)
al5 = (5000, "Eva",    TE,  Aprov 12)
al6 = (6000, "Filipe", ORD, Rep)
al7 = (7000, "Gloria", TE,  Faltou)

-- turma vazia
turma0 :: Turma
turma0 = Empty

-- turma com um so aluno
turma1 :: Turma
turma1 = Node al1 Empty Empty

-- turma completa (equilibrada)
--              4000
--           /        \
--       2000          6000
--      /    \        /    \
--   1000    3000  5000    7000
turma2 :: Turma
turma2 = Node al4
           (Node al2 (Node al1 Empty Empty) (Node al3 Empty Empty))
           (Node al6 (Node al5 Empty Empty) (Node al7 Empty Empty))

-- turma desequilibrada (so para a direita)
turma3 :: Turma
turma3 = Node al1 Empty (Node al3 Empty (Node al5 Empty Empty))

-- turma sem nenhum aprovado (um reprovado e um faltou)
turma4 :: Turma
turma4 = Node al3 (Node al2 Empty Empty) Empty



-- inscNum :: Numero -> Turma -> Bool (verifica se um aluno com um dado numero ta inscrito)
inscNum :: Numero -> Turma -> Bool
inscNum x Empty = False
inscNum x (Node (nu,na,r,c) e d)
    | x < nu = inscNum x e
    | x > nu = inscNum x d
    | otherwise = True

-- inscNome :: Nome -> Turma -> Bool (verifica se um aluno com um dado nome ta inscrito)

inscNome :: Nome -> Turma -> Bool
inscNome _ Empty = False
inscNome s (Node (numero,nome,regime,classificacao) e d)
    | s == nome = True
    | otherwise = inscNome s e || inscNome s d

-- trabEst :: Turma -> [(Numero,Nome)] (lista o n´umero e nome dos alunos trabalhadores-estudantes (ordenados por n´umero))

trabEst :: Turma -> [(Numero,Nome)]
trabEst Empty = []
trabEst (Node (numero,nome,regime,_) e d)
    | regime == TE = (numero,nome) : (trabEst e ++ trabEst d)
    | otherwise = trabEst e ++ trabEst d

-- nota :: Numero -> Turma -> Maybe Classificacao (calcula a classifica¸c˜aode um aluno)

nota :: Numero -> Turma -> Maybe Classificacao
nota _ Empty = Nothing
nota x (Node (numero,_,_,classificacao) e d)
    | x < numero = nota x e
    | x > numero = nota x d
    | otherwise = Just classificacao
    
-- percFaltas :: Turma -> Float (calcula a percentagem de alunos que faltaram à avaliação)

percFaltas :: Turma -> Float 
percFaltas Empty = 0 
percFaltas (Node (_,_,_,classificacao) e d) = aux _ 0
    where
        
-- mediaAprov :: Turma -> Float (calcula a media das notas dos alunos que passaram)

-- aprovAv :: Turma -> Float (calcula o racio de alunos aprovados por avaliados)





-- function name
-- function empty case = ...
-- function normal tree case = Node r (apply left) (apply right)