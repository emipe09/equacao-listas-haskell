-- Marcos Paulo de Oliveira Pereira
-- 21.1.1090
--
-- Mariles Costa Teixeira
-- 21.2.8010



module TrabalhoHaskellFinal where

data MMaybe a = MNothing | MJust a deriving (Show, Eq)

data Expressao = LitInt Int
               | LitBool Bool
               | Add Expressao Expressao
               | Sub Expressao Expressao
               | Mult Expressao Expressao
               | Div Expressao Expressao
               | MenorQue Expressao Expressao
               | MaiorQue Expressao Expressao
               | Igual Expressao Expressao
               | E Expressao Expressao
               | Ou Expressao Expressao
               deriving (Eq, Show)

data Valor = VInt Int | VBool Bool
               deriving (Eq, Show)

eval :: Expressao -> MMaybe Valor
eval (LitInt n)   = MJust (VInt n)
eval (LitBool b)  = MJust (VBool b)
eval (Add e1 e2)  = addMaybes (eval e1) (eval e2)
  where
    addMaybes (MJust (VInt v1)) (MJust (VInt v2)) = MJust (VInt (v1 + v2))
    addMaybes _ _ = MNothing
eval (Sub e1 e2)  = subMaybes (eval e1) (eval e2)
  where
    subMaybes (MJust (VInt v1)) (MJust (VInt v2)) = MJust (VInt (v1 - v2))
    subMaybes _ _ = MNothing
eval (Mult e1 e2) = multMaybes (eval e1) (eval e2)
  where
    multMaybes (MJust (VInt v1)) (MJust (VInt v2)) = MJust (VInt (v1 * v2))
    multMaybes _ _ = MNothing
eval (Div e1 e2) = divMaybes (eval e1) (eval e2)
  where
    divMaybes (MJust (VInt v1)) (MJust (VInt v2)) | v2 /= 0 = MJust (VInt (v1 `div` v2))
    divMaybes _ _ = MNothing
eval (MenorQue e1 e2) = menorQueMaybes (eval e1) (eval e2)
  where
    menorQueMaybes (MJust (VInt v1)) (MJust (VInt v2)) = MJust (VBool (v1 < v2))
    menorQueMaybes _ _ = MNothing
eval (MaiorQue e1 e2) = maiorQueMaybes (eval e1) (eval e2)
  where
    maiorQueMaybes (MJust (VInt v1)) (MJust (VInt v2)) = MJust (VBool (v1 > v2))
    maiorQueMaybes _ _ = MNothing
eval (Igual e1 e2) = igualMaybes (eval e1) (eval e2)
  where
    igualMaybes (MJust (VInt a))  (MJust (VInt b))  = MJust (VBool (a == b))
    igualMaybes (MJust (VBool a)) (MJust (VBool b)) = MJust (VBool (a == b))
    igualMaybes _ _ = MNothing
eval (E e1 e2) = eMaybes (eval e1) (eval e2)
  where
    eMaybes (MJust (VBool b1)) (MJust (VBool b2)) = MJust (VBool (b1 && b2))
    eMaybes _ _ = MNothing
eval (Ou e1 e2) = ouMaybes (eval e1) (eval e2)
  where
    ouMaybes (MJust (VBool b1)) (MJust (VBool b2)) = MJust (VBool (b1 || b2))
    ouMaybes _ _ = MNothing

meuMap :: (a -> b) -> [a] -> [b]
meuMap _ [] = []
meuMap f (x:xs) = (f x) : meuMap f xs

meuFilter :: (a -> Bool) -> [a] -> [a]
meuFilter _ [] = []
meuFilter p (x:xs)
  | p x = x : meuFilter p xs
  | otherwise = meuFilter p xs

aplicarEConsolidar :: (a -> [b]) -> [a] -> [b]
aplicarEConsolidar _ [] = []
aplicarEConsolidar f (x:xs) = (f x) ++ aplicarEConsolidar f xs

splits :: [a] -> [([a], [a])]
splits [] = []
splits [_] = []
splits (x:xs) = ([x], xs) : meuMap (\(esq, dir) -> (x:esq, dir)) (splits xs)

gerarExprs :: [Expressao] -> [Expressao]
gerarExprs [n] = [n]
gerarExprs xs =
  gerarAPartirDasDivisoes (splits xs)
  where
    gerarAPartirDasDivisoes :: [([Expressao], [Expressao])] -> [Expressao]
    gerarAPartirDasDivisoes [] = []
    gerarAPartirDasDivisoes ((esq, dir):resto) =
      let
        exprsEsquerda = gerarExprs esq
        exprsDireita = gerarExprs dir
        expressoesCombinadas = combinarTodas exprsEsquerda exprsDireita
      in
        expressoesCombinadas ++ gerarAPartirDasDivisoes resto

    combinarTodas :: [Expressao] -> [Expressao] -> [Expressao]
    combinarTodas [] _ = []
    combinarTodas (e1:restoEsquerda) exprsDireita =
      let
        novasExpressoes = combinarComTodos e1 exprsDireita
      in
        novasExpressoes ++ combinarTodas restoEsquerda exprsDireita

    combinarComTodos :: Expressao -> [Expressao] -> [Expressao]
    combinarComTodos _ [] = []
    combinarComTodos e1 (e2:restoDireita) =
      let
        expressoesComOperadores =
          [ Add e1 e2, Sub e1 e2, Mult e1 e2, Div e1 e2,
            MenorQue e1 e2, MaiorQue e1 e2, Igual e1 e2, E e1 e2, Ou e1 e2 ]
      in
        expressoesComOperadores ++ combinarComTodos e1 restoDireita

isMJust :: MMaybe a -> Bool
isMJust MNothing = False
isMJust _        = True

isValida :: Expressao -> Bool
isValida expr = isMJust (eval expr)

equacaoValida :: (Expressao, Expressao) -> Bool
equacaoValida (e1, e2) = eval e1 == eval e2

solution :: [Expressao] -> [(Expressao, Expressao)]
solution elementos =
    meuFilter equacaoValida todosOsParesValidos
  where
    todasAsDivisoes = splits elementos
    todosOsPares = aplicarEConsolidar gerarParesParaDivisao todasAsDivisoes
    
    todosOsParesValidos = meuFilter (\(e1, e2) -> isValida e1 && isValida e2) todosOsPares

    gerarParesParaDivisao :: ([Expressao], [Expressao]) -> [(Expressao, Expressao)]
    gerarParesParaDivisao (esq, dir) =
        let exprsEsq = gerarExprs esq
            exprsDir = gerarExprs dir
        in
            aplicarEConsolidar (\e1 -> meuMap (\e2 -> (e1, e2)) exprsDir) exprsEsq