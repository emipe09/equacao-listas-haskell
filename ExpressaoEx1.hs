-- Marcos Paulo de Oliveira Pereira
-- 21.1.1090
--
-- Mariles Costa Teixeira
-- 21.2.8010


module TrabalhoHaskellHOF where

data Expressao = Num Int
               | Add Expressao Expressao
               | Sub Expressao Expressao
               | Mult Expressao Expressao
               | Div Expressao Expressao
               deriving (Eq, Show)

eval :: Expressao -> Int
eval (Num n) = n
eval (Add e1 e2) = eval e1 + eval e2
eval (Sub e1 e2) = eval e1 - eval e2
eval (Mult e1 e2) = eval e1 * eval e2
eval (Div e1 e2) =
    let res1 = eval e1
        res2 = eval e2
    in if res2 == 0 then 0
       else res1 `div` res2

aplicarEConsolidar :: (a -> [b]) -> [a] -> [b]
aplicarEConsolidar _ [] = []
aplicarEConsolidar f (x:xs) = (f x) ++ aplicarEConsolidar f xs

meuMap :: (a -> b) -> [a] -> [b]
meuMap _ [] = []
meuMap f (x:xs) = (f x) : meuMap f xs

meuFilter :: (a -> Bool) -> [a] -> [a]
meuFilter _ [] = []
meuFilter p (x:xs)
  | p x = x : meuFilter p xs
  | otherwise = meuFilter p xs


splits :: [a] -> [([a], [a])]
splits [] = []
splits [_] = []
splits (x:xs) = ([x], xs) : meuMap (\(esq, dir) -> (x:esq, dir)) (splits xs)

gerarExprs :: [Int] -> [Expressao]
gerarExprs [n] = [Num n]
gerarExprs xs =
  gerarAPartirDasDivisoes (splits xs)
  where
    gerarAPartirDasDivisoes :: [([Int], [Int])] -> [Expressao]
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
          [ Add e1 e2, Sub e1 e2, Mult e1 e2, Div e1 e2 ]
      in
        expressoesComOperadores ++ combinarComTodos e1 restoDireita

isValida :: Expressao -> Bool
isValida (Num _) = True
isValida (Add e1 e2) = isValida e1 && isValida e2
isValida (Sub e1 e2) = isValida e1 && isValida e2
isValida (Mult e1 e2) = isValida e1 && isValida e2
isValida (Div e1 e2) = isValida e1 && isValida e2 && eval e2 /= 0

solution :: [Int] -> [(Expressao, Expressao)]
solution numeros =
    meuFilter equacaoValida todosOsParesValidos 
    where
      todasAsDivisoes = splits numeros
      todosOsPares = aplicarEConsolidar gerarParesParaDivisao todasAsDivisoes
      todosOsParesValidos = meuFilter (\(e1, e2) -> isValida e1 && isValida e2) todosOsPares 

      gerarParesParaDivisao :: ([Int], [Int]) -> [(Expressao, Expressao)]
      gerarParesParaDivisao (esq, dir) =
          let exprsEsq = gerarExprs esq
              exprsDir = gerarExprs dir
          in
              aplicarEConsolidar (\e1 -> meuMap (\e2 -> (e1, e2)) exprsDir) exprsEsq 

equacaoValida :: (Expressao, Expressao) -> Bool
equacaoValida (e1, e2) = (eval e1) == (eval e2)
