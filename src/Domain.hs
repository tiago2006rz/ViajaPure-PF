module Domain where

import Model

-- 1. Verificar se uma rota passa por uma determinada cidade (recursividade sobre listas)
rotaPassaPor :: Cidade -> Rota -> Bool
rotaPassaPor cidade r = contemCidade cidade (cidades r)
  where
    contemCidade _ [] = False
    contemCidade c (x:xs)
      | c == x    = True
      | otherwise = contemCidade c xs

-- 2. Pesquisar rotas diretas ou com passagem entre origem e destino (garantindo ordem)
pesquisarRotas :: Cidade -> Cidade -> SistemaTransportes -> [Rota]
pesquisarRotas _ _ [] = []
pesquisarRotas origem destino (t:ts) =
  filtrarRotasValidas (rotas t) ++ pesquisarRotas origem destino ts
  where
    filtrarRotasValidas [] = []
    filtrarRotasValidas (r:rs)
      | verificaOrdem origem destino (cidades r) = r : filtrarRotasValidas rs
      | otherwise                                = filtrarRotasValidas rs

    verificaOrdem _ _ [] = False
    verificaOrdem orig dest (c:cs)
      | c == orig = contem dest cs
      | otherwise = verificaOrdem orig dest cs

    contem _ [] = False
    contem x (y:ys) = x == y || contem x ys

-- 3. Filtrar transportes por tipo (Comboio, Autocarro, Voo)
filtrarPorTipoTransporte :: TipoTransporte -> SistemaTransportes -> [Transporte]
filtrarPorTipoTransporte _ [] = []
filtrarPorTipoTransporte tipoAlvo (t:ts)
  | tipo t == tipoAlvo = t : filtrarPorTipoTransporte tipoAlvo ts
  | otherwise          = filtrarPorTipoTransporte tipoAlvo ts

-- 4. Filtrar rotas por preço máximo
filtrarRotasPorPrecoMaximo :: Double -> SistemaTransportes -> [Rota]
filtrarRotasPorPrecoMaximo _ [] = []
filtrarRotasPorPrecoMaximo maxPreco (t:ts) =
  rotasBaratas (rotas t) ++ filtrarRotasPorPrecoMaximo maxPreco ts
  where
    rotasBaratas [] = []
    rotasBaratas (r:rs)
      | preco r <= maxPreco = r : rotasBaratas rs
      | otherwise           = rotasBaratas rs

-- 5. Calcular o total de passageiros numa rota e num transporte inteiro
totalPassageirosRota :: Rota -> Int
totalPassageirosRota r = contar (passageiros r)
  where
    contar []     = 0
    contar (_:xs) = 1 + contar xs

totalPassageirosTransporte :: Transporte -> Int
totalPassageirosTransporte t = somarRotas (rotas t)
  where
    somarRotas []     = 0
    somarRotas (r:rs) = totalPassageirosRota r + somarRotas rs

-- 6. Calcular a média das avaliações (feedbacks) de uma rota
mediaFeedbackRota :: Rota -> Double
mediaFeedbackRota r
  | total == 0 = 0.0
  | otherwise  = fromIntegral soma / fromIntegral total
  where
    (soma, total) = somaEConta (feedbacks r)
    somaEConta []     = (0, 0)
    somaEConta (f:fs) =
      let (s, c) = somaEConta fs
      in (nota f + s, 1 + c) 