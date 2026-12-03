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


-- =========================================================================
-- FASE 2 - PARTE 1: HOF, Pipelines, Composição e Maybe
-- =========================================================================

-- 7. Função auxiliar de pipeline: obter todas as rotas do sistema
todasAsRotas :: SistemaTransportes -> [Rota]
todasAsRotas = concatMap rotas

-- 8. Função de Ordem Superior (HOF) genérica para filtrar rotas por qualquer critério
filtrarRotas :: (Rota -> Bool) -> SistemaTransportes -> [Rota]
filtrarRotas criterio = filter criterio . todasAsRotas

-- 9. Refatoração idiomática das pesquisas usando HOF, pipelines e composição (.)
pesquisarRotasHOF :: Cidade -> Cidade -> SistemaTransportes -> [Rota]
pesquisarRotasHOF origem destino = filtrarRotas (verificaOrdem origem destino . cidades)
  where
    verificaOrdem _ _ [] = False
    verificaOrdem orig dest (c:cs)
      | c == orig = dest `elem` cs
      | otherwise = verificaOrdem orig dest cs

filtrarPorTipoHOF :: TipoTransporte -> SistemaTransportes -> [Transporte]
filtrarPorTipoHOF tipoAlvo = filter ((== tipoAlvo) . tipo)

filtrarPorPrecoMaximoHOF :: Double -> SistemaTransportes -> [Rota]
filtrarPorPrecoMaximoHOF maxPreco = filtrarRotas ((<= maxPreco) . preco)

-- 10. Pesquisas seguras com Maybe (tratamento explícito de ausência)

-- Procura uma rota específica pelo seu ID
procurarRotaPorId :: Int -> SistemaTransportes -> Maybe Rota
procurarRotaPorId alvo = procurarNaLista . filtrarRotas ((== alvo) . idRota)
  where
    procurarNaLista []    = Nothing
    procurarNaLista (r:_) = Just r

-- Procura um transporte específico pelo seu ID
procurarTransportePorId :: Int -> SistemaTransportes -> Maybe Transporte
procurarTransportePorId alvo = procurarNaLista . filter ((== alvo) . idTransporte)
  where
    procurarNaLista []    = Nothing
    procurarNaLista (t:_) = Just t

-- Procura um passageiro pelo seu email dentro de uma rota
procurarPassageiroPorEmail :: Email -> Rota -> Maybe Passageiro
procurarPassageiroPorEmail emailAlvo = procurarNaLista . filter ((== emailAlvo) . email) . passageiros
  where
    procurarNaLista []    = Nothing
    procurarNaLista (p:_) = Just p

-- Encontra a rota mais barata entre duas cidades (devolve Nothing se não existir ligação)
rotaMaisBarata :: Cidade -> Cidade -> SistemaTransportes -> Maybe Rota
rotaMaisBarata origem destino sistema =
  case pesquisarRotasHOF origem destino sistema of
    []     -> Nothing
    (r:rs) -> Just (escolherMaisBarata r rs)
  where
    escolherMaisBarata atual [] = atual
    escolherMaisBarata atual (x:xs)
      | preco x < preco atual = escolherMaisBarata x xs
      | otherwise             = escolherMaisBarata atual xs
      