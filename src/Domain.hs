module Domain where

import Model

-- =========================================================================
-- FUNÇÕES AUXILIARES E PIPELINES 
-- =========================================================================

-- Obter todas as rotas do sistema num único pipeline
todasAsRotas :: SistemaTransportes -> [Rota]
todasAsRotas = concatMap rotas

-- Função de Ordem Superior (HOF) genérica para filtrar rotas por qualquer critério
filtrarRotas :: (Rota -> Bool) -> SistemaTransportes -> [Rota]
filtrarRotas criterio = filter criterio . todasAsRotas

-- =========================================================================
-- 1 a 4. PESQUISAS E FILTROS REFATORADOS (HOF, filter, composição) 
-- =========================================================================

-- 1. Verificar se uma rota passa por uma determinada cidade
rotaPassaPor :: Cidade -> Rota -> Bool
rotaPassaPor cidade = elem cidade . cidades

-- 2. Pesquisar rotas diretas ou com passagem entre origem e destino (garantindo ordem)
pesquisarRotas :: Cidade -> Cidade -> SistemaTransportes -> [Rota]
pesquisarRotas origem destino = filtrarRotas (verificaOrdem origem destino . cidades)
  where
    verificaOrdem _ _ [] = False
    verificaOrdem orig dest (c:cs)
      | c == orig = dest `elem` cs
      | otherwise = verificaOrdem orig dest cs

-- 3. Filtrar transportes por tipo (Comboio, Autocarro, Voo)
filtrarPorTipoTransporte :: TipoTransporte -> SistemaTransportes -> [Transporte]
filtrarPorTipoTransporte tipoAlvo = filter ((== tipoAlvo) . tipo)

-- 4. Filtrar rotas por preço máximo
filtrarRotasPorPrecoMaximo :: Double -> SistemaTransportes -> [Rota]
filtrarRotasPorPrecoMaximo maxPreco = filtrarRotas ((<= maxPreco) . preco)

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

-- 7. PESQUISAS SEGURAS COM MAYBE 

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
  case pesquisarRotas origem destino sistema of
    []     -> Nothing
    (r:rs) -> Just (foldl escolherMaisBarata r rs)
  where
    escolherMaisBarata atual x
      | preco x < preco atual = x
      | otherwise             = atual
  