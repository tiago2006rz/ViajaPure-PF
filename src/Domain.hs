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
  

-- =========================================================================
-- FASE 2 - PARTE 2: Atualizações Puras e Validações com Either
-- =========================================================================

-- Função auxiliar interna: aplica uma transformação a uma rota específica pelo seu ID
atualizarRotaNoSistema :: Int -> (Rota -> Either String Rota) -> SistemaTransportes -> Either String SistemaTransportes
atualizarRotaNoSistema alvoId transformar sistema =
  case procurarRotaPorId alvoId sistema of
    Nothing -> Left ("Erro: Rota com ID " ++ show alvoId ++ " nao encontrada.")
    Just _  -> mapM atualizarTransporte sistema
  where
    atualizarTransporte t = do
      novasRotas <- mapM atualizarRota (rotas t)
      return t { rotas = novasRotas }

    atualizarRota r
      | idRota r == alvoId = transformar r
      | otherwise          = Right r

-- Registar um passageiro numa rota (valida ID duplicado, email duplicado e existência da rota)
adicionarPassageiroRota :: Int -> Passageiro -> SistemaTransportes -> Either String SistemaTransportes
adicionarPassageiroRota alvoId novoPass sistema
  | null (nome novoPass)  = Left "Erro: O nome do passageiro nao pode estar vazio."
  | null (email novoPass) = Left "Erro: O email do passageiro nao pode estar vazio."
  | otherwise             = atualizarRotaNoSistema alvoId validarEAdicionar sistema
  where
    validarEAdicionar r
      | any ((== idPassageiro novoPass) . idPassageiro) (passageiros r) =
          Left ("Erro: Ja existe um passageiro com ID " ++ show (idPassageiro novoPass) ++ " nesta rota.")
      | any ((== email novoPass) . email) (passageiros r) =
          Left ("Erro: O email " ++ email novoPass ++ " ja esta registado nesta rota.")
      | otherwise =
          Right r { passageiros = passageiros r ++ [novoPass] }

-- Adicionar feedback a uma rota (valida nota entre 1 e 5 e autor não vazio)
adicionarFeedbackRota :: Int -> Feedback -> SistemaTransportes -> Either String SistemaTransportes
adicionarFeedbackRota alvoId novoFb sistema
  | nota novoFb < 1 || nota novoFb > 5 = Left "Erro: A nota do feedback deve estar entre 1 e 5."
  | null (autorFeedback novoFb)        = Left "Erro: O autor do feedback nao pode estar vazio."
  | otherwise                          = atualizarRotaNoSistema alvoId inserirFb sistema
  where
    inserirFb r = Right r { feedbacks = feedbacks r ++ [novoFb] }

-- Atualizar o preço de uma rota (valida que o novo preço é estritamente positivo)
atualizarPrecoRota :: Int -> Double -> SistemaTransportes -> Either String SistemaTransportes
atualizarPrecoRota alvoId novoPreco sistema
  | novoPreco <= 0 = Left "Erro: O preco da rota deve ser superior a zero."
  | otherwise      = atualizarRotaNoSistema alvoId (\r -> Right r { preco = novoPreco }) sistema 
  