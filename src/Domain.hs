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
totalPassageirosRota = length . passageiros

totalPassageirosTransporte :: Transporte -> Int
totalPassageirosTransporte = sum . map totalPassageirosRota . rotas

-- 6. Calcular a média das avaliações (feedbacks) de uma rota usando foldl
mediaFeedbackRota :: Rota -> Double
mediaFeedbackRota r
  | total == 0 = 0.0
  | otherwise  = fromIntegral soma / fromIntegral total
  where
    (soma, total) = foldl (\(s, c) f -> (s + nota f, c + 1)) (0, 0 :: Int) (feedbacks r)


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
  

-- =========================================================================
-- FASE 2 - PARTE 3: Relatórios Globais e Estatísticas com Folds
-- =========================================================================

-- Total de passageiros registados em todo o sistema (usando foldr)
totalPassageirosSistema :: SistemaTransportes -> Int
totalPassageirosSistema = foldr ((+) . totalPassageirosTransporte) 0

-- Receita total acumulada de todas as rotas do sistema (usando foldl)
receitaTotalSistema :: SistemaTransportes -> Double
receitaTotalSistema = foldl (\acc r -> acc + preco r * fromIntegral (totalPassageirosRota r)) 0.0 . todasAsRotas

-- Média global de todas as avaliações (feedbacks) do sistema (usando foldl)
mediaGeralFeedbacks :: SistemaTransportes -> Double
mediaGeralFeedbacks sistema
  | totalNotas == 0 = 0.0
  | otherwise       = fromIntegral somaNotas / fromIntegral totalNotas
  where
    todosFeedbacks = concatMap feedbacks (todasAsRotas sistema)
    (somaNotas, totalNotas) = foldl (\(s, c) f -> (s + nota f, c + 1)) (0, 0 :: Int) todosFeedbacks

-- Resumo estatístico completo do sistema: (Total Transportes, Total Rotas, Total Passageiros, Receita Total)
resumoSistema :: SistemaTransportes -> (Int, Int, Int, Double)
resumoSistema sistema =
  ( length sistema
  , length (todasAsRotas sistema)
  , totalPassageirosSistema sistema
  , receitaTotalSistema sistema
  )
