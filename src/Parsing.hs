module Parsing
  ( -- Tipos auxiliares de registo plano para CSV
    RegistoViagem(..)
  , RegistoHistorico(..)
  , RegistoFeedback(..)
  -- Parsing de texto para estruturas Haskell (seguro com Either)
  , parseTipoTransporte
  , parseViagem
  , parseHistorico
  , parseFeedback
  , carregarSistemaDeLinhas
  -- Formatação inversa (para gravar nos CSVs)
  , formatarViagem
  , formatarHistorico
  , formatarFeedback
  ) where

import Data.List (intercalate, nub)
import Text.Read (readMaybe)
import Model

-- Registos planos que espelham diretamente as colunas dos ficheiros CSV
data RegistoViagem = RegistoViagem
  { rvIdTransporte :: Int
  , rvNomeVeiculo  :: String
  , rvTipo         :: TipoTransporte
  , rvIdRota       :: Int
  , rvCidades      :: [Cidade]
  , rvHorario      :: Horario
  , rvPreco        :: Double
  } deriving (Eq, Show)

data RegistoHistorico = RegistoHistorico
  { rhIdRota     :: Int
  , rhPassageiro :: Passageiro
  } deriving (Eq, Show)

data RegistoFeedback = RegistoFeedback
  { rfIdRota   :: Int
  , rfFeedback :: Feedback
  } deriving (Eq, Show)

-- Utilitário puro para dividir uma String por um delimitador (ex: ',' ou ';')
splitPor :: Char -> String -> [String]
splitPor _ "" = [""]
splitPor delim str =
  let (antes, resto) = break (== delim) str
  in case resto of
       []     -> [antes]
       (_:xs) -> antes : splitPor delim xs

-- Remove espaços no início e no fim de uma String
trim :: String -> String
trim = f . f
  where f = reverse . dropWhile (== ' ')

-- Parsing seguro de TipoTransporte
parseTipoTransporte :: String -> Either String TipoTransporte
parseTipoTransporte s = case trim s of
  "Comboio"   -> Right Comboio
  "Autocarro" -> Right Autocarro
  "Voo"       -> Right Voo
  outro       -> Left ("Tipo de transporte inválido: " ++ outro)

-- Parsing seguro de uma linha de viagens.csv
parseViagem :: String -> Either String RegistoViagem
parseViagem linha =
  case map trim (splitPor ',' linha) of
    [idTStr, nomeV, tipoStr, idRStr, cidadesStr, hor, precoStr] -> do
      idT   <- maybe (Left "idTransporte inválido") Right (readMaybe idTStr)
      tipoT <- parseTipoTransporte tipoStr
      idR   <- maybe (Left "idRota inválido") Right (readMaybe idRStr)
      prec  <- maybe (Left "preco inválido") Right (readMaybe precoStr)
      if prec < 0
        then Left "preco não pode ser negativo"
        else Right RegistoViagem
          { rvIdTransporte = idT
          , rvNomeVeiculo  = nomeV
          , rvTipo         = tipoT
          , rvIdRota       = idR
          , rvCidades      = filter (not . null) (map trim (splitPor ';' cidadesStr))
          , rvHorario      = hor
          , rvPreco        = prec
          }
    _ -> Left "Número de colunas inválido em viagens.csv (esperadas 7)"

-- Parsing seguro de uma linha de historico.csv
parseHistorico :: String -> Either String RegistoHistorico
parseHistorico linha =
  case map trim (splitPor ',' linha) of
    [idRStr, idPStr, nomeP, emailP] -> do
      idR <- maybe (Left "idRota inválido") Right (readMaybe idRStr)
      idP <- maybe (Left "idPassageiro inválido") Right (readMaybe idPStr)
      if null nomeP || null emailP
        then Left "Nome ou email vazio em historico.csv"
        else Right RegistoHistorico
          { rhIdRota     = idR
          , rhPassageiro = Passageiro idP nomeP emailP
          }
    _ -> Left "Número de colunas inválido em historico.csv (esperadas 4)"

-- Parsing seguro de uma linha de feedbacks.csv
parseFeedback :: String -> Either String RegistoFeedback
parseFeedback linha =
  case map trim (splitPor ',' linha) of
    [idRStr, autor, notaStr, coment] -> do
      idR <- maybe (Left "idRota inválido") Right (readMaybe idRStr)
      n   <- maybe (Left "nota inválida") Right (readMaybe notaStr)
      if n < 1 || n > 5
        then Left "nota deve estar entre 1 e 5"
        else Right RegistoFeedback
          { rfIdRota   = idR
          , rfFeedback = Feedback autor n coment
          }
    _ -> Left "Número de colunas inválido em feedbacks.csv (esperadas 4)"

-- Reconstrói o SistemaTransportes completo a partir dos registos lidos dos 3 CSVs
carregarSistemaDeLinhas :: [RegistoViagem] -> [RegistoHistorico] -> [RegistoFeedback] -> SistemaTransportes
carregarSistemaDeLinhas viagens hist feeds =
  let idsTransportes = nub (map rvIdTransporte viagens)
  in [ t | idT <- idsTransportes, Just t <- [construirTransporte viagens hist feeds idT] ]

construirTransporte :: [RegistoViagem] -> [RegistoHistorico] -> [RegistoFeedback] -> Int -> Maybe Transporte
construirTransporte viagens hist feeds idT =
  case filter (\v -> rvIdTransporte v == idT) viagens of
    []             -> Nothing
    (primeiro : rs) ->
      let listaRotas = map (construirRota hist feeds) (primeiro : rs)
      in Just Transporte
           { idTransporte = idT
           , nomeVeiculo  = rvNomeVeiculo primeiro
           , tipo         = rvTipo primeiro
           , rotas        = listaRotas
           }

construirRota :: [RegistoHistorico] -> [RegistoFeedback] -> RegistoViagem -> Rota
construirRota hist feeds v =
  let idR = rvIdRota v
      ps  = [rhPassageiro h | h <- hist, rhIdRota h == idR]
      fs  = [rfFeedback f   | f <- feeds, rfIdRota f == idR]
  in Rota
       { idRota      = idR
       , cidades     = rvCidades v
       , horario     = rvHorario v
       , preco       = rvPreco v
       , passageiros = ps
       , feedbacks   = fs
       }

-- Funções inversas: convertem registos Haskell de volta para linhas CSV
formatarViagem :: RegistoViagem -> String
formatarViagem v = intercalate ","
  [ show (rvIdTransporte v)
  , rvNomeVeiculo v
  , show (rvTipo v)
  , show (rvIdRota v)
  , intercalate ";" (rvCidades v)
  , rvHorario v
  , show (rvPreco v)
  ]

formatarHistorico :: RegistoHistorico -> String
formatarHistorico (RegistoHistorico idR p) = intercalate ","
  [ show idR
  , show (idPassageiro p)
  , nome p
  , email p
  ]

formatarFeedback :: RegistoFeedback -> String
formatarFeedback (RegistoFeedback idR f) = intercalate ","
  [ show idR
  , autorFeedback f
  , show (nota f)
  , comentario f
  ] 