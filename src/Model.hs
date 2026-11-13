module Model where

-- Sinónimos de tipos básicos
type Cidade = String
type Horario = String
type Email = String

-- Tipo algébrico para o meio de transporte
data TipoTransporte = Comboio | Autocarro | Voo
  deriving (Eq, Show)

-- Registo de um Passageiro
data Passageiro = Passageiro
  { idPassageiro :: Int
  , nome         :: String
  , email        :: Email
  } deriving (Eq, Show)

-- Registo de Feedback sobre uma viagem
data Feedback = Feedback
  { autorFeedback :: String
  , nota          :: Int    -- Classificação de 1 a 5
  , comentario    :: String
  } deriving (Eq, Show)

-- Registo de uma Rota (contém lista de cidades, passageiros e feedbacks)
data Rota = Rota
  { idRota      :: Int
  , cidades     :: [Cidade]
  , horario     :: Horario
  , preco       :: Double
  , passageiros :: [Passageiro]
  , feedbacks   :: [Feedback]
  } deriving (Eq, Show)

-- Registo de um Transporte (contém uma lista de rotas associadas)
data Transporte = Transporte
  { idTransporte :: Int
  , nomeVeiculo  :: String
  , tipo         :: TipoTransporte
  , rotas        :: [Rota]
  } deriving (Eq, Show)

-- Estrutura global do sistema
type SistemaTransportes = [Transporte]