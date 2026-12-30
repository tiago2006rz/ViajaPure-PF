module Testes where

import Model
import Domain
import Parsing ()

-- Passageiros de exemplo
p1, p2, p3, p4 :: Passageiro
p1 = Passageiro 1 "Sofia Gomes" "sofia@utad.pt"
p2 = Passageiro 2 "Tiago Rodrigues" "tiago@utad.pt"
p3 = Passageiro 3 "Pedro Martins" "pedro@utad.pt"
p4 = Passageiro 4 "Ana Silva" "ana@utad.pt"

-- Feedbacks de exemplo
f1, f2, f3 :: Feedback
f1 = Feedback "Sofia Gomes" 5 "Viagem pontual e confortavel"
f2 = Feedback "Tiago Rodrigues" 4 "Bom servico, mas ligeiro atraso"
f3 = Feedback "Pedro Martins" 5 "Excelente ligacao direta"

-- Rotas de exemplo
r1, r2, r3 :: Rota
r1 = Rota 101 ["Vila Real", "Porto"] "08:30" 9.50 [p1, p2] [f1, f2]
r2 = Rota 102 ["Porto", "Coimbra", "Lisboa"] "10:15" 24.00 [p3, p4] [f3]
r3 = Rota 103 ["Vila Real", "Braga", "Viana do Castelo"] "14:00" 12.50 [p1] []

-- Transportes de exemplo
t1, t2 :: Transporte
t1 = Transporte 1 "Expresso Transmontano" Autocarro [r1, r3]
t2 = Transporte 2 "Alfa Pendular" Comboio [r2]

-- Sistema completo para testes
sistemaTeste :: SistemaTransportes
sistemaTeste = [t1, t2]

-- =========================================================================
-- TESTES FASE 1
-- =========================================================================
testePassaPorPorto :: Bool
testePassaPorPorto = rotaPassaPor "Porto" r1

testePesquisaVilaRealPorto :: [Rota]
testePesquisaVilaRealPorto = pesquisarRotas "Vila Real" "Porto" sistemaTeste

testeFiltrarComboios :: [Transporte]
testeFiltrarComboios = filtrarPorTipoTransporte Comboio sistemaTeste

testeRotasBaratas :: [Rota]
testeRotasBaratas = filtrarRotasPorPrecoMaximo 15.00 sistemaTeste

testeTotalPassageirosT1 :: Int
testeTotalPassageirosT1 = totalPassageirosTransporte t1

testeMediaFeedbackR1 :: Double
testeMediaFeedbackR1 = mediaFeedbackRota r1

-- =========================================================================
-- TESTES FASE 2 -- =========================================================================
testeRotaMaisBarata :: Maybe Rota
testeRotaMaisBarata = rotaMaisBarata "Vila Real" "Porto" sistemaTeste

testeAdicionarPassageiroOk :: Either String SistemaTransportes
testeAdicionarPassageiroOk = adicionarPassageiroRota 101 (Passageiro 5 "Joao Costa" "joao@utad.pt") sistemaTeste

testeAdicionarPassageiroErro :: Either String SistemaTransportes
testeAdicionarPassageiroErro = adicionarPassageiroRota 101 (Passageiro 6 "Duplicado" "sofia@utad.pt") sistemaTeste
testeResumoSistema :: (Int, Int, Int, Double)
testeResumoSistema = resumoSistema sistemaTeste

testeMediaGeralFeedbacks :: Double
testeMediaGeralFeedbacks = mediaGeralFeedbacks sistemaTeste

-- =========================================================================
-- EXECUÇÃO AUTOMÁTICA DE TODOS OS TESTES
-- =========================================================================
correrTestes :: IO ()
correrTestes = do
  putStrLn "=== DEMONSTRACAO VIAJAPURE (FASE 1) ==="
  putStrLn $ "1. Rota passa por Porto? " ++ show testePassaPorPorto
  putStrLn $ "2. Pesquisa Vila Real -> Porto: " ++ show testePesquisaVilaRealPorto
  putStrLn $ "3. Filtrar Comboios: " ++ show testeFiltrarComboios
  putStrLn $ "4. Rotas ate 15 EUR: " ++ show testeRotasBaratas
  putStrLn $ "5. Total passageiros T1: " ++ show testeTotalPassageirosT1
  putStrLn $ "6. Media feedback R1: " ++ show testeMediaFeedbackR1
  putStrLn "\n=== DEMONSTRACAO VIAJAPURE (FASE 2) ==="
  putStrLn $ "7. Rota mais barata VR -> Porto (Maybe): " ++ show testeRotaMaisBarata
  putStrLn $ "8. Adicionar passageiro valido (Either): " ++ show testeAdicionarPassageiroOk
  putStrLn $ "9. Adicionar email duplicado (Either): " ++ show testeAdicionarPassageiroErro
  putStrLn $ "10. Resumo do sistema (Transp, Rotas, Pass, Receita): " ++ show testeResumoSistema
  putStrLn $ "11. Media geral de feedbacks: " ++ show testeMediaGeralFeedbacks
  putStrLn "\n=== FASE 3 ==="
  putStrLn "12. Modulo Parsing carregado com sucesso." 