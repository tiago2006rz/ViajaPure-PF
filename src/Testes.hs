module Testes where

import Model
import Domain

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

-- Exemplos de chamadas para validar todas as funções do Domain.hs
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

-- Função para demonstrar todos os testes de uma só vez na apresentação
correrTestes :: IO ()
correrTestes = do
    putStrLn "=== DEMONSTRACAO VIAJAPURE (FASE 1) ==="
    putStrLn ("1. Rota passa por Porto? " ++ show testePassaPorPorto)
    putStrLn ("2. Pesquisa Vila Real -> Porto: " ++ show testePesquisaVilaRealPorto)
    putStrLn ("3. Filtrar Comboios: " ++ show testeFiltrarComboios)
    putStrLn ("4. Rotas ate 15 EUR: " ++ show testeRotasBaratas)
    putStrLn ("5. Total passageiros T1: " ++ show testeTotalPassageirosT1)
    putStrLn ("6. Media feedback R1: " ++ show testeMediaFeedbackR1) 