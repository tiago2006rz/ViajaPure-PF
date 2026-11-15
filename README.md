# ViajaPure — Sistema de Gestão e Planeamento de Viagens

Projeto semestral da unidade curricular de **Programação Funcional** (Licenciatura em Engenharia Informática — UTAD).

## Sobre o Projeto
O **ViajaPure** é uma aplicação desenvolvida em Haskell para a gestão e planeamento de viagens em transportes públicos (autocarros e comboios). O sistema permite modelar rotas, passageiros e avaliações (*feedbacks*), oferecendo operações funcionais puras para pesquisar ligações entre cidades, filtrar transportes e tarifas, contabilizar passageiros e calcular médias de satisfação.

## Equipa
* Sofia Gomes — `al2024157343`
* Tiago Rodrigues — `al2024157357`
* Pedro Martins — `al81103`

## Estrutura do Projeto (Fase 1)
* `src/Model.hs`: Definição dos tipos algébricos (`data`), sinónimos (`type`) e registos (`records`) do domínio.
* `src/Domain.hs`: Núcleo funcional com funções puras e algoritmos recursivos de pesquisa, filtragem e cálculo.
* `src/Testes.hs`: Conjunto de dados fictícios para demonstração e validação das funções.

## Como Compilar e Testar
1. Abrir o terminal na raiz do projeto.
2. Iniciar o interpretador GHCi carregando os módulos:
   ```bash
   ghci -isrc src/Testes.hs
   ```  