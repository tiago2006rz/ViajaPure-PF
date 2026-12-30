# ViajaPure — Sistema de Gestão e Planeamento de Viagens

Projeto semestral da unidade curricular de **Programação Funcional** (Licenciatura em Engenharia Informática — UTAD).

## Sobre o Projeto

O **ViajaPure** é uma aplicação desenvolvida em Haskell para a gestão e planeamento de viagens em transportes públicos (autocarros e comboios). O sistema permite modelar rotas, passageiros e avaliações (*feedbacks*), oferecendo operações funcionais puras para pesquisar ligações entre cidades, filtrar transportes e tarifas, atualizar registos de forma imutável e calcular estatísticas globais.

## Equipa

* Sofia Gomes — `al2024157343`
* Tiago Rodrigues — `al2024157357`
* Pedro Martins — `al81103`

## Estrutura do Projeto (Fases 1, 2 e 3)

* `src/Model.hs` : Definição dos tipos algébricos (`data`), sinónimos (`type`) e registos (`records`) do domínio.
* `src/Domain.hs` : Núcleo funcional com funções puras, pipelines com funções de ordem superior (`map`, `filter`, `concatMap`, `foldr`, `foldl`) e composição (`.`), pesquisas seguras com `Maybe` e atualizações validadas com `Either`.
* `src/Testes.hs` : Conjunto de dados de exemplo e bateria automatizada de 12 testes (`correrTestes`) para validação das funcionalidades das Fases 1,2 e 3. 
* `src/Parsing.hs` : Leitura e escrita dos ficheiros CSV.
* `app/Main.hs` : Camada de `IO` e menu interativo CLI.
* `data/` (`viagens.csv`, `historico.csv`, `feedbacks.csv`) : Ficheiros de dados iniciais do sistema.


## Como Compilar e Testar

1. Abrir o terminal na pasta raiz do projeto (`ViajaPure-PF`).

2. Verificar a compilação de todos os módulos sem avisos:
   ```bash
   ghc -Wall -isrc -fno-code src/Testes.hs
   ```

3. Executar os testes automáticos:
   ```bash
   ghci -isrc src/Testes.hs -e "correrTestes" 
   ```

4. Compilar e executar a aplicação principal:
   ```bash
   ghc -Wall -isrc app/Main.hs -o viaja-pure
   ./viaja-pure
   ```
