module Main where

import Control.Exception (IOException, try)
import Data.List (intercalate)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)
import Text.Printf (printf)

import Model
import Domain
import Parsing

-- Caminhos dos ficheiros de dados
ficheiroViagens :: FilePath
ficheiroViagens = "data/viagens.csv"

ficheiroHistorico :: FilePath
ficheiroHistorico = "data/historico.csv"

ficheiroFeedbacks :: FilePath
ficheiroFeedbacks = "data/feedbacks.csv"

ficheiroRelatorio :: FilePath
ficheiroRelatorio = "relatorio_resumo.txt"

-- =========================================================================
-- FUNÇÃO PRINCIPAL (Ponto de entrada IO)
-- =========================================================================

main :: IO ()
main = do
  putStrLn "========================================"
  putStrLn "        Bem-vindo ao ViajaPure-PF       "
  putStrLn "========================================"
  resultado <- carregarSistemaCSV
  case resultado of
    Left erro -> do
      putStrLn ("Erro ao carregar dados: " ++ erro)
      putStrLn "A iniciar com sistema vazio."
      loopMenu []
    Right sistema -> do
      putStrLn "Dados carregados com sucesso!"
      loopMenu sistema

-- =========================================================================
-- LEITURA E GRAVAÇÃO DE FICHEIROS (Camada IO)
-- =========================================================================

lerLinhasSemCabecalho :: FilePath -> IO (Either String [String])
lerLinhasSemCabecalho caminho = do
  resultado <- try (readFile caminho) :: IO (Either IOException String)
  case resultado of
    Left ex -> return (Left ("Nao foi possivel ler " ++ caminho ++ ": " ++ show ex))
    Right conteudo ->
      let linhasNaoVazias = filter (not . null) (lines conteudo)
      in case linhasNaoVazias of
           []     -> return (Right [])
           (_:ls) -> return (Right ls)

parseListaSegura :: String -> (String -> Either String a) -> [String] -> Either String [a]
parseListaSegura nomeFicheiro parser linhas =
  mapM (\(num, l) -> case parser l of
    Left err -> Left (nomeFicheiro ++ " (linha " ++ show num ++ "): " ++ err)
    Right v  -> Right v) (zip ([2..] :: [Int]) linhas)

carregarSistemaCSV :: IO (Either String SistemaTransportes)
carregarSistemaCSV = do
  eViagens <- lerLinhasSemCabecalho ficheiroViagens
  eHist    <- lerLinhasSemCabecalho ficheiroHistorico
  eFeeds   <- lerLinhasSemCabecalho ficheiroFeedbacks
  return $ do
    lViagens <- eViagens
    lHist    <- eHist
    lFeeds   <- eFeeds
    viagens  <- parseListaSegura ficheiroViagens parseViagem lViagens
    hist     <- parseListaSegura ficheiroHistorico parseHistorico lHist
    feeds    <- parseListaSegura ficheiroFeedbacks parseFeedback lFeeds
    Right (carregarSistemaDeLinhas viagens hist feeds)

guardarSistemaCSV :: SistemaTransportes -> IO (Either String ())
guardarSistemaCSV sistema = do
  let cabViagens   = "idTransporte,nomeVeiculo,tipo,idRota,cidades,horario,preco"
      cabHistorico = "idRota,idPassageiro,nome,email"
      cabFeedbacks = "idRota,autorFeedback,nota,comentario"

      linhasV = [ formatarViagem (RegistoViagem (idTransporte t) (nomeVeiculo t) (tipo t) (idRota r) (cidades r) (horario r) (preco r))
                | t <- sistema, r <- rotas t ]
      linhasH = [ formatarHistorico (RegistoHistorico (idRota r) p)
                | t <- sistema, r <- rotas t, p <- passageiros r ]
      linhasF = [ formatarFeedback (RegistoFeedback (idRota r) f)
                | t <- sistema, r <- rotas t, f <- feedbacks r ]

      txtV = unlines (cabViagens : linhasV)
      txtH = unlines (cabHistorico : linhasH)
      txtF = unlines (cabFeedbacks : linhasF)

  res <- try $ do
    writeFile ficheiroViagens txtV
    writeFile ficheiroHistorico txtH
    writeFile ficheiroFeedbacks txtF
  case (res :: Either IOException ()) of
    Left ex  -> return (Left ("Erro ao guardar ficheiros CSV: " ++ show ex))
    Right () -> return (Right ())

exportarRelatorio :: SistemaTransportes -> IO ()
exportarRelatorio sistema = do
  let (nTrans, nRotas, nPass, receita) = resumoSistema sistema
      media = mediaGeralFeedbacks sistema
      conteudo = unlines
        [ "========================================"
        , "    RELATORIO RESUMO - ViajaPure-PF     "
        , "========================================"
        , "Total de Transportes : " ++ show nTrans
        , "Total de Rotas       : " ++ show nRotas
        , "Total de Passageiros : " ++ show nPass
        , printf "Receita Total        : %.2f EUR" receita
        , printf "Media Geral Feedback : %.2f / 5.00" media
        , "========================================"
        ]
  res <- try (writeFile ficheiroRelatorio conteudo) :: IO (Either IOException ())
  case res of
    Left ex  -> putStrLn ("Erro ao exportar relatorio: " ++ show ex)
    Right () -> putStrLn ("Relatorio exportado para " ++ ficheiroRelatorio)

-- =========================================================================
-- MENU INTERATIVO (CLI)
-- =========================================================================

pedirInput :: String -> IO String
pedirInput prompt = do
  putStr prompt
  hFlush stdout
  linha <- getLine
  return (reverse . dropWhile (`elem` " \t\r") . reverse . dropWhile (`elem` " \t\r") $ linha) 

loopMenu :: SistemaTransportes -> IO ()
loopMenu sistema = do
  putStrLn "\n--- MENU PRINCIPAL ---"
  putStrLn "1. Listar todas as rotas"
  putStrLn "2. Pesquisar rotas (origem -> destino)"
  putStrLn "3. Filtrar transportes por tipo"
  putStrLn "4. Efetuar reserva (adicionar passageiro)"
  putStrLn "5. Submeter feedback a uma rota"
  putStrLn "6. Consultar estatisticas e resumo"
  putStrLn "7. Exportar relatorio para .txt"
  putStrLn "0. Guardar e sair"
  opcao <- pedirInput "Escolha uma opcao: "
  case opcao of
    "1" -> listarRotas sistema >> loopMenu sistema
    "2" -> menuPesquisarRotas sistema >> loopMenu sistema
    "3" -> menuFiltrarTipo sistema >> loopMenu sistema
    "4" -> do
      novoSistema <- menuReserva sistema
      loopMenu novoSistema
    "5" -> do
      novoSistema <- menuFeedback sistema
      loopMenu novoSistema
    "6" -> mostrarEstatisticas sistema >> loopMenu sistema
    "7" -> exportarRelatorio sistema >> loopMenu sistema
    "0" -> do
      res <- guardarSistemaCSV sistema
      case res of
        Left err -> putStrLn ("Aviso: " ++ err)
        Right () -> putStrLn "Alteracoes guardadas nos ficheiros CSV."
      putStrLn "Ate breve!"
    _ -> do
      putStrLn "Opcao invalida. Tente novamente."
      loopMenu sistema

-- =========================================================================
-- AÇÕES DO MENU
-- =========================================================================

mostrarRota :: Rota -> IO ()
mostrarRota r = do
  putStrLn $ "  [ID " ++ show (idRota r) ++ "] "
          ++ intercalate " -> " (cidades r)
          ++ " | Horario: " ++ horario r
          ++ printf " | Preco: %.2f EUR" (preco r)
          ++ " | Passageiros: " ++ show (totalPassageirosRota r)
          ++ printf " | Media Feedback: %.1f" (mediaFeedbackRota r)

listarRotas :: SistemaTransportes -> IO ()
listarRotas [] = putStrLn "Nenhuma viagem disponivel no sistema."
listarRotas sistema = mapM_ mostrarTransporte sistema
  where
    mostrarTransporte t = do
      putStrLn $ "\n" ++ show (tipo t) ++ " - " ++ nomeVeiculo t ++ " (ID " ++ show (idTransporte t) ++ ")"
      mapM_ mostrarRota (rotas t)

menuPesquisarRotas :: SistemaTransportes -> IO ()
menuPesquisarRotas sistema = do
  origem  <- pedirInput "Cidade de origem: "
  destino <- pedirInput "Cidade de destino: "
  let encontradas = pesquisarRotas origem destino sistema
  if null encontradas
    then putStrLn "Nenhuma rota encontrada para esse percurso."
    else do
      putStrLn "\nRotas encontradas:"
      mapM_ mostrarRota encontradas
      case rotaMaisBarata origem destino sistema of
        Nothing -> return ()
        Just rb -> putStrLn $ "Opcao mais barata: ID " ++ show (idRota rb) ++ printf " (%.2f EUR)" (preco rb)

menuFiltrarTipo :: SistemaTransportes -> IO ()
menuFiltrarTipo sistema = do
  tipoStr <- pedirInput "Tipo (Comboio / Autocarro / Voo): "
  case parseTipoTransporte tipoStr of
    Left err -> putStrLn err
    Right t  -> listarRotas (filtrarPorTipoTransporte t sistema)

menuReserva :: SistemaTransportes -> IO SistemaTransportes
menuReserva sistema = do
  idRStr <- pedirInput "ID da rota para reserva: "
  idPStr <- pedirInput "ID do passageiro: "
  nomeP  <- pedirInput "Nome do passageiro: "
  emailP <- pedirInput "Email do passageiro: "
  case (readMaybe idRStr, readMaybe idPStr) of
    (Just idR, Just idP) ->
      case adicionarPassageiroRota idR (Passageiro idP nomeP emailP) sistema of
        Left err -> putStrLn err >> return sistema
        Right novoS -> putStrLn "Reserva efetuada com sucesso!" >> return novoS
    _ -> putStrLn "Erro: IDs devem ser numeros inteiros." >> return sistema

menuFeedback :: SistemaTransportes -> IO SistemaTransportes
menuFeedback sistema = do
  idRStr  <- pedirInput "ID da rota a avaliar: "
  autor   <- pedirInput "Seu nome: "
  notaStr <- pedirInput "Nota (1 a 5): "
  coment  <- pedirInput "Comentario: "
  case (readMaybe idRStr, readMaybe notaStr) of
    (Just idR, Just n) ->
      case adicionarFeedbackRota idR (Feedback autor n coment) sistema of
        Left err -> putStrLn err >> return sistema
        Right novoS -> putStrLn "Feedback registado com sucesso!" >> return novoS
    _ -> putStrLn "Erro: ID da rota e nota devem ser numeros inteiros." >> return sistema

mostrarEstatisticas :: SistemaTransportes -> IO ()
mostrarEstatisticas sistema = do
  let (nTrans, nRotas, nPass, receita) = resumoSistema sistema
      media = mediaGeralFeedbacks sistema
  putStrLn "\n--- ESTATISTICAS DO SISTEMA ---"
  putStrLn $ "Total de Transportes : " ++ show nTrans
  putStrLn $ "Total de Rotas       : " ++ show nRotas
  putStrLn $ "Total de Passageiros : " ++ show nPass
  putStrLn $ printf "Receita Total        : %.2f EUR" receita
  putStrLn $ printf "Media Geral Feedback : %.2f / 5.00" media 