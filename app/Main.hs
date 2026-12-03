{-|
Module      : Main
Description : Interface de linha de comando (interativa e em lote) para o Analisador de Textos.

Separa claramente os efeitos colaterais de entrada/saída (IO) do núcleo
puramente funcional definido em 'TextAnalyzer' e 'Stopwords'.
-}
module Main (main) where

import Control.Exception (IOException, catch)
import Data.Char (isSpace, toUpper)
import qualified Data.Set as Set
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.IO
    ( BufferMode (NoBuffering)
    , IOMode (ReadMode)
    , hFlush
    , hGetContents'
    , hSetBuffering
    , hSetEncoding
    , openFile
    , stderr
    , stdin
    , stdout
    , utf8
    )
import Text.Read (readMaybe)

import Stopwords (defaultStopwords, mergeStopwords)
import TextAnalyzer
    ( AnalysisConfig (..)
    , SortOrder (..)
    , analyzeText
    , defaultConfig
    , formatReport
    )

-- | Estado imutável da sessão interativa.
data AppState = AppState
    { stTextSource :: Maybe String
    , stSourceName :: String
    , stConfig     :: AnalysisConfig
    }

initialState :: AppState
initialState = AppState
    { stTextSource = Nothing
    , stSourceName = "(nenhum texto carregado)"
    , stConfig     = defaultConfig
    }

pdfExampleText :: String
pdfExampleText =
    "Programação funcional utiliza funções. Funções podem ser combinadas e funções podem ser reutilizadas."

main :: IO ()
main = do
    hSetEncoding stdin utf8
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    hSetBuffering stdout NoBuffering
    args <- getArgs
    if null args
        then appLoop initialState
        else runCliArgs args

-- | Interpretação recursiva de argumentos de linha de comando (modo lote).
runCliArgs :: [String] -> IO ()
runCliArgs args =
    case parseArgs args (defaultConfig, Nothing, Nothing, False) of
        Left errMsg -> do
            putStrLn $ "Erro: " ++ errMsg
            printUsage
        Right (_, _, _, True) -> printUsage
        Right (cfg, Just txt, _, False) ->
            putStr (formatReport cfg (analyzeText cfg txt))
        Right (cfg, Nothing, Just path, False) -> do
            res <- readUtf8FileSafe path
            case res of
                Left err -> putStrLn $ "Erro ao ler arquivo: " ++ err
                Right content -> putStr (formatReport cfg (analyzeText cfg content))
        Right (_, Nothing, Nothing, False) -> do
            putStrLn "Informe --text \"...\" ou --file <caminho>, ou execute sem argumentos para o menu interativo."
            printUsage

type ParsedFlags = (AnalysisConfig, Maybe String, Maybe FilePath, Bool)

parseArgs :: [String] -> ParsedFlags -> Either String ParsedFlags
parseArgs [] acc = Right acc
parseArgs ("--help" : rest) (cfg, txt, fp, _) =
    parseArgs rest (cfg, txt, fp, True)
parseArgs ("-h" : rest) (cfg, txt, fp, _) =
    parseArgs rest (cfg, txt, fp, True)
parseArgs ("--stopwords" : rest) (cfg, txt, fp, h) =
    parseArgs rest (cfg { cfgRemoveStopwords = True }, txt, fp, h)
parseArgs ("-s" : rest) (cfg, txt, fp, h) =
    parseArgs rest (cfg { cfgRemoveStopwords = True }, txt, fp, h)
parseArgs ("--text" : val : rest) (cfg, _, fp, h) =
    parseArgs rest (cfg, Just val, fp, h)
parseArgs ("-t" : val : rest) (cfg, _, fp, h) =
    parseArgs rest (cfg, Just val, fp, h)
parseArgs ("--file" : val : rest) (cfg, txt, _, h) =
    parseArgs rest (cfg, txt, Just val, h)
parseArgs ("-f" : val : rest) (cfg, txt, _, h) =
    parseArgs rest (cfg, txt, Just val, h)
parseArgs ("--sort" : "freq" : rest) (cfg, txt, fp, h) =
    parseArgs rest (cfg { cfgSortOrder = ByFrequencyDesc }, txt, fp, h)
parseArgs ("--sort" : "alpha" : rest) (cfg, txt, fp, h) =
    parseArgs rest (cfg { cfgSortOrder = ByAlphabetical }, txt, fp, h)
parseArgs ("--sort" : other : _) _ =
    Left $ "Critério de ordenação inválido: " ++ other ++ " (use 'freq' ou 'alpha')."
parseArgs ("--top" : val : rest) (cfg, txt, fp, h) =
    case readMaybe val :: Maybe Int of
        Just n | n > 0 -> parseArgs rest (cfg { cfgTopN = Just n }, txt, fp, h)
        _              -> Left $ "Valor inválido para --top: " ++ val ++ " (informe inteiro > 0)."
parseArgs ("-n" : val : rest) acc = parseArgs ("--top" : val : rest) acc
parseArgs (unknown : _) _ =
    Left $ "Opção desconhecida ou incompleta: " ++ unknown

printUsage :: IO ()
printUsage = putStrLn $ unlines
    [ ""
    , "Uso:"
    , "  anatext                         Inicia o menu interativo"
    , "  anatext [OPÇÕES]                Executa em modo linha de comando"
    , ""
    , "Opções:"
    , "  -t, --text \"TEXTO\"              Texto a ser analisado diretamente"
    , "  -f, --file CAMINHO              Caminho de arquivo de texto UTF-8"
    , "  -s, --stopwords                 Ativa remoção de stopwords em português"
    , "      --sort freq|alpha           Ordenação por frequência (padrão) ou alfabética"
    , "  -n, --top N                     Exibe apenas as N palavras mais frequentes/primeiras"
    , "  -h, --help                      Mostra esta ajuda"
    ]

-- | [Conceito Funcional: Recursão em Fluxo de Estado Imutável]
-- Loop principal interativo: em vez de mutar variáveis globais, passa uma nova
-- cópia atualizada de 'AppState' para a próxima chamada recursiva.
appLoop :: AppState -> IO ()
appLoop st = do
    printMenu st
    choice <- promptLine "Escolha uma opção: "
    case trim choice of
        "1" -> do
            txt <- readMultilineText
            if null (trim txt)
                then do
                    putStrLn "\n[Aviso] Nenhum texto foi informado. Estado anterior mantido.\n"
                    appLoop st
                else do
                    putStrLn "\nTexto carregado com sucesso!\n"
                    appLoop st { stTextSource = Just txt, stSourceName = "Texto digitado pelo usuário" }

        "2" -> do
            path <- promptLine "Informe o caminho do arquivo: "
            res <- readUtf8FileSafe (trim path)
            case res of
                Left err -> do
                    putStrLn $ "\n[Erro] " ++ err ++ "\n"
                    appLoop st
                Right content -> do
                    putStrLn $ "\nArquivo \"" ++ trim path ++ "\" carregado com sucesso!\n"
                    appLoop st { stTextSource = Just content, stSourceName = "Arquivo: " ++ trim path }

        "3" -> do
            let cfg = stConfig st
                newCfg = cfg { cfgRemoveStopwords = not (cfgRemoveStopwords cfg) }
            putStrLn $ "\nRemoção de stopwords agora está: "
                ++ (if cfgRemoveStopwords newCfg then "ATIVADA" else "DESATIVADA") ++ "\n"
            appLoop st { stConfig = newCfg }

        "4" -> do
            let cfg = stConfig st
                newOrder = case cfgSortOrder cfg of
                    ByFrequencyDesc -> ByAlphabetical
                    ByAlphabetical  -> ByFrequencyDesc
                newCfg = cfg { cfgSortOrder = newOrder }
            putStrLn $ "\nOrdenação alterada para: " ++ sortLabel newOrder ++ "\n"
            appLoop st { stConfig = newCfg }

        "5" -> do
            rawN <- promptLine "Quantas palavras deseja visualizar? (0 ou Enter para exibir todas): "
            let cfg = stConfig st
            case trim rawN of
                "" -> do
                    putStrLn "\nExibição definida para TODAS as palavras.\n"
                    appLoop st { stConfig = cfg { cfgTopN = Nothing } }
                "0" -> do
                    putStrLn "\nExibição definida para TODAS as palavras.\n"
                    appLoop st { stConfig = cfg { cfgTopN = Nothing } }
                s -> case readMaybe s :: Maybe Int of
                    Just n | n > 0 -> do
                        putStrLn $ "\nLimite definido para Top " ++ show n ++ " palavras.\n"
                        appLoop st { stConfig = cfg { cfgTopN = Just n } }
                    _ -> do
                        putStrLn "\n[Erro] Valor inválido. Informe um número inteiro positivo.\n"
                        appLoop st

        "6" -> do
            newCfg <- manageStopwordsMenu (stConfig st)
            appLoop st { stConfig = newCfg }

        "7" -> do
            case stTextSource st of
                Nothing ->
                    putStrLn "\n[Aviso] Carregue ou digite um texto primeiro (opções 1, 2 ou 8).\n"
                Just txt ->
                    putStrLn $ "\n" ++ formatReport (stConfig st) (analyzeText (stConfig st) txt)
            appLoop st

        "8" -> do
            let newSt = st
                    { stTextSource = Just pdfExampleText
                    , stSourceName = "Exemplo do enunciado (PDF)"
                    }
            putStrLn $ "\nTexto carregado:\n\"" ++ pdfExampleText ++ "\"\n"
            putStrLn $ formatReport (stConfig newSt) (analyzeText (stConfig newSt) pdfExampleText)
            appLoop newSt

        "0" -> putStrLn "Encerrando o Analisador de Textos. Até logo!"

        _ -> do
            putStrLn "\n[Aviso] Opção inválida. Tente novamente.\n"
            appLoop st

manageStopwordsMenu :: AnalysisConfig -> IO AnalysisConfig
manageStopwordsMenu cfg = do
    putStrLn $ "\n--- Stopwords (" ++ show (Set.size (cfgStopwords cfg)) ++ " palavras cadastradas) ---"
    putStrLn "1. Adicionar palavras personalizadas (separadas por espaço ou vírgula)"
    putStrLn "2. Restaurar lista padrão de stopwords em português"
    putStrLn "0. Voltar"
    opt <- promptLine "Escolha: "
    case trim opt of
        "1" -> do
            raw <- promptLine "Digite as palavras a ignorar: "
            let extras = words (map (\c -> if c == ',' then ' ' else c) raw)
                updated = mergeStopwords (cfgStopwords cfg) extras
            putStrLn $ "Adicionadas! Total atual: " ++ show (Set.size updated) ++ " stopwords.\n"
            return cfg { cfgStopwords = updated }
        "2" -> do
            putStrLn "Lista padrão restaurada.\n"
            return cfg { cfgStopwords = defaultStopwords }
        _ -> return cfg

printMenu :: AppState -> IO ()
printMenu st = do
    let cfg = stConfig st
        stopTxt = if cfgRemoveStopwords cfg then "ATIVADA" else "DESATIVADA"
        topTxt = case cfgTopN cfg of
            Nothing -> "Todas"
            Just n  -> "Top " ++ show n
    putStrLn "======================================================================"
    putStrLn "        ANATEXT - Analisador de Textos e Frequência de Palavras"
    putStrLn "======================================================================"
    putStrLn $ "Fonte atual : " ++ stSourceName st
    putStrLn $ "Configuração: Stopwords = " ++ stopTxt
        ++ " | Ordenação = " ++ sortLabel (cfgSortOrder cfg)
        ++ " | Exibição = " ++ topTxt
    putStrLn "----------------------------------------------------------------------"
    putStrLn "1. Informar texto diretamente"
    putStrLn "2. Carregar texto de um arquivo"
    putStrLn "3. Alternar remoção de stopwords"
    putStrLn "4. Alternar ordenação (Frequência / Alfabética)"
    putStrLn "5. Definir quantidade de palavras mais frequentes (Top N)"
    putStrLn "6. Gerenciar stopwords personalizadas"
    putStrLn "7. Executar análise e exibir resultados"
    putStrLn "8. Carregar e analisar exemplo do enunciado (PDF)"
    putStrLn "0. Sair"
    putStrLn "----------------------------------------------------------------------"

sortLabel :: SortOrder -> String
sortLabel ByFrequencyDesc = "Frequência decrescente"
sortLabel ByAlphabetical  = "Alfabética (A-Z)"

promptLine :: String -> IO String
promptLine label = do
    putStr label
    hFlush stdout
    getLine

readMultilineText :: IO String
readMultilineText = do
    putStrLn "Digite ou cole o texto abaixo."
    putStrLn "(Para finalizar, digite uma linha contendo apenas FIM):"
    go []
  where
    go acc = do
        line <- getLine
        if map toUpper (trim line) == "FIM"
            then return (unlines (reverse acc))
            else go (line : acc)

readUtf8FileSafe :: FilePath -> IO (Either String String)
readUtf8FileSafe path = do
    exists <- doesFileExist path
    if not exists
        then return $ Left ("Arquivo não encontrado: " ++ path)
        else
            (do
                handle <- openFile path ReadMode
                hSetEncoding handle utf8
                content <- hGetContents' handle
                return (Right content)
            ) `catch` (\e -> return $ Left (show (e :: IOException)))

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse
