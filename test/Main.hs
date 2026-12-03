module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)

import Stopwords (defaultStopwords, mergeStopwords)
import TextAnalyzer
    ( AnalysisConfig (..)
    , AnalysisReport (..)
    , SortOrder (..)
    , WordStat (..)
    , analyzeText
    , defaultConfig
    , tokenizeWords
    )

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO Bool
assertEqual label expected actual
    | expected == actual = do
        putStrLn $ "[PASS] " ++ label
        return True
    | otherwise = do
        putStrLn $ "[FAIL] " ++ label
        putStrLn $ "  Esperado: " ++ show expected
        putStrLn $ "  Obtido  : " ++ show actual
        return False

assertApprox :: String -> Double -> Double -> Double -> IO Bool
assertApprox label expected actual tol
    | abs (expected - actual) <= tol = do
        putStrLn $ "[PASS] " ++ label
        return True
    | otherwise = do
        putStrLn $ "[FAIL] " ++ label
        putStrLn $ "  Esperado: " ++ show expected ++ " (±" ++ show tol ++ ")"
        putStrLn $ "  Obtido  : " ++ show actual
        return False

main :: IO ()
main = do
    let pdfInput =
            "Programação funcional utiliza funções. Funções podem ser combinadas e funções podem ser reutilizadas."
        pdfReport = analyzeText defaultConfig pdfInput
        pdfCounts = Map.fromList [(wsWord s, wsCount s) | s <- repStats pdfReport]

    r1 <- assertEqual "PDF: contagem total de palavras (13)"
        13 (repRawWordCount pdfReport)

    r2 <- assertEqual "PDF: contagem de palavras únicas (9)"
        9 (repUniqueWordCount pdfReport)

    r3 <- assertEqual "PDF: frequências exatas do exemplo"
        (Map.fromList
            [ ("funções", 3)
            , ("podem", 2)
            , ("ser", 2)
            , ("combinadas", 1)
            , ("e", 1)
            , ("funcional", 1)
            , ("programação", 1)
            , ("reutilizadas", 1)
            , ("utiliza", 1)
            ])
        pdfCounts

    -- Stopwords ativadas no exemplo do PDF (remove "ser" e "e")
    let stopCfg = defaultConfig { cfgRemoveStopwords = True }
        stopReport = analyzeText stopCfg pdfInput

    r4 <- assertEqual "Stopwords: total considerado após remover 'ser' (2x) e 'e' (1x)"
        10 (repConsideredWordCount stopReport)

    r5 <- assertEqual "Stopwords: quantidade removida"
        3 (repRemovedStopwords stopReport)

    -- Ordenação alfabética
    let alphaCfg = defaultConfig { cfgSortOrder = ByAlphabetical }
        alphaReport = analyzeText alphaCfg pdfInput

    r6 <- assertEqual "Ordenação alfabética: lista de palavras ordenada"
        ["combinadas", "e", "funcional", "funções", "podem", "programação", "reutilizadas", "ser", "utiliza"]
        (map wsWord (repStats alphaReport))

    -- Top N
    let topCfg = defaultConfig { cfgTopN = Just 3 }
        topReport = analyzeText topCfg pdfInput

    r7 <- assertEqual "Top 3 por frequência"
        [("funções", 3), ("podem", 2), ("ser", 2)]
        [(wsWord s, wsCount s) | s <- repStats topReport]

    -- Frequência relativa: funções = 3 / 13
    r8 <- case repStats pdfReport of
        (funcoesStat : _) ->
            assertApprox "Frequência relativa de 'funções' (3/13)"
                (3.0 / 13.0) (wsRelativeFrequency funcoesStat) 1e-9
        [] ->
            assertEqual "Frequência relativa de 'funções' (lista não vazia)" True False

    -- Tratamento de maiúsculas, pontuação múltipla e espaços extras
    r9 <- assertEqual "Normalização de maiúsculas, acentos, pontuação e espaços"
        ["olá", "ação", "coração", "função", "olá"]
        (tokenizeWords "   OLÁ,   Ação!!   Coração...   FUNÇÃO?  olá; ")

    -- Stopwords personalizadas
    let customStops = mergeStopwords defaultStopwords ["Haskell", "FUNCIONAL"]
    r10 <- assertEqual "Stopwords personalizadas normalizadas"
        True (Set.member "haskell" customStops && Set.member "funcional" customStops)

    -- Texto vazio
    let emptyRep = analyzeText defaultConfig "   ... !!! \n\t "
    r11 <- assertEqual "Texto vazio / apenas pontuação"
        0 (repRawWordCount emptyRep)

    let allResults = [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11]
    if and allResults
        then do
            putStrLn $ "\nTodos os " ++ show (length allResults) ++ " testes passaram com sucesso!"
            exitSuccess
        else do
            putStrLn "\nAlguns testes falharam!"
            exitFailure
