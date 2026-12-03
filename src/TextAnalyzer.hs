{-|
Module      : TextAnalyzer
Description : Núcleo puramente funcional para análise de textos e frequência de palavras.

Este módulo concentra toda a lógica de processamento léxico e estatístico sem
efeitos colaterais (sem IO). Demonstra os seguintes conceitos de programação funcional:
  * Funções puras e imutabilidade
  * Funções anônimas (lambda)
  * Funções de ordem superior (parâmetros e retorno de funções)
  * Map, Filter e Fold (foldl')
  * Composição de funções (.)
  * Recursão estrutural (tokenização recursiva e merge sort recursivo)
  * List comprehensions
  * Avaliação preguiçosa (streaming sob demanda de tokens e seleção lazy com take)
-}
module TextAnalyzer
    ( SortOrder (..)
    , AnalysisConfig (..)
    , WordStat (..)
    , AnalysisReport (..)
    , defaultConfig
    , normalizeChar
    , normalizeText
    , tokenizeRec
    , tokenizeWords
    , streamWordsFromLines
    , makeWordPredicate
    , filterWords
    , countFrequencies
    , buildWordStats
    , buildComparator
    , mergeSortBy
    , takeTopRec
    , analyzeText
    , formatReport
    ) where

import Data.Char (isLetter, toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Text.Printf (printf)

import Stopwords (defaultStopwords)

-- | Critério de ordenação dos resultados da análise.
data SortOrder
    = ByFrequencyDesc  -- ^ Ordena por frequência decrescente (empate em ordem alfabética).
    | ByAlphabetical   -- ^ Ordena alfabeticamente de A a Z.
    deriving (Eq, Show)

-- | Configuração imutável da análise de texto.
data AnalysisConfig = AnalysisConfig
    { cfgRemoveStopwords :: Bool
    , cfgStopwords       :: Set String
    , cfgSortOrder       :: SortOrder
    , cfgTopN            :: Maybe Int
    }
    deriving (Eq, Show)

-- | Estatística individual de uma palavra.
data WordStat = WordStat
    { wsWord              :: String
    , wsCount             :: Int
    , wsRelativeFrequency :: Double  -- ^ Proporção no intervalo [0.0, 1.0].
    }
    deriving (Eq, Show)

-- | Relatório completo gerado de forma pura a partir de um texto e configuração.
data AnalysisReport = AnalysisReport
    { repRawWordCount        :: Int         -- ^ Total de palavras antes de remover stopwords.
    , repConsideredWordCount :: Int         -- ^ Total de palavras efetivamente analisadas.
    , repUniqueWordCount     :: Int         -- ^ Quantidade de palavras distintas consideradas.
    , repRemovedStopwords    :: Int         -- ^ Quantidade de ocorrências removidas como stopwords.
    , repStats               :: [WordStat]  -- ^ Lista ordenada (e limitada por Top N, se definido).
    }
    deriving (Eq, Show)

-- | Configuração padrão: sem remoção de stopwords, ordenado por frequência, todas as palavras.
defaultConfig :: AnalysisConfig
defaultConfig = AnalysisConfig
    { cfgRemoveStopwords = False
    , cfgStopwords       = defaultStopwords
    , cfgSortOrder       = ByFrequencyDesc
    , cfgTopN            = Nothing
    }

-- | [Conceito Funcional: Função Pura]
-- Converte letras para minúsculas e substitui pontuação/símbolos por espaço,
-- preservando letras acentuadas da língua portuguesa (via Data.Char.isLetter).
normalizeChar :: Char -> Char
normalizeChar c
    | isLetter c = toLower c
    | otherwise  = ' '

-- | [Conceito Funcional: Map e Função Anônima (Lambda)]
-- Aplica 'normalizeChar' a cada caractere do texto usando 'map' e lambda.
normalizeText :: String -> String
normalizeText = map (\c -> normalizeChar c)

-- | [Conceito Funcional: Recursão Estrutural e Função de Ordem Superior]
-- Extrai tokens de uma string recursivamente usando um predicado de pertinência.
-- Substitui laços imperativos (while/for) por recursão pura sobre listas.
tokenizeRec :: (Char -> Bool) -> String -> [String]
tokenizeRec _ [] = []
tokenizeRec isTokenChar str =
    case dropWhile (not . isTokenChar) str of
        [] -> []
        rest ->
            let (tok, remaining) = span isTokenChar rest
             in tok : tokenizeRec isTokenChar remaining

-- | [Conceito Funcional: Composição de Funções (.) e Filter]
-- Constrói o extrator de palavras compondo normalização, tokenização recursiva
-- e filtragem de tokens vazios.
tokenizeWords :: String -> [String]
tokenizeWords = filter (not . null) . tokenizeRec isLetter . normalizeText

-- | [Conceito Funcional: Avaliação Preguiçosa (Lazy Evaluation) e Composição]
-- Processa uma lista potencialmente grande de linhas sob demanda: cada linha
-- só é normalizada e tokenizada quando o consumidor demanda o próximo token.
streamWordsFromLines :: [String] -> [String]
streamWordsFromLines = concatMap tokenizeWords

-- | [Conceito Funcional: Função de Ordem Superior (Retorno de Função) e Lambda]
-- Constrói e retorna uma função predicado que decide se uma palavra deve ser
-- mantida na análise de acordo com a configuração de remoção de stopwords.
makeWordPredicate :: Bool -> Set String -> (String -> Bool)
makeWordPredicate False _       = \_ -> True
makeWordPredicate True stopSet  = \word -> not (Set.member word stopSet)

-- | [Conceito Funcional: Filter e Função de Ordem Superior]
-- Seleciona apenas as palavras que satisfazem o predicado fornecido.
filterWords :: (String -> Bool) -> [String] -> [String]
filterWords = filter

-- | [Conceito Funcional: Fold (foldl') e Função Anônima (Lambda)]
-- Reduz a lista de palavras a um mapa imutável de frequências (palavra -> contagem),
-- acumulando as ocorrências sem mutação de estado.
countFrequencies :: [String] -> Map String Int
countFrequencies = foldl' (\acc word -> Map.insertWith (+) word 1 acc) Map.empty

-- | [Conceito Funcional: List Comprehension]
-- Calcula a frequência absoluta e relativa de cada palavra em relação ao total
-- de palavras consideradas na análise.
buildWordStats :: Int -> Map String Int -> [WordStat]
buildWordStats totalWords freqMap
    | totalWords <= 0 = []
    | otherwise =
        [ WordStat
            { wsWord = word
            , wsCount = count
            , wsRelativeFrequency = fromIntegral count / fromIntegral totalWords
            }
        | (word, count) <- Map.toList freqMap
        ]

-- | [Conceito Funcional: Função de Ordem Superior (Retorno de Função) e Lambda]
-- Retorna uma função de comparação ('Ordering') conforme o critério escolhido.
buildComparator :: SortOrder -> (WordStat -> WordStat -> Ordering)
buildComparator ByAlphabetical =
    \a b -> compare (wsWord a) (wsWord b)
buildComparator ByFrequencyDesc =
    \a b ->
        case compare (wsCount b) (wsCount a) of
            EQ  -> compare (wsWord a) (wsWord b)
            ord -> ord

-- | [Conceito Funcional: Recursão e Função de Ordem Superior]
-- Ordena uma lista utilizando Merge Sort puramente funcional e recursivo,
-- parametrizado pela função comparadora 'cmp'.
mergeSortBy :: (a -> a -> Ordering) -> [a] -> [a]
mergeSortBy _ []  = []
mergeSortBy _ [x] = [x]
mergeSortBy cmp xs =
    let half = length xs `div` 2
        (left, right) = splitAt half xs
     in merge cmp (mergeSortBy cmp left) (mergeSortBy cmp right)
  where
    merge _ [] ys = ys
    merge _ xs' [] = xs'
    merge c (x : xs') (y : ys') =
        case c x y of
            GT -> y : merge c (x : xs') ys'
            _  -> x : merge c xs' (y : ys')

-- | [Conceito Funcional: Recursão e Avaliação Preguiçosa]
-- Seleciona recursivamente os primeiros N elementos de uma lista (Top N).
takeTopRec :: Int -> [a] -> [a]
takeTopRec n _ | n <= 0 = []
takeTopRec _ []         = []
takeTopRec n (x : xs)   = x : takeTopRec (n - 1) xs

-- | [Conceito Funcional: Composição de Funções e Pipeline Puro]
-- Executa todo o pipeline de análise de texto de forma pura e determinística:
--   1. Tokeniza e normaliza o texto (via linhas lazy)
--   2. Filtra stopwords se configurado
--   3. Conta ocorrências via foldl'
--   4. Constrói estatísticas com frequência relativa
--   5. Ordena usando mergeSortBy com comparador de ordem superior
--   6. Aplica seleção Top N sob demanda
analyzeText :: AnalysisConfig -> String -> AnalysisReport
analyzeText cfg inputText =
    let rawWords        = streamWordsFromLines (lines inputText)
        rawCount        = length rawWords
        predicate       = makeWordPredicate (cfgRemoveStopwords cfg) (cfgStopwords cfg)
        consideredWords = filterWords predicate rawWords
        consideredCount = length consideredWords
        freqMap         = countFrequencies consideredWords
        uniqueCount     = Map.size freqMap
        comparator      = buildComparator (cfgSortOrder cfg)
        orderedStats    = (mergeSortBy comparator . buildWordStats consideredCount) freqMap
        selectedStats   = case cfgTopN cfg of
            Nothing -> orderedStats
            Just n  -> takeTopRec n orderedStats
     in AnalysisReport
            { repRawWordCount = rawCount
            , repConsideredWordCount = consideredCount
            , repUniqueWordCount = uniqueCount
            , repRemovedStopwords = rawCount - consideredCount
            , repStats = selectedStats
            }

-- | [Conceito Funcional: Map, Fold (foldl') e Composição]
-- Formata o relatório de análise como texto tabular legível para exibição no terminal.
formatReport :: AnalysisConfig -> AnalysisReport -> String
formatReport cfg rep = unlines $ header ++ body ++ footer
  where
    sortLabel = case cfgSortOrder cfg of
        ByFrequencyDesc -> "Frequência (decrescente)"
        ByAlphabetical  -> "Alfabética (A-Z)"

    stopLabel = if cfgRemoveStopwords cfg then "Ativada" else "Desativada"

    topLabel = case cfgTopN cfg of
        Nothing -> "Todas"
        Just n  -> "Top " ++ show n

    header =
        [ "======================================================================"
        , "                      RESULTADO DA ANÁLISE DE TEXTO"
        , "======================================================================"
        , "Total de palavras no texto       : " ++ show (repRawWordCount rep)
        , "Palavras consideradas na análise : " ++ show (repConsideredWordCount rep)
        , "Stopwords removidas              : " ++ show (repRemovedStopwords rep)
        , "Palavras únicas consideradas     : " ++ show (repUniqueWordCount rep)
        , "Remoção de stopwords             : " ++ stopLabel
        , "Ordenação                        : " ++ sortLabel
        , "Limite de exibição               : " ++ topLabel
        , "----------------------------------------------------------------------"
        ]

    -- [Conceito Funcional: Fold para calcular largura dinâmica da coluna]
    maxWordLen = foldl' (\acc st -> max acc (length (wsWord st))) 12 (repStats rep)

    tableHeader =
        [ printf ("%-4s  %-" ++ show maxWordLen ++ "s  %10s  %14s")
            "Pos" "Palavra" "Frequência" "Freq. Relativa"
        , replicate (4 + 2 + maxWordLen + 2 + 10 + 2 + 14) '-'
        ]

    -- [Conceito Funcional: Map com Função Anônima sobre pares (índice, estatística)]
    formatRows =
        map
            (\(idx, st) ->
                printf
                    ("%-4d  %-" ++ show maxWordLen ++ "s  %10d  %13.2f%%")
                    idx
                    (wsWord st)
                    (wsCount st)
                    (wsRelativeFrequency st * 100.0)
            )
            (zip [1 :: Int ..] (repStats rep))

    body
        | null (repStats rep) = ["Nenhuma palavra encontrada após os filtros aplicados."]
        | otherwise           = tableHeader ++ formatRows

    footer =
        [ "======================================================================" ]
