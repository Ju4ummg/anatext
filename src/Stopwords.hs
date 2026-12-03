{-|
Module      : Stopwords
Description : Conjunto imutável de palavras comuns (stopwords) da língua portuguesa.

Fornece conjuntos imutáveis de artigos, preposições, conjunções e pronomes comuns
em português, além de funções puras para combinação com stopwords personalizadas.
-}
module Stopwords
    ( defaultStopwords
    , mergeStopwords
    , isStopword
    ) where

import Data.Char (toLower)
import Data.Set (Set)
import qualified Data.Set as Set

-- | [Conceito Funcional: Imutabilidade e Estruturas de Dados Persistentes]
-- Conjunto imutável padrão de stopwords em português (artigos, preposições,
-- conjunções e palavras funcionais de alta frequência).
defaultStopwords :: Set String
defaultStopwords = Set.fromList $ artigos ++ preposicoes ++ conjuncoes ++ pronomesEOutros
  where
    artigos =
        [ "o", "a", "os", "as"
        , "um", "uma", "uns", "umas"
        ]
    preposicoes =
        [ "a", "ante", "após", "até", "com", "contra", "de", "desde"
        , "em", "entre", "para", "per", "perante", "por", "sem", "sob"
        , "sobre", "trás"
        , "do", "da", "dos", "das"
        , "no", "na", "nos", "nas"
        , "ao", "aos", "à", "às"
        , "pelo", "pela", "pelos", "pelas"
        , "num", "numa", "nuns", "numas"
        , "dum", "duma", "duns", "dumas"
        ]
    conjuncoes =
        [ "e", "ou", "mas", "porém", "contudo", "todavia", "entretanto"
        , "porque", "pois", "que", "se", "como", "quando", "embora"
        , "portanto", "logo", "nem", "senão", "enquanto", "caso"
        ]
    pronomesEOutros =
        [ "eu", "tu", "ele", "ela", "nós", "vós", "eles", "elas"
        , "me", "te", "se", "lhe", "lhes", "nos", "vos"
        , "meu", "minha", "meus", "minhas", "seu", "sua", "seus", "suas"
        , "este", "esta", "estes", "estas", "isto"
        , "esse", "essa", "esses", "essas", "isso"
        , "aquele", "aquela", "aqueles", "aquelas", "aquilo"
        , "é", "são", "foi", "ser", "está", "estão", "não", "sim"
        , "mais", "menos", "muito", "muita", "muitos", "muitas", "já", "também"
        ]

-- | [Conceito Funcional: Composição de Funções, Map e Imutabilidade]
-- Combina o conjunto base com uma lista de palavras extras, normalizando
-- cada item para minúsculas via 'map (map toLower)' antes da união imutável.
mergeStopwords :: Set String -> [String] -> Set String
mergeStopwords base extras =
    Set.union base (Set.fromList (map (map toLower) extras))

-- | [Conceito Funcional: Função Pura]
-- Verifica se uma palavra (já normalizada ou não) pertence ao conjunto de stopwords.
isStopword :: Set String -> String -> Bool
isStopword stopSet word = Set.member (map toLower word) stopSet
