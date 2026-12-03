# `anatext` — Analisador de Textos e Frequência de Palavras

Aplicação desenvolvida em **Haskell** como Parte 1 do Trabalho 2 de Aspectos de Linguagens de Programação (BCC6002 — UTFPR Campo Mourão).

## Integrantes

* **João Pedro Moraes Guedes** (`joaopedromoraesguedes@gmail.com`)

## Tecnologias e Justificativa

* **GHC 9.10.3**, **Cabal 3.18.2.0**, `base ^>=4.20.2.0`, `containers ^>=0.7`, `directory ^>=1.3.8.5`.
* Haskell permite modelar o analisador como um *pipeline* de funções puras sobre estruturas imutáveis (`Map`, `Set`, listas preguiçosas), separando completamente o núcleo lógico (`src/TextAnalyzer.hs`, `src/Stopwords.hs`) da camada de I/O (`app/Main.hs`).

## Compilação, Testes e Execução

```bash
# Compilar tudo
cabal build all

# Rodar os 11 testes automatizados
cabal test --test-show-details=direct

# Iniciar o menu interativo
cabal run anatext

# Uso via linha de comando (modo lote)
cabal run anatext -- --file exemplos/texto_pdf.txt
cabal run anatext -- --file exemplos/texto_funcional.txt --stopwords --sort freq --top 8
cabal run anatext -- --text "Programação funcional utiliza funções." --sort alpha
```

## Funcionalidades Implementadas

1. **Leitura de texto:** entrada direta multilinha (interativa ou `--text`) ou leitura de arquivo UTF-8 (`--file`).
2. **Contagem de palavras:** total de palavras lidas, total considerado após filtros, stopwords removidas e vocabulário único.
3. **Frequência de palavras:** contagem exata com normalização de maiúsculas/minúsculas, preservação de acentos em português e remoção de pontuação/espaços.
4. **Top N palavras mais frequentes:** limite configurável pelo usuário.
5. **Remoção de stopwords:** conjunto padrão em português (`Stopwords.defaultStopwords`) ativável/desativável e extensível com palavras personalizadas (`Stopwords.mergeStopwords`).
6. **Ordenação:** por frequência decrescente (desempate alfabético) ou alfabética (A–Z).
7. **Frequência relativa:** proporção percentual de cada palavra em relação ao total considerado.

## Conceitos Funcionais Aplicados

* **Imutabilidade e funções puras:** `defaultStopwords` (`src/Stopwords.hs:21-53`), `normalizeChar` (`src/TextAnalyzer.hs:92-95`), `analyzeText` (`src/TextAnalyzer.hs:203-222`).
* **Funções anônimas (`lambda`):** `normalizeText` (`src/TextAnalyzer.hs:100`), `makeWordPredicate` (`src/TextAnalyzer.hs:130-131`), `countFrequencies` (`src/TextAnalyzer.hs:142`), `buildComparator` (`src/TextAnalyzer.hs:162-168`), `formatReport` (`src/TextAnalyzer.hs:256,266`).
* **Funções de ordem superior:** `tokenizeRec` (`src/TextAnalyzer.hs:105-112`), `makeWordPredicate` e `buildComparator` retornando funções (`src/TextAnalyzer.hs:129-131,161-168`), `mergeSortBy` (`src/TextAnalyzer.hs:173-186`).
* **Map / Filter / Fold:** `mergeStopwords` (`src/Stopwords.hs:58-60`), `tokenizeWords` (`src/TextAnalyzer.hs:118`), `countFrequencies` com `foldl'` (`src/TextAnalyzer.hs:141-142`), `formatReport` (`src/TextAnalyzer.hs:256,265-275`).
* **Composição de funções (`.`):** `tokenizeWords` (`src/TextAnalyzer.hs:118`), `analyzeText` (`src/TextAnalyzer.hs:212`).
* **Recursão:** `tokenizeRec` (`src/TextAnalyzer.hs:105-112`), `mergeSortBy` (`src/TextAnalyzer.hs:173-186`), `takeTopRec` (`src/TextAnalyzer.hs:190-193`), `appLoop` (`app/Main.hs:140-231`).
* **List comprehensions:** `buildWordStats` (`src/TextAnalyzer.hs:147-157`).
* **Avaliação preguiçosa:** `streamWordsFromLines` (`src/TextAnalyzer.hs:123-124`) e `takeTopRec` sob demanda.

## Exemplo de Execução (Enunciado do PDF)

```bash
cabal run anatext -- --file exemplos/texto_pdf.txt
```

```text
======================================================================
                      RESULTADO DA ANÁLISE DE TEXTO
======================================================================
Total de palavras no texto       : 13
Palavras consideradas na análise : 13
Stopwords removidas              : 0
Palavras únicas consideradas     : 9
Remoção de stopwords             : Desativada
Ordenação                        : Frequência (decrescente)
Limite de exibição               : Todas
----------------------------------------------------------------------
Pos   Palavra       Frequência  Freq. Relativa
----------------------------------------------
1     funções                3          23.08%
2     podem                  2          15.38%
3     ser                    2          15.38%
4     combinadas             1           7.69%
5     e                      1           7.69%
6     funcional              1           7.69%
7     programação            1           7.69%
8     reutilizadas           1           7.69%
9     utiliza                1           7.69%
======================================================================
```
