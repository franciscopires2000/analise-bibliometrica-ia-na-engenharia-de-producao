setwd("C:/Users/franc/Desktop/BIIAP/04.Segunda Entrega/Materiais/Analise")

# #############################################################################
#
#   QUESTÃO 4 – TÓPICOS DE ENGENHARIA DE PRODUÇÃO BENEFICIADOS PELA MODERN IA
#   Etapa 1: leitura e frequência das palavras-chave dos autores
#
#   Fonte: dados/q4_ep_ia_registros.csv  (um artigo por linha; coluna
#          "palavras_chave_autor" com as palavras-chave separadas por " | ")
#   Período: 2020–2025
#   Não faz consultas à API.
#
#   O que o script faz:
#     1. Lê os artigos de 2020 a 2025.
#     2. Separa as palavras-chave de cada artigo (uma por linha).
#     3. Padroniza a escrita (minúsculas, espaços extras removidos), para que
#        "Machine Learning" e "machine learning" contem como a mesma palavra.
#        NÃO junta sinônimos (ex.: "ML" e "machine learning" continuam
#        separados) – isso será feito numa etapa posterior, com um tesauro.
#     4. REMOVE as palavras-chave que são os próprios termos da busca de IA
#        (ex.: "artificial intelligence", "llm"), pois estão presentes em todos
#        os artigos por construção da amostra.
#     5. Conta em quantos ARTIGOS cada palavra-chave aparece (uma palavra-chave
#        repetida no mesmo artigo conta uma vez só).
#        Os percentuais usam como base os artigos que têm palavras-chave
#        (antes da remoção dos termos de busca).
#
#   Saídas (resultados/q4/tabelas/):
#     T4_0_resumo.csv                  -> nº de artigos e de palavras-chave, geral e por ano
#     T4_0b_termos_de_busca_removidos.csv -> quais termos de busca foram removidos e quantas vezes
#     T4_1_frequencia_geral.csv        -> frequência de cada palavra-chave em 2020–2025
#     T4_2_frequencia_por_ano.csv      -> frequência de cada palavra-chave em cada ano (formato longo)
#     T4_3_frequencia_por_ano_largo.csv-> as mesmas frequências, uma coluna por ano
#     T4_4_keywords_por_frequencia.csv -> quantas palavras-chave têm cada frequência (geral e por ano)
#     T4_5_top_keywords.csv            -> as ~200 palavras-chave mais frequentes no período (com empates)
#     T4_6_base_keywords_IA.csv        -> palavras-chave classificadas como IA, com frequências
#     T4_7_base_keywords_OUTRAS.csv    -> palavras-chave classificadas como OUTRAS, com frequências
#     T4_8_classificacao_nao_encontrada.csv -> palavras da classificação que não existem nos dados
#     T4_9_top_sem_classificacao.csv   -> palavras da T4_5 que ainda não têm classificação
#     T4_10_outras_quartil_tipo_tempo.csv -> base OUTRAS expandida por tipo x quartil x ano
#     T4_11_outras_proporcao_por_ano.csv  -> base OUTRAS em % dos artigos de cada ano/período
#   Gráficos (resultados/q4/graficos), a partir da T4_11:
#     G4_1_outras_proporcao_ano_a_ano.png   -> uma linha por palavra-chave, 2020 a 2025
#     G4_3_outras_distribuicao_tendencia.png -> histograma da tendência linear (p.p./ano)
#   T4_12_distribuicao_tendencia.csv (resumo) e T4_12b_tendencia_por_faixa.csv (faixas)
#     G4_4_outras_distribuicao_diferenca.png -> histograma de dif_pp (2023-2025 menos 2020-2022)
#   T4_13_distribuicao_diferenca.csv (resumo) e T4_13b_diferenca_por_faixa.csv (faixas)
#     G4_2_outras_proporcao_periodos.png    -> 2020–2022 x 2023–2025 (azul celeste = subiu,
#                                              vermelho = caiu)
#
# #############################################################################


# =============================================================================
# 1. CONFIGURAÇÃO
# =============================================================================
# Na primeira vez: install.packages(c("readr", "dplyr", "tidyr", "stringr"))
library("readr")
library("dplyr")
library("tidyr")
library("stringr")
library("ggplot2")
library("scales")

ARQ_Q4   <- "dados/q4_ep_ia_registros.csv"
ANOS     <- 2020:2025
PASTA_T  <- "resultados/q4/tabelas"
TOP_N_CONSOLE <- 30     # quantas palavras-chave mostrar no console
TOP_N_LISTA   <- 100    # seção 8: tamanho da lista das mais frequentes (empates incluídos)

# Seção 9: classificação manual das palavras-chave (IA / OUTRAS / REMOVER).
# Arquivo com ";" como separador e, no mínimo, as colunas "keyword" e "classe".
# Se a coluna "decisao" estiver preenchida, ela prevalece sobre "classe".
ARQ_CLASSIF  <- "dados/classificacao_keywords_top.csv"
PERIODO_ANTES  <- 2020:2022   # antes da popularização da Modern IA
PERIODO_DEPOIS <- 2023:2025   # depois

# Seções 11 e 12: faixas da tendência linear (b, em p.p. por ano)
#   Queda forte  b < -0,20
#   Queda        -0,20 <= b < -0,05
#   Estável      -0,05 <= b <= +0,05
#   Alta         +0,05 <  b <= +0,20
#   Alta forte   b > +0,20
LIMITE_ESTAVEL <- 0.05
LIMITE_FORTE   <- 0.20

# Seções 11 e 12: faixas da diferença entre os períodos (dif_pp, em p.p.),
# usadas nas cores do G4_2. Mesmos cortes da tendência, aplicados à diferença:
#   Queda forte  dif < -0,20 | Queda -0,20 <= dif < -0,05 | Estável -0,05 <= dif <= +0,05
#   Alta +0,05 < dif <= +0,20 | Alta forte dif > +0,20
LIMITE_ESTAVEL_DIF <- 0.05
LIMITE_FORTE_DIF   <- 0.20

# Classifica um valor nas 5 faixas (limites simétricos em torno de zero)
classificar_faixa <- function(x, estavel, forte) {
  case_when(x <  -forte   ~ "Queda forte",
            x <  -estavel ~ "Queda",
            x <=  estavel ~ "Estável",
            x <=  forte   ~ "Alta",
            TRUE          ~ "Alta forte")
}

# Seção 10: quartil do local de publicação de cada artigo, vindo da base da Q3
# (gerada por montar_base_q3.R; uma linha por local x ano, com quartil_melhor).
ARQ_Q3_SJR <- "dados/q3_base_veiculos_sjr.csv"
ROTULO_TIPO <- c(artigo        = "Artigo de periódico",
                 artigo_evento = "Artigo de evento",
                 revisao       = "Revisão")
NIVEIS_QUARTIL <- c("Q1", "Q2", "Q3", "Q4", "Sem quartil", "Sem SJR")

# Termos da string de busca do Scopus, EXATAMENTE como aparecem nela
# (em minúsculas, pois as palavras-chave são padronizadas para minúsculas):
#   AUTHKEY("artificial intelligence" OR "generative AI" OR "large language model"
#           OR LLM OR "AI agent" OR "agentic AI")
# Eles aparecem nos artigos por construção da amostra e são REMOVIDOS da
# contagem. A comparação é com a palavra-chave inteira: variações de escrita,
# plurais e termos compostos (ex.: "large language models", "explainable
# artificial intelligence") NÃO são removidos.
TERMOS_BUSCA <- c("artificial intelligence", "generative ai", "large language model",
                  "llm", "ai agent", "agentic ai")

dir.create(PASTA_T, recursive = TRUE, showWarnings = FALSE)

salvar_tabela <- function(tab, nome) {
  write_csv2(tab, file.path(PASTA_T, paste0(nome, ".csv")))
  View(tab, nome)
  tab
}


# =============================================================================
# 2. LEITURA DOS ARTIGOS
# =============================================================================
artigos <- read_csv(ARQ_Q4, show_col_types = FALSE,
                    col_types = cols(.default = col_character())) |>
  mutate(ano = as.integer(ano)) |>
  filter(ano %in% ANOS) |>
  distinct(eid, .keep_all = TRUE)

message("Artigos de ", min(ANOS), " a ", max(ANOS), ": ", nrow(artigos))


# =============================================================================
# 3. SEPARAÇÃO E PADRONIZAÇÃO DAS PALAVRAS-CHAVE
# =============================================================================
# Cada artigo vira várias linhas, uma por palavra-chave.
# O separador da API é " | "; ";" também é aceito por segurança.
kw <- artigos |>
  select(eid, ano, palavras_chave_autor) |>
  filter(!is.na(palavras_chave_autor), str_trim(palavras_chave_autor) != "") |>
  separate_rows(palavras_chave_autor, sep = "\\s*[|;]\\s*") |>
  mutate(keyword_original = str_squish(palavras_chave_autor),
         # padronização: minúsculas e espaços extras removidos
         keyword = str_to_lower(keyword_original)) |>
  filter(keyword != "") |>
  select(eid, ano, keyword, keyword_original)

# Artigos com palavras-chave ANTES de remover os termos de busca
# (é a base dos percentuais)
kw_antes <- kw |> distinct(eid, ano, keyword)

# Remoção dos termos de busca
removidos <- kw_antes |>
  filter(keyword %in% TERMOS_BUSCA) |>
  count(keyword, name = "artigos") |>
  arrange(desc(artigos))
kw <- kw |> filter(!keyword %in% TERMOS_BUSCA)

cat("\n=== Termos de busca removidos (nº de artigos em que apareciam) ===\n")
print(removidos, n = Inf)
t4_0b <- salvar_tabela(removidos, "T4_0b_termos_de_busca_removidos")

# Uma palavra-chave repetida no mesmo artigo conta uma vez só
kw_artigo <- kw |> distinct(eid, ano, keyword)

# Forma de escrita mais comum de cada palavra-chave (para exibir nas tabelas)
grafia <- kw |>
  count(keyword, keyword_original, name = "n") |>
  group_by(keyword) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(keyword, grafia_mais_comum = keyword_original)


# =============================================================================
# 4. RESUMO: QUANTAS PALAVRAS-CHAVE EXISTEM
# =============================================================================
# kw_ant = palavras-chave antes da remoção; kw_art = depois da remoção
resumir <- function(art, kw_ant, kw_art) {
  tibble(
    artigos                   = nrow(art),
    artigos_com_keywords      = n_distinct(kw_ant$eid),
    artigos_sem_keywords      = nrow(art) - n_distinct(kw_ant$eid),
    # artigos cujas únicas palavras-chave eram termos de busca
    artigos_so_termos_busca   = n_distinct(kw_ant$eid) - n_distinct(kw_art$eid),
    # a partir daqui, já sem os termos de busca:
    ocorrencias_de_keywords   = nrow(kw_art),          # soma das palavras-chave de todos os artigos
    keywords_distintas        = n_distinct(kw_art$keyword),
    media_keywords_por_artigo = round(nrow(kw_art) / max(n_distinct(kw_art$eid), 1), 2),
    keywords_em_1_artigo      = sum(table(kw_art$keyword) == 1)   # aparecem uma única vez
  )
}

resumo <- bind_rows(
  resumir(artigos, kw_antes, kw_artigo) |> mutate(periodo = paste0(min(ANOS), "-", max(ANOS))),
  bind_rows(lapply(ANOS, function(a)
    resumir(filter(artigos, ano == a), filter(kw_antes, ano == a), filter(kw_artigo, ano == a)) |>
      mutate(periodo = as.character(a))))
) |>
  relocate(periodo)

t4_0 <- salvar_tabela(resumo, "T4_0_resumo")

cat("\n=== Resumo das palavras-chave ===\n")
print(resumo, width = Inf)


# =============================================================================
# 5. FREQUÊNCIA GERAL (2020–2025)
# =============================================================================
n_artigos_kw <- n_distinct(kw_antes$eid)   # base: artigos com palavras-chave

freq_geral <- kw_artigo |>
  count(keyword, name = "artigos") |>
  mutate(pct_artigos = round(100 * artigos / n_artigos_kw, 2)) |>
  left_join(grafia, by = "keyword") |>
  arrange(desc(artigos), keyword) |>
  mutate(posicao = row_number()) |>
  select(posicao, keyword, grafia_mais_comum, artigos, pct_artigos)

t4_1 <- salvar_tabela(freq_geral, "T4_1_frequencia_geral")

cat("\n=== As ", TOP_N_CONSOLE, " palavras-chave mais frequentes (2020–2025) ===\n", sep = "")
cat("(artigos = nº de artigos em que aparece; pct_artigos = % dos artigos com palavras-chave)\n")
print(head(freq_geral, TOP_N_CONSOLE), n = TOP_N_CONSOLE, width = Inf)


# =============================================================================
# 6. FREQUÊNCIA POR ANO
# =============================================================================
artigos_ano <- kw_antes |> group_by(ano) |> summarise(base = n_distinct(eid), .groups = "drop")

freq_ano <- kw_artigo |>
  count(ano, keyword, name = "artigos") |>
  left_join(artigos_ano, by = "ano") |>
  mutate(pct_artigos_do_ano = round(100 * artigos / base, 2)) |>
  group_by(ano) |>
  arrange(desc(artigos), keyword, .by_group = TRUE) |>
  mutate(posicao_no_ano = row_number()) |>
  ungroup() |>
  select(ano, posicao_no_ano, keyword, artigos, pct_artigos_do_ano)

t4_2 <- salvar_tabela(freq_ano, "T4_2_frequencia_por_ano")

# Formato largo: uma linha por palavra-chave, uma coluna por ano (nº de artigos)
freq_largo <- freq_ano |>
  select(ano, keyword, artigos) |>
  pivot_wider(names_from = ano, values_from = artigos, values_fill = 0,
              names_sort = TRUE)
# garante uma coluna para cada ano, mesmo sem palavras-chave naquele ano
for (a in as.character(ANOS)) if (!a %in% names(freq_largo)) freq_largo[[a]] <- 0L
freq_largo <- freq_largo |>
  select(keyword, all_of(as.character(ANOS))) |>
  left_join(select(freq_geral, keyword, grafia_mais_comum, total = artigos),
            by = "keyword") |>
  arrange(desc(total), keyword) |>
  relocate(keyword, grafia_mais_comum)

t4_3 <- salvar_tabela(freq_largo, "T4_3_frequencia_por_ano_largo")

cat("\n=== As 10 palavras-chave mais frequentes em cada ano ===\n")
for (a in ANOS) {
  top <- freq_ano |> filter(ano == a) |> head(10)
  n_a <- sum(artigos_ano$base[artigos_ano$ano == a])
  cat("\n", a, " (", n_a, " artigos com palavras-chave)\n", sep = "")
  print(select(top, posicao_no_ano, keyword, artigos, pct_artigos_do_ano), n = 10)
}


# =============================================================================
# 7. QUANTAS PALAVRAS-CHAVE TÊM CADA FREQUÊNCIA (geral e por ano)
#    Frequência = nº de artigos em que a palavra-chave aparece (já sem os
#    termos da string de busca).
#    Ex.: na linha "frequencia = 3", a coluna "geral_2020_2025" diz quantas
#    palavras-chave aparecem em exatamente 3 artigos no período todo, e a
#    coluna "ano_2023" quantas aparecem em exatamente 3 artigos em 2023.
#    A coluna geral NÃO é a soma dos anos: a frequência é contada no período.
# =============================================================================
por_freq_geral <- freq_geral |>
  count(frequencia = artigos, name = "keywords") |>
  mutate(coluna = paste0("geral_", min(ANOS), "_", max(ANOS)))

por_freq_ano <- freq_ano |>
  count(ano, frequencia = artigos, name = "keywords") |>
  mutate(coluna = paste0("ano_", ano)) |>
  select(-ano)

ordem_colunas <- c(paste0("geral_", min(ANOS), "_", max(ANOS)), paste0("ano_", ANOS))

keywords_por_freq <- bind_rows(por_freq_geral, por_freq_ano) |>
  pivot_wider(names_from = coluna, values_from = keywords, values_fill = 0) |>
  arrange(frequencia)
# garante todas as colunas (mesmo um ano sem palavras-chave) e na ordem certa
for (cl in ordem_colunas) if (!cl %in% names(keywords_por_freq)) keywords_por_freq[[cl]] <- 0L
keywords_por_freq <- keywords_por_freq |> select(frequencia, all_of(ordem_colunas))

# linha final com o total de palavras-chave distintas de cada coluna
keywords_por_freq <- bind_rows(
  keywords_por_freq |> mutate(frequencia = as.character(frequencia)),
  keywords_por_freq |> summarise(across(all_of(ordem_colunas), sum)) |> mutate(frequencia = "Total")
)

t4_4 <- salvar_tabela(keywords_por_freq, "T4_4_keywords_por_frequencia")

cat("\n=== Nº de palavras-chave em cada frequência (geral e por ano) ===\n")
print(keywords_por_freq, n = Inf, width = Inf)

# =============================================================================
# 8. AS PALAVRAS-CHAVE MAIS FREQUENTES (≈ 200, com empates)
#    Pega as TOP_N_LISTA palavras-chave mais frequentes no período. Se a
#    palavra-chave da posição 200 tiver a mesma frequência de outras, TODAS as
#    palavras-chave dessa frequência entram (a lista pode passar de 200).
#    Ex.: se a 200ª aparece em 15 artigos, entram todas com 15 artigos ou mais.
# =============================================================================
freq_corte <- freq_geral$artigos[min(TOP_N_LISTA, nrow(freq_geral))]   # frequência da 200ª

top_kw <- freq_geral |>
  filter(artigos >= freq_corte) |>
  select(posicao, keyword, grafia_mais_comum, artigos, pct_artigos)

t4_5 <- salvar_tabela(top_kw, "T4_5_top_keywords")

cat("\n=== Palavras-chave mais frequentes (2020-2025) ===\n")
cat("Frequência de corte: ", freq_corte, " artigos | palavras-chave na lista: ", nrow(top_kw),
    " (inclui todas as empatadas na frequência de corte)\n", sep = "")
cat("(artigos = nº de artigos em que aparece; pct_artigos = % dos artigos com palavras-chave)\n")
print(as.data.frame(top_kw), row.names = FALSE, right = FALSE)

# =============================================================================
# 9. BASES SEPARADAS: PALAVRAS-CHAVE DE IA E DE OUTRAS
#    Usa a classificação manual (ARQ_CLASSIF) para separar as palavras-chave em
#    duas bases. Entram só as palavras-chave que estão na lista T4_5 (recorte
#    TOP_N_LISTA) e foram classificadas como IA ou OUTRAS (as de REMOVER e as
#    não classificadas ficam de fora).
#    Frequência = nº de artigos em que a palavra-chave aparece.
#    Como cada artigo pertence a um único ano, a frequência de um período
#    (ex.: 2020–2022) é a soma das frequências dos seus anos.
# =============================================================================
classif <- read_delim(ARQ_CLASSIF, delim = ";", show_col_types = FALSE,
                      col_types = cols(.default = col_character()),
                      locale = locale(encoding = "UTF-8"))
if (!"decisao" %in% names(classif)) classif$decisao <- NA_character_   # coluna opcional

classif <- classif |>
  mutate(keyword = str_to_lower(str_squish(keyword)),
         # a decisão do check, quando preenchida, prevalece sobre a sugestão
         classe_final = str_to_upper(str_trim(coalesce(na_if(str_trim(decisao), ""), classe)))) |>
  distinct(keyword, .keep_all = TRUE)

invalidas <- setdiff(unique(classif$classe_final), c("IA", "OUTRAS", "REMOVER"))
if (length(invalidas))
  stop("Classes não reconhecidas no arquivo de classificação: ", paste(invalidas, collapse = ", "),
       ". Use IA, OUTRAS ou REMOVER.")

cat("\n=== Classificação lida de ", ARQ_CLASSIF, " ===\n", sep = "")
print(count(classif, classe_final, name = "palavras_chave"))

# Palavras da classificação que não aparecem nos dados (ex.: grafia diferente)
nao_encontradas <- classif |> filter(!keyword %in% freq_largo$keyword) |> select(keyword, classe_final)
if (nrow(nao_encontradas)) {
  warning(nrow(nao_encontradas), " palavras-chave da classificação não aparecem nos dados ",
          "(lista em T4_8_classificacao_nao_encontrada).")
  salvar_tabela(nao_encontradas, "T4_8_classificacao_nao_encontrada")
}

# As bases seguem o recorte da lista T4_5 (seção 8): só entram as palavras-chave
# que estão na lista das mais frequentes. Assim, se TOP_N_LISTA diminuir, as
# palavras classificadas que saíram da lista também saem das bases.
fora_do_top <- classif |> filter(keyword %in% freq_largo$keyword, !keyword %in% top_kw$keyword)
cat("\nPalavras-chave classificadas que ficaram fora da lista T4_5 (TOP_N_LISTA = ", TOP_N_LISTA,
    "): ", nrow(fora_do_top), " (não entram nas bases)\n", sep = "")

# Se TOP_N_LISTA aumentar, entram na T4_5 palavras-chave ainda sem classificação
sem_classif <- top_kw |> filter(!keyword %in% classif$keyword) |> select(posicao, keyword, artigos)
if (nrow(sem_classif)) {
  warning(nrow(sem_classif), " palavras-chave da lista T4_5 não têm classificação e ficaram fora ",
          "das bases (lista em T4_9_top_sem_classificacao). Classifique-as em ", ARQ_CLASSIF, ".")
  salvar_tabela(sem_classif, "T4_9_top_sem_classificacao")
}

# Base com todas as frequências (uma linha por palavra-chave)
col_ano <- paste0("freq_", ANOS)
nome_antes  <- paste0("freq_", min(PERIODO_ANTES),  "_", max(PERIODO_ANTES))
nome_depois <- paste0("freq_", min(PERIODO_DEPOIS), "_", max(PERIODO_DEPOIS))

base_freq <- freq_largo |>
  filter(keyword %in% top_kw$keyword) |>          # recorte da T4_5
  select(keyword, all_of(as.character(ANOS))) |>
  rename_with(~ paste0("freq_", .x), all_of(as.character(ANOS))) |>
  mutate(freq_geral         = rowSums(across(all_of(col_ano))),
         !!nome_antes       := rowSums(across(all_of(paste0("freq_", PERIODO_ANTES)))),
         !!nome_depois      := rowSums(across(all_of(paste0("freq_", PERIODO_DEPOIS))))) |>
  select(keyword, freq_geral, all_of(col_ano), all_of(c(nome_antes, nome_depois)))

montar_base <- function(cl) {
  base_freq |>
    inner_join(select(classif, keyword, classe_final), by = "keyword") |>
    filter(classe_final == cl) |>
    select(-classe_final) |>
    arrange(desc(freq_geral), keyword)
}

base_ia     <- montar_base("IA")
base_outras <- montar_base("OUTRAS")

t4_6 <- salvar_tabela(base_ia,     "T4_6_base_keywords_IA")
t4_7 <- salvar_tabela(base_outras, "T4_7_base_keywords_OUTRAS")

cat("\n=== Base de palavras-chave de IA: ", nrow(base_ia), " palavras-chave (10 primeiras) ===\n", sep = "")
print(head(base_ia, 10), width = Inf)
cat("\n=== Base de palavras-chave de OUTRAS: ", nrow(base_outras), " palavras-chave (10 primeiras) ===\n", sep = "")
print(head(base_outras, 10), width = Inf)

# =============================================================================
# 10. BASE OUTRAS EXPANDIDA: TIPO x QUARTIL x TEMPO
#     Para cada palavra-chave da base OUTRAS (T4_7), conta em quantos artigos
#     ela aparece em cada combinação de tipo de publicação e quartil do local
#     (melhor quartil do local em qualquer área, no ano do artigo), ano a ano.
#
#     Uma linha = palavra-chave x tipo x quartil. "Todos" nas colunas tipo ou
#     quartil é o total daquela dimensão; assim, a linha tipo = "Todos" e
#     quartil = "Todos" repete exatamente a linha da T4_7.
#     Combinações sem nenhum artigo aparecem com zero, para que todas as
#     palavras-chave tenham as mesmas linhas e possam ser comparadas.
#
#     Colunas de composição (efeito temporal sobre o quartil):
#       pct_2020_2022 / pct_2023_2025 -> % dos artigos da palavra-chave (naquele
#           tipo) que estão no quartil, em cada período. Na linha quartil =
#           "Todos" vale 100.
#       dif_pp -> pct_2023_2025 - pct_2020_2022, em pontos percentuais. Positivo
#           = a palavra-chave passou a aparecer proporcionalmente mais nesse
#           quartil depois da Modern IA.
#     Os percentuais ficam vazios quando a palavra-chave não tem artigos
#     daquele tipo no período.
# =============================================================================

# ---- Quartil de cada artigo ---------------------------------------------------
quartis <- read_csv(ARQ_Q3_SJR, show_col_types = FALSE,
                    col_types = cols(.default = col_character())) |>
  mutate(ano = as.integer(ano)) |>
  distinct(source_id, ano, quartil_melhor)

if (anyDuplicated(quartis[c("source_id", "ano")]))
  stop("A base da Q3 tem mais de um quartil para o mesmo local e ano. Verifique ", ARQ_Q3_SJR, ".")

info_artigo <- artigos |>
  select(eid, ano, tipo, source_id) |>
  left_join(quartis, by = c("source_id", "ano")) |>
  mutate(quartil = coalesce(quartil_melhor, "Sem ligação"),
         tipo    = coalesce(unname(ROTULO_TIPO[tipo]), tipo, "Sem tipo"))

sem_ligacao <- sum(info_artigo$quartil == "Sem ligação")
if (sem_ligacao)
  warning(sem_ligacao, " artigos não foram encontrados na base da Q3 (rótulo \"Sem ligação\"). ",
          "Rode montar_base_q3.R de novo com o mesmo arquivo da Q4.")

# ---- Contagem por palavra-chave x tipo x quartil x ano ----------------------
kw_outras <- kw_artigo |>
  filter(keyword %in% base_outras$keyword) |>
  inner_join(select(info_artigo, eid, tipo, quartil), by = "eid")

# Duplica as linhas para criar os totais "Todos" de cada dimensão
kw_outras_tot <- bind_rows(
  kw_outras,
  mutate(kw_outras, tipo = "Todos"),
  mutate(kw_outras, quartil = "Todos"),
  mutate(kw_outras, tipo = "Todos", quartil = "Todos")
)

ordem_tipo    <- c("Todos", ROTULO_TIPO, setdiff(unique(info_artigo$tipo), ROTULO_TIPO))
ordem_quartil <- c("Todos", NIVEIS_QUARTIL, setdiff(unique(info_artigo$quartil), NIVEIS_QUARTIL))

outras_exp <- kw_outras_tot |>
  mutate(keyword = factor(keyword, levels = base_outras$keyword),   # ordem da T4_7
         tipo    = factor(tipo,    levels = ordem_tipo),
         quartil = factor(quartil, levels = ordem_quartil),
         ano     = factor(ano,     levels = ANOS)) |>
  count(keyword, tipo, quartil, ano, name = "n", .drop = FALSE) |>   # inclui os zeros
  pivot_wider(names_from = ano, values_from = n, names_prefix = "freq_") |>
  mutate(freq_geral   = rowSums(across(all_of(col_ano))),
         !!nome_antes  := rowSums(across(all_of(paste0("freq_", PERIODO_ANTES)))),
         !!nome_depois := rowSums(across(all_of(paste0("freq_", PERIODO_DEPOIS))))) |>
  group_by(keyword, tipo) |>
  mutate(pct_antes  = round(100 * .data[[nome_antes]]  / na_if(.data[[nome_antes]][quartil == "Todos"],  0), 2),
         pct_depois = round(100 * .data[[nome_depois]] / na_if(.data[[nome_depois]][quartil == "Todos"], 0), 2),
         dif_pp     = round(pct_depois - pct_antes, 2)) |>
  ungroup() |>
  rename(!!paste0("pct_", min(PERIODO_ANTES),  "_", max(PERIODO_ANTES))  := pct_antes,
         !!paste0("pct_", min(PERIODO_DEPOIS), "_", max(PERIODO_DEPOIS)) := pct_depois) |>
  # tira "Sem ligação" e "Sem tipo" quando não existem nos dados
  filter(!(quartil == "Sem ligação" & sem_ligacao == 0),
         !(tipo == "Sem tipo" & !any(info_artigo$tipo == "Sem tipo"))) |>
  mutate(across(c(keyword, tipo, quartil), as.character)) |>
  select(keyword, tipo, quartil, freq_geral, all_of(col_ano), all_of(c(nome_antes, nome_depois)),
         starts_with("pct_"), dif_pp)

# Conferência: o total "Todos x Todos" tem de bater com a base OUTRAS (T4_7)
confere <- outras_exp |>
  filter(tipo == "Todos", quartil == "Todos") |>
  select(keyword, freq_geral) |>
  inner_join(select(base_outras, keyword, freq_t4_7 = freq_geral), by = "keyword")
stopifnot(nrow(confere) == nrow(base_outras), all(confere$freq_geral == confere$freq_t4_7))

t4_10 <- salvar_tabela(outras_exp, "T4_10_outras_quartil_tipo_tempo")

cat("\n=== Base OUTRAS expandida (tipo x quartil x tempo): ", nrow(outras_exp), " linhas = ",
    nrow(base_outras), " palavras-chave x ", n_distinct(outras_exp$tipo), " tipos x ",
    n_distinct(outras_exp$quartil), " quartis ===\n", sep = "")
cat("Exemplo: a palavra-chave mais frequente, todos os tipos\n")
print(outras_exp |> filter(keyword == base_outras$keyword[1], tipo == "Todos"), width = Inf)

# =============================================================================
# 11. BASE OUTRAS EM PROPORÇÃO DOS ARTIGOS DE CADA ANO / PERÍODO
#     Independe de tipo e quartil. Para cada palavra-chave da base OUTRAS:
#       pct_<ano ou período> = 100 x (artigos com a palavra-chave no ano/período)
#                                   / (total de artigos do ano/período)
#     O denominador é o total de artigos da amostra (EP com IA) no ano ou
#     período, com ou sem palavras-chave. Assim, um ano com mais publicações
#     não infla a frequência: a comparação entre anos fica justa.
#     A primeira linha ("n_artigos") traz esses totais absolutos, para conferir.
#     Para recompor a contagem absoluta: pct x n_artigos / 100 (ou veja a T4_7).
#     dif_pp = pct_2023_2025 - pct_2020_2022, em pontos percentuais.
#     tendencia_pp_ano = inclinação da reta (MQO) da proporção anual, em p.p./ano;
#     tendencia = positiva / negativa / nula, conforme o sinal dessa inclinação.
#     faixa_tendencia = Queda forte / Queda / Estável / Alta / Alta forte
#     (limites LIMITE_ESTAVEL e LIMITE_FORTE na configuração).
#     faixa_diferenca = as mesmas 5 faixas aplicadas a dif_pp
#     (limites LIMITE_ESTAVEL_DIF e LIMITE_FORTE_DIF na configuração).
# =============================================================================
grupos <- c(list(geral = ANOS), setNames(as.list(ANOS), ANOS),
            setNames(list(PERIODO_ANTES, PERIODO_DEPOIS),
                     c(paste0(min(PERIODO_ANTES),  "_", max(PERIODO_ANTES)),
                       paste0(min(PERIODO_DEPOIS), "_", max(PERIODO_DEPOIS)))))

# Total de artigos de cada ano / período (denominadores)
n_grupo <- sapply(grupos, function(a) sum(artigos$ano %in% a))

# Nº de artigos com cada palavra-chave em cada ano / período (numeradores)
cols_freq <- c("freq_geral", col_ano, nome_antes, nome_depois)
stopifnot(length(cols_freq) == length(grupos))

prop_outras <- base_outras |>
  select(keyword, all_of(cols_freq)) |>
  mutate(across(all_of(cols_freq), as.numeric))
prop_outras[cols_freq] <- Map(function(x, n) round(100 * x / n, 2), prop_outras[cols_freq], n_grupo)
names(prop_outras)[-1] <- paste0("pct_", names(grupos))

nome_pct_antes  <- paste0("pct_", min(PERIODO_ANTES),  "_", max(PERIODO_ANTES))
nome_pct_depois <- paste0("pct_", min(PERIODO_DEPOIS), "_", max(PERIODO_DEPOIS))
prop_outras <- prop_outras |>
  mutate(dif_pp = round(.data[[nome_pct_depois]] - .data[[nome_pct_antes]], 2))

# Tendência linear (2020 a 2025): inclinação da reta, igual à função
# INCLINAÇÃO (SLOPE) do Excel, com known_y = proporções anuais da palavra-chave
# e known_x = anos:
#     b = soma[(x - média_x) x (y - média_y)] / soma[(x - média_x)^2]
# (mesma fórmula da documentação da Microsoft; é a reta de mínimos quadrados,
# o mesmo valor de coef(lm(y ~ x)) no R).
# b está em pontos percentuais por ano: b = 0,5 significa que, em média, a
# palavra-chave ganhou 0,5 p.p. de participação nos artigos a cada ano.
#   tendencia = "positiva" se b > 0, "negativa" se b < 0, "nula" se b = 0
# A inclinação usa as proporções sem arredondamento; recalculada no Excel
# sobre os valores da T4_11 (2 casas decimais) pode diferir na 3ª casa.

# Equivalente a INCLINAÇÃO(val_conhecidos_y; val_conhecidos_x) do Excel
inclinacao <- function(y, x) {
  sum((x - mean(x)) * (y - mean(y))) / sum((x - mean(x))^2)
}

# y = proporção anual (%) de cada palavra-chave: artigos com a palavra / total de artigos do ano
m_pct  <- 100 * as.matrix(base_outras[col_ano]) /
  matrix(n_grupo[as.character(ANOS)], nrow(base_outras), length(ANOS), byrow = TRUE)
inclin <- apply(m_pct, 1, inclinacao, x = ANOS)    # uma inclinação por palavra-chave

prop_outras <- prop_outras |>
  mutate(tendencia_pp_ano = round(inclin, 3),
         tendencia        = case_when(inclin > 0 ~ "positiva", inclin < 0 ~ "negativa", TRUE ~ "nula"),
         # faixas usadas nas cores do G4_1 (limites na configuração)
         faixa_tendencia  = classificar_faixa(inclin, LIMITE_ESTAVEL, LIMITE_FORTE),
         # faixas usadas nas cores do G4_2
         faixa_diferenca  = classificar_faixa(dif_pp, LIMITE_ESTAVEL_DIF, LIMITE_FORTE_DIF))

# Conferência com lm() na primeira palavra-chave
if (nrow(base_outras) > 0)
  stopifnot(abs(coef(lm(m_pct[1, ] ~ ANOS))[[2]] - inclin[1]) < 1e-9)

cat("\n=== Tendência linear (", min(ANOS), "-", max(ANOS), ") das palavras-chave OUTRAS ===\n", sep = "")
print(count(prop_outras, tendencia, name = "palavras_chave"))
print(prop_outras |>
        count(faixa_tendencia = factor(faixa_tendencia,
                                       levels = c("Queda forte", "Queda", "Estável", "Alta", "Alta forte")),
              name = "palavras_chave", .drop = FALSE))
cat("\n=== Faixas da diferença entre os períodos (dif_pp) ===\n")
print(prop_outras |>
        count(faixa_diferenca = factor(faixa_diferenca,
                                       levels = c("Queda forte", "Queda", "Estável", "Alta", "Alta forte")),
              name = "palavras_chave", .drop = FALSE))

# Linha com os n absolutos de cada grupo temporal (dif_pp não se aplica)
linha_n <- as_tibble(as.list(setNames(as.numeric(n_grupo), paste0("pct_", names(grupos))))) |>
  mutate(keyword = "n_artigos", dif_pp = NA_real_, tendencia_pp_ano = NA_real_, tendencia = NA_character_,
         faixa_tendencia = NA_character_, faixa_diferenca = NA_character_)

prop_outras <- bind_rows(linha_n, prop_outras) |> relocate(keyword)

t4_11 <- salvar_tabela(prop_outras, "T4_11_outras_proporcao_por_ano")

cat("\n=== Base OUTRAS em % dos artigos de cada ano / período ===\n")
cat("(1ª linha = nº absoluto de artigos de cada ano / período, usado como denominador)\n")
print(head(prop_outras, 11), width = Inf)

# =============================================================================
# 12. GRÁFICOS DA BASE OUTRAS EM PROPORÇÃO (a partir da T4_11)
#     Uma linha por palavra-chave, sem legenda: o objetivo é ver o
#     comportamento do conjunto ao longo do tempo.
#     G4_1: ano a ano (2020 a 2025), cor pela faixa de tendência linear (T4_11),
#           de vermelho escuro (queda forte) a azul escuro (alta forte), com
#           cinza-escuro no centro (estável); legenda no topo.
#     G4_2: os dois períodos, cor pela faixa da diferença (dif_pp), com as
#           mesmas 5 faixas e cores do G4_1; legenda no topo.
#     Abaixo de cada ano/período, o n de artigos usado como denominador.
# =============================================================================
PASTA_G       <- "resultados/q4/graficos"
DATA_EXTRACAO <- "19/10/2026"
MARCO_IA      <- 2022.5
TINTA   <- "#0b0b0b"; TINTA_2 <- "#52514e"; GRADE <- "#e4e3df"
AZUL_MARINHO <- "#1c4fa3"
AZUL_CELESTE <- "#55aaea"
VERMELHO     <- "#d6403a"
CINZA        <- "#a8a7a1"

dir.create(PASTA_G, recursive = TRUE, showWarnings = FALSE)

tema <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = GRADE, linewidth = 0.3),
        axis.title         = element_text(colour = TINTA_2),
        axis.text          = element_text(colour = TINTA_2),
        plot.title         = element_text(face = "bold", colour = TINTA),
        plot.subtitle      = element_text(colour = TINTA_2),
        plot.caption       = element_text(colour = "#7a7974", hjust = 0),
        legend.position    = "none")

pct_eixo <- label_number(accuracy = 1, suffix = "%", decimal.mark = ",")
num_br   <- label_number(big.mark = ".", decimal.mark = ",")
fonte    <- paste0("Fonte: Scopus (dados extraídos em ", DATA_EXTRACAO, ").")

salvar_grafico <- function(grafico, nome, largura = 11, altura = 6) {
  ggsave(file.path(PASTA_G, paste0(nome, ".png")), grafico,
         width = largura, height = altura, dpi = 300, bg = "white")
  print(grafico)
}

dados_prop <- filter(prop_outras, keyword != "n_artigos")
n_kw <- nrow(dados_prop)

# ---- G4_1: ano a ano ----------------------------------------------------------
NIVEIS_FAIXA <- c("Queda forte", "Queda", "Estável", "Alta", "Alta forte")
COR_FAIXA <- c("Queda forte" = "#b2221c",   # vermelho escuro
               "Queda"       = "#ec8a80",   # vermelho claro
               "Estável"     = "#5c5b57",   # cinza-escuro
               "Alta"        = "#7fbfee",   # azul claro
               "Alta forte"  = "#1c4fa3")   # azul escuro

longo_ano <- dados_prop |>
  select(keyword, faixa_tendencia, all_of(paste0("pct_", ANOS))) |>
  pivot_longer(starts_with("pct_"), names_to = "ano", names_prefix = "pct_", values_to = "pct") |>
  mutate(ano = as.integer(ano),
         faixa_tendencia = factor(faixa_tendencia, levels = NIVEIS_FAIXA),
         # ordem de desenho: estáveis embaixo, depois as faixas moderadas, as fortes por cima
         ordem = match(as.character(faixa_tendencia), c("Estável", "Queda", "Alta", "Queda forte", "Alta forte"))) |>
  arrange(ordem)

# Rótulos da legenda: faixa, intervalo da medida (var) e nº de palavras-chave
rotular_faixas <- function(faixas, estavel, forte, var) {
  n   <- table(factor(faixas, levels = NIVEIS_FAIXA))
  fmt <- function(x) format(x, nsmall = 2, decimal.mark = ",")
  e <- fmt(estavel); f <- fmt(forte)
  intervalo <- c(paste0(var, " < -", f),
                 paste0("-", f, " \u2264 ", var, " < -", e),
                 paste0("-", e, " \u2264 ", var, " \u2264 +", e),
                 paste0("+", e, " < ", var, " \u2264 +", f),
                 paste0(var, " > +", f))
  setNames(paste0(NIVEIS_FAIXA, " (", intervalo, "): ", as.integer(n)), NIVEIS_FAIXA)
}
rotulo_faixa <- rotular_faixas(dados_prop$faixa_tendencia, LIMITE_ESTAVEL, LIMITE_FORTE, "b")

# Tema da legenda (G4_1 e G4_2): uma linha, título em cima
tema_legenda <- theme(legend.position      = "top",
                      legend.justification = "left",
                      legend.title         = element_text(colour = TINTA_2, size = 9.5),
                      legend.text          = element_text(colour = TINTA_2, size = 8.5, margin = margin(r = 10)),
                      legend.key.width     = unit(14, "pt"),
                      legend.spacing.x     = unit(3, "pt"),
                      legend.margin        = margin(0, 0, 0, 0))

rotulo_ano <- paste0(ANOS, "\nn = ", num_br(n_grupo[as.character(ANOS)]))

g4_1 <- ggplot(longo_ano, aes(ano, pct, group = keyword, colour = faixa_tendencia)) +
  geom_vline(xintercept = MARCO_IA, linetype = "dotted", colour = "#bdbcb6", linewidth = 0.6) +
  geom_line(alpha = 0.6, linewidth = 0.45) +
  geom_point(alpha = 0.7, size = 0.8) +
  scale_colour_manual(values = COR_FAIXA, labels = rotulo_faixa, drop = FALSE,
                      name = "Tendência linear 2020-2025 (b, p.p./ano):") +
  guides(colour = guide_legend(nrow = 1, title.position = "top",
                               override.aes = list(alpha = 1, linewidth = 1.2, size = 1.5))) +
  scale_x_continuous(breaks = ANOS, labels = rotulo_ano, expand = expansion(add = 0.3)) +
  scale_y_continuous(labels = pct_eixo, expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) +
  labs(title = "Proporção de Artigos por Palavra-chave - Ano a Ano",
       subtitle = "Palavras-chave com a maior frequência absoluta observada; % do total de artigos a cada ano",
       x = NULL, y = "Artigos com a palavra-chave (% do ano)",
       caption = paste0(fonte, "\nLinha vertical pontilhada: transição 2022-2023, popularização da Modern IA.")) +
  tema + tema_legenda

salvar_grafico(g4_1, "G4_1_outras_proporcao_ano_a_ano", largura = 12, altura = 6.5)

# ---- G4_2: dois períodos --------------------------------------------------------
rot_antes  <- paste0(min(PERIODO_ANTES),  "-", max(PERIODO_ANTES))
rot_depois <- paste0(min(PERIODO_DEPOIS), "-", max(PERIODO_DEPOIS))

longo_per <- dados_prop |>
  select(keyword, faixa_diferenca, antes = all_of(nome_pct_antes), depois = all_of(nome_pct_depois)) |>
  pivot_longer(c(antes, depois), names_to = "periodo", values_to = "pct") |>
  mutate(periodo = factor(periodo, levels = c("antes", "depois"),
                          labels = c(paste0(rot_antes,  "\nn = ", num_br(n_grupo[[sub("pct_", "", nome_pct_antes)]])),
                                     paste0(rot_depois, "\nn = ", num_br(n_grupo[[sub("pct_", "", nome_pct_depois)]])))),
         faixa_diferenca = factor(faixa_diferenca, levels = NIVEIS_FAIXA),
         # ordem de desenho: estáveis embaixo, depois as faixas moderadas, as fortes por cima
         ordem = match(as.character(faixa_diferenca), c("Estável", "Queda", "Alta", "Queda forte", "Alta forte"))) |>
  arrange(ordem)

rotulo_faixa_dif <- rotular_faixas(dados_prop$faixa_diferenca, LIMITE_ESTAVEL_DIF, LIMITE_FORTE_DIF, "dif")

g4_2 <- ggplot(longo_per, aes(periodo, pct, group = keyword, colour = faixa_diferenca)) +
  geom_line(alpha = 0.6, linewidth = 0.45) +
  geom_point(alpha = 0.7, size = 1) +
  scale_colour_manual(values = COR_FAIXA, labels = rotulo_faixa_dif, drop = FALSE,
                      name = paste0("Diferença entre os períodos (dif = ", rot_depois, " menos ",
                                    rot_antes, ", em p.p.):")) +
  guides(colour = guide_legend(nrow = 1, title.position = "top",
                               override.aes = list(alpha = 1, linewidth = 1.2, size = 1.5))) +
  scale_x_discrete(expand = expansion(add = 0.15)) +
  scale_y_continuous(labels = pct_eixo, expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) +
  labs(title = paste0("Proporção de Artigos por Palavra-chave - ", rot_antes, " x ", rot_depois),
       subtitle = "Palavras-chave com a maior frequência absoluta observada; % do total de artigos a cada período",
       x = NULL, y = "Artigos com a palavra-chave (% do período)",
       caption = paste0(fonte, "\nPeríodos: antes (", rot_antes, ") e depois (", rot_depois,
                        ") da popularização da Modern IA.")) +
  tema + tema_legenda

salvar_grafico(g4_2, "G4_2_outras_proporcao_periodos", largura = 12, altura = 7)

# =============================================================================
# 13. DISTRIBUIÇÃO DA TENDÊNCIA LINEAR (apoio para definir as faixas da legenda)
#     Resumo estatístico de b (p.p./ano), contagem por faixas simétricas e
#     histograma. As faixas abaixo são só para exploração; ajuste FAIXAS_TEND
#     à vontade.
# =============================================================================
FAIXAS_TEND <- c(-Inf, -1, -0.5, -0.25, -0.1, 0, 0.1, 0.25, 0.5, 1, Inf)

b_tend <- dados_prop$tendencia_pp_ano

resumo_tend <- tibble(
  estatistica = c("n palavras-chave", "positivas (b > 0)", "negativas (b < 0)", "nulas (b = 0)",
                  "mínimo", "percentil 5", "percentil 10", "1º quartil", "mediana", "média",
                  "3º quartil", "percentil 90", "percentil 95", "máximo", "desvio-padrão",
                  "mediana de |b|", "percentil 75 de |b|", "percentil 90 de |b|"),
  valor = c(length(b_tend), sum(b_tend > 0), sum(b_tend < 0), sum(b_tend == 0),
            min(b_tend), quantile(b_tend, c(.05, .10, .25, .50)), mean(b_tend),
            quantile(b_tend, c(.75, .90, .95)), max(b_tend), sd(b_tend),
            quantile(abs(b_tend), c(.50, .75, .90)))
) |>
  mutate(valor = round(valor, 3))

por_faixa <- dados_prop |>
  mutate(faixa = cut(tendencia_pp_ano, FAIXAS_TEND, right = FALSE, dig.lab = 4)) |>
  count(faixa, name = "palavras_chave", .drop = FALSE) |>
  mutate(pct           = round(100 * palavras_chave / sum(palavras_chave), 1),
         pct_acumulado = round(100 * cumsum(palavras_chave) / sum(palavras_chave), 1),
         faixa = as.character(faixa))

t4_12  <- salvar_tabela(resumo_tend, "T4_12_distribuicao_tendencia")
t4_12b <- salvar_tabela(por_faixa,   "T4_12b_tendencia_por_faixa")

cat("\n=== Distribuição da tendência linear (b, em p.p. por ano) ===\n")
print(as.data.frame(resumo_tend), row.names = FALSE, right = FALSE)
cat("\n=== Palavras-chave por faixa de tendência (intervalos [início, fim) ) ===\n")
print(as.data.frame(por_faixa), row.names = FALSE, right = FALSE)
cat("\n=== 10 maiores tendências positivas ===\n")
print(dados_prop |> arrange(desc(tendencia_pp_ano)) |> select(keyword, pct_geral, tendencia_pp_ano) |> head(10))
cat("\n=== 10 maiores tendências negativas ===\n")
print(dados_prop |> arrange(tendencia_pp_ano) |> select(keyword, pct_geral, tendencia_pp_ano) |> head(10))

# Histograma: azul celeste = positivas, vermelho = negativas
g4_3 <- ggplot(dados_prop, aes(tendencia_pp_ano,
                               fill = ifelse(tendencia_pp_ano > 0, "positiva", "negativa"))) +
  geom_histogram(binwidth = 0.05, boundary = 0, colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, colour = TINTA_2, linewidth = 0.4) +
  scale_fill_manual(values = c(positiva = AZUL_CELESTE, negativa = VERMELHO)) +
  scale_x_continuous(labels = label_number(accuracy = 0.1, decimal.mark = ",")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Distribuição da Tendência Linear das Palavras-chave",
       subtitle = paste0(n_kw, " palavras-chave classificadas como OUTRAS; mediana = ",
                         format(round(median(b_tend), 3), decimal.mark = ","), " p.p./ano; ",
                         "mediana de |b| = ", format(round(median(abs(b_tend)), 3), decimal.mark = ","), " p.p./ano"),
       x = "Inclinação da reta (pontos percentuais por ano)", y = "Palavras-chave",
       caption = paste0(fonte, "\nTendência: inclinação da reta de mínimos quadrados da proporção anual, ",
                        min(ANOS), "-", max(ANOS), ". Faixas de 0,05 p.p./ano.")) +
  tema +
  theme(panel.grid.major.x = element_line(colour = GRADE, linewidth = 0.3))

salvar_grafico(g4_3, "G4_3_outras_distribuicao_tendencia", largura = 10, altura = 5.5)

# =============================================================================
# 14. DISTRIBUIÇÃO DA DIFERENÇA ENTRE OS PERÍODOS (apoio para as faixas do G4_2)
#     dif_pp = pct_2023_2025 - pct_2020_2022, em pontos percentuais (T4_11).
#     Mesmo formato da seção 13: resumo, contagem por faixas e histograma.
#     As faixas abaixo são só para exploração; ajuste FAIXAS_DIF à vontade.
# =============================================================================
FAIXAS_DIF <- c(-Inf, -2, -1, -0.5, -0.25, 0, 0.25, 0.5, 1, 2, Inf)

d_dif <- dados_prop$dif_pp

resumo_dif <- tibble(
  estatistica = c("n palavras-chave", "aumentaram (dif > 0)", "diminuíram (dif < 0)", "iguais (dif = 0)",
                  "mínimo", "percentil 5", "percentil 10", "1º quartil", "mediana", "média",
                  "3º quartil", "percentil 90", "percentil 95", "máximo", "desvio-padrão",
                  "mediana de |dif|", "percentil 75 de |dif|", "percentil 90 de |dif|"),
  valor = c(length(d_dif), sum(d_dif > 0), sum(d_dif < 0), sum(d_dif == 0),
            min(d_dif), quantile(d_dif, c(.05, .10, .25, .50)), mean(d_dif),
            quantile(d_dif, c(.75, .90, .95)), max(d_dif), sd(d_dif),
            quantile(abs(d_dif), c(.50, .75, .90)))
) |>
  mutate(valor = round(valor, 3))

dif_por_faixa <- dados_prop |>
  mutate(faixa = cut(dif_pp, FAIXAS_DIF, right = FALSE, dig.lab = 4)) |>
  count(faixa, name = "palavras_chave", .drop = FALSE) |>
  mutate(pct           = round(100 * palavras_chave / sum(palavras_chave), 1),
         pct_acumulado = round(100 * cumsum(palavras_chave) / sum(palavras_chave), 1),
         faixa = as.character(faixa))

t4_13  <- salvar_tabela(resumo_dif,    "T4_13_distribuicao_diferenca")
t4_13b <- salvar_tabela(dif_por_faixa, "T4_13b_diferenca_por_faixa")

cat("\n=== Distribuição da diferença entre os períodos (dif_pp, em p.p.) ===\n")
print(as.data.frame(resumo_dif), row.names = FALSE, right = FALSE)
cat("\n=== Palavras-chave por faixa de diferença (intervalos [início, fim) ) ===\n")
print(as.data.frame(dif_por_faixa), row.names = FALSE, right = FALSE)
cat("\n=== 10 maiores aumentos ===\n")
print(dados_prop |> arrange(desc(dif_pp)) |>
        select(keyword, all_of(c(nome_pct_antes, nome_pct_depois)), dif_pp) |> head(10))
cat("\n=== 10 maiores quedas ===\n")
print(dados_prop |> arrange(dif_pp) |>
        select(keyword, all_of(c(nome_pct_antes, nome_pct_depois)), dif_pp) |> head(10))

# Histograma: azul celeste = aumentaram, vermelho = diminuíram
g4_4 <- ggplot(dados_prop, aes(dif_pp, fill = ifelse(dif_pp > 0, "subiu", "caiu"))) +
  geom_histogram(binwidth = 0.1, boundary = 0, colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, colour = TINTA_2, linewidth = 0.4) +
  scale_fill_manual(values = c(subiu = AZUL_CELESTE, caiu = VERMELHO)) +
  scale_x_continuous(labels = label_number(accuracy = 0.1, decimal.mark = ",")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = paste0("Distribuição da Diferença entre os Períodos - ",
                      sub("pct_", "", nome_pct_depois) |> sub(pattern = "_", replacement = "-"), " menos ",
                      sub("pct_", "", nome_pct_antes)  |> sub(pattern = "_", replacement = "-")),
       subtitle = paste0(n_kw, " palavras-chave classificadas como OUTRAS; mediana = ",
                         format(round(median(d_dif), 3), decimal.mark = ","), " p.p.; ",
                         "mediana de |dif| = ", format(round(median(abs(d_dif)), 3), decimal.mark = ","), " p.p."),
       x = "Diferença na proporção de artigos (pontos percentuais)", y = "Palavras-chave",
       caption = paste0(fonte, "\nDiferença = % dos artigos em ",
                        sub("pct_", "", nome_pct_depois) |> sub(pattern = "_", replacement = "-"),
                        " menos % dos artigos em ",
                        sub("pct_", "", nome_pct_antes) |> sub(pattern = "_", replacement = "-"),
                        ". Faixas de 0,1 p.p.")) +
  tema +
  theme(panel.grid.major.x = element_line(colour = GRADE, linewidth = 0.3))

salvar_grafico(g4_4, "G4_4_outras_distribuicao_diferenca", largura = 10, altura = 5.5)

message("\nGráficos salvos em ", PASTA_G)
message("\nTabelas salvas em ", PASTA_T)