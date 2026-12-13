setwd("C:/Users/franc/Desktop/BIIAP/04.Segunda Entrega/Materiais/Analise")

# #############################################################################
#
#   MONTAR BASE DA QUESTÃO 3 – QUALIDADE DOS LOCAIS DE PUBLICAÇÃO
#   Pesquisa: Efeito da Modern IA sobre a publicação científica
#   Período analisado na Q3: 2015–2025 (2026, ano incompleto, fica de fora)
#
#   Entrada 1: dados/q4_ep_ia_registros.csv  (registros baixados na extração da Q4)
#   Entrada 2: dados/sjr/*.csv               (rankings anuais do SCImago, um arquivo por ano)
#
#   Passo A – agrupa os registros por LOCAL DE PUBLICAÇÃO x ANO:
#             source_id | ano | qtde_total | qtde_artigo | qtde_artigo_evento | qtde_revisao
#   Passo B – lê os arquivos do SJR e junta (merge) com a tabela do passo A
#             pelo ID do local (Scopus Source ID = "Sourceid" do SJR) e pelo ano;
#             o que não ligar pelo ID tenta uma segunda vez pelo ISSN/e-ISSN
#
#   Saídas:
#     dados/q3_base_veiculos.csv      -> tabela do passo A (sem SJR)
#     dados/q3_base_veiculos_sjr.csv  -> tabela final, com SJR, quartil e h-index
#     dados/q3_veiculos_sem_sjr.csv   -> locais que não foram encontrados no SJR
#     dados/q3_veiculos_ligados_por_issn.csv -> locais ligados ao SJR pelo ISSN (conferência)
#
#   Não faz consultas à API.
#
# #############################################################################


# =============================================================================
# 1. CONFIGURAÇÃO
# =============================================================================
# Na primeira vez: install.packages(c("readr", "dplyr", "tidyr", "stringr", "purrr"))
library("readr")
library("dplyr")
library("tidyr")
library("stringr")
library("purrr")

ARQ_Q4    <- "dados/q4_ep_ia_registros.csv"
PASTA_SJR <- "dados/sjr"
ANOS      <- 2015:2025   # 2026 excluído da Q3 (ano incompleto)

# Categorias do SJR que correspondem aos códigos ASJC usados para definir EP.
# Usadas para calcular o "melhor quartil dentro de EP" de cada local.
CATEGORIAS_EP <- c(
  "Business and International Management",        # 1403
  "Management of Technology and Innovation",      # 1405
  "Strategy and Management",                      # 1408
  "Industrial Relations",                         # 1410
  "Computer Science Applications",                # 1706
  "Management Science and Operations Research",   # 1803
  "Industrial and Manufacturing Engineering"      # 2209
)

dir.create(PASTA_SJR, recursive = TRUE, showWarnings = FALSE)


# =============================================================================
# 2. PASSO A – TABELA POR LOCAL DE PUBLICAÇÃO x ANO
# =============================================================================
q4 <- read_csv(ARQ_Q4, show_col_types = FALSE,
               col_types = cols(.default = col_character()))   # tudo como texto, sem perder zeros do ISSN

# Valor mais frequente de um campo (ignora vazios)
moda <- function(x) {
  x <- x[!is.na(x) & x != ""]
  if (!length(x)) NA_character_ else names(which.max(table(x)))
}

base <- q4 |>
  mutate(ano = as.integer(ano)) |>
  filter(ano %in% ANOS) |>
  # Um local de publicação pode aparecer com pequenas variações de nome entre os
  # registros; o ID (source_id) é o identificador estável, por isso o
  # agrupamento é feito por ele. Nome, ISSN e tipo de fonte ficam com o valor
  # mais frequente para aquele ID.
  group_by(source_id) |>
  mutate(veiculo    = moda(veiculo),
         issn       = moda(issn),
         eissn      = moda(eissn),
         tipo_fonte = moda(tipo_fonte)) |>
  ungroup() |>
  count(source_id, veiculo, issn, eissn, tipo_fonte, ano, tipo, name = "n") |>
  pivot_wider(names_from = tipo, values_from = n, values_fill = 0,
              names_prefix = "qtde_")

# garante as três colunas mesmo que algum tipo não apareça nos dados
for (cl in c("qtde_artigo", "qtde_artigo_evento", "qtde_revisao"))
  if (!cl %in% names(base)) base[[cl]] <- 0L

base <- base |>
  mutate(qtde_total = qtde_artigo + qtde_artigo_evento + qtde_revisao) |>
  select(source_id, veiculo, issn, eissn, tipo_fonte, ano,
         qtde_total, qtde_artigo, qtde_artigo_evento, qtde_revisao) |>
  arrange(ano, desc(qtde_total))

write_csv(base, "dados/q3_base_veiculos.csv", na = "")
message("Passo A: ", n_distinct(base$source_id), " locais de publicação | ",
        nrow(base), " linhas (local x ano) | ", sum(base$qtde_total), " publicações")

# Conferência: o total da base deve bater com o nº de registros da Q4 no período
n_q4 <- sum(as.integer(q4$ano) %in% ANOS)
if (sum(base$qtde_total) != n_q4)
  warning("Total da base (", sum(base$qtde_total), ") difere dos registros da Q4 (", n_q4,
          "). Verifique registros sem tipo ou sem source_id.")


# =============================================================================
# 3. PASSO B – LEITURA DO SJR
# =============================================================================
# Como baixar: em https://www.scimagojr.com/journalrank.php escolha o ano
# (sem filtrar área/categoria) e clique em "Download data". Salve cada arquivo
# em dados/sjr/ mantendo o ano no nome (ex.: "scimagojr 2023.csv").
# O arquivo vem com ";" como separador e vírgula decimal.

ler_sjr <- function(arquivo) {
  ano_arq <- as.integer(str_extract(basename(arquivo), "\\d{4}"))
  if (is.na(ano_arq)) stop("O nome do arquivo precisa conter o ano: ", arquivo)
  
  df <- read_delim(arquivo, delim = ";", show_col_types = FALSE,
                   locale = locale(decimal_mark = ",", grouping_mark = "."),
                   col_types = cols(.default = col_character()))
  
  # Localiza as colunas pelo nome (o SCImago muda alguns nomes entre anos)
  col <- function(padrao) {
    achou <- grep(padrao, names(df), ignore.case = TRUE, value = TRUE)
    if (length(achou)) achou[1] else NA_character_
  }
  pegar <- function(padrao) {
    nome <- col(padrao)
    if (is.na(nome)) rep(NA_character_, nrow(df)) else df[[nome]]
  }
  
  tibble(
    ano_sjr        = ano_arq,
    source_id      = pegar("^Sourceid$"),
    titulo_sjr     = pegar("^Title$"),
    tipo_sjr       = pegar("^Type$"),
    issn_sjr       = pegar("^Issn$"),
    sjr            = parse_number(pegar("^SJR$"), locale = locale(decimal_mark = ",")),
    quartil_arquivo = pegar("Best Quartile"),   # "SJR Best Quartile" do arquivo (só para conferência)
    h_index        = parse_number(pegar("^H index$")),
    categorias     = pegar("^Categories$")
  )
}

arquivos_sjr <- list.files(PASTA_SJR, pattern = "\\.csv$", full.names = TRUE)
if (!length(arquivos_sjr))
  stop("Nenhum arquivo do SJR em ", PASTA_SJR, ". Baixe os rankings anuais e rode de novo.")

sjr <- map_dfr(arquivos_sjr, ler_sjr) |>
  filter(!is.na(source_id)) |>
  distinct(ano_sjr, source_id, .keep_all = TRUE)

ANOS_SJR <- sort(unique(sjr$ano_sjr))
message("SJR lido: anos ", paste(ANOS_SJR, collapse = ", "), " | ", nrow(sjr), " linhas")

# Os DOIS quartis são calculados da MESMA fonte (o campo "Categories"), para
# serem sempre coerentes entre si:
#   quartil_melhor -> melhor quartil entre TODAS as categorias do local
#   quartil_ep     -> melhor quartil entre as categorias de EP (CATEGORIAS_EP)
# Como EP é um subconjunto das categorias, quartil_melhor é sempre igual ou
# melhor que quartil_ep.
# O campo "Categories" vem como "Categoria A (Q1); Categoria B (Q2); ..."
melhor_quartil <- function(categorias, so_estas = NULL) {
  map_chr(categorias, function(txt) {
    if (is.na(txt)) return(NA_character_)
    partes <- str_split(txt, ";\\s*")[[1]]
    nomes  <- str_trim(str_remove(partes, "\\s*\\(Q\\d\\)$"))
    quart  <- str_extract(partes, "Q\\d")
    manter <- !is.na(quart)
    if (!is.null(so_estas)) manter <- manter & nomes %in% so_estas
    if (!any(manter)) NA_character_ else sort(quart[manter])[1]   # "Q1" < "Q2" < ...
  })
}
sjr <- sjr |>
  mutate(quartil_melhor = melhor_quartil(categorias),
         quartil_ep     = melhor_quartil(categorias, so_estas = CATEGORIAS_EP))

# Conferência: quartil calculado x "SJR Best Quartile" do arquivo
diverge <- sjr |>
  filter(!is.na(quartil_arquivo), quartil_arquivo != "-",
         quartil_arquivo != coalesce(quartil_melhor, ""))
if (nrow(diverge))
  message("Aviso: ", nrow(diverge), " linhas do SJR em que o 'SJR Best Quartile' do arquivo ",
          "difere do melhor quartil das categorias (prevalece o das categorias).")


# =============================================================================
# 4. MERGE – BASE x SJR
# =============================================================================
# Regra do ano: cada publicação recebe o SJR do MESMO ano. Com o período
# 2015–2025 e o SJR baixado até 2025, todas as linhas usam o ranking do próprio
# ano. A regra de fallback (usar o ranking mais recente disponível) fica como
# proteção caso falte algum arquivo do SJR; a coluna "sjr_usado_outro_ano"
# mostra se isso aconteceu.
#
# A ligação é feita em DUAS etapas:
#   Etapa 1 – pelo source_id (ID do Scopus = "Sourceid" do SJR) e pelo ano.
#   Etapa 2 – SÓ para as linhas que ficaram sem ligação na etapa 1: pelo ISSN
#             ou e-ISSN e pelo ano. Recupera revistas que o Scopus recadastrou
#             com um ID novo enquanto o SJR manteve o antigo.
#             Se um ISSN apontar para mais de uma revista no SJR daquele ano,
#             a ligação é descartada (ambígua).
# A coluna "ligacao_sjr" registra como cada linha foi ligada:
#   "source_id" | "issn" | "sem ligação"

# Padroniza ISSN: só dígitos/X, 8 caracteres (repõe zero inicial perdido)
norm_issn <- function(x) {
  x <- toupper(gsub("[^0-9Xx]", "", x))
  ifelse(nchar(x) %in% 7:8, str_pad(x, 8, side = "left", pad = "0"), NA_character_)
}

# Tabela auxiliar do SJR: um ISSN por linha (o campo Issn pode ter vários,
# separados por vírgula). Remove ISSNs ambíguos (ligados a mais de um Sourceid
# no mesmo ano).
sjr_issn <- sjr |>
  select(ano_sjr, source_id_sjr = source_id, issn_sjr) |>
  separate_rows(issn_sjr, sep = ",\\s*") |>
  mutate(issn_chave = norm_issn(issn_sjr)) |>
  filter(!is.na(issn_chave)) |>
  distinct(ano_sjr, issn_chave, source_id_sjr) |>
  group_by(ano_sjr, issn_chave) |>
  filter(n_distinct(source_id_sjr) == 1) |>
  ungroup()

base_ano <- base |>
  mutate(ano_sjr = pmin(ano, max(ANOS_SJR)),
         ano_sjr = ifelse(ano_sjr < min(ANOS_SJR), min(ANOS_SJR), ano_sjr))

# ---- Etapa 1: ligação pelo source_id ----------------------------------------
etapa1 <- base_ano |>
  left_join(sjr |> mutate(.ligacao = "source_id"), by = c("source_id", "ano_sjr"))

ligadas_id <- etapa1 |>
  filter(!is.na(.ligacao)) |>
  mutate(source_id_sjr = source_id)

# ---- Etapa 2: ligação pelo ISSN (só para quem ficou sem ligação) ------------
sem_ligacao <- etapa1 |>
  filter(is.na(.ligacao)) |>
  select(all_of(names(base_ano))) |>
  mutate(.linha = row_number())

candidatos <- sem_ligacao |>
  select(.linha, ano_sjr, issn, eissn) |>
  pivot_longer(c(issn, eissn), names_to = "campo", values_to = "issn_valor") |>
  mutate(issn_chave = norm_issn(issn_valor)) |>
  filter(!is.na(issn_chave)) |>
  inner_join(sjr_issn, by = c("ano_sjr", "issn_chave")) |>
  group_by(.linha) |>
  filter(n_distinct(source_id_sjr) == 1) |>   # ISSN e e-ISSN apontando para revistas diferentes -> descarta
  summarise(source_id_sjr = first(source_id_sjr), .groups = "drop")

ligadas_issn <- sem_ligacao |>
  left_join(candidatos, by = ".linha") |>
  left_join(sjr |> rename(source_id_sjr = source_id) |> mutate(.ligacao = "issn"),
            by = c("source_id_sjr", "ano_sjr")) |>
  select(-.linha)

message("Ligação pelo ISSN: ", sum(ligadas_issn$.ligacao == "issn", na.rm = TRUE),
        " linhas (local x ano) recuperadas | ",
        sum(ligadas_issn$qtde_total[ligadas_issn$.ligacao %in% "issn"]), " publicações")

# ---- Junta as duas etapas e cria os rótulos ---------------------------------
base_sjr <- bind_rows(ligadas_id, ligadas_issn) |>
  mutate(
    ligacao_sjr = coalesce(.ligacao, "sem ligação"),
    sjr_usado_outro_ano = ano_sjr != ano,
    # Rótulos para quando não há quartil:
    #   "Sem SJR"         -> o local não está no ranking do SJR
    #   "Sem quartil"     -> está no SJR, mas sem quartil (ex.: algumas séries de anais)
    #   "Sem quartil EP"  -> tem quartil, mas em nenhuma categoria de EP
    quartil_melhor = case_when(is.na(sjr)            ~ "Sem SJR",
                               is.na(quartil_melhor) ~ "Sem quartil",
                               TRUE                  ~ quartil_melhor),
    quartil_ep     = case_when(is.na(sjr)                      ~ "Sem SJR",
                               quartil_melhor == "Sem quartil" ~ "Sem quartil",
                               is.na(quartil_ep)               ~ "Sem quartil EP",
                               TRUE                            ~ quartil_ep)
  ) |>
  select(source_id, veiculo, issn, eissn, tipo_fonte, ano,
         qtde_total, qtde_artigo, qtde_artigo_evento, qtde_revisao,
         ligacao_sjr, source_id_sjr, ano_sjr, sjr_usado_outro_ano,
         sjr, quartil_melhor, quartil_ep, h_index,
         titulo_sjr, tipo_sjr, categorias) |>
  arrange(ano, desc(qtde_total))

# Conferência: a junção não pode criar nem perder linhas
stopifnot(nrow(base_sjr) == nrow(base), sum(base_sjr$qtde_total) == sum(base$qtde_total))

# Locais recuperados pelo ISSN (para conferência visual)
recuperados_issn <- base_sjr |>
  filter(ligacao_sjr == "issn") |>
  group_by(source_id, source_id_sjr, veiculo, titulo_sjr) |>
  summarise(publicacoes = sum(qtde_total), anos = paste(sort(unique(ano)), collapse = ", "),
            .groups = "drop") |>
  arrange(desc(publicacoes))
write_csv(recuperados_issn, "dados/q3_veiculos_ligados_por_issn.csv", na = "")

write_csv(base_sjr, "dados/q3_base_veiculos_sjr.csv", na = "")


# =============================================================================
# 5. CONFERÊNCIA DO MERGE
# =============================================================================
sem_sjr <- base_sjr |>
  filter(is.na(sjr)) |>
  group_by(source_id, veiculo, tipo_fonte) |>
  summarise(publicacoes = sum(qtde_total), anos = paste(sort(unique(ano)), collapse = ", "),
            .groups = "drop") |>
  arrange(desc(publicacoes))
write_csv(sem_sjr, "dados/q3_veiculos_sem_sjr.csv", na = "")

cobertura <- base_sjr |>
  group_by(ano) |>
  summarise(publicacoes = sum(qtde_total),
            com_sjr     = sum(qtde_total[!is.na(sjr)]),
            pct_com_sjr = round(100 * com_sjr / publicacoes, 1),
            ano_sjr     = first(ano_sjr),
            .groups = "drop")

cat("\n=== Cobertura do SJR (publicações cujo local tem SJR) ===\n")
print(cobertura, n = Inf)
cat("\n=== Publicações por quartil (melhor quartil em EP) ===\n")
print(base_sjr |> count(quartil_ep, wt = qtde_total, name = "publicacoes") |>
        mutate(pct = round(100 * publicacoes / sum(publicacoes), 1)))
cat("\n=== Como as publicações foram ligadas ao SJR ===\n")
print(base_sjr |> count(ligacao_sjr, wt = qtde_total, name = "publicacoes") |>
        mutate(pct = round(100 * publicacoes / sum(publicacoes), 1)))
cat("\nLocais sem SJR: ", nrow(sem_sjr), " (lista em dados/q3_veiculos_sem_sjr.csv)\n")
cat("Locais ligados pelo ISSN: ", nrow(recuperados_issn),
    " (lista em dados/q3_veiculos_ligados_por_issn.csv)\n")

View(base_sjr, "Q3 base com SJR")
View(sem_sjr,  "Q3 locais sem SJR")
View(recuperados_issn, "Q3 ligados por ISSN")
if (any(base_sjr$sjr_usado_outro_ano))
  warning("Algumas linhas usaram o SJR de outro ano. Verifique se falta algum arquivo em ", PASTA_SJR)
message("Base da Q3 salva em dados/q3_base_veiculos_sjr.csv")