setwd("C:/Users/franc/Desktop/BIIAP/04.Segunda Entrega/Materiais/Analise")

# #############################################################################
#
#   ANÁLISE DESCRITIVA
#   Pesquisa: Efeito da Modern IA sobre a publicação científica (2015–2025)
#
#   Fonte: dados/q3_base_veiculos_sjr.csv  (gerado pelo montar_base_q3.R)
#          uma linha por local de publicação x ano, com a contagem de
#          publicações de EP com IA e o quartil do local no SJR daquele ano
#   Não faz consultas à API.
#
#   QUESTÃO 3 – Como a qualidade dos locais de publicação se comportou com o
#   surgimento da Modern IA (Engenharia de Produção com IA)?
#
#     Gráfico 3.1  Distribuição anual das publicações por quartil do local
#                  (barras 100% empilhadas por quartil, rótulo = % do quartil no ano;
#                   acima de cada barra, n = total de publicações do ano)
#     Gráfico 3.2  O mesmo gráfico, considerando só as publicações em locais com
#                  quartil (Q1 a Q4); n = publicações com quartil no ano
#     Gráfico 3.3  Como o 3.1, um arquivo por tipo de publicação (3 imagens)
#     Gráfico 3.4  Como o 3.2, um arquivo por tipo de publicação (3 imagens)
#     Gráfico 3.5  Série temporal (linhas) da participação de cada quartil,
#                  incluindo "Sem quartil" – geral e por tipo (4 imagens)
#     Gráfico 3.6  Série temporal (linhas) da participação de cada quartil,
#                  só Q1–Q4 – geral e por tipo (4 imagens)
#                  (no eixo X, abaixo de cada ano: n = publicações do ano)
#
#   Quartil usado: melhor quartil do local em qualquer área (quartil_melhor)
#
#   Saídas: resultados/q3/quartil_melhor/{graficos,tabelas}/
#
# #############################################################################


# =============================================================================
# 1. CONFIGURAÇÃO
# =============================================================================

# Na primeira vez: install.packages(c("readr", "dplyr", "tidyr", "ggplot2", "scales"))
library("readr")
library("dplyr")
library("tidyr")
library("ggplot2")
library("scales")

# ---- Parâmetros ------------------------------------------------------------
ANOS            <- 2015:2025
# Definição de quartil usada. Cada versão é salva numa pasta própria
# (resultados/q3/<nome>/graficos e .../tabelas). Opções disponíveis:
#   quartil_melhor -> melhor quartil do local em qualquer área   (em uso)
#   quartil_ep     -> melhor quartil do local nas categorias de EP
# Para voltar a gerar também a versão de EP, acrescente à lista:
#   quartil_ep = "melhor quartil do local nas categorias de Engenharia de Produção"
QUARTIS_USADOS <- c(quartil_melhor = "melhor quartil do local em qualquer área")
AGRUPAR_SEM_QUARTIL <- TRUE       # TRUE = junta "Sem SJR", "Sem quartil" e "Sem quartil EP"
#        numa só categoria "Sem quartil"
MIN_PCT_ROTULO  <- 0              # Gráficos 3.1 e 3.2: só rotula segmentos com participação >= este %
MIN_PCT_ROTULO_TIPO <- 3          # Gráficos 3.3 e 3.4 (por tipo): idem; evita rótulos sobrepostos
# em segmentos muito finos (o valor exato fica na tabela)
DATA_EXTRACAO   <- "19/10/2026"
MARCO_IA        <- 2022.5         # linha vertical pontilhada entre 2022 e 2023 (início da Modern IA)

# ---- Tipos de publicação (painéis dos Gráficos 3.3 e 3.4) --------------------
ROTULO_TIPO <- c(qtde_artigo        = "Artigo de periódico",
                 qtde_artigo_evento = "Artigo de evento",
                 qtde_revisao       = "Revisão")

# ---- Cores -----------------------------------------------------------------
# Quartil é uma escala ORDENADA: um único tom de azul, do mais escuro (Q1) ao
# mais claro (Q4). As categorias sem quartil ficam em cinza (neutro).
TINTA   <- "#0b0b0b"   # texto principal e linha do total
TINTA_2 <- "#52514e"   # texto secundário
GRADE   <- "#e4e3df"

COR_QUARTIL <- c("Q1"             = "#1c4fa3",
                 "Q2"             = "#3f78c8",
                 "Q3"             = "#7aa9e0",
                 "Q4"             = "#b7d1f0",
                 "Sem quartil"    = "#c9c8c2",   # usado quando AGRUPAR_SEM_QUARTIL = TRUE
                 "Sem SJR"        = "#a8a7a1",
                 "Sem quartil EP" = "#e2e1dc")
# cor do texto dentro de cada segmento (contraste com o preenchimento)
COR_TEXTO_QUARTIL <- c("Q1" = "white", "Q2" = "white", "Q3" = TINTA, "Q4" = TINTA,
                       "Sem quartil" = TINTA, "Sem SJR" = TINTA, "Sem quartil EP" = TINTA)

# Cores para LINHAS (Gráficos 3.5 e 3.6): mesma ordem de azuis, porém mais
# escuras, porque uma linha fina precisa de mais contraste que uma barra.
COR_QUARTIL_LINHA <- c("Q1" = "#0d2f6e", "Q2" = "#1c4fa3", "Q3" = "#4f86d1",
                       "Q4" = "#8ab4e8", "Sem quartil" = "#8f8e88",
                       "Sem SJR" = "#8f8e88", "Sem quartil EP" = "#bdbcb6")

# ---- Formatação de números (padrão brasileiro) ------------------------------
num <- label_number(big.mark = ".", decimal.mark = ",")
pct <- label_number(accuracy = 0.1, suffix = "%", decimal.mark = ",")

# ---- Tema dos gráficos (igual ao das Questões 1 e 2) ------------------------
tema <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor     = element_blank(),
        panel.grid.major.x   = element_blank(),
        panel.grid.major.y   = element_line(colour = GRADE, linewidth = 0.3),
        axis.title           = element_text(colour = TINTA_2),
        axis.text            = element_text(colour = TINTA_2),
        plot.title           = element_text(face = "bold", colour = TINTA),
        plot.subtitle        = element_text(colour = TINTA_2),
        plot.caption         = element_text(colour = "#7a7974", hjust = 0),
        legend.position      = "top",
        legend.justification = "left",
        legend.title         = element_blank())

marco_ia <- geom_vline(xintercept = MARCO_IA, linetype = "dotted",
                       colour = "#bdbcb6", linewidth = 0.6)
eixo_x   <- scale_x_continuous(breaks = ANOS, expand = expansion(add = 0.6))


# =============================================================================
# 2. LEITURA E PREPARAÇÃO DOS DADOS
# =============================================================================
base_bruta <- read_csv("dados/q3_base_veiculos_sjr.csv", show_col_types = FALSE,
                       col_types = cols(.default = col_character())) |>
  mutate(ano = as.integer(ano),
         across(c(qtde_total, qtde_artigo, qtde_artigo_evento, qtde_revisao), as.integer)) |>
  filter(ano %in% ANOS)

# Resume a base por ano e quartil, considerando só os quartis em 'niveis'.
# Devolve a contagem e a participação (%) de cada quartil no ano, e o total do ano.
# Se a base tiver a coluna 'tipo_rot', o resumo é feito separadamente por tipo.
resumir_quartis <- function(base, niveis) {
  por_tipo <- "tipo_rot" %in% names(base)
  por_quartil <- base |>
    filter(quartil %in% niveis) |>
    group_by(across(any_of("tipo_rot")), ano, quartil) |>
    summarise(n = sum(qtde_total), .groups = "drop")
  por_quartil <- if (por_tipo) {
    complete(por_quartil, tipo_rot, ano = ANOS, quartil = niveis, fill = list(n = 0))
  } else {
    complete(por_quartil, ano = ANOS, quartil = niveis, fill = list(n = 0))
  }
  por_quartil <- por_quartil |>
    group_by(across(any_of("tipo_rot")), ano) |>
    # pmax(..., 1) evita divisão por zero em ano sem publicações
    mutate(prop_quartil = n / pmax(sum(n), 1),       # proporção 0–1 (usada no gráfico)
           pct_quartil  = 100 * prop_quartil) |>      # percentual 0–100 (rótulos e tabela)
    ungroup() |>
    mutate(quartil = factor(quartil, levels = niveis))   # Q1 primeiro (embaixo da pilha)
  
  por_ano <- por_quartil |>
    group_by(across(any_of("tipo_rot")), ano) |>
    summarise(total = sum(n), .groups = "drop")
  
  list(por_quartil = por_quartil, por_ano = por_ano)
}

# =============================================================================
# 3. FUNÇÕES AUXILIARES
# =============================================================================
# Títulos longos são quebrados em duas linhas no último " - " antes do limite,
# para não serem cortados na imagem
quebrar_titulo <- function(x, limite = 90) {
  if (nchar(x) <= limite) return(x)
  pos <- gregexpr(" - ", x, fixed = TRUE)[[1]]
  pos <- pos[pos <= limite]
  if (!length(pos) || pos[1] < 0) return(x)
  p <- max(pos)
  paste0(substr(x, 1, p - 1), "\n", substr(x, p + 3, nchar(x)))
}

# Seleciona um tipo e remove a coluna do tipo (assim o gráfico sai sem painéis)
so_tipo <- function(df, tp) df |> filter(tipo_rot == tp) |> select(-tipo_rot)

salvar_grafico <- function(grafico, pasta, nome, largura = 11, altura = 6) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(pasta, paste0(nome, ".png")), grafico,
         width = largura, height = altura, dpi = 300, bg = "white")
  print(grafico)
}

salvar_tabela <- function(tab, pasta, nome) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  write_csv2(tab, file.path(pasta, paste0(nome, ".csv")))
  View(tab, paste0(nome, " (", basename(dirname(pasta)), ")"))   # ex.: "T3_1_por_quartil (quartil_ep)"
  tab
}


# =============================================================================
# 4. GRÁFICO 3.1 – DISTRIBUIÇÃO DAS PUBLICAÇÕES POR QUARTIL (100%)
#    Cada barra soma 100% e mostra como as publicações do ano se dividem entre
#    os quartis (Q1 embaixo); rótulo do segmento = % do quartil no ano.
#    Acima de cada barra: n = total de publicações do ano, para o leitor saber
#    sobre quantas publicações cada percentual foi calculado.
# =============================================================================
grafico_por_quartil <- function(por_ano, por_quartil, titulo,
                                subtitulo = "Barras: participação de cada quartil no total de publicações do ano (%) | n: total de publicações do ano",
                                rodape = nota_rodape, min_pct = MIN_PCT_ROTULO) {
  niveis   <- levels(por_quartil$quartil)
  por_tipo <- "tipo_rot" %in% names(por_quartil)
  
  # Posição de cada rótulo = meio do segmento (na escala de 0 a 1 = 0% a 100%)
  rot_seg <- por_quartil |>
    arrange(ano, quartil) |>
    group_by(across(any_of("tipo_rot")), ano) |>
    mutate(y_meio = cumsum(prop_quartil) - prop_quartil / 2) |>
    ungroup() |>
    filter(n > 0, pct_quartil >= min_pct) |>
    mutate(rotulo = pct(pct_quartil))
  
  ggplot() +
    marco_ia +
    # position_fill: cada barra é normalizada para somar exatamente 100%,
    # então todas têm a mesma altura, qualquer que seja o n do ano
    geom_col(data = por_quartil,
             aes(ano, n, fill = quartil),
             width = 0.75, colour = "white", linewidth = 0.4,
             position = position_fill(reverse = TRUE)) +
    geom_text(data = rot_seg,
              aes(ano, y_meio, label = rotulo, colour = quartil),
              size = 2.6, show.legend = FALSE) +
    geom_text(data = por_ano, aes(ano, 1, label = paste0("n = ", num(total))),
              vjust = -0.6, size = 2.8, colour = TINTA) +
    # um painel por tipo de publicação (só nos Gráficos 3.3 e 3.4)
    { if (por_tipo) facet_wrap(~ tipo_rot, ncol = 1) } +
    scale_fill_manual(values = COR_QUARTIL[niveis], breaks = niveis) +
    scale_colour_manual(values = COR_TEXTO_QUARTIL, guide = "none") +
    eixo_x +
    # sem "limits" no eixo: travar em 0–100% faria o ggplot descartar segmentos
    # cuja soma passa de 100% por arredondamento (barras ficariam incompletas)
    scale_y_continuous(labels = label_percent(), breaks = seq(0, 1, 0.25),
                       expand = expansion(mult = c(0, 0.07))) +
    labs(title = quebrar_titulo(titulo),
         subtitle = subtitulo,
         x = NULL, y = "Participação no ano (%)", caption = rodape) +
    tema +
    theme(strip.text = element_text(face = "bold", colour = TINTA, hjust = 0, size = 10),
          panel.spacing.y = unit(1.6, "lines"))
}

# =============================================================================
# GRÁFICO DE LINHAS – PARTICIPAÇÃO DE CADA QUARTIL AO LONGO DO TEMPO
#   Uma linha por quartil com a % que ele representa no ano.
#   O n de cada ano aparece no eixo X, abaixo do ano.
#   O nome de cada quartil é escrito no fim da sua linha (além da legenda).
#   Anos com n = 0 ficam sem ponto (a linha é interrompida), para não
#   parecer que todos os quartis caíram para 0%.
# =============================================================================
grafico_linhas_quartil <- function(por_ano, por_quartil, titulo, subtitulo, rodape) {
  niveis <- levels(por_quartil$quartil)
  
  df <- por_quartil |>
    left_join(por_ano, by = "ano") |>
    mutate(pct_quartil = ifelse(total > 0, pct_quartil, NA_real_))
  
  # rótulo do fim da linha: último ano com dado. Quando dois quartis terminam
  # com valores próximos, os rótulos são afastados verticalmente (distância
  # mínima = 4% da altura do eixo) para não se sobreporem.
  fim <- df |>
    filter(!is.na(pct_quartil)) |>
    group_by(quartil) |>
    slice_max(ano, n = 1) |>
    ungroup() |>
    arrange(pct_quartil)
  dist_min <- 0.04 * max(df$pct_quartil, na.rm = TRUE)
  fim$y_rotulo <- fim$pct_quartil
  for (k in seq_len(nrow(fim))[-1])
    fim$y_rotulo[k] <- max(fim$y_rotulo[k], fim$y_rotulo[k - 1] + dist_min)
  
  rotulos_x <- setNames(paste0(por_ano$ano, "\nn = ", num(por_ano$total)), por_ano$ano)
  
  ggplot(df, aes(ano, pct_quartil, colour = quartil, group = quartil)) +
    marco_ia +
    geom_line(linewidth = 0.9, na.rm = TRUE) +
    geom_point(size = 2.4, na.rm = TRUE) +
    geom_text(data = fim, aes(y = y_rotulo, label = quartil), hjust = 0, nudge_x = 0.25,
              size = 3, fontface = "bold", show.legend = FALSE) +
    scale_colour_manual(values = COR_QUARTIL_LINHA[niveis], breaks = niveis) +
    scale_x_continuous(breaks = ANOS, labels = rotulos_x[as.character(ANOS)],
                       expand = expansion(add = c(0.4, 1.3))) +
    scale_y_continuous(labels = label_number(suffix = "%"), limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.08))) +
    labs(title = quebrar_titulo(titulo), subtitle = subtitulo,
         x = NULL, y = "Participação no ano (%)", caption = rodape) +
    tema +
    theme(axis.text.x = element_text(lineheight = 1.1))
}

tabela_por_quartil <- function(por_ano, por_quartil) {
  niveis <- levels(por_quartil$quartil)
  if ("tipo_rot" %in% names(por_quartil)) {      # versão por tipo (Tabelas 3.3 e 3.4)
    return(por_quartil |>
             select(Tipo = tipo_rot, Ano = ano, quartil, n, pct_quartil) |>
             pivot_wider(names_from = quartil, values_from = c(n, pct_quartil),
                         names_glue = "{quartil} ({ifelse(.value == 'n', 'n', '%')})") |>
             mutate(across(ends_with("(%)"), ~ round(.x, 2))) |>
             left_join(select(por_ano, Tipo = tipo_rot, Ano = ano, Total = total), by = c("Tipo", "Ano")) |>
             select(Tipo, Ano, unlist(lapply(niveis, \(q) paste0(q, c(" (n)", " (%)")))), Total) |>
             arrange(Tipo, Ano))
  }
  por_quartil |>
    select(Ano = ano, quartil, n, pct_quartil) |>
    pivot_wider(names_from = quartil, values_from = c(n, pct_quartil),
                names_glue = "{quartil} ({ifelse(.value == 'n', 'n', '%')})") |>
    mutate(across(ends_with("(%)"), ~ round(.x, 2))) |>
    left_join(select(por_ano, Ano = ano, Total = total), by = "Ano") |>
    select(Ano, unlist(lapply(niveis, \(q) paste0(q, c(" (n)", " (%)")))), Total) |>
    arrange(Ano)
}


# =============================================================================
# 5. QUESTÃO 3 – ENGENHARIA DE PRODUÇÃO COM IA
# =============================================================================
for (QUARTIL_USADO in names(QUARTIS_USADOS)) {
  # ---- Quartil desta rodada e rodapé dos gráficos ----
  nome_quartil <- QUARTIS_USADOS[[QUARTIL_USADO]]
  
  nota_rodape <- paste0(
    "Fonte: Scopus (dados extraídos em ", DATA_EXTRACAO, ") e SCImago Journal Rank (SJR).",
    "\nLinha vertical pontilhada: transição 2022-2023, popularização da Modern IA.")
  
  # ---- Classificação de cada linha pelo quartil desta rodada ----
  base <- base_bruta
  base$quartil <- base[[QUARTIL_USADO]]
  if (AGRUPAR_SEM_QUARTIL)
    base$quartil <- ifelse(base$quartil %in% c("Q1", "Q2", "Q3", "Q4"), base$quartil, "Sem quartil")
  
  # ---- Resumos usados nos gráficos ----
  # Gráfico 3.1: todas as categorias (Q1–Q4 e sem quartil)
  NIVEIS_TODOS <- intersect(names(COR_QUARTIL), unique(base$quartil))
  todos <- resumir_quartis(base, NIVEIS_TODOS)
  
  # Gráfico 3.2: só Q1–Q4
  NIVEIS_Q <- c("Q1", "Q2", "Q3", "Q4")
  so_quartis <- resumir_quartis(base, NIVEIS_Q)
  
  # Gráficos 3.3 e 3.4: mesma lógica, separada por tipo de publicação.
  # A base tem uma linha por local x ano com as contagens de cada tipo em colunas;
  # aqui ela vira uma linha por local x ano x tipo (qtde_total = contagem do tipo).
  base_tipo <- base |>
    select(ano, quartil, all_of(names(ROTULO_TIPO))) |>
    pivot_longer(all_of(names(ROTULO_TIPO)), names_to = "tipo", values_to = "qtde_total") |>
    mutate(tipo_rot = factor(ROTULO_TIPO[tipo], levels = ROTULO_TIPO))
  
  todos_tipo      <- resumir_quartis(base_tipo, NIVEIS_TODOS)
  so_quartis_tipo <- resumir_quartis(base_tipo, NIVEIS_Q)
  
  # ---- Pastas de saída desta rodada ----
  PASTA_Q3_G <- file.path("resultados/q3", QUARTIL_USADO, "graficos")
  PASTA_Q3_T <- file.path("resultados/q3", QUARTIL_USADO, "tabelas")
  
  # Gráfico 3.1 – publicações por quartil (todas as categorias)
  t3_1 <- salvar_tabela(tabela_por_quartil(todos$por_ano, todos$por_quartil),
                        PASTA_Q3_T, "T3_1_por_quartil")
  salvar_grafico(grafico_por_quartil(todos$por_ano, todos$por_quartil,
                                     "Distribuição das Publicações por Quartil por Ano - Publicações em Geral"),
                 PASTA_Q3_G, "G3_1_por_quartil", altura = 7)
  
  # Gráfico 3.2 – publicações por quartil, só locais com quartil (Q1–Q4)
  rodape_3_2 <- paste0(
    "Fonte: Scopus (dados extraídos em ", DATA_EXTRACAO, ") e SCImago Journal Rank (SJR).",
    "\nLinha vertical pontilhada: transição 2022-2023, popularização da Modern IA.")
  
  t3_2 <- salvar_tabela(tabela_por_quartil(so_quartis$por_ano, so_quartis$por_quartil),
                        PASTA_Q3_T, "T3_2_por_quartil_so_q1_q4")
  salvar_grafico(grafico_por_quartil(so_quartis$por_ano, so_quartis$por_quartil,
                                     "Distribuição das Publicações entre Quartis por Ano - Publicações em Geral",
                                     subtitulo = "Barras: participação de cada quartil nas publicações com quartil do ano (%) | n: publicações com quartil no ano",
                                     rodape = rodape_3_2),
                 PASTA_Q3_G, "G3_2_por_quartil_so_q1_q4", altura = 7)
  
  # Gráficos 3.3 e 3.4 – um arquivo por tipo de publicação
  # (as tabelas T3_3 e T3_4 continuam reunindo os três tipos)
  t3_3 <- salvar_tabela(tabela_por_quartil(todos_tipo$por_ano, todos_tipo$por_quartil),
                        PASTA_Q3_T, "T3_3_por_quartil_por_tipo")
  t3_4 <- salvar_tabela(tabela_por_quartil(so_quartis_tipo$por_ano, so_quartis_tipo$por_quartil),
                        PASTA_Q3_T, "T3_4_por_quartil_so_q1_q4_por_tipo")
  
  for (i in seq_along(ROTULO_TIPO)) {
    tp     <- ROTULO_TIPO[[i]]
    sufixo <- sub("^qtde_", "", names(ROTULO_TIPO)[i])   # artigo, artigo_evento, revisao
    
    # Gráfico 3.3 – como o 3.1 (todas as categorias), só para este tipo
    salvar_grafico(
      grafico_por_quartil(so_tipo(todos_tipo$por_ano, tp), so_tipo(todos_tipo$por_quartil, tp),
                          paste0("Distribuição das Publicações por Quartil por Ano - ", tp),
                          subtitulo = "Barras: participação de cada quartil no total de publicações do tipo no ano (%) | n: publicações do tipo no ano",
                          min_pct = MIN_PCT_ROTULO_TIPO),
      PASTA_Q3_G, paste0("G3_3_por_quartil_", sufixo), altura = 7)
    
    # Gráfico 3.4 – como o 3.2 (só Q1–Q4), só para este tipo
    salvar_grafico(
      grafico_por_quartil(so_tipo(so_quartis_tipo$por_ano, tp), so_tipo(so_quartis_tipo$por_quartil, tp),
                          paste0("Distribuição das Publicações entre Quartis por Ano - ", tp),
                          subtitulo = "Barras: participação de cada quartil nas publicações com quartil do tipo no ano (%) | n: publicações do tipo com quartil no ano",
                          rodape = rodape_3_2, min_pct = MIN_PCT_ROTULO_TIPO),
      PASTA_Q3_G, paste0("G3_4_por_quartil_so_q1_q4_", sufixo), altura = 7)
  }
  
  # Gráficos 3.5 e 3.6 – séries temporais da participação de cada quartil
  # 4 escopos (geral + 3 tipos) x 2 versões (com e sem "Sem quartil") = 8 imagens
  escopos <- c(list(geral = list(nome = "Publicações em Geral",
                                 todos = todos, so_q = so_quartis)),
               setNames(lapply(seq_along(ROTULO_TIPO), function(i) {
                 tp <- ROTULO_TIPO[[i]]
                 list(nome  = tp,
                      todos = list(por_ano     = so_tipo(todos_tipo$por_ano, tp),
                                   por_quartil = so_tipo(todos_tipo$por_quartil, tp)),
                      so_q  = list(por_ano     = so_tipo(so_quartis_tipo$por_ano, tp),
                                   por_quartil = so_tipo(so_quartis_tipo$por_quartil, tp)))
               }), sub("^qtde_", "", names(ROTULO_TIPO))))
  
  for (chave in names(escopos)) {
    e <- escopos[[chave]]
    
    # Gráfico 3.5 – com "Sem quartil"
    salvar_grafico(
      grafico_linhas_quartil(e$todos$por_ano, e$todos$por_quartil,
                             paste0("Distribuição das Publicações por Quartil ao Longo do Tempo - ", e$nome),
                             subtitulo = "Linhas: participação de cada quartil no total de publicações do ano (%) | n: publicações do ano",
                             rodape = nota_rodape),
      PASTA_Q3_G, paste0("G3_5_linhas_quartil_", chave))
    
    # Gráfico 3.6 – só Q1–Q4
    salvar_grafico(
      grafico_linhas_quartil(e$so_q$por_ano, e$so_q$por_quartil,
                             paste0("Distribuição das Publicações entre Quartis ao Longo do Tempo - ", e$nome),
                             subtitulo = "Linhas: participação de cada quartil nas publicações com quartil do ano (%) | n: publicações com quartil no ano",
                             rodape = rodape_3_2),
      PASTA_Q3_G, paste0("G3_6_linhas_quartil_so_q1_q4_", chave))
  }
  
  message("Versão ", QUARTIL_USADO, " concluída: gráficos em ", PASTA_Q3_G, " e tabelas em ", PASTA_Q3_T)
}

message("Questão 3 concluída: resultados em resultados/q3/", paste(names(QUARTIS_USADOS), collapse = " e resultados/q3/"))