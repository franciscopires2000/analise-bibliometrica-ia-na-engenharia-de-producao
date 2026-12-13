setwd("C:/Users/franc/Desktop/BIIAP/04.Segunda Entrega/Materiais/Analise")

# #############################################################################
#
#   ANÁLISE DESCRITIVA
#   Pesquisa: Efeito da Modern IA sobre a publicação científica (2015–2026)
#
#   Fonte: dados/q1_q2_volume_anual.csv  (gerado pelo script de extração)
#          colunas: cenario | tipo | ano | publicacoes
#          cenários usados aqui: "ep" (Engenharia de Produção) e "ep_ia"
#          (Engenharia de Produção com IA nas palavras-chave dos autores)
#   Não faz consultas à API.
#
#   QUESTÃO 2 – Como a Modern IA afetou a publicação científica em Engenharia
#   de Produção, na ótica do volume anual, na temática geral da área e nas
#   pesquisas com IA?
#
#     Gráfico 2.1  Evolução anual do total de publicações
#                  (linha; rótulo = variação absoluta e % sobre o ano anterior)
#     Gráfico 2.2  Evolução anual por tipo de publicação
#                  (linha do total, rótulo = valor absoluto;
#                   barras empilhadas por tipo, rótulo = % do tipo no ano)
#     Gráfico 2.3  Evolução anual das publicações com IA
#                  (linha lilás; rótulo = valor absoluto e % do total do ano)
#     Gráfico 2.4  Taxa de crescimento anual: total x publicações com IA
#                  (barras agrupadas; rótulo = variação % sobre o ano anterior)
#     Gráfico 2.5  Participação de IA em cada tipo de publicação
#                  (um painel por tipo; rótulo = % com IA e nº de publicações com IA do tipo)
#
#   Saídas: resultados/q2/graficos/*.png  e  resultados/q2/tabelas/*.csv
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
ANO_PARCIAL     <- 2026    # ano em andamento: exibido mais claro e com linha tracejada
INCLUIR_PARCIAL <- TRUE    # FALSE para mostrar só 2015–2025
MIN_PCT_ROTULO  <- 0       # Gráfico 2.2: só rotula segmentos com participação >= este %
G5_ESCALA_LIVRE <- FALSE         # Gráfico 2.5: TRUE = cada painel com seu próprio eixo Y;
#              FALSE = mesmo eixo nos 3 painéis (compara níveis)
CRESC_INCLUIR_PARCIAL <- FALSE  # Gráfico 2.4: TRUE inclui a variação 2025->2026 (ano incompleto)
DATA_EXTRACAO   <- "19/10/2026"
MARCO_IA        <- 2022.5  # linha vertical pontilhada entre 2022 e 2023 (início da Modern IA)

# ---- Nomes e cores ---------------------------------------------------------
ROTULO_TIPO <- c(artigo        = "Artigo de periódico",
                 artigo_evento = "Artigo de evento",
                 revisao       = "Revisão")

AZUL_MARINHO <- "#1c4fa3"   # artigo de periódico
AZUL_CELESTE <- "#55aaea"   # artigo de evento
LARANJA      <- "#eb6834"   # revisão
LILAS        <- "#8b7fe0"   # publicações com IA
TINTA        <- "#0b0b0b"   # texto principal e linha do total
TINTA_2      <- "#52514e"   # texto secundário
GRADE        <- "#e4e3df"

COR_TIPO <- c("Artigo de periódico" = AZUL_MARINHO,
              "Artigo de evento"    = AZUL_CELESTE,
              "Revisão"             = LARANJA)
# cor do texto dentro de cada segmento (contraste com o preenchimento)
COR_TEXTO_TIPO <- c("Artigo de periódico" = "white",
                    "Artigo de evento"    = TINTA,
                    "Revisão"             = "white")

# ---- Formatação de números (padrão brasileiro) ------------------------------
num   <- label_number(big.mark = ".", decimal.mark = ",")
num_s <- label_number(big.mark = ".", decimal.mark = ",", style_positive = "plus")
pct   <- label_number(accuracy = 0.1, suffix = "%", decimal.mark = ",")
pct_s <- label_number(accuracy = 0.1, suffix = "%", decimal.mark = ",", style_positive = "plus")
pct2  <- label_number(accuracy = 0.01, suffix = "%", decimal.mark = ",")   # duas casas decimais

# ---- Tema dos gráficos -----------------------------------------------------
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

# Rodapé de todos os gráficos: fonte, data da extração e aviso do ano parcial
nota_parcial <- paste0(
  "Fonte: Scopus. Dados extraídos em ", DATA_EXTRACAO, ".",
  if (INCLUIR_PARCIAL)
    paste0(" ", ANO_PARCIAL, " é parcial (até a data de extração)"),
  "\nLinha vertical pontilhada: transição 2022–2023, popularização da Modern IA.")

# Linha vertical pontilhada cinza-clara entre 2022 e 2023 (fica atrás dos dados)
marco_ia <- geom_vline(xintercept = MARCO_IA, linetype = "dotted",
                       colour = "#bdbcb6", linewidth = 0.6)


# =============================================================================
# 2. LEITURA DOS DADOS
# =============================================================================
vol <- read_csv("dados/q1_q2_volume_anual.csv", show_col_types = FALSE) |>
  mutate(tipo_rot = factor(ROTULO_TIPO[tipo], levels = ROTULO_TIPO))
if (!INCLUIR_PARCIAL) vol <- filter(vol, ano != ANO_PARCIAL)
ANOS <- sort(unique(vol$ano))


# =============================================================================
# 3. FUNÇÕES AUXILIARES
# =============================================================================

# Salva o gráfico em PNG (300 dpi) e mostra no RStudio
salvar_grafico <- function(grafico, pasta, nome, largura = 11, altura = 6) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(pasta, paste0(nome, ".png")), grafico,
         width = largura, height = altura, dpi = 300, bg = "white")
  print(grafico)
}

# Salva a tabela em CSV (separador ";" e vírgula decimal, abre direto no Excel)
salvar_tabela <- function(tab, pasta, nome) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  write_csv2(tab, file.path(pasta, paste0(nome, ".csv")))
  View(tab, nome)
  tab
}

# Ano parcial em tom mais claro
eh_parcial   <- function(ano) ifelse(ano == ANO_PARCIAL, "parcial", "completo")
escala_alpha <- scale_alpha_manual(values = c(completo = 1, parcial = 0.45), guide = "none")
eixo_x       <- scale_x_continuous(breaks = ANOS, expand = expansion(add = 0.6))

# Linha de série temporal: sólida nos anos completos e tracejada até o ano parcial.
# 'mapeamento' deve conter x = ano e y; 'extra' recebe argumentos fixos (ex.: colour).
camadas_linha <- function(df, mapeamento, ...) {
  completo <- filter(df, ano <= ANO_PARCIAL - 1)
  parcial  <- filter(df, ano >= ANO_PARCIAL - 1)
  camadas <- list(geom_line(data = completo, mapping = mapeamento, linewidth = 0.9, ...))
  if (INCLUIR_PARCIAL && nrow(parcial) > 1)
    camadas <- c(camadas, list(geom_line(data = parcial, mapping = mapeamento,
                                         linewidth = 0.9, linetype = "22", ...)))
  c(camadas, list(geom_point(data = df,
                             mapping = modifyList(mapeamento, aes(alpha = eh_parcial(ano))),
                             size = 2.6, ...)))
}


# =============================================================================
# 4. PREPARAÇÃO DOS DADOS DE UM ESCOPO
#    (mesma função da Questão 1; aqui é chamada com os cenários de EP)
# =============================================================================
preparar <- function(cen_total, cen_ia) {
  
  # Total por ano (soma dos tipos) e publicações com IA
  por_ano <- vol |>
    filter(cenario %in% c(cen_total, cen_ia)) |>
    mutate(grupo = ifelse(cenario == cen_total, "total", "ia")) |>
    group_by(ano, grupo) |>
    summarise(n = sum(publicacoes), .groups = "drop") |>
    pivot_wider(names_from = grupo, values_from = n) |>
    arrange(ano) |>
    mutate(var_abs    = total - lag(total),                       # variação absoluta
           var_pct    = 100 * (total / lag(total) - 1),           # variação %
           pct_ia     = 100 * ia / total,                         # participação de IA
           var_ia_abs = ia - lag(ia),
           var_ia_pct = ifelse(lag(ia) > 0, 100 * (ia / lag(ia) - 1), NA))
  
  # Total por ano e tipo, com a participação de cada tipo no ano
  por_tipo <- vol |>
    filter(cenario == cen_total) |>
    group_by(ano, tipo_rot) |>
    summarise(n = sum(publicacoes), .groups = "drop") |>
    group_by(ano) |>
    mutate(pct_tipo = 100 * n / sum(n)) |>
    ungroup()
  
  # Total e publicações com IA por ano e tipo, com a % de IA dentro de cada tipo
  por_tipo_ia <- vol |>
    filter(cenario %in% c(cen_total, cen_ia)) |>
    mutate(grupo = ifelse(cenario == cen_total, "total", "ia")) |>
    group_by(ano, tipo_rot, grupo) |>
    summarise(n = sum(publicacoes), .groups = "drop") |>
    pivot_wider(names_from = grupo, values_from = n) |>
    mutate(pct_ia = ifelse(total > 0, 100 * ia / total, NA)) |>
    arrange(tipo_rot, ano)
  
  list(por_ano = por_ano, por_tipo = por_tipo, por_tipo_ia = por_tipo_ia)
}


# =============================================================================
# 5. GRÁFICOS
# =============================================================================

# -----------------------------------------------------------------------------
# Gráfico X.1 – Evolução anual do total de publicações
#   Linha do total; rótulo em cada ponto = variação absoluta e % sobre o ano
#   anterior (em duas linhas). O primeiro ano não tem rótulo.
# -----------------------------------------------------------------------------
grafico_evolucao <- function(por_ano, titulo) {
  df <- por_ano |>
    mutate(rotulo = ifelse(is.na(var_abs), "",
                           paste0(num_s(var_abs), "\n(", pct_s(var_pct), ")")))
  
  ggplot(df, aes(ano, total)) +
    marco_ia +
    camadas_linha(df, aes(x = ano, y = total), colour = AZUL_CELESTE) +
    geom_text(aes(label = rotulo), vjust = -0.5, size = 2.8,
              lineheight = 0.85, colour = TINTA_2) +
    escala_alpha + eixo_x +
    scale_y_continuous(labels = num, limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.15))) +
    labs(title = titulo,
         subtitle = "Rótulo: variação em relação ao ano anterior (absoluta e %)",
         x = NULL, y = "Publicações", caption = nota_parcial) +
    tema
}

# -----------------------------------------------------------------------------
# Gráfico X.2 – Evolução anual por tipo de publicação
#   Barras empilhadas por tipo; rótulo do segmento = % do tipo no ano.
#   Linha do total por cima; rótulo = valor absoluto do ano.
# -----------------------------------------------------------------------------
grafico_por_tipo <- function(por_ano, por_tipo, titulo) {
  
  # Posição de cada rótulo = meio do segmento (artigo de periódico embaixo)
  rot_seg <- por_tipo |>
    arrange(ano, tipo_rot) |>
    group_by(ano) |>
    mutate(y_meio = cumsum(n) - n / 2) |>
    ungroup() |>
    filter(n > 0, pct_tipo >= MIN_PCT_ROTULO) |>
    mutate(rotulo = pct(pct_tipo))
  
  ggplot() +
    marco_ia +
    geom_col(data = por_tipo,
             aes(ano, n, fill = tipo_rot, alpha = eh_parcial(ano)),
             width = 0.75, colour = "white", linewidth = 0.4,
             position = position_stack(reverse = TRUE)) +
    geom_text(data = rot_seg,
              aes(ano, y_meio, label = rotulo, colour = tipo_rot),
              size = 2.6, show.legend = FALSE) +
    camadas_linha(por_ano, aes(x = ano, y = total), colour = TINTA) +
    geom_text(data = por_ano, aes(ano, total, label = num(total)),
              vjust = -1.1, size = 2.8, colour = TINTA) +
    scale_fill_manual(values = COR_TIPO) +
    scale_colour_manual(values = COR_TEXTO_TIPO, guide = "none") +
    escala_alpha + eixo_x +
    scale_y_continuous(labels = num, limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.10))) +
    labs(title = titulo,
         subtitle = "Barras: participação de cada tipo no total do ano (%) | Linha: total do ano",
         x = NULL, y = "Publicações", caption = nota_parcial) +
    tema
}

# -----------------------------------------------------------------------------
# Gráfico X.3 – Evolução anual das publicações com IA
#   Linha lilás com o volume de publicações com IA; rótulo em cada ponto =
#   valor absoluto e, embaixo, a % que ele representa no total do ano.
# -----------------------------------------------------------------------------
grafico_ia <- function(por_ano, titulo) {
  df <- por_ano |>
    mutate(rotulo = paste0(num(ia), "\n(", pct2(pct_ia), ")"))
  
  ggplot(df, aes(ano, ia)) +
    marco_ia +
    camadas_linha(df, aes(x = ano, y = ia), colour = LILAS) +
    geom_text(aes(label = rotulo), vjust = -0.5, size = 2.8,
              lineheight = 0.85, colour = TINTA_2) +
    escala_alpha + eixo_x +
    scale_y_continuous(labels = num, limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.15))) +
    labs(title = titulo,
         subtitle = "Rótulo: publicações com IA e participação no total de publicações do ano (%)",
         x = NULL, y = "Publicações com IA", caption = nota_parcial) +
    tema
}

# -----------------------------------------------------------------------------
# Gráfico X.4 – Taxa de crescimento anual: total x publicações com IA
#   Barras agrupadas por ano com a variação % em relação ao ano anterior.
#   Por padrão exclui a variação para o ano parcial (2025 -> 2026), pois
#   comparar um ano incompleto com um completo distorce a taxa.
# -----------------------------------------------------------------------------
grafico_crescimento <- function(por_ano, titulo) {
  nomes <- c("Publicações totais", "Publicações com IA")
  df <- por_ano |>
    filter(!is.na(var_pct), CRESC_INCLUIR_PARCIAL | ano != ANO_PARCIAL) |>
    select(ano, `Publicações totais` = var_pct, `Publicações com IA` = var_ia_pct) |>
    pivot_longer(-ano, names_to = "serie", values_to = "taxa") |>
    filter(!is.na(taxa)) |>   # em EP pode haver ano anterior sem IA (variação indefinida)
    mutate(serie = factor(serie, levels = nomes))
  
  rodape <- paste0(nota_parcial,
                   if (!CRESC_INCLUIR_PARCIAL && INCLUIR_PARCIAL)
                     paste0("\nA variação ", ANO_PARCIAL - 1, "–", ANO_PARCIAL,
                            " não é exibida por ", ANO_PARCIAL, " estar incompleto."))
  
  ggplot(df, aes(ano, taxa, fill = serie)) +
    marco_ia +
    geom_hline(yintercept = 0, colour = "#bdbcb6", linewidth = 0.3) +
    geom_col(position = position_dodge(width = 0.8, preserve = "single"), width = 0.75,
             colour = "white", linewidth = 0.3) +
    geom_text(aes(label = pct(taxa), vjust = ifelse(taxa >= 0, -0.4, 1.3)),
              position = position_dodge(width = 0.8, preserve = "single"),
              size = 2.5, colour = TINTA_2) +
    scale_fill_manual(values = setNames(c(AZUL_CELESTE, LILAS), nomes)) +
    scale_x_continuous(breaks = sort(unique(df$ano)), expand = expansion(add = 0.6)) +
    scale_y_continuous(labels = pct, expand = expansion(mult = c(0.05, 0.12))) +
    labs(title = titulo,
         subtitle = "Rótulo: variação em relação ao ano anterior (%)",
         x = NULL, y = "Crescimento anual (%)", caption = rodape) +
    tema
}


# -----------------------------------------------------------------------------
# Gráfico X.5 – Participação de IA em cada tipo de publicação
#   Três painéis empilhados (um por tipo), com o mesmo eixo X (anos).
#   Em cada painel, a linha é a % das publicações daquele tipo que envolvem IA.
#   Rótulo = % com IA e, embaixo, o nº de publicações com IA daquele tipo.
#   G5_ESCALA_LIVRE controla se cada painel tem o seu próprio eixo Y.
# -----------------------------------------------------------------------------
grafico_ia_por_tipo <- function(por_tipo_ia, titulo) {
  df <- por_tipo_ia |>
    filter(!is.na(pct_ia)) |>
    mutate(rotulo = paste0(pct2(pct_ia), "\n(", num(ia), ")"))
  
  ggplot(df, aes(ano, pct_ia, colour = tipo_rot, group = tipo_rot)) +
    marco_ia +
    camadas_linha(df, aes(x = ano, y = pct_ia, colour = tipo_rot, group = tipo_rot)) +
    geom_text(aes(label = rotulo), vjust = -0.45, size = 2.5,
              lineheight = 0.85, colour = TINTA_2) +
    facet_wrap(~ tipo_rot, ncol = 1,
               scales = if (G5_ESCALA_LIVRE) "free_y" else "fixed") +
    scale_colour_manual(values = COR_TIPO, guide = "none") +   # o título do painel já nomeia o tipo
    escala_alpha + eixo_x +
    scale_y_continuous(labels = pct, limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.30))) +
    labs(title = titulo,
         subtitle = paste0("Rótulo: % das publicações por tipo que envolvem IA e total de publicações com IA no tipo",
                           if (G5_ESCALA_LIVRE) "\nAtenção: cada painel tem a sua própria escala no eixo Y."),
         x = NULL, y = "Publicações com IA por tipo (%)", caption = nota_parcial) +
    tema +
    theme(strip.text = element_text(face = "bold", colour = TINTA, hjust = 0, size = 10),
          panel.spacing.y = unit(1.2, "lines"))
}


# =============================================================================
# 6. TABELAS
# =============================================================================
tabela_evolucao <- function(por_ano) {
  por_ano |>
    transmute(Ano = ano, Publicacoes = total,
              `Variacao absoluta` = var_abs,
              `Variacao (%)` = round(var_pct, 2))
}

tabela_por_tipo <- function(por_ano, por_tipo) {
  por_tipo |>
    select(Ano = ano, tipo_rot, n, pct_tipo) |>
    pivot_wider(names_from = tipo_rot, values_from = c(n, pct_tipo),
                names_glue = "{tipo_rot} ({ifelse(.value == 'n', 'n', '%')})") |>
    mutate(across(ends_with("(%)"), ~ round(.x, 2))) |>
    left_join(select(por_ano, Ano = ano, Total = total), by = "Ano") |>
    select(Ano,
           `Artigo de periódico (n)`, `Artigo de periódico (%)`,
           `Artigo de evento (n)`,    `Artigo de evento (%)`,
           `Revisão (n)`,             `Revisão (%)`,
           Total) |>
    arrange(Ano)
}

tabela_ia <- function(por_ano) {
  por_ano |>
    transmute(Ano = ano, Total = total, `Com IA` = ia, `Sem IA` = total - ia,
              `% com IA` = round(pct_ia, 2))
}

tabela_ia_por_tipo <- function(por_tipo_ia) {
  por_tipo_ia |>
    transmute(Tipo = tipo_rot, Ano = ano, `Total do tipo` = total,
              `Com IA` = ia, `% com IA` = round(pct_ia, 2))
}

tabela_crescimento <- function(por_ano) {
  por_ano |>
    transmute(Ano = ano,
              `Total` = total, `Crescimento total (absoluto)` = var_abs,
              `Crescimento total (%)` = round(var_pct, 2),
              `Com IA` = ia, `Crescimento com IA (absoluto)` = var_ia_abs,
              `Crescimento com IA (%)` = round(var_ia_pct, 2))
}


# =============================================================================
# 7. QUESTÃO 2 – ENGENHARIA DE PRODUÇÃO
# =============================================================================
PASTA_Q2_G <- "resultados/q2/graficos"
PASTA_Q2_T <- "resultados/q2/tabelas"

q2 <- preparar(cen_total = "ep", cen_ia = "ep_ia")

# Gráfico 2.1 – evolução anual do total
t2_1 <- salvar_tabela(tabela_evolucao(q2$por_ano), PASTA_Q2_T, "T2_1_evolucao_anual")
salvar_grafico(grafico_evolucao(q2$por_ano,
                                "Total de Publicações por Ano - Engenharia de Produção"),
               PASTA_Q2_G, "G2_1_evolucao_anual")

# Gráfico 2.2 – evolução por tipo de publicação
t2_2 <- salvar_tabela(tabela_por_tipo(q2$por_ano, q2$por_tipo), PASTA_Q2_T, "T2_2_por_tipo")
salvar_grafico(grafico_por_tipo(q2$por_ano, q2$por_tipo,
                                "Total de Publicações por Ano Segmentadas por Tipo - Engenharia de Produção"),
               PASTA_Q2_G, "G2_2_por_tipo", altura = 7)

# Gráfico 2.3 – evolução das publicações com IA
t2_3 <- salvar_tabela(tabela_ia(q2$por_ano), PASTA_Q2_T, "T2_3_publicacoes_ia")
salvar_grafico(grafico_ia(q2$por_ano,
                          "Publicações com IA por Ano - Engenharia de Produção"),
               PASTA_Q2_G, "G2_3_publicacoes_ia")

# Gráfico 2.4 – taxa de crescimento anual
t2_4 <- salvar_tabela(tabela_crescimento(q2$por_ano), PASTA_Q2_T, "T2_4_crescimento_anual")
salvar_grafico(grafico_crescimento(q2$por_ano,
                                   "Taxa de Crescimento Anual das Publicações - Engenharia de Produção"),
               PASTA_Q2_G, "G2_4_crescimento_anual")

# Gráfico 2.5 – participação de IA em cada tipo de publicação
t2_5 <- salvar_tabela(tabela_ia_por_tipo(q2$por_tipo_ia), PASTA_Q2_T, "T2_5_ia_por_tipo")
salvar_grafico(grafico_ia_por_tipo(q2$por_tipo_ia,
                                   "Participação de IA por Tipo de Publicação - Engenharia de Produção"),
               PASTA_Q2_G, "G2_5_ia_por_tipo", altura = 10)

message("Questão 2 concluída: gráficos em ", PASTA_Q2_G, " e tabelas em ", PASTA_Q2_T)