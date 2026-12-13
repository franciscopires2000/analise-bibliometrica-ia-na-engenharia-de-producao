# #############################################################################
#
#   EXTRAÇÃO BIBLIOMÉTRICA – SCOPUS (API Elsevier)
#   Pesquisa: Efeito da Modern IA sobre a publicação científica (2015–2026)
#
#   VERSÃO COMENTADA PASSO A PASSO
#
# -----------------------------------------------------------------------------
#   VISÃO GERAL – o que este script faz
# -----------------------------------------------------------------------------
#   O script conversa com a API do Scopus (o "serviço" da Elsevier que responde
#   a buscas feitas por programa, em vez de pelo site). Cada consulta é uma
#   busca igual à da "Busca avançada" do Scopus, só que enviada pelo R.
#
#   Na maioria das consultas NÃO baixamos artigos: pedimos ao Scopus apenas
#   CONTAGENS agrupadas (as chamadas "facetas"), como um GROUP BY em SQL.
#   Ex.: "quantos artigos por ano?" ou "quantos artigos por revista?".
#   Isso deixa a extração rápida e gasta poucas consultas da cota.
#
#   Só na Q4 baixamos registro a registro (título, palavras-chave, etc.).
#
# -----------------------------------------------------------------------------
#   O QUE É GERADO (pasta dados/)
# -----------------------------------------------------------------------------
#   q1_q2_volume_anual.csv    -> Q1/Q2: nº de publicações por cenário x tipo x ano
#   q3_veiculo_ano.csv        -> Q3: nº de publicações por revista/evento x ano x tipo
#   q3_cobertura.csv          -> controle: % dos documentos capturada na Q3
#   q3_cenarios_completos.csv -> Q3 pronta para análise: ep, ep_ia, ep_sem_ia
#   q4_ep_ia_registros.csv    -> Q4: cada artigo de EP com IA com as palavras-chave definidas
#   log_consultas.csv         -> registro de todas as consultas (data, busca, total)
#
#   IMPORTANTE: o script requer acesso a API da Scopus e assinatura do repositorio.
#
# #############################################################################


# =============================================================================
# PASSO 0 – PASTA DE TRABALHO
# =============================================================================
# Define a pasta onde tudo será lido e salvo. A subpasta "dados/" será criada
# dentro dela.
setwd("C:/Users/franc/Desktop/BIIAP/04.Segunda Entrega/Materiais/Analise")


# =============================================================================
# PASSO 1 – PACOTES
# =============================================================================
# Pacotes são "extensões" do R. Cada um tem uma função:
#   httr2    -> faz as requisições (chamadas) à API pela internet
#   jsonlite -> lê as respostas da API, que vêm no formato JSON
#   dplyr    -> manipula tabelas (filtrar, juntar, criar colunas)
#   purrr    -> repete uma operação para vários itens (ex.: para cada ano)
#   tibble   -> cria tabelas (data frames) de forma prática
#   readr    -> lê e grava arquivos CSV
#   tidyr    -> reorganiza tabelas (linhas <-> colunas, combinações)
#
library("httr2")
library("jsonlite")
library("dplyr")
library("purrr")
library("tibble")
library("readr")
library("tidyr")

# Dois "atalhos" usados ao longo do script:
#   a %||% b   -> se 'a' não existir (NULL), usa 'b'. Evita erro quando a API
#                 não devolve algum campo (ex.: artigo sem DOI).
#   a %|NA|% b -> se 'a' for NA (vazio), usa 'b'.
`%||%`   <- function(a, b) if (is.null(a)) b else a
`%|NA|%` <- function(a, b) ifelse(is.na(a), b, a)


# =============================================================================
# PASSO 2 – CONFIGURAÇÃO (chave e período)
# =============================================================================
# API_KEY: a sua chave pessoal da Elsevier (dev.elsevier.com).
API_KEY   <- "API_KEY"

# INSTTOKEN: token institucional (opcional)
INSTTOKEN <- Sys.getenv("SCOPUS_INSTTOKEN")

# Trava de segurança: para o script se a chave não tiver sido preenchida.
if (!nzchar(API_KEY) || API_KEY == "AAAAA") stop("Coloque a sua chave da API em API_KEY.")

# Período analisado (2026 entra como ano de acompanhamento).
ANOS <- 2015:2026

# Cria as pastas de saída (se já existirem, nada acontece).
dir.create("dados/brutos", recursive = TRUE, showWarnings = FALSE)


# =============================================================================
# PASSO 3 – DEFINIÇÃO DAS BUSCAS (o "coração" metodológico)
# =============================================================================
# As buscas usam a mesma sintaxe da Busca Avançada do site do Scopus.

# 3.1 Filtro BASE, aplicado a TODAS as consultas:
#     - PUBYEAR > 2014 AND PUBYEAR < 2027 -> publicações de 2015 a 2026
#     - LANGUAGE(english)                 -> apenas em inglês
BASE <- 'PUBYEAR > 2014 AND PUBYEAR < 2027 AND LANGUAGE(english)'

# 3.2 Tipos de documento (campo DOCTYPE do Scopus). O nome à esquerda é o que
#     aparece nas tabelas; o código à direita é o que vai na busca:
#       ar = Article (artigo de periódico)
#       cp = Conference Paper (artigo de evento)
#       re = Review (revisão)
TIPOS <- c(artigo = "ar", artigo_evento = "cp", revisao = "re")

# 3.3 Tradução do nome do tipo que a API devolve (em inglês) para o nome
#     usado nas tabelas. Usado só na Q4.
MAPA_TIPO <- c("Article" = "artigo", "Conference Paper" = "artigo_evento",
               "Conference paper" = "artigo_evento", "Review" = "revisao")

# 3.4 Termos que definem "Modern IA".
#     Termos entre aspas são buscados como frase exata.
TERMOS_IA <- c(
  '"artificial intelligence"', '"generative AI"', '"large language model"',
  'LLM', '"AI agent"', '"agentic AI"'
)

# 3.5 Filtro de IA: procura os termos SOMENTE nas palavras-chave dos autores
#     (campo AUTHKEY). O resultado é o texto:
#     AUTHKEY("artificial intelligence" OR "generative AI" OR ... OR "agentic AI")
IA <- paste0("AUTHKEY(", paste(TERMOS_IA, collapse = " OR "), ")")

# 3.6 Filtro de Engenharia de Produção: códigos ASJC que definem a área.
#     Lembrete: a classificação ASJC é atribuída ao VEÍCULO (revista/evento),
#     e o artigo a herda. Basta o veículo ter UM dos códigos para entrar.
#       1403 Business and International Management
#       1405 Management of Technology and Innovation
#       1408 Strategy and Management
#       1410 Industrial Relations
#       1706 Computer Science Applications (REMOVIDO)
#       1803 Management Science and Operations Research
#       2209 Industrial and Manufacturing Engineering
ASJC_EP <- c(1403, 1405, 1408, 1410, 1803, 2209)
EP <- paste0("(", paste0("SUBJTERMS(", ASJC_EP, ")", collapse = " OR "), ")")

# 3.7 Os 4 CENÁRIOS da pesquisa = combinações dos filtros acima:
#       geral    -> BASE                     (todas as temáticas)
#       geral_ia -> BASE + IA                (todas as temáticas, com IA)
#       ep       -> BASE + EP                (Engenharia de Produção)
#       ep_ia    -> BASE + EP + IA           (Engenharia de Produção, com IA)
#     Os cenários "sem IA" não são consultados: são calculados depois por
#     subtração (ex.: ep_sem_ia = ep - ep_ia).
CENARIOS <- tibble(
  cenario = c("geral", "geral_ia", "ep", "ep_ia"),
  query   = c(BASE,
              paste(BASE, "AND", IA),
              paste(BASE, "AND", EP),
              paste(BASE, "AND", EP, "AND", IA))
)

# =============================================================================
# PASSO 4 – FUNÇÕES DE ACESSO À API (as "ferramentas" do script)
# =============================================================================
# Aqui só DEFINIMOS funções; nada é executado ainda. Elas serão usadas
# pelas extrações dos passos 6 a 9.

# LOG: lista em memória onde cada consulta feita é anotada. Depois é gravada
# em dados/log_consultas.csv pela função salvar_log().
LOG <- list()

# -----------------------------------------------------------------------------
# 4.1 erro_elsevier(): quando a API recusa uma consulta (ex.: erro 400 ou 401),
#     extrai a explicação que a Elsevier envia e a mostra no console, em vez
#     de apenas "HTTP 400".
# -----------------------------------------------------------------------------
erro_elsevier <- function(resp) {
  corpo <- tryCatch(resp_body_json(resp), error = function(e) NULL)
  msg <- corpo[["service-error"]][["status"]][["statusText"]] %||%
    corpo[["error-response"]][["error-message"]] %||%
    tryCatch(resp_body_string(resp), error = function(e) "")
  paste0("Resposta da Elsevier: ", msg)
}

# -----------------------------------------------------------------------------
# 4.2 erro_temporario(): decide se um erro vale uma NOVA TENTATIVA.
#     São temporários:
#       429           -> muitas consultas em pouco tempo (limite de taxa)
#       500/502/503/504 -> instabilidade no servidor da Elsevier
#       400 com "Error translating query" -> falha intermitente da Elsevier
#     Qualquer outro erro (ex.: chave inválida) NÃO é repetido.
# -----------------------------------------------------------------------------
erro_temporario <- function(r) {
  st <- resp_status(r)
  if (st %in% c(429, 500, 502, 503, 504)) return(TRUE)
  st == 400 && grepl("translating query",
                     tryCatch(resp_body_string(r), error = function(e) ""),
                     ignore.case = TRUE)
}

# -----------------------------------------------------------------------------
# 4.3 scopus_get(): A FUNÇÃO PRINCIPAL. Envia UMA consulta à API e devolve a
#     resposta. Todas as extrações passam por ela.
#
#     Argumentos:
#       query  -> a busca (mesma sintaxe da Busca Avançada)
#       facets -> qual contagem agrupada pedir. Ex.:
#                   "pubyear(count=50)"       = contagem por ano
#                   "exactsrctitle(count=1000)" = contagem por revista/evento
#       count  -> quantos registros devolver (1 = só queremos a contagem)
#       view   -> nível de detalhe: STANDARD (básico) ou COMPLETE (com
#                 palavras-chave e resumo; usado na Q4)
#       cursor -> "marcador de página" para percorrer muitos resultados (Q4)
#       field  -> limita os campos devolvidos (opcional)
# -----------------------------------------------------------------------------
scopus_get <- function(query, facets = NULL, count = 1, view = "STANDARD",
                       cursor = NULL, field = NULL) {
  
  # Monta a requisição:
  req <- request("https://api.elsevier.com/content/search/scopus") |>   # endereço da API de busca
    req_headers("X-ELS-APIKey" = API_KEY,                               # chave
                Accept = "application/json") |>                         # resposta em JSON
    req_url_query(query = query, count = count, view = view,            # parâmetros da busca
                  facets = facets, cursor = cursor, field = field) |>
    req_throttle(rate = 5) |>                     # no máximo 5 consultas por segundo
    req_retry(max_tries = 6, backoff = ~ 2^.x,    # em erro temporário, tenta de novo
              is_transient = erro_temporario) |>  # esperando 2, 4, 8, 16 e 32 s
    req_error(body = erro_elsevier)               # mensagem de erro legível
  
  # Se houver token institucional, ele é enviado junto.
  if (nzchar(INSTTOKEN)) req <- req_headers(req, "X-ELS-Insttoken" = INSTTOKEN)
  
  # Envia a consulta e recebe a resposta.
  resp <- req_perform(req)
  
  # A resposta vem em JSON; o conteúdo útil fica no bloco "search-results".
  sr <- resp_body_json(resp, simplifyVector = FALSE)[["search-results"]]
  
  # Anota a consulta no LOG: data/hora, busca, faceta, total de resultados
  # e a cota restante da chave.
  LOG[[length(LOG) + 1]] <<- tibble(
    momento = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), query = query,
    facets = facets %||% "", total = as.numeric(sr[["opensearch:totalResults"]]),
    cota_restante = resp_header(resp, "X-RateLimit-Remaining") %||% NA_character_)
  
  sr   # devolve a resposta
}

# -----------------------------------------------------------------------------
# 4.4 total_resultados(): lê da resposta o TOTAL de documentos encontrados
#     pela busca (o mesmo número que o site mostra em "X document results").
# -----------------------------------------------------------------------------
total_resultados <- function(sr) as.numeric(sr[["opensearch:totalResults"]] %||% 0)

# -----------------------------------------------------------------------------
# 4.5 entradas(): devolve a lista de registros (artigos) da resposta.
#     Quando a busca não encontra nada, o Scopus devolve uma "entrada de erro";
#     aqui ela é transformada em lista vazia. Usado na Q4.
# -----------------------------------------------------------------------------
entradas <- function(sr) {
  ent <- sr[["entry"]]
  if (is.null(ent) || !length(ent) || !is.null(ent[[1]][["error"]])) return(list())
  ent
}

# -----------------------------------------------------------------------------
# 4.6 ler_faceta(): transforma a contagem agrupada (faceta) da resposta em
#     uma tabela com duas colunas:
#       valor    -> o grupo (ex.: o ano "2023" ou o nome da revista)
#       contagem -> quantos documentos há naquele grupo
#     Se a busca não tiver resultados, devolve uma tabela vazia
# -----------------------------------------------------------------------------
ler_faceta <- function(sr) {
  vazia <- tibble(valor = character(), contagem = numeric())
  f <- sr[["facet"]]
  if (is.null(f) || !length(f)) return(vazia)            # sem faceta na resposta
  if (!is.null(f[["category"]])) f <- list(f)            # padroniza: uma só faceta
  if (!length(f) || !is.list(f[[1]])) return(vazia)
  cats <- f[[1]][["category"]]                           # os grupos ("baldes")
  if (is.null(cats) || !length(cats)) return(vazia)      # faceta vazia (0 resultados)
  if (!is.null(cats[["name"]])) cats <- list(cats)       # padroniza: um só balde
  tibble(valor    = map_chr(cats, ~ .x[["name"]] %||% NA_character_),
         contagem = map_dbl(cats, ~ as.numeric(.x[["hitCount"]] %||% NA)))
}

# -----------------------------------------------------------------------------
# 4.7 salvar_log(): grava as consultas anotadas no arquivo
#     dados/log_consultas.csv (acrescentando ao que já existe) e limpa o LOG.
#     Esse arquivo serve de comprovação da extração na metodologia.
# -----------------------------------------------------------------------------
salvar_log <- function() {
  if (!length(LOG)) return(invisible(NULL))
  write_csv(bind_rows(LOG), "dados/log_consultas.csv",
            append = file.exists("dados/log_consultas.csv"))
  LOG <<- list()
}


# =============================================================================
# PASSO 5 – TESTE DE ACESSO  (rode primeiro: n <- testar_acesso())
# =============================================================================
# Faz três verificações antes da extração de verdade:
#   1) a chave e a rede funcionam?
#   2) qual o maior número de veículos que a faceta aceita devolver?
#      (esse número, "n", é usado na Q3)
#   3) quantos documentos tem cada um dos 4 cenários? (conferência de sanidade)
# -----------------------------------------------------------------------------
testar_acesso <- function() {
  
  # 1) Consulta simples para confirmar o acesso.
  sr <- scopus_get('TITLE("artificial intelligence") AND PUBYEAR = 2020')
  message("Acesso OK. Resultados de teste: ", total_resultados(sr))
  
  # 2) Testa limites decrescentes (10000, 5000, 2000, 1000, 500, 200, 100) na
  #    faceta de veículos, usando EP em 2020, e guarda o maior que a API aceitar.
  #    [ALTERADO PARA A Q3] antes o teste começava em 1000 e nunca verificava
  #    se a API aceitava limites maiores.
  q_teste <- paste(BASE, "AND", EP, "AND PUBYEAR = 2020")
  max_baldes <- NA
  for (k in c(10000, 5000, 2000, 1000, 500, 200, 100)) {   # do maior para o menor
    sr2 <- tryCatch(scopus_get(q_teste, facets = paste0("exactsrctitle(count=", k, ")")),
                    error = function(e) NULL)
    if (!is.null(sr2)) { max_baldes <- k; break }
  }
  if (is.na(max_baldes)) stop("A faceta exactsrctitle não foi aceita pela API.")
  tab <- ler_faceta(sr2)
  message("Faceta aceita count = ", max_baldes,
          " | veículos retornados (EP, 2020): ", nrow(tab),
          " | cobertura: ", round(100 * sum(tab$contagem) / total_resultados(sr2), 1), "%")
  
  # 3) Total de documentos de cada cenário (todo o período). Se um cenário
  #    falhar, mostra o motivo e segue para os demais.
  totais <- CENARIOS |>
    mutate(total = map_dbl(query, \(q) tryCatch(
      total_resultados(scopus_get(q)),
      error = function(e) { message("  Falhou: ", conditionMessage(e)); NA_real_ })))
  print(select(totais, cenario, total))
  
  salvar_log()
  invisible(max_baldes)   # devolve o limite da faceta (guardado em "n")
}

# =============================================================================
# PASSO 6 – Q1 e Q2: VOLUME ANUAL   (vol <- extrair_volume())
# =============================================================================
# Para cada combinação de CENÁRIO x TIPO (4 x 3 = 12 consultas), pede ao
# Scopus a contagem por ANO (faceta "pubyear").
#   Ex. de uma consulta: BASE AND EP AND IA AND DOCTYPE(ar)
#       -> resposta: 2015: 3 | 2016: 5 | ... | 2025: 410
#
# Resultado: dados/q1_q2_volume_anual.csv, com as colunas
#   cenario | tipo | ano | publicacoes
# -----------------------------------------------------------------------------
extrair_volume <- function() {
  
  # Todas as combinações cenário x tipo (12 linhas).
  combinacoes <- tidyr::crossing(CENARIOS, tipo = names(TIPOS))
  
  # Para cada combinação: monta a busca, pede a faceta por ano e
  # converte a resposta em tabela.
  res <- pmap_dfr(combinacoes, function(cenario, query, tipo) {
    sr <- scopus_get(paste0(query, " AND DOCTYPE(", TIPOS[[tipo]], ")"),
                     facets = "pubyear(count=50)")
    ler_faceta(sr) |>
      transmute(cenario = cenario, tipo = tipo,
                ano = as.integer(valor), publicacoes = contagem)
  }) |>
    # Mantém só os anos do período.
    filter(ano %in% ANOS) |>
    # Garante uma linha para todo cenário x tipo x ano. Anos sem publicações
    # não aparecem na faceta; aqui eles entram com 0.
    right_join(tidyr::crossing(cenario = CENARIOS$cenario, tipo = names(TIPOS), ano = ANOS),
               by = c("cenario", "tipo", "ano")) |>
    mutate(publicacoes = coalesce(publicacoes, 0)) |>
    arrange(cenario, tipo, ano)
  
  write_csv(res, "dados/q1_q2_volume_anual.csv")
  message("Q1/Q2 salvo: dados/q1_q2_volume_anual.csv")
  res
}

# =============================================================================
# PASSO 7 – Q3: CONTAGEM POR VEÍCULO (somente EP)
#           (q3 <- extrair_veiculos(max_baldes = n))
# =============================================================================
# Para cada combinação de CENÁRIO (ep, ep_ia) x TIPO x ANO
# (2 x 3 x 12 = 72 consultas), pede a contagem por VEÍCULO
# (faceta "exactsrctitle" = nome exato da revista/evento).
#   Ex.: BASE AND EP AND PUBYEAR = 2023 AND DOCTYPE(ar)
#        -> Int. J. of Production Research: 610 | Computers & Ind. Eng.: 820 | ...
#
# A faceta devolve no máximo "max_baldes" veículos (os maiores). Por isso a
# função também registra a COBERTURA: soma das contagens / total da busca.
#
# [ALTERADO PARA A Q3] Com a definição ampla de EP (6 códigos ASJC), uma busca
# pode ter mais veículos do que o limite da faceta. Quando a cobertura de uma
# combinação fica abaixo de 100%, a consulta é refeita separadamente para cada
# código ASJC de ASJC_EP e os resultados são juntados (ver 7.2).
# -----------------------------------------------------------------------------

# 7.1 Uma consulta de veículos: devolve a tabela de veículos e o total da busca.
faceta_veiculo <- function(q, max_baldes) {
  sr <- scopus_get(q, facets = paste0("exactsrctitle(count=", max_baldes, ")"))
  list(tab = ler_faceta(sr), total = total_resultados(sr))
}

# 7.2 Extração completa da Q3.
#     É RETOMÁVEL: cada combinação é salva em um arquivo próprio em
#     dados/brutos/q3_partes/. Se a execução cair no meio, basta rodar de novo:
#     as combinações já salvas são puladas e só as faltantes são baixadas.
extrair_veiculos <- function(max_baldes = 200) {
  pasta <- "dados/brutos/q3_partes"
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  
  # As 72 combinações (só cenários de EP).
  cen_ep <- CENARIOS |> filter(cenario %in% c("ep", "ep_ia"))
  combinacoes <- tidyr::crossing(cen_ep, tipo = names(TIPOS), ano = ANOS)
  falhas <- character()
  
  for (i in seq_len(nrow(combinacoes))) {
    cb <- combinacoes[i, ]
    
    # Nome dos arquivos desta combinação (ex.: ep_ia_artigo_2023_veiculos.csv).
    rotulo <- paste(cb$cenario, cb$tipo, cb$ano, sep = "_")
    arq_veic <- file.path(pasta, paste0(rotulo, "_veiculos.csv"))
    arq_cob  <- file.path(pasta, paste0(rotulo, "_cobertura.csv"))
    
    # Se já foi baixada antes, pula.
    if (file.exists(arq_veic) && file.exists(arq_cob)) next
    
    # Monta a busca: cenário + ano + tipo.
    q <- paste0(cb$query, " AND PUBYEAR = ", cb$ano,
                " AND DOCTYPE(", TIPOS[[cb$tipo]], ")")
    
    # Faz a consulta. Se falhar (mesmo após as novas tentativas), anota a
    # falha e segue para a próxima combinação, sem parar o script.
    r <- tryCatch(faceta_veiculo(q, max_baldes), error = function(e) {
      message(sprintf("[%d/%d] %s -> FALHOU: %s", i, nrow(combinacoes), rotulo,
                      conditionMessage(e)))
      NULL
    })
    if (is.null(r)) { falhas <- c(falhas, rotulo); next }
    
    tab <- r$tab
    
    # [ALTERADO PARA A Q3] Se a faceta não trouxe todos os veículos
    # (cobertura < 100%), refaz a consulta para CADA código ASJC da definição
    # de EP e junta os resultados. Cada pedaço tem menos veículos e cabe no
    # limite. Um veículo com mais de um código (ex.: 1408 e 2209) aparece em
    # mais de um pedaço SEMPRE com a mesma contagem (o código é do veículo,
    # não do artigo); por isso a contagem é registrada uma única vez (max).
    if (r$total > 0 && sum(tab$contagem) < r$total && length(ASJC_EP) > 1) {
      message(sprintf("[%d/%d] %s -> cobertura %.1f%%: subdividindo pelos %d códigos ASJC...",
                      i, nrow(combinacoes), rotulo,
                      100 * sum(tab$contagem) / r$total, length(ASJC_EP)))
      pedacos <- map(ASJC_EP, \(cod) {
        q_cod <- sub(EP, paste0("SUBJTERMS(", cod, ")"), q, fixed = TRUE)
        faceta_veiculo(q_cod, max_baldes)$tab
      })
      tab <- bind_rows(pedacos) |>
        group_by(valor) |>
        summarise(contagem = max(contagem), .groups = "drop")
    }
    
    # Salva a tabela de veículos desta combinação.
    write_csv(tab |> transmute(cenario = cb$cenario, tipo = cb$tipo, ano = cb$ano,
                               veiculo = valor, publicacoes = contagem), arq_veic)
    
    # Salva a cobertura desta combinação: capturado / total da busca.
    cob <- tibble(cenario = cb$cenario, tipo = cb$tipo, ano = cb$ano,
                  total_scopus = r$total, capturado = sum(tab$contagem),
                  cobertura = ifelse(r$total > 0, round(sum(tab$contagem) / r$total, 4), 1))
    write_csv(cob, arq_cob)
    
    # Mostra o progresso no console.
    message(sprintf("[%d/%d] %s | %s | %d -> %s documentos | cobertura %.1f%%", i,
                    nrow(combinacoes), cb$cenario, cb$tipo, cb$ano,
                    format(r$total, big.mark = ".", decimal.mark = ","),
                    100 * cob$cobertura))
  }
  salvar_log()
  
  # Se algo falhou, avisa e para aqui (sem juntar arquivos incompletos).
  if (length(falhas)) {
    message("\n", length(falhas), " combinação(ões) falharam: ", paste(falhas, collapse = ", "),
            "\nRode extrair_veiculos(max_baldes = n) de novo para baixar só as faltantes.")
    return(invisible(NULL))
  }
  
  # Junta as 72 partes em dois arquivos finais. Os tipos das colunas são
  # fixados para que partes vazias (combinações sem documentos) não quebrem
  # a junção (era o erro "Can't combine ... <double> and <character>").
  tipos_veic <- cols(cenario = col_character(), tipo = col_character(),
                     ano = col_integer(), veiculo = col_character(),
                     publicacoes = col_double())
  tipos_cob  <- cols(cenario = col_character(), tipo = col_character(),
                     ano = col_integer(), total_scopus = col_double(),
                     capturado = col_double(), cobertura = col_double())
  ler <- \(padrao, tipos) map_dfr(list.files(pasta, pattern = padrao, full.names = TRUE),
                                  \(f) read_csv(f, col_types = tipos))
  veic <- ler("_veiculos\\.csv$", tipos_veic) |> arrange(cenario, tipo, ano, desc(publicacoes))
  cob  <- ler("_cobertura\\.csv$", tipos_cob) |> arrange(cenario, tipo, ano)
  write_csv(veic, "dados/q3_veiculo_ano.csv")
  write_csv(cob,  "dados/q3_cobertura.csv")
  message("Q3 completo (", nrow(combinacoes), " combinações): ",
          "dados/q3_veiculo_ano.csv e dados/q3_cobertura.csv")
  invisible(list(veiculos = veic, cobertura = cob))
}

# 7.3 calcular_sem_ia(): monta a tabela final da Q3 (não faz consultas).
#     Coloca lado a lado, para cada veículo/ano/tipo:
#       ep        -> total de publicações de EP no veículo
#       ep_ia     -> publicações de EP com IA no veículo
#       ep_sem_ia -> ep - ep_ia
#     alerta_cobertura = TRUE se a subtração der negativa (indicaria um
#     veículo ausente no cenário "ep"; com cobertura de 100% deve ser sempre FALSE).
calcular_sem_ia <- function() {
  veic <- read_csv("dados/q3_veiculo_ano.csv", show_col_types = FALSE)
  base <- veic |> filter(cenario == "ep")    |> select(tipo, ano, veiculo, ep = publicacoes)
  ia   <- veic |> filter(cenario == "ep_ia") |> select(tipo, ano, veiculo, ep_ia = publicacoes)
  
  res <- full_join(base, ia, by = c("tipo", "ano", "veiculo")) |>   # junta pelo veículo
    mutate(ep = coalesce(ep, 0), ep_ia = coalesce(ep_ia, 0),        # ausente = 0
           ep_sem_ia = ep - ep_ia,
           alerta_cobertura = ep_sem_ia < 0) |>
    select(tipo, ano, veiculo, ep, ep_ia, ep_sem_ia, alerta_cobertura) |>
    arrange(tipo, ano, desc(ep))
  write_csv(res, "dados/q3_cenarios_completos.csv")
  message("Q3 completo salvo: dados/q3_cenarios_completos.csv")
  res
}

# =============================================================================
# PASSO 8 – Q4: REGISTROS DE EP COM IA   (q4 <- extrair_q4())
# =============================================================================
# Aqui baixamos cada artigo (não só contagens), ano a ano, com título,
# veículo, citações, palavras-chave dos autores e resumo.
# Usa a visão COMPLETE, que depende da permissão da chave/instituição.
# -----------------------------------------------------------------------------

# 8.1 Busca de um ano: BASE + EP + IA + (artigo OU evento OU revisão) + ano.
query_q4 <- function(ano) {
  paste0(BASE, " AND ", EP, " AND ", IA,
         " AND DOCTYPE(", paste(TIPOS, collapse = " OR "), ") AND PUBYEAR = ", ano)
}

# 8.2 Download. A API devolve no máximo 25 registros por página (na visão
#     COMPLETE), então o script "vira as páginas" com o cursor até o fim.
extrair_q4 <- function() {
  todos <- list()
  for (ano in ANOS) {
    q <- query_q4(ano)
    cursor <- "*"; pag <- list()      # "*" = primeira página
    
    repeat {
      sr <- scopus_get(q, count = 25, view = "COMPLETE", cursor = cursor)
      ent <- entradas(sr)
      if (!length(ent)) break          # sem registros: acabou
      
      # Para cada registro, extrai os campos de interesse.
      # (%||% NA evita erro quando um campo não existe, ex.: artigo sem DOI)
      pag[[length(pag) + 1]] <- map_dfr(ent, \(e) tibble(
        eid         = e[["eid"]] %||% NA_character_,              # ID do Scopus
        doi         = e[["prism:doi"]] %||% NA_character_,
        titulo      = e[["dc:title"]] %||% NA_character_,
        ano         = ano,
        data        = e[["prism:coverDate"]] %||% NA_character_,  # data de publicação
        tipo_scopus = e[["subtypeDescription"]] %||% NA_character_, # Article / Conference Paper / Review
        tipo_fonte  = e[["prism:aggregationType"]] %||% NA_character_, # Journal / Conference Proceeding...
        veiculo     = e[["prism:publicationName"]] %||% NA_character_,
        issn        = e[["prism:issn"]] %||% NA_character_,
        eissn       = e[["prism:eIssn"]] %||% NA_character_,
        source_id   = as.character(e[["source-id"]] %||% NA_character_), # ID do veículo (cruza com CiteScore/SJR)
        citacoes    = as.numeric(e[["citedby-count"]] %||% NA),   # citações na data da extração
        palavras_chave_autor = e[["authkeywords"]] %||% NA_character_, # separadas por " | "
        resumo      = e[["dc:description"]] %||% NA_character_))
      
      if (length(ent) < 25) break      # página incompleta = última página
      cursor <- sr[["cursor"]][["@next"]]   # marcador da próxima página
      if (is.null(cursor)) break
    }
    
    # Junta as páginas do ano, cria a coluna "tipo" padronizada e salva uma
    # cópia do ano em dados/brutos/ (segurança caso a execução caia).
    df_ano <- bind_rows(pag)
    if (nrow(df_ano)) df_ano <- mutate(df_ano, tipo = unname(MAPA_TIPO[tipo_scopus]), .after = ano)
    write_csv(df_ano, sprintf("dados/brutos/q4_%d.csv", ano))
    message("Q4 ", ano, ": ", nrow(df_ano), " registros")
    todos[[as.character(ano)]] <- df_ano
    salvar_log()
  }
  
  # Junta todos os anos e remove eventuais duplicados (mesmo EID).
  q4 <- bind_rows(todos) |> distinct(eid, .keep_all = TRUE)
  write_csv(q4, "dados/q4_ep_ia_registros.csv")
  message("Q4 salvo: dados/q4_ep_ia_registros.csv | ", nrow(q4), " registros")
  invisible(q4)
}


# =============================================================================
# EXECUÇÃO – rode o arquivo inteiro (só carrega as funções) e depois,
#            no console, um bloco de cada vez:
# =============================================================================
n <- testar_acesso()                                                    # Teste 
vol <- extrair_volume(); salvar_log()                                   # Q1 e Q2   
q3 <- extrair_veiculos(max_baldes = n)                                  # Q3        
q3_completo <- calcular_sem_ia()                                        # Q3
q4 <- extrair_q4(); salvar_log()                                        # Q4