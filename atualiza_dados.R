# atualiza dados
#
# Baixa as expectativas anuais da pesquisa Focus (API Olinda do BCB) e grava
# um CSV por indicador. Se algum download vier vazio ou falhar, o script para
# com erro sem sobrescrever os CSVs existentes.

base_url <- "https://olinda.bcb.gov.br/olinda/servico/Expectativas/versao/v1/odata/ExpectativasMercadoAnuais"

# Nomes dos indicadores como aparecem hoje na API.
# (Em 2021 o BCB trocou "Taxa de câmbio" por "Câmbio" e
#  "Meta para taxa over-selic" por "Selic".)
indicadores <- c(
  pib    = "PIB Total",
  cambio = "C\u00e2mbio",
  ipca   = "IPCA",
  selic  = "Selic"
)

monta_url <- function(indicador, top = 100) {
  filtro <- URLencode(sprintf("Indicador eq '%s'", enc2utf8(indicador)), reserved = TRUE)
  sprintf("%s?$top=%d&$filter=%s&$orderby=Data%%20desc&$format=text/csv",
          base_url, top, filtro)
}

baixa <- function(indicador, destino, tentativas = 3) {
  url <- monta_url(indicador)
  tmp <- tempfile(fileext = ".csv")

  for (i in seq_len(tentativas)) {
    ok <- tryCatch({
      download.file(url, tmp, quiet = TRUE, mode = "wb")
      TRUE
    }, error = function(e) {
      message(sprintf("Tentativa %d falhou para %s: %s", i, indicador, conditionMessage(e)))
      FALSE
    })
    if (ok) break
    Sys.sleep(10 * i)
  }
  if (!ok) stop(sprintf("Não foi possível baixar '%s'.", indicador))

  n <- nrow(read.csv(tmp, encoding = "UTF-8"))
  if (n == 0) stop(sprintf("A API retornou 0 linhas para '%s'. O nome do indicador mudou?", indicador))

  file.copy(tmp, destino, overwrite = TRUE)
  message(sprintf("%s: %d linhas gravadas em %s", indicador, n, destino))
}

for (nome in names(indicadores)) {
  baixa(indicadores[[nome]], paste0(nome, ".csv"))
}
