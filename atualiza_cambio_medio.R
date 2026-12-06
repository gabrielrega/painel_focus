# atualiza_cambio_medio.R
#
# Baixa os insumos da análise adicional "câmbio médio do ano (aprox.)":
#  - cambio_mensal.csv: expectativas mensais do Focus para o câmbio
#    (média da Ptax de venda de cada mês), pesquisa mais recente;
#  - ptax_mensal.csv: Ptax de venda média mensal realizada (SGS 3698).
#
# O Focus deixou de coletar o câmbio médio anual em 2021; a aproximação é
# montada em gera_cambio_medio.R. Se algum download falhar ou vier vazio, o
# script para com erro sem sobrescrever os CSVs existentes.

base_url <- "https://olinda.bcb.gov.br/olinda/servico/Expectativas/versao/v1/odata/ExpectativaMercadoMensais"

baixa_arquivo <- function(url, destino, le, rotulo, tentativas = 3) {
  tmp <- tempfile(fileext = ".csv")
  for (i in seq_len(tentativas)) {
    ok <- tryCatch({
      download.file(url, tmp, quiet = TRUE, mode = "wb")
      TRUE
    }, error = function(e) {
      message(sprintf("Tentativa %d falhou para %s: %s", i, rotulo, conditionMessage(e)))
      FALSE
    })
    if (ok) break
    Sys.sleep(10 * i)
  }
  if (!ok) stop(sprintf("Não foi possível baixar %s.", rotulo))

  n <- nrow(le(tmp))
  if (n == 0) stop(sprintf("A API retornou 0 linhas para %s.", rotulo))

  file.copy(tmp, destino, overwrite = TRUE)
  message(sprintf("%s: %d linhas gravadas em %s", rotulo, n, destino))
}

# Codifica byte a byte em UTF-8: URLencode() estraga o "a" com circunflexo
# quando o R roda em locale C.
pct <- function(s) paste0(sprintf("%%%02X", as.integer(charToRaw(enc2utf8(s)))), collapse = "")

# Focus mensal: as ~25 linhas da pesquisa mais recente vêm primeiro.
filtro <- pct("Indicador eq 'C\u00e2mbio' and baseCalculo eq 0")
url_focus <- sprintf("%s?$top=60&$filter=%s&$orderby=Data%%20desc&$format=text/csv",
                     base_url, filtro)
baixa_arquivo(url_focus, "cambio_mensal.csv",
              function(f) read.csv(f, encoding = "UTF-8"), "Focus mensal do câmbio")

# Ptax média mensal realizada, desde janeiro do ano anterior.
inicio <- format(as.Date(sprintf("%d-01-01", as.integer(format(Sys.Date(), "%Y")) - 1)), "%d/%m/%Y")
url_ptax <- sprintf("https://api.bcb.gov.br/dados/serie/bcdata.sgs.3698/dados?formato=csv&dataInicial=%s",
                    inicio)
baixa_arquivo(url_ptax, "ptax_mensal.csv",
              function(f) read.csv2(f), "Ptax média mensal (SGS 3698)")
