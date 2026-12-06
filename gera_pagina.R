# gera_pagina.R
#
# Monta a versão estática do Painel Focus em _site/: quatro gráficos PNG,
# uma tabela com as medianas e um index.html. Usa os CSVs gravados por
# atualiza_dados.R e as funções de gera_dado.R (as mesmas do app Shiny).

suppressMessages({
  library(dplyr)
  library(lubridate)
  library(ggplot2)
})
source("gera_dado.R")

saida <- "_site"
dir.create(saida, showWarnings = FALSE)

paineis <- list(
  list(arquivo = "pib.csv",    id = "pib",    titulo = "PIB",                  unidade = "% a.a.", cor = "#1b7f5c"),
  list(arquivo = "ipca.csv",   id = "ipca",   titulo = "IPCA",                 unidade = "% a.a.", cor = "#c2410c"),
  list(arquivo = "cambio.csv", id = "cambio", titulo = "C\u00e2mbio (fim do ano)", unidade = "R$/US$", cor = "#1f5fa8"),
  list(arquivo = "selic.csv",  id = "selic",  titulo = "Selic (fim do ano)",   unidade = "% a.a.", cor = "#7b3fa0")
)

tema <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"),
        plot.caption = element_text(colour = "grey40"))

fmt <- function(x) formatC(x, format = "f", digits = 2, decimal.mark = ",")
esc <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  # Caracteres fora do ASCII viram entidades numéricas, para o HTML sair
  # correto qualquer que seja o locale do R.
  vapply(x, function(s) {
    cp <- utf8ToInt(enc2utf8(s))
    paste(ifelse(cp > 127, sprintf("&#%d;", cp), intToUtf8(cp, multiple = TRUE)),
          collapse = "")
  }, "", USE.NAMES = FALSE)
}

dados_paineis <- lapply(paineis, function(p) {
  d <- dados(p$arquivo)
  g <- grafico(d, p$titulo, p$cor) + tema + theme(plot.title = element_text(colour = p$cor)) + labs(caption = p$unidade)
  ggsave(file.path(saida, paste0(p$id, ".png")), g,
         width = 7, height = 4.5, dpi = 150, bg = "white")
  d
})

data_focus <- max(do.call(c, lapply(dados_paineis, function(d) d$data)))
anos <- sort(unique(do.call(c, lapply(dados_paineis, function(d) year(d$ref)))))

# Tabela de medianas: uma linha por indicador, uma coluna por ano.
linhas <- vapply(seq_along(paineis), function(i) {
  d <- dados_paineis[[i]]
  celulas <- vapply(anos, function(a) {
    v <- d$mediana[year(d$ref) == a]
    if (length(v)) fmt(v[1]) else "&ndash;"
  }, "")
  sprintf("<tr><th scope=\"row\"><span class=\"pt\" style=\"background:%s\"></span>%s <span class=\"un\">%s</span></th>%s</tr>",
          paineis[[i]]$cor, esc(paineis[[i]]$titulo), esc(paineis[[i]]$unidade),
          paste0("<td>", celulas, "</td>", collapse = ""))
}, "")

figuras <- vapply(paineis, function(p) {
  sprintf('<figure style="border-top-color:%s"><img src="%s.png" alt="Expectativas do Focus para %s" loading="lazy"></figure>',
          p$cor, p$id, esc(p$titulo))
}, "")

html <- sprintf('<!DOCTYPE html>
<html lang="pt-BR">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Painel Focus</title>
<meta name="description" content="Expectativas de mercado da pesquisa Focus do Banco Central: PIB, IPCA, c&acirc;mbio e Selic.">
<style>
  :root { --tx: #1d1d1f; --mut: #6e6e73; --bd: #e5e5ea; --bg: #fff; }
  * { box-sizing: border-box; }
  body { margin: 0; font: 16px/1.5 system-ui, -apple-system, "Segoe UI", Roboto, sans-serif;
         color: var(--tx); background: var(--bg); }
  main { max-width: 1200px; margin: 0 auto; padding: 24px 16px 48px; }
  h1 { font-size: 1.75rem; margin: 0; }
  .sub { color: var(--mut); margin: 4px 0 24px; }
  .grade { display: grid; grid-template-columns: repeat(auto-fit, minmax(420px, 1fr)); gap: 16px; }
  @media (max-width: 480px) { .grade { grid-template-columns: 1fr; } }
  figure { margin: 0; border: 1px solid var(--bd); border-top-width: 4px; border-radius: 10px; overflow: hidden; }
  figure img { display: block; width: 100%%; height: auto; }
  h2 { font-size: 1.15rem; margin: 32px 0 8px; }
  .tab { overflow-x: auto; }
  table { border-collapse: collapse; width: 100%%; font-variant-numeric: tabular-nums; }
  th, td { padding: 8px 10px; border-bottom: 1px solid var(--bd); text-align: right; white-space: nowrap; }
  th[scope=row], thead th:first-child { text-align: left; }
  .pt { display: inline-block; width: .6em; height: .6em; border-radius: 50%%; margin-right: .5em; vertical-align: .05em; }
  .un { color: var(--mut); font-weight: normal; font-size: .85em; }
  footer { color: var(--mut); font-size: .875rem; margin-top: 32px; }
  a { color: inherit; }
</style>
</head>
<body>
<main>
  <h1>Painel Focus</h1>
  <p class="sub">Medianas das expectativas de mercado &middot; pesquisa de %s</p>

  <div class="grade">
    %s
  </div>

  <h2>Medianas</h2>
  <div class="tab">
    <table>
      <thead><tr><th>Indicador</th>%s</tr></thead>
      <tbody>
        %s
      </tbody>
    </table>
  </div>

  <footer>
    <p>Linha: mediana. Faixa escura: mediana &plusmn; 1 desvio-padr&atilde;o. Faixa clara: m&iacute;nimo a m&aacute;ximo das respostas.
    Considera todos os respondentes (base de c&aacute;lculo 0).</p>
    <p>Fonte: <a href="https://www.bcb.gov.br/publicacoes/focus">Banco Central do Brasil, Relat&oacute;rio Focus</a>,
    via API de Expectativas de Mercado. Atualizado automaticamente toda segunda-feira.</p>
  </footer>
</main>
</body>
</html>
',
  format(data_focus, "%d/%m/%Y"),
  paste(figuras, collapse = "\n    "),
  paste0("<th>", anos, "</th>", collapse = ""),
  paste(linhas, collapse = "\n        ")
)

writeLines(html, file.path(saida, "index.html"))
message("Pagina gerada em ", saida, "/ (Focus de ", data_focus, ")")
