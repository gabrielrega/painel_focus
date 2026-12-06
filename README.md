# painel_focus

Painel Focus é uma página de internet simples com as principais informações da pesquisa FOCUS, atualizadas automaticamente.

- Página: https://gabrielrega.github.io/painel_focus/

Toda segunda-feira o workflow `Atualiza-Dados` baixa as expectativas da API do BCB (`atualiza_dados.R`),
faz commit dos CSVs, gera a página estática (`gera_pagina.R`) e publica no GitHub Pages.

O app Shiny (`app.R`) continua no repositório para rodar localmente, mas não é mais publicado:
o shinyapps.io será desligado pela Posit em 28/01/2027.
