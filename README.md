# painel_focus

Painel Focus é uma página de internet simples com as principais informações da pesquisa FOCUS, atualizadas automaticamente.

- Página: https://gabrielrega.github.io/painel_focus/

Toda segunda-feira o workflow `Atualiza-Dados` baixa as expectativas da API do BCB (`atualiza_dados.R`),
faz commit dos CSVs, gera a página estática (`gera_pagina.R`) e publica no GitHub Pages.

A página traz também uma análise adicional, o **câmbio médio do ano (aprox.)**, que o Focus
deixou de coletar em 2021. `atualiza_cambio_medio.R` baixa o Focus mensal do câmbio e a Ptax média
mensal realizada (SGS 3698); `gera_cambio_medio.R` faz a média dos 12 meses (realizado + média das
respostas do Focus) e dá limites para o desvio-padrão e uma faixa externa. A metodologia está na página.

O app Shiny (`app.R`) continua no repositório para rodar localmente, mas não é mais publicado:
o shinyapps.io será desligado pela Posit em 28/01/2027.
