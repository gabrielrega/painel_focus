# painel_focus

Painel Focus é uma página de internet simples com as principais informações da pesquisa FOCUS, atualizadas automaticamente.

- Página estática: https://gabrielrega.github.io/painel_focus/
- App Shiny (até a migração do shinyapps.io): https://gabrielrega.shinyapps.io/painel_focus/

Toda segunda-feira o workflow `Atualiza-Dados` baixa as expectativas da API do BCB (`atualiza_dados.R`),
faz commit dos CSVs, gera a página (`gera_pagina.R`) e publica nos dois endereços.
