# `cor` é opcional: sem ela o gráfico sai em cinza/preto, como no app Shiny.
grafico <- function(data, title, cor = NULL) {

  faixa <- if (is.null(cor)) "grey20" else cor
  linha <- if (is.null(cor)) "black" else cor

  ggplot(data = data, aes(x = ref, y = mediana)) +
    ggtitle(title) +
    geom_ribbon(aes(ymin = minimo, ymax = maximo), fill = faixa, alpha = 0.2) +
    geom_ribbon(aes(ymin = onedown, ymax = oneup), fill = faixa, alpha = 0.3) +
    geom_line(colour = linha) +
    geom_label(aes(label = formatC(mediana, format = "f", digits = 2, decimal.mark = ",")),
               colour = linha, vjust = -0.5) +
    labs(caption = paste("Focus de", format(data$data[1], "%d/%m/%Y")),
         x = "", y = "")

}

num <- function(x) as.numeric(gsub(",", ".", x))

# Lê o CSV de um indicador e devolve as projeções da pesquisa mais recente
# (base de cálculo 0, i.e. todos os respondentes), ano a ano.
dados <- function(arquivo, anos = 5) {

  arquivo %>%
    read.csv(encoding = "UTF-8") %>%
    filter(baseCalculo == 0,
           is.na(IndicadorDetalhe) |
             IndicadorDetalhe %in% c("null", "", "Fim do ano")) %>%
    transmute(
      data = as.Date(Data),
      ref = ymd(paste0(DataReferencia, "-01-01")),
      mediana = num(Mediana),
      minimo = num(Minimo),
      maximo = num(Maximo),
      oneup = mediana + num(DesvioPadrao),
      onedown = mediana - num(DesvioPadrao)
    ) %>%
    filter(data == max(data)) %>%
    arrange(ref) %>%
    head(anos)

}
