grafico <- function(data, title) {
  
  ggplot(data = data, aes(x = ref, y=mediana)) + 
    ggtitle(title) +
    geom_line() +
    geom_ribbon(aes(ymin = minimo, ymax = maximo), alpha = 0.2) +
    geom_ribbon(aes(ymin = onedown, ymax = oneup), alpha = 0.3) +
    geom_label(label = data$mediana, vjust = -0.5) +
    labs(caption = data[1,1], x = "", y = "") 
  
}

dados <- function(url) {
  
  df <- url %>% 
    read.csv() %>% 
    data.frame() %>% 
    filter(baseCalculo == 0,
           IndicadorDetalhe == "Média do ano" | IndicadorDetalhe == "null") %>% 
    transmute(
      data = as.Date(Data),
      ref = ymd(paste(DataReferencia, "-01-01")),
      mediana = as.numeric(gsub(",",".",Mediana)),
      minimo = as.numeric(gsub(",",".",Minimo)),
      maximo = as.numeric(gsub(",",".",Maximo)),
      oneup = as.numeric(gsub(",",".",DesvioPadrao)) + mediana,
      onedown = mediana - as.numeric(gsub(",",".",DesvioPadrao))
    ) %>% 
    head(5)
  
}
