# gera_cambio_medio.R
#
# Analise adicional: aproximacao do cambio medio anual, que o Focus deixou de
# coletar em 2021. Para cada ano, faz a media simples dos 12 meses: Ptax media
# mensal realizada nos meses ja fechados e, nos demais, a MEDIA das respostas
# do Focus mensal (a media e linear; a mediana nao).
#
# Dispersao: o desvio exato exigiria os microdados do Focus (sigilosos). Com os
# desvios mensais (s_m) da para limitar o desvio da media anual:
#   teto = soma(s_m) / n          (desvios perfeitamente correlacionados)
#   piso = sqrt(soma(s_m^2)) / n  (desvios independentes)
# Meses realizados entram com desvio zero. A media dos minimos e dos maximos
# mensais da uma faixa externa que certamente contem a menor e a maior media
# anual entre os respondentes.

cambio_medio <- function(focus_csv = "cambio_mensal.csv", ptax_csv = "ptax_mensal.csv") {

  f <- read.csv(focus_csv, encoding = "UTF-8")
  f <- f[f$baseCalculo == 0, ]
  f <- f[as.Date(f$Data) == max(as.Date(f$Data)), ]
  focus <- data.frame(
    mes   = as.Date(paste0("01/", f$DataReferencia), "%d/%m/%Y"),
    media = num(f$Media), dp = num(f$DesvioPadrao),
    minimo = num(f$Minimo), maximo = num(f$Maximo)
  )
  data_focus <- max(as.Date(f$Data))

  p <- read.csv2(ptax_csv)
  real <- data.frame(mes = as.Date(p$data, "%d/%m/%Y"), media = as.numeric(p$valor))
  real$dp <- 0
  real$minimo <- real$media
  real$maximo <- real$media
  real$realizado <- TRUE
  focus$realizado <- FALSE

  # Mes realizado tem prioridade sobre a projecao do mesmo mes.
  meses <- rbind(real, focus[!focus$mes %in% real$mes, ])
  meses$ano <- as.integer(format(meses$mes, "%Y"))

  anos <- sort(unique(focus$mes))
  anos <- unique(as.integer(format(anos, "%Y")))

  do.call(rbind, lapply(anos, function(a) {
    m <- meses[meses$ano == a, ]
    n <- nrow(m)
    data.frame(
      data      = data_focus,
      ref       = as.Date(sprintf("%d-01-01", a)),
      ano       = a,
      mediana   = mean(m$media),   # nome que grafico() espera; e a media
      teto      = sum(m$dp) / n,
      piso      = sqrt(sum(m$dp^2)) / n,
      minimo    = mean(m$minimo),
      maximo    = mean(m$maximo),
      n_meses   = n,
      n_real    = sum(m$realizado),
      ultimo    = max(m$mes)
    )
  })) -> r

  r$oneup   <- r$mediana + r$teto
  r$onedown <- r$mediana - r$teto
  r
}
