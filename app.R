#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)
library(ggplot2)
library(lubridate)
library(dplyr)
library(tidyr)
source("gera_dado.R")

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Painel FOCUS"),
    
    
    fluidRow(
        
        column(6,
               plotOutput("distPlot")
               ),
        
        column(6,
               plotOutput("plotRate"))
        
    ),
    
    fluidRow(
        
        column(6,
               plotOutput("plotIPCA")
        ),
        
        column(6,
               plotOutput("plotSELIC"))
        
    )
    
)


# Define server logic required to draw a histogram
server <- function(input, output) {

    output$distPlot <- renderPlot({
        
        # PIB Anual
        
        url2 <- "https://olinda.bcb.gov.br/olinda/servico/Expectativas/versao/v1/odata/ExpectativasMercadoAnuais?$top=10&$filter=Indicador%20eq%20'PIB%20Total'&$orderby=Data%20desc&$format=text/csv"
        
        df2 <- url2 %>% 
            read.csv() %>% 
            data.frame() %>% 
            transmute(
                data = as.Date(Data),
                ref = ymd(paste(DataReferencia, "-01-01")),
                mediana = as.numeric(gsub(",",".",Mediana)),
                minimo = as.numeric(gsub(",",".",Minimo)),
                maximo = as.numeric(gsub(",",".",Maximo)),
                oneup = as.numeric(gsub(",",".",DesvioPadrao)) + mediana,
                onedown = mediana - as.numeric(gsub(",",".",DesvioPadrao))
            ) %>% head(5)
        
        #desenha graficos
        
        grafico(df2, "PIB Anual")
        
    })

    output$plotRate <- renderPlot({
    
        url <- "https://olinda.bcb.gov.br/olinda/servico/Expectativas/versao/v1/odata/ExpectativasMercadoAnuais?$top=10&$filter=Indicador%20eq%20'Taxa%20de%20c%C3%A2mbio'&$orderby=Data%20desc&$format=text/csv"
        cambio <- dados(url)
        grafico(cambio, "Câmbio ao fim do ano")
    
    })
    
    output$plotIPCA <- renderPlot({
        
        url <- "https://olinda.bcb.gov.br/olinda/servico/Expectativas/versao/v1/odata/ExpectativasMercadoAnuais?$top=10&$filter=Indicador%20eq%20'IPCA'&$orderby=Data%20desc&$format=text/csv"
        ipca <- dados(url)
        grafico(ipca, "IPCA")
        
    })
    
    output$plotSELIC <- renderPlot({
        
        url <- "https://olinda.bcb.gov.br/olinda/servico/Expectativas/versao/v1/odata/ExpectativasMercadoAnuais?$top=10&$filter=Indicador%20eq%20'Meta%20para%20taxa%20over-selic'&$orderby=Data%20desc&$format=text/csv"
        selic <- dados(url)
        grafico(selic, "SELIC ao fim do ano")
        
    })
    
    
}

# Run the application 
shinyApp(ui = ui, server = server)
