##############################
# DASHBOARD COMPLETO PM2.5   #
##############################

library(shiny)
library(shinydashboard)
library(dplyr)
library(lubridate)
library(ggplot2)
library(reshape2)
library(readxl)
library(sf)
library(tidyr)
library(patchwork)
library(ggpubr)

setwd("/home/aluno/Área de Trabalho/Pratica2_apagar/Analise-PM2.5")

#############################################
### 1. LEITURA DOS DADOS
#############################################

dadoscams2023 <- read.csv2("daily_pm25_all_regions_2023.csv")
dadoscams2022 <- read.csv2("daily_pm25_all_regions_2022.csv")
dadosdon2023 <- read_excel("Donkelar_dados_completos_consolidado_2023.xlsx")  
dadosdon2022 <- read_excel("Donkelar_dados_completos_consolidado_2022.xlsx")  
shapefile_pb <- st_read("PB_Municipios_2024.shp", quiet=TRUE)

#############################################
### 2. PRÉ-PROCESSAMENTO (idêntico ao seu)
#############################################

processar_cams <- function(dados, ano){
  dados |> 
    select(Date, starts_with("ID_25")) |> 
    rename_with(~ gsub("ID_", "", .x)) |>
    pivot_longer(cols = -Date, names_to = "ID", values_to = "PM25") |>
    mutate(
      Date = as.Date(Date),
      Mes = month(Date),
      Ano = ano,
      Fonte = "CAMS"
    ) |>
    group_by(ID, Mes, Ano, Fonte) |> 
    summarise(
      Media_PM25 = mean(PM25, na.rm = TRUE),
      Mediana_PM25 = median(PM25, na.rm = TRUE),
      .groups = "drop"
    )
}

dados_cams_2022_paraiba <- processar_cams(dadoscams2022, 2022)
dados_cams_2023_paraiba <- processar_cams(dadoscams2023, 2023)

dados_donkelar_2022_paraiba <- dadosdon2022 |> 
  filter(SIGLA_UF == "PB") |> 
  mutate(
    ID = as.character(CD_MUN),
    Ano = 2022,
    Fonte = "Donkelar",
    Mes = Mes,
    Mediana_PM25 = Media_PM25
  ) |> select(ID, Mes, Ano, Fonte, Media_PM25, Mediana_PM25)

dados_donkelar_2023_paraiba <- dadosdon2023 |> 
  filter(SIGLA_UF == "25") |> 
  mutate(
    ID = as.character(CD_MUN),
    Ano = 2023,
    Fonte = "Donkelar",
    Mes = Mes,
    Mediana_PM25 = Media_PM25
  ) |> select(ID, Mes, Ano, Fonte, Media_PM25, Mediana_PM25)

dados_comparacao_completa <- bind_rows(
  dados_cams_2022_paraiba,
  dados_cams_2023_paraiba,
  dados_donkelar_2022_paraiba,
  dados_donkelar_2023_paraiba
) |> mutate(
  Mes = factor(Mes, levels = 1:12, labels = month.abb),
  Fonte = factor(Fonte, levels = c("CAMS", "Donkelar"))
)

#############################################
### 3. FUNÇÃO DE CLASSIFICAÇÃO
#############################################

classificar_impacto <- function(pm25){
  case_when(
    pm25 <= 5 ~ "Ideal (0-5)",
    pm25 <= 10 ~ "Baixo (5-10)",
    pm25 <= 15 ~ "Moderado (10-15)",
    pm25 <= 20 ~ "Alto (15-20)",
    TRUE ~ "Muito Alto (>20)"
  )
}

#############################################
### 4. UI DO DASHBOARD
#############################################

ui <- dashboardPage(
  
  dashboardHeader(title = "Paraíba PM2.5"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Boxplots Comparativos", tabName="boxplots", icon=icon("chart-bar")),
      menuItem("Frequências", tabName="frequencias", icon=icon("percent")),
      menuItem("Mapas Médias Anuais", tabName="mapas_medias", icon=icon("map")),
      menuItem("Mapas de Diferença", tabName="mapas_dif", icon=icon("arrows-left-right")),
      menuItem("Dispersão Municipal", tabName="dispersao", icon=icon("circle")),
      menuItem("Correlação", tabName="correlacao", icon=icon("expand")),
      menuItem("Densidade Conjunta", tabName="densidade", icon=icon("layer-group")),
      menuItem("Bland-Altman", tabName="bland", icon=icon("arrows-up-down"))
    )
  ),
  
  dashboardBody(
    tabItems(
      
      ###########################
      ### 1. Boxplots
      ###########################
      tabItem(tabName="boxplots",
              h3("Boxplots Comparativos"),
              p("Comparação entre métodos CAMS e Donkelar."),
              radioButtons("ano_box", "Escolha o Ano:",
                           c("2022","2023"), inline=TRUE),
              plotOutput("plot_box")
      ),
      
      ###########################
      ### 2. Frequências
      ###########################
      tabItem(tabName="frequencias",
              h3("Frequência Absoluta e Relativa"),
              radioButtons("ano_freq", "Ano:", c("2022","2023"), inline=TRUE),
              plotOutput("plot_freq")
      ),
      
      ###########################
      ### 3. Mapas Médias
      ###########################
      tabItem(tabName="mapas_medias",
              h3("Mapas de Média Anual"),
              radioButtons("ano_mapa", "Ano:", c(2022,2023), inline=TRUE),
              radioButtons("fonte_mapa", "Fonte:", c("CAMS","Donkelar"), inline=TRUE),
              plotOutput("plot_mapa_media")
      ),
      
      ###########################
      ### 4. Mapas de Diferença
      ###########################
      tabItem(tabName="mapas_dif",
              h3("Diferença 2023 - 2022"),
              radioButtons("fonte_dif", "Fonte:", c("CAMS","Donkelar"), inline=TRUE),
              plotOutput("plot_mapa_dif")
      ),
      
      ###########################
      ### 5. Dispersão Municipal
      ###########################
      tabItem(tabName="dispersao",
              h3("Dispersão Municipal"),
              radioButtons("fonte_disc", "Fonte:", c("CAMS","Donkelar"), inline=TRUE),
              plotOutput("plot_dispersao")
      ),
      
      ###########################
      ### 6. Correlação
      ###########################
      tabItem(tabName="correlacao",
              h3("Correlação CAMS x Donkelar"),
              plotOutput("plot_correlacao")
      ),
      
      ###########################
      ### 7. Densidade Conjunta
      ###########################
      tabItem(tabName="densidade",
              h3("Densidade Conjunta CAMS x Donkelar"),
              plotOutput("plot_densidade")
      ),
      
      ###########################
      ### 8. Bland-Altman
      ###########################
      tabItem(tabName="bland",
              h3("Análise de Bland-Altman"),
              plotOutput("plot_bland")
      )
    )
  )
)

#############################################
### 5. SERVER LÓGICA
#############################################

server <- function(input, output){
  
  ###############################
  ### BOX-PLOTS
  ###############################
  output$plot_box <- renderPlot({
    ano_sel <- as.numeric(input$ano_box)
    ggplot(dados_comparacao_completa |> filter(Ano == ano_sel),
           aes(x = Mes, y = Media_PM25, fill = Fonte)) +
      geom_boxplot(position=position_dodge(0.8)) +
      scale_fill_manual(values=c("CAMS"="steelblue","Donkelar"="pink")) +
      theme_minimal() +
      labs(title=paste("Boxplot", ano_sel),
           y="PM2.5 (µg/m³)")
  })
  
  ###############################
  ### FREQUÊNCIAS
  ###############################
  output$plot_freq <- renderPlot({
    ano_sel <- as.numeric(input$ano_freq)
    
    dados <- dados_comparacao_completa |> 
      filter(Ano == ano_sel) |> 
      mutate(Categoria = classificar_impacto(Media_PM25)) |> 
      count(Fonte, Categoria) |>  
      mutate(FreqRel = 100*n/sum(n))
    
    g1 <- ggplot(dados, aes(x=Categoria,y=n,fill=Fonte)) +
      geom_col(position="dodge") +
      theme_minimal() +
      labs(title=paste("Frequência Absoluta -", ano_sel), y="Freq. Abs.")
    
    g2 <- ggplot(dados, aes(x=Categoria,y=FreqRel,fill=Fonte)) +
      geom_col(position="dodge") +
      theme_minimal() +
      labs(title=paste("Frequência Relativa -", ano_sel), y="%")
    
    g1 + g2
  })
  
  ###############################
  ### MAPAS MÉDIAS
  ###############################
  output$plot_mapa_media <- renderPlot({
    
    ano_sel <- as.numeric(input$ano_mapa)
    fonte_sel <- input$fonte_mapa
    
    dados_filtrados <- dados_comparacao_completa |> 
      filter(Ano == ano_sel, Fonte==fonte_sel) |> 
      group_by(ID) |> 
      summarise(Media = mean(Media_PM25, na.rm=TRUE))
    
    mapa <- shapefile_pb |> left_join(dados_filtrados, by=c("CD_MUN"="ID"))
    
    ggplot(mapa) +
      geom_sf(aes(fill=Media)) +
      scale_fill_viridis_c(option="plasma", limits=c(0,20)) +
      theme_minimal() +
      labs(title=paste("Mapa", fonte_sel, ano_sel), fill="PM2.5")
  })
  
  ###############################
  ### MAPA DIFERENÇA
  ###############################
  output$plot_mapa_dif <- renderPlot({
    fonte_sel <- input$fonte_dif
    
    base2022 <- dados_comparacao_completa |> 
      filter(Ano==2022, Fonte==fonte_sel) |> group_by(ID) |> 
      summarise(Media=mean(Media_PM25))
    
    base2023 <- dados_comparacao_completa |> 
      filter(Ano==2023, Fonte==fonte_sel) |> group_by(ID) |> 
      summarise(Media=mean(Media_PM25))
    
    dif <- left_join(base2023, base2022, by="ID", suffix=c("_23","_22")) |> 
      mutate(Dif = Media_23 - Media_22)
    
    mapa <- shapefile_pb |> left_join(dif, by=c("CD_MUN"="ID"))
    
    ggplot(mapa) +
      geom_sf(aes(fill=Dif)) +
      scale_fill_gradient2(low="blue", mid="white", high="orange",
                           midpoint=0, limits=c(-5,5)) +
      labs(title=paste("Diferença 2023 - 2022 (",fonte_sel,")")) +
      theme_minimal()
  })
  
  ###############################
  ### DISPERSÃO MUNICIPAL
  ###############################
  output$plot_dispersao <- renderPlot({
    fonte_sel <- input$fonte_disc
    
    dados <- dados_comparacao_completa |> 
      filter(Fonte==fonte_sel) |> group_by(ID) |> 
      summarise(Media=mean(Media_PM25))
    
    ggplot(dados, aes(x=factor(ID), y=Media)) +
      geom_point(color="darkblue",alpha=.6) +
      theme_minimal() +
      theme(axis.text.x=element_blank()) +
      labs(title=paste("Dispersão Municipal -",fonte_sel),
           y="PM2.5")
  })
  
  ###############################
  ### CORRELAÇÃO
  ###############################
  output$plot_correlacao <- renderPlot({
    dados_cor <- dados_comparacao_completa |> 
      group_by(ID,Ano,Fonte) |> 
      summarise(Media = mean(Media_PM25),.groups="drop") |> 
      tidyr::pivot_wider(names_from=Fonte, values_from=Media)
    
    ggplot(dados_cor, aes(x=CAMS, y=Donkelar)) +
      geom_point(alpha=.6) +
      geom_smooth(method="lm", color="red") +
      facet_wrap(~Ano) +
      theme_minimal() +
      labs(title="Correlação CAMS x Donkelar")
  })
  
  ###############################
  ### DENSIDADE CONJUNTA
  ###############################
  output$plot_densidade <- renderPlot({
    dados_cor <- dados_comparacao_completa |> 
      group_by(ID,Ano,Fonte) |> 
      summarise(Media = mean(Media_PM25),.groups="drop") |> 
      tidyr::pivot_wider(names_from=Fonte, values_from=Media)
    
    ggplot(dados_cor, aes(x=CAMS, y=Donkelar)) +
      geom_density_2d_filled() +
      facet_wrap(~Ano) +
      theme_minimal() +
      labs(title="Densidade Conjunta CAMS x Donkelar")
  })
  
  ###############################
  ### BLAND-ALTMAN
  ###############################
  output$plot_bland <- renderPlot({
    dados_cor <- dados_comparacao_completa |> 
      group_by(ID,Fonte) |> 
      summarise(Media = mean(Media_PM25),.groups="drop") |> 
      tidyr::pivot_wider(names_from=Fonte, values_from=Media)
    
    dados_ba <- dados_cor |> 
      mutate(MediaMed=(CAMS+Donkelar)/2,
             Dif=CAMS-Donkelar)
    
    m <- mean(dados_ba$Dif,na.rm=TRUE)
    sdv <- sd(dados_ba$Dif,na.rm=TRUE)
    
    ggplot(dados_ba, aes(x=MediaMed,y=Dif)) +
      geom_point(alpha=.6) +
      geom_hline(yintercept=m, color="red") +
      geom_hline(yintercept=m+1.96*sdv, linetype="dashed") +
      geom_hline(yintercept=m-1.96*sdv, linetype="dashed") +
      theme_minimal() +
      labs(title="Bland-Altman", y="CAMS - Donkelar")
  })
  
}

#############################################
### 6. INICIAR A APLICAÇÃO
#############################################

shinyApp(ui, server)

