library(shiny)
library(tidyverse)
library(bslib)
library(bsicons)
library(htmltools)
library(echarts4r)

# Carregamento e tratamento dos dados
dados <- read_rds('Data/processed/dados.rds') |>
  mutate(
    chapa = case_when(
      chapa_ibs_fnp != 0 ~ "Chapa FNP",
      chapa_ibs_cnm != 0 ~ "Chapa CNM",
      TRUE ~ "Sem Nenhuma Chapa"
    )
  )

# Definindo a interface (UI)
ui <- page_sidebar(
  title = "Painel IBS", 
  
  # 1. Configuração dos Filtros (Barra Lateral)
  sidebar = sidebar(
    title = "Filtros",
    # O Shiny vai puxar as opções únicas direto da sua base, mais a opção "Todas"
    selectInput("var_regiao", "Região:", choices = c("Todas", sort(unique(dados$regiao)))),
    selectInput("var_uf", "UF:", choices = c("Todas", sort(unique(dados$uf)))),
    
    selectInput("filtro_chapa", "Status na Chapa:", 
                choices = c("Todas" = "Todas", "Eleito" = "1", "1° Suplente" = "2", "2° Suplente" = "3")),
    
    width = 250
  ),
  
  # 2. Primeira Linha: Value Boxes 
  layout_column_wrap(
    width = 1/3, 
    value_box(title = "Chapa FNP", value = "39" ),
    value_box(title = "Chapa CNM", value = "42"),
    value_box(title = "Em construção", value = "Em construção")
  ),
  
  # 3. Segunda Linha: Dois cards 
  layout_column_wrap(
    width = NULL,
    style = htmltools::css(grid_template_columns = "1fr 1fr"), 
    card(
      card_header(
        "Receita per Capita"
      ),
      "Em construção"
    ),
    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        "ICMS + ISS", 
        selectInput(
          inputId = "filtro_card_icms", label = NULL, 
          choices = c("Total", "Apenas ICMS", "Apenas ISS"),
          width = "150px"
        )
      ),
      echarts4rOutput("grafico_chapa", height = "300px")
    )

  ),
  
  # 4. Terceira Linha: Dois cards iguais
  layout_column_wrap(
    width = 1/2,
    card(
      card_header("PIB"),
      echarts4rOutput("grafico_pib", height = "100%")
    ),
    card(
      card_header("População"),
      echarts4rOutput("grafico_pop", height = "300px")
    )
  )
)

# Definindo a lógica do servidor
server <- function(input, output, session) {

  # =========================================================================
  # LÓGICA CENTRAL DE FILTRAGEM (REATIVA)
  # =========================================================================
  dados_filtrados <- reactive({
    df <- dados
    
    # 1. Filtros que realmente EXCLUEM municípios da conta (Região e UF)
    if (input$var_regiao != "Todas") {
      df <- df |> filter(regiao == input$var_regiao)
    }
    
    if (input$var_uf != "Todas") {
      df <- df |> filter(uf == input$var_uf)
    }
    
    # 2. Filtro que RECLASSIFICA quem é Chapa e quem não é
    if (input$filtro_chapa == "Todas") {
      # Se for "Todas", qualquer número diferente de 0 vira Chapa
      df <- df |> 
        mutate(
          chapa = case_when(
            chapa_ibs_fnp != 0 ~ "Chapa FNP",
            chapa_ibs_cnm != 0 ~ "Chapa CNM",
            TRUE ~ "Sem Nenhuma Chapa"
          )
        )
    } else {
      # Se escolher "Eleito" (1), SÓ quem tiver 1 na coluna vira Chapa. O resto cai no TRUE (Sem Chapa)
      status_num <- as.numeric(input$filtro_chapa)
      
      df <- df |> 
        mutate(
          chapa = case_when(
            chapa_ibs_fnp == status_num ~ "Chapa FNP",
            chapa_ibs_cnm == status_num ~ "Chapa CNM",
            TRUE ~ "Sem Nenhuma Chapa"
          )
        )
    }
    
    return(df)
  })

  # =========================================================================
  # GRÁFICOS (Usando a base dados_filtrados() ao invés de dados)
  # =========================================================================

  output$grafico_chapa <- renderEcharts4r({
    # Pega os dados filtrados do momento
    df_base <- dados_filtrados() 

    if(input$filtro_card_icms == "Total"){
      iss <- df_base |>
        group_by(chapa) |>
        summarise(iss = sum(itc_imp_ser + trf_est_icm, na.rm = TRUE) / 1000000000) |>
        ungroup() |>
        mutate(perc = round((iss / sum(iss)) *100,2)) 
    } else if(input$filtro_card_icms == "Apenas ICMS"){
      iss <- df_base |>
        group_by(chapa) |>
        summarise(iss = sum(trf_est_icm, na.rm = TRUE) / 1000000000) |>
        ungroup() |>
        mutate(perc = round((iss / sum(iss)) *100,2)) 
    } else if(input$filtro_card_icms == "Apenas ISS"){
      iss <- df_base |>
        group_by(chapa) |>
        summarise(iss = sum(itc_imp_ser, na.rm = TRUE) / 1000000000) |>
        ungroup() |>
        mutate(perc = round((iss / sum(iss)) *100,2)) 
    }

    iss |>
      arrange(desc(iss)) |> 
      e_charts(chapa) |> 
      e_bar(iss, bind = perc, name = "Valor de ISS") |> 
      e_labels(
        show = TRUE, position = "top",
        formatter = htmlwidgets::JS("
          function(params) {
            let valor = Number(params.value[1]).toFixed(2); 
            let percentual = params.name;
            return valor + ' (' + percentual + '%)';
          }
        ")
      ) |> 
      e_title("", "") |> 
      e_tooltip(trigger = "axis") |> 
      e_legend(show = FALSE) |> 
      e_x_axis(axisLabel = list(interval = 0)) |>
      e_grid(left = "2%", right = "2%", bottom = "5%", top = "15%", containLabel = TRUE)
  })

  output$grafico_pop <- renderEcharts4r({
    df_pop <- dados_filtrados() |>
      group_by(chapa) |>
      summarise(populacao = sum(populacao_24, na.rm = TRUE) / 1000000) |>
      ungroup() |>
      mutate(perc = round((populacao / sum(populacao)) * 100, 2)) 

    df_pop |>
      arrange(desc(populacao)) |> 
      e_charts(chapa) |> 
      e_bar(populacao, bind = perc, name = "População (em milhões)") |> 
      e_labels(
        show = TRUE, position = "top",
        formatter = htmlwidgets::JS("
          function(params) {
            let valor = Number(params.value[1]).toFixed(2); 
            let percentual = params.name;
            return valor + ' (' + percentual + '%)';
          }
        ")
      ) |> 
      e_title("", "") |> 
      e_tooltip(trigger = "axis") |> 
      e_legend(show = FALSE) |> 
      e_x_axis(axisLabel = list(interval = 0)) |>
      e_grid(left = "2%", right = "2%", bottom = "5%", top = "15%", containLabel = TRUE)
  })

  output$grafico_pib <- renderEcharts4r({
    df_pib <- dados_filtrados() |>
      group_by(chapa) |>
      summarise(pib = sum(pib, na.rm = TRUE) / 1000000) |>
      ungroup() |>
      mutate(perc = round((pib / sum(pib)) * 100, 2)) 

    df_pib |>
      arrange(desc(pib)) |> 
      e_charts(chapa) |> 
      e_bar(pib, bind = perc, name = "PIB") |> # CORRIGIDO o nome do rótulo aqui!
      e_labels(
        show = TRUE, position = "top",
        formatter = htmlwidgets::JS("
          function(params) {
            let valor = Number(params.value[1]).toFixed(2); 
            let percentual = params.name;
            return valor + ' (' + percentual + '%)';
          }
        ")
      ) |> 
      e_title("", "") |> 
      e_tooltip(trigger = "axis") |> 
      e_legend(show = FALSE) |> 
      e_x_axis(axisLabel = list(interval = 0)) |>
      e_grid(left = "2%", right = "2%", bottom = "5%", top = "15%", containLabel = TRUE)
  })

  output$plot1 <- renderPlot({ plot(cars) })
  output$plot2 <- renderPlot({ hist(rnorm(100)) })
  output$plot3 <- renderPlot({ barplot(1:5) })
  output$plot4 <- renderPlot({ boxplot(rnorm(100)) })
}

shinyApp(ui, server)
