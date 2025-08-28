library(shiny)
library(tidyverse)
library(shinythemes)
library(leaflet)
library(sf)
library(DBI)
library(RPostgres)
library(scales)
library(lubridate)

# Operador de coalescência nula
`%||%` <- function(a, b) if (!is.null(a)) a else b

# Dicionário de códigos para nomes
codigos_locais <- c(
  "CB_C_CAC_01" = "Córrego Cacoal",                     
  "CB_C_SRO_01" = "Córrego Salobro",                    
  "CB_C_BUG_01" = "Córrego Mangavazinho",               
  "CB_R_NOB_01" = "Ribeirão Nobres",                    
  "CB_R_JAN_02" = "Rio Jangada",                        
  "CB_A_ESM_01" = "Afluente Ribeirão Esmeril",          
  "CB_C_SAL_01" = "Afluente Córrego Salgadeira",        
  "CB_C_LAG_01" = "Córrego Lagoinha",                   
  "CB_C_CAJ_01" = "Córrego Cajazeiros",                 
  "CB_C_PON_01" = "Córrego Ponte Alta",                 
  "CB_R_CAC_01" = "Rio Cachoeirinha",                   
  "CB_R_RON_01" = "Rio Roncador",                       
  "CB_R_CAI_01" = "Ribeirão Caiana",                    
  "CB_R_FIF_01" = "Rio Finca a Faca",                   
  "CB_C_PRA_01" = "Córrego da Prainha",                 
  "CB_C_GEN_01" = "Córrego General",                    
  "CB_C_LAV_01" = "Córrego Lavrinha",                   
  "CB_C_TRA_01" = "Córrego Traíra",                     
  "CB_C_ESP_01" = "Córrego Espinheiro",                 
  "CB_C_CAS_01" = "Córrego Castelhano",                 
  "CB_C_ALI_01" = "Córrego Águas Limpas",               
  "CB_C_GAM_01" = "Córrego do Gambá",                   
  "CB_C_MPI_01" = "Córrego Mané Pinto",                 
  "CB_C_BAR_01" = "Córrego do Barbado",                 
  "CB_R_LIP_01" = "Córrego Ribeirão do Lipa",           
  "CB_C_SGO_01" = "Córrego São Gonçalo",                
  "CB_R_PAR_01" = "Rio Pari",                           
  "CB_R_COC_01" = "Ribeirão Cocaes",                    
  "CB_R_COX_05" = "Rio Coxipó"                         
)

# Dicionário de nomes de parâmetros
nomes_parametros <- c(
  "tempar_c" = "Temperatura do Ar (°C)",
  "tempag_c" = "Temperatura da Água (°C)",
  "turbidez_ntu" = "Turbidez (NTU)",
  "cor_aparente_mgptco_l" = "Cor Aparente (mg PtCo/L)",
  "condutividade_us_cm" = "Condutividade (µS/cm)",
  "vazao_m3_s" = "Vazão (m³/s)",
  "ph" = "pH",
  "oxigenio_dissolvido_mg_l" = "Oxigênio Dissolvido (mg/L)",
  "dbo5_mg_l" = "DBO5 (mg/L)",
  "dqo_mg_l" = "DQO (mg/L)",
  "solidos_totais_mg_l" = "Sólidos Totais (mg/L)",
  "fosforo_mg_l" = "Fósforo (mg/L)",
  "nitrato_mg_l" = "Nitrato (mg/L)",
  "nitrito_mg_l" = "Nitrito (mg/L)",
  "ag_mg_l" = "Prata (mg/L)",
  "al_mg_l" = "Alumínio (mg/L)",
  "as_mg_l" = "Arsênio (mg/L)",
  "ba_mg_l" = "Bário (mg/L)",
  "cd_mg_l" = "Cádmio (mg/L)",
  "cu_mg_l" = "Cobre (mg/L)",
  "fe_mg_l" = "Ferro (mg/L)",
  "hg_mg_l" = "Mercúrio (mg/L)",
  "pb_mg_l" = "Chumbo (mg/L)",
  "zn_mg_l" = "Zinco (mg/L)",
  "coliformes_totais_nmp_100ml" = "Coliformes Totais (NMP/100mL)",
  "escherichia_coli_nmp_100ml" = "E. coli (NMP/100mL)",
  "atrazina" = "Atrazina",
  "carbofurano" = "Carbofurano",
  "imidacloprido" = "Imidacloprido",
  "metolacloro" = "Metolacloro",
  "carbendazim" = "Carbendazim"
)

# Interface do usuário
ui <- fluidPage(
  theme = shinytheme("yeti"),
  titlePanel("Monitoramento da Qualidade da Água"),
  sidebarLayout(
    sidebarPanel(
      div(
        h4("Controles do Mapa"),
        selectInput("codigo", "Selecione o Local:", choices = NULL, selectize = TRUE),
        actionButton("limpar", "Limpar Seleção", icon = icon("times-circle")),
        style = "margin-bottom: 20px; border-bottom: 1px solid #eee; padding-bottom: 15px;"
      ),
      
      selectInput("variavel", "Selecione o parâmetro:",
                  choices = list(
                    "Físicos" = c(
                      "Temperatura do Ar (°C)" = "tempar_c",
                      "Temperatura da Água (°C)" = "tempag_c",
                      "Turbidez (NTU)" = "turbidez_ntu",
                      "Cor Aparente (mg PtCo/L)" = "cor_aparente_mgptco_l",
                      "Condutividade (µS/cm)" = "condutividade_us_cm",
                      "Vazão (m³/s)" = "vazao_m3_s"
                    ),
                    "Químicos" = c(
                      "pH" = "ph",
                      "Oxigênio Dissolvido (mg/L)" = "oxigenio_dissolvido_mg_l",
                      "DBO5 (mg/L)" = "dbo5_mg_l",
                      "DQO (mg/L)" = "dqo_mg_l",
                      "Sólidos Totais (mg/L)" = "solidos_totais_mg_l",
                      "Fósforo (mg/L)" = "fosforo_mg_l",
                      "Nitrato (mg/L)" = "nitrato_mg_l",
                      "Nitrito (mg/L)" = "nitrito_mg_l"
                    ),
                    "Metais" = c(
                      "Prata (mg/L)" = "ag_mg_l",
                      "Alumínio (mg/L)" = "al_mg_l",
                      "Arsênio (mg/L)" = "as_mg_l",
                      "Bário (mg/L)" = "ba_mg_l",
                      "Cádmio (mg/L)" = "cd_mg_l",
                      "Cobre (mg/L)" = "cu_mg_l",
                      "Ferro (mg/L)" = "fe_mg_l",
                      "Mercúrio (mg/L)" = "hg_mg_l",
                      "Chumbo (mg/L)" = "pb_mg_l",
                      "Zinco (mg/L)" = "zn_mg_l"
                    ),
                    "Microbiológicos" = c(
                      "Coliformes Totais (NMP/100mL)" = "coliformes_totais_nmp_100ml",
                      "E. coli (NMP/100mL)" = "escherichia_coli_nmp_100ml"
                    ),
                    "Pesticidas" = c(
                      "Atrazina" = "atrazina",
                      "Carbofurano" = "carbofurano",
                      "Imidacloprido" = "imidacloprido",
                      "Metolacloro" = "metolacloro",
                      "Carbendazim" = "carbendazim"
                    )
                  )),
      
      radioButtons("filtro_data", "Filtrar por período:",
                   choices = c("Todos os dados", "Selecionar período"),
                   selected = "Todos os dados"),
      
      conditionalPanel(
        condition = "input.filtro_data == 'Selecionar período'",
        dateRangeInput("periodo", "Selecione o período:",
                       start = Sys.Date() - 365,
                       end = Sys.Date(),
                       format = "dd/mm/yyyy",
                       language = "pt-BR")
      ),
      
      actionButton("gerar", "Gerar Gráfico"),
      br(), br(),
      downloadButton("downloadPlot", "Salvar Gráfico")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Gráfico", plotOutput("grafico_qualidade", height = "600px"), htmlOutput("info_media")),
        tabPanel("Resumo Estatístico", verbatimTextOutput("resumo_completo")),
        tabPanel("Mapa", 
                 div(
                   h3("Visualização Geográfica dos Pontos de Coleta"),
                   tags$div(
                     style = "margin-bottom: 10px;",
                     tags$p("Clique em um ponto no mapa para selecionar ou use o menu ao lado.")
                   ),
                   leafletOutput("mapa", height = "600px"),
                   verbatimTextOutput("info_tabela")
                 )
        ),
        tabPanel("Debug", 
                 verbatimTextOutput("debug_columns"),
                 verbatimTextOutput("debug_bacia"))
      )
    )
  )
)

# Lógica do servidor
server <- function(input, output, session) {
  # Função para obter nome amigável do parâmetro
  nome_parametro <- function(var_tecnica) {
    if (var_tecnica %in% names(nomes_parametros)) {
      nomes_parametros[var_tecnica]
    } else {
      var_tecnica
    }
  }
  
  # Conexão com o banco de dados
  conn <- reactive({
    tryCatch({
      dbConnect(
        RPostgres::Postgres(),
        dbname = "niesa",
        host = "localhost",
        port = 5432,
        user = "postgres",
        password = "123456"
      )
    }, error = function(e) {
      showNotification(paste("Falha na conexão com o banco de dados:", e$message), type = "error", duration = 10)
      NULL
    })
  })
  
  # Verifica conexão
  observe({
    if (is.null(conn())) {
      output$debug_columns <- renderPrint({
        "ERRO: Não foi possível conectar ao banco de dados. Verifique:
        1. Se o PostgreSQL está rodando
        2. Se as credenciais estão corretas
        3. Se o banco 'niesa' existe"
      })
    }
  })
  
  # Carrega dados de qualidade
  dados_qualidade <- reactive({
    req(conn())
    tryCatch({
      df <- dbGetQuery(conn(), 'SELECT * FROM dados_teste') %>%
        rename_with(tolower) %>%
        mutate(
          codigo = str_trim(codigo),
          data_inoc = as.Date(data_inoc),
          local = ifelse(codigo %in% names(codigos_locais), 
                         unname(codigos_locais[codigo]),
                         codigo)
        )
      
      problematicos <- df %>% filter(!codigo %in% names(codigos_locais)) %>% distinct(codigo)
      if (nrow(problematicos) > 0) {
        showNotification(
          paste("Códigos sem correspondência no dicionário:", paste(problematicos$codigo, collapse = ", ")),
          type = "warning"
        )
      }
      
      df
    }, error = function(e) {
      showNotification(paste("Erro ao carregar dados:", e$message), type = "error", duration = 10)
      NULL
    })
  })
  
  # Carrega dados da bacia - CORREÇÃO PARA MULTIPLAS CATEGORIAS
  dados_bacia <- reactive({
    req(conn())
    tryCatch({
      # Verifica se a tabela existe
      tabelas <- dbListTables(conn())
      if (!"dados_bacia" %in% tolower(tabelas)) {
        showNotification("Tabela 'dados_bacia' não encontrada no banco de dados", type = "warning")
        return(NULL)
      }
      
      # Carrega os dados SEM renomear as colunas de porcentagem
      df <- dbGetQuery(conn(), 'SELECT * FROM dados_bacia') %>%
        rename_with(tolower) %>%
        rename(
          impermeavel_pct = superficie_impermeavel_pct,
          dens_pop = dens_pop_hab_km2,
          cobertura_esgoto_pct = cobertura_economias_esgoto,
          extensao_rede_hidro = extensao_rede_hidrografica_km
        )
      
      # Verifica colunas necessárias
      colunas_necessarias <- c(
        "codigo", "bacia", "area_km2", "impermeavel_pct", "dens_pop", "cobertura_esgoto_pct",
        "altitude_minima", "altitude_maxima", "extensao_rede_hidro", "solos", "area_pct_solos",
        "unidade_geomorfologica", "area_pct_geomorf", "geologia", "area_pct_geologia",
        "uso_cobertura_terra", "area_pct_uct"
      )
      
      colunas_faltantes <- setdiff(colunas_necessarias, names(df))
      
      if (length(colunas_faltantes) > 0) {
        showNotification(paste("Colunas faltantes na tabela dados_bacia:", 
                               paste(colunas_faltantes, collapse = ", ")), 
                         type = "warning")
      }
      
      # Converte colunas numéricas com segurança
      colunas_numericas <- c(
        "area_km2", "impermeavel_pct", "dens_pop", "cobertura_esgoto_pct",
        "altitude_minima", "altitude_maxima", "extensao_rede_hidro",
        "area_pct_solos", "area_pct_geomorf", "area_pct_geologia", "area_pct_uct"
      )
      
      for (col in colunas_numericas) {
        if (col %in% names(df)) {
          df[[col]] <- suppressWarnings(as.numeric(as.character(df[[col]])))
        }
      }
      
      df
    }, error = function(e) {
      showNotification(paste("Erro ao carregar dados da bacia:", e$message), type = "error")
      NULL
    })
  })
    
    # Atualiza lista de códigos no dropdown
    observe({
      req(dados_qualidade())
      choices <- unique(dados_qualidade()$codigo)
      names(choices) <- sapply(choices, function(x) {
        if (x %in% names(codigos_locais)) {
          paste(codigos_locais[x], "-", x)
        } else {
          x
        }
      })
      updateSelectInput(session, "codigo", choices = choices)
    })
    
    # Carrega dados espaciais
    dados_espaciais <- reactive({
      req(conn())
      tryCatch({
        dados <- st_read(conn(), query = 'SELECT * FROM "Monitor_NIESA_todos"') %>%
          mutate(
            codigo = str_trim(codigo),
            local = ifelse(codigo %in% names(codigos_locais), 
                           unname(codigos_locais[codigo]),
                           codigo),
            captacao = codigo %in% c("CB_R_NOB_01", "CB_R_CAC_01", "CB_R_JAN_02", "CB_R_CAI_01")
          )
        
        if (all(st_geometry_type(dados) %in% c("POINT", "MULTIPOINT"))) {
          dados <- st_zm(dados, drop = TRUE, what = "ZM")
        }
        
        dados
      }, error = function(e) {
        showNotification(paste("Erro ao carregar dados espaciais:", e$message), type = "error")
        NULL
      })
    })
    
    # Prepara dados para o mapa
    dados_mapa <- reactive({
      validate(
        need(!is.null(dados_espaciais()), "Aguardando dados espaciais..."),
        need(!is.null(dados_qualidade()), "Aguardando dados de qualidade..."),
        need(!is.null(input$variavel), "Selecione um parâmetro")
      )
      
      tryCatch({
        # Extrair coordenadas de forma segura
        coords <- tryCatch(
          st_coordinates(dados_espaciais()),
          error = function(e) {
            showNotification("Erro ao extrair coordenadas", type = "error")
            NULL
          }
        )
        
        if (is.null(coords)) return(NULL)
        
        variavel_selecionada <- input$variavel
        
        if (!variavel_selecionada %in% names(dados_qualidade())) {
          showNotification(paste("Variável", variavel_selecionada, "não encontrada"), type = "warning")
          return(NULL)
        }
        
        # Cálculo do último valor e data de forma robusta
        resumo_qualidade <- dados_qualidade() %>%
          group_by(codigo) %>%
          summarise(
            valores_validos = list(na.omit(.data[[variavel_selecionada]])),
            datas_validas = list(na.omit(data_inoc[!is.na(.data[[variavel_selecionada]])])),
            .groups = 'drop'
          ) %>%
          mutate(
            ultimo_valor = map_dbl(valores_validos, ~ {
              if (length(.x) > 0) last(.x) else NA_real_
            }),
            ultima_data = map(datas_validas, ~ {
              if (length(.x) > 0) max(.x) else as.Date(NA)
            }),
            # Conversão segura para vetor de datas
            ultima_data = as.Date(unlist(ultima_data), origin = "1970-01-01")
          ) %>%
          select(-valores_validos, -datas_validas)
        
        # Juntar dados de forma segura
        resultado <- tryCatch({
          dados_espaciais() %>%
            bind_cols(as.data.frame(coords)) %>%
            left_join(resumo_qualidade, by = "codigo") %>%
            mutate(
              popup = sprintf(
                "<div style='max-width:300px;'>
            <h4>%s (Código: %s)</h4>
            <b>Coordenadas:</b> %.6f, %.6f<br>
            <b>Último valor de %s:</b> %s<br>
            <b>Última medição:</b> %s
            </div>",
                local, codigo, X, Y, nome_parametro(variavel_selecionada),
                ifelse(is.na(ultimo_valor), "N/A", round(ultimo_valor, 3)),
                ifelse(is.na(ultima_data), "N/A", format(ultima_data, "%d/%m/%Y"))
              )
            )
        }, error = function(e) {
          showNotification(paste("Erro ao combinar dados:", e$message), type = "error")
          NULL
        })
        
        return(resultado)
        
      }, error = function(e) {
        showNotification(paste("Erro crítico no mapa:", e$message), type = "error")
        NULL
      })
    })
    
    dados_filtrados <- reactive({
      req(dados_qualidade(), input$codigo)
      
      df <- dados_qualidade() %>% 
        filter(codigo == input$codigo)
      
      if (nrow(df) == 0) {
        showNotification(paste("Nenhum dado disponível para o código", input$codigo), 
                         type = "warning")
        return(NULL)
      }
      
      if (input$filtro_data == "Selecionar período") {
        req(input$periodo)
        df <- df %>%
          filter(data_inoc >= input$periodo[1] & data_inoc <= input$periodo[2])
        
        if (nrow(df) == 0) {
          showNotification(paste("Nenhum dado disponível para o período selecionado"), 
                           type = "warning")
          return(NULL)
        }
      }
      
      return(df %>% arrange(data_inoc))
    })
    
    # Obtém nome do local
    nome_local <- reactive({
      tryCatch({
        if (input$codigo %in% names(codigos_locais)) {
          codigos_locais[input$codigo]
        } else {
          input$codigo
        }
      }, error = function(e) {
        input$codigo
      })
    })
    
    # Cria gráfico
    grafico_reativo <- eventReactive(input$gerar, {
      req(input$codigo, input$variavel, dados_filtrados())
      
      dados_local <- dados_filtrados()
      nome_amigavel <- nome_parametro(input$variavel)
      
      if (is.null(dados_local)) {
        return(ggplot() + 
                 annotate("text", x = 1, y = 1, 
                          label = "Nenhum dado disponível", size = 6) + 
                 theme_void())
      }
      
      if (!input$variavel %in% names(dados_local)) {
        return(ggplot() + 
                 annotate("text", x = 1, y = 1, 
                          label = paste("Variável", nome_amigavel, "não encontrada"), 
                          size = 6) + 
                 theme_void())
      }
      
      valores_variavel <- dados_local[[input$variavel]]
      
      if (all(is.na(valores_variavel))) {
        return(ggplot() + 
                 annotate("text", x = 1, y = 1, 
                          label = paste("Nenhum dado disponível para", nome_amigavel), 
                          size = 6) + 
                 theme_void())
      }
      
      # Cálculos estatísticos
      media_valor <- mean(valores_variavel, na.rm = TRUE)
      desvio_padrao <- sd(valores_variavel, na.rm = TRUE)
      n_amostras <- sum(!is.na(valores_variavel))
      
      # Obter informações da bacia com tratamento seguro
      bacia_info <- tryCatch({
        if (is.null(dados_bacia())) {
          return(NULL)
        }
        
        info <- dados_bacia() %>%
          filter(codigo == input$codigo)
        
        if (nrow(info) == 0) {
          return(NULL)
        }
        
        # Retorna todos os registros (não apenas a primeira linha)
        info
      }, error = function(e) {
        NULL
      })
      
      isolate({
        # Construir conteúdo HTML
        html_content <- paste0(
          "<div style='background-color:#f8f9fa; padding:10px; border-radius:5px; margin-top:10px;'>",
          "<strong>Estatísticas do Parâmetro:</strong><br>",
          "Média: ", round(media_valor, 2), "<br>",
          "Desvio Padrão: ", round(desvio_padrao, 2), "<br>",
          "Número de amostras: ", n_amostras
        )
        
        # Adicionar informações da bacia se disponíveis
        if (!is.null(bacia_info) && nrow(bacia_info) > 0) {
          # Função para formatar valores com segurança
          formatar_valor <- function(valor, sufixo = "") {
            if (is.numeric(valor) && !is.na(valor)) {
              paste0(round(valor, 2), sufixo)
            } else if (is.character(valor)) {
              valor
            } else {
              "N/A"
            }
          }
          
          # Informações básicas (usamos a primeira linha)
          info_basica <- bacia_info[1, ]
          html_content <- paste0(
            html_content,
            "<br><br><strong>Características da Bacia:</strong><br>",
            "<strong>Bacia:</strong> ", info_basica$bacia %||% "N/A", "<br>",
            "Área (km²): ", formatar_valor(info_basica$area_km2), "<br>",
            "Superfície impermeável (%): ", formatar_valor(info_basica$impermeavel_pct), "<br>",
            "Densidade populacional (hab/km²): ", formatar_valor(info_basica$dens_pop), "<br>",
            "Cobertura de esgoto (%): ", formatar_valor(info_basica$cobertura_esgoto_pct), "<br>",
            "Altitude mínima (m): ", formatar_valor(info_basica$altitude_minima), "<br>",
            "Altitude máxima (m): ", formatar_valor(info_basica$altitude_maxima), "<br>",
            "Extensão da rede hidrográfica (km): ", formatar_valor(info_basica$extensao_rede_hidro), "<br>",
            "<br><strong>Características Físicas:</strong><br>"
          )
          
          # Adicionar informações de solo (todas as linhas)
          html_content <- paste0(html_content, "<strong>Solos:</strong><br>")
          if (all(is.na(bacia_info$solos))) {
            html_content <- paste0(html_content, "N/A<br>")
          } else {
            for (i in 1:nrow(bacia_info)) {
              if (!is.na(bacia_info$solos[i])) {
                html_content <- paste0(
                  html_content, 
                  "- ", bacia_info$solos[i], " (", 
                  formatar_valor(bacia_info$area_pct_solos[i], "%"), ")<br>"
                )
              }
            }
          }
          
          # Adicionar informações geomorfológicas (todas as linhas)
          html_content <- paste0(html_content, "<strong>Unidades geomorfológicas:</strong><br>")
          if (all(is.na(bacia_info$unidade_geomorfologica))) {
            html_content <- paste0(html_content, "N/A<br>")
          } else {
            for (i in 1:nrow(bacia_info)) {
              if (!is.na(bacia_info$unidade_geomorfologica[i])) {
                html_content <- paste0(
                  html_content, 
                  "- ", bacia_info$unidade_geomorfologica[i], " (", 
                  formatar_valor(bacia_info$area_pct_geomorf[i], "%"), ")<br>"
                )
              }
            }
          }
          
          # Adicionar informações geológicas (todas as linhas)
          html_content <- paste0(html_content, "<strong>Geologia:</strong><br>")
          if (all(is.na(bacia_info$geologia))) {
            html_content <- paste0(html_content, "N/A<br>")
          } else {
            for (i in 1:nrow(bacia_info)) {
              if (!is.na(bacia_info$geologia[i])) {
                html_content <- paste0(
                  html_content, 
                  "- ", bacia_info$geologia[i], " (", 
                  formatar_valor(bacia_info$area_pct_geologia[i], "%"), ")<br>"
                )
              }
            }
          }
          
          # Adicionar informações de uso da terra (todas as linhas)
          html_content <- paste0(html_content, "<strong>Uso e cobertura da terra:</strong><br>")
          if (all(is.na(bacia_info$uso_cobertura_terra))) {
            html_content <- paste0(html_content, "N/A")
          } else {
            for (i in 1:nrow(bacia_info)) {
              if (!is.na(bacia_info$uso_cobertura_terra[i])) {
                html_content <- paste0(
                  html_content, 
                  "- ", bacia_info$uso_cobertura_terra[i], " (", 
                  formatar_valor(bacia_info$area_pct_uct[i], "%"), ")<br>"
                )
              }
            }
          }
        } else {
          html_content <- paste0(
            html_content,
            "<br><br><strong>Características da Bacia:</strong><br>",
            "Dados não disponíveis para esta estação"
          )
        }
        
        # Fechar div
        html_content <- paste0(html_content, "</div>")
        
        output$info_media <- renderUI({
          HTML(html_content)
        })
      })
      
      # Cria gráfico
      tryCatch({
        p <- ggplot(dados_local, aes(x = data_inoc, y = .data[[input$variavel]])) +
          geom_bar(stat = "identity", fill = "#3A55EA", alpha = 0.8) +
          geom_hline(yintercept = media_valor, color = "#EB683B", 
                     linetype = "dashed", size = 1, alpha = 0.7) +
          annotate("label", x = min(dados_local$data_inoc, na.rm = TRUE), 
                   y = media_valor * 1.05,
                   label = paste("Média:", round(media_valor, 2)), 
                   color = "#EB683B", fill = "white", alpha = 0.7, 
                   hjust = 0, vjust = 0, size = 4.5) +
          theme_light(base_size = 14) +
          labs(
            x = "", 
            y = nome_amigavel,
            title = paste(nome_amigavel, "-", nome_local(), "(Código:", input$codigo, ")"),
            subtitle = if (input$filtro_data == "Selecionar período") {
              paste("Período:", format(input$periodo[1], "%d/%m/%Y"), 
                    "a", format(input$periodo[2], "%d/%m/%Y"))
            } else {
              "Todos os dados disponíveis"
            }
          ) +
          theme(
            axis.text.x = element_text(angle = 45, hjust = 1),
            plot.title = element_text(hjust = 0.5, size = 16),
            plot.subtitle = element_text(hjust = 0.5, size = 12),
            axis.title.y = element_text(size = 14)
          )
        
        # Ajusta quebras de data apenas se houver múltiplas datas
        if (length(unique(dados_local$data_inoc)) > 5) {
          p <- p + scale_x_date(date_breaks = "1 month", labels = scales::date_format("%m/%y"))
        } else {
          p <- p + scale_x_date(labels = scales::date_format("%d/%m/%Y"))
        }
        
        return(p)
        
      }, error = function(e) {
        showNotification(paste("Erro ao criar gráfico:", e$message), type = "error")
        ggplot() + 
          annotate("text", x = 1, y = 1, label = "Erro ao renderizar gráfico", size = 6) + 
          theme_void()
      })
    })
    
    # Renderiza gráfico
    output$grafico_qualidade <- renderPlot({
      grafico_reativo()
    })
    
    # Renderiza resumo estatístico
    output$resumo_completo <- renderPrint({
      req(input$codigo, input$variavel, dados_filtrados())
      
      dados_local <- dados_filtrados()
      nome_amigavel <- nome_parametro(input$variavel)
      
      if (is.null(dados_local)) {
        cat("Nenhum dado disponível para o código e período selecionados.\n")
        return()
      }
      
      if (!input$variavel %in% names(dados_local)) {
        cat("Variável selecionada não encontrada nos dados.\n")
        return()
      }
      
      valores_variavel <- dados_local[[input$variavel]]
      
      if (all(is.na(valores_variavel))) {
        cat("Nenhum dado disponível para esta variável no local e período selecionados.\n")
        return()
      }
      
      # Calcula estatísticas
      media_valor <- mean(valores_variavel, na.rm = TRUE)
      desvio_padrao <- sd(valores_variavel, na.rm = TRUE)
      n_amostras <- sum(!is.na(valores_variavel))
      n_nas <- sum(is.na(valores_variavel))
      minimo <- min(valores_variavel, na.rm = TRUE)
      maximo <- max(valores_variavel, na.rm = TRUE)
      quartis <- quantile(valores_variavel, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
      
      # Exibe resumo completo
      cat("=== Resumo Estatístico ===\n")
      cat("Código:", input$codigo, "\n")
      cat("Local:", nome_local(), "\n")
      cat("Parâmetro:", nome_amigavel, "\n")
      
      if (input$filtro_data == "Selecionar período") {
        cat("Período:", format(input$periodo[1], "%d/%m/%Y"), "a", 
            format(input$periodo[2], "%d/%m/%Y"), "\n")
      }
      
      cat("\n")
      cat("Número de amostras:", n_amostras, "\n")
      cat("Média:", round(media_valor, 4), "\n")
      cat("Desvio Padrão:", round(desvio_padrao, 3), "\n")
      cat("Mínimo:", minimo, "\n")
      cat("1º Quartil:", round(quartis[1], 2), "\n")
      cat("Mediana:", round(quartis[2], 2), "\n")
      cat("3º Quartil:", round(quartis[3], 3), "\n")
      cat("Máximo:", maximo, "\n")
      cat("NA's:", n_nas, "\n")
      cat("\n")
      
      # Teste de normalidade (apenas para n > 3)
      if (n_amostras > 3) {
        cat("Teste de normalidade (Shapiro-Wilk):\n")
        teste_normalidade <- shapiro.test(valores_variavel)
        cat("W =", round(teste_normalidade$statistic, 3), 
            "p-value =", format.pval(teste_normalidade$p.value, digits = 4), "\n")
        
        if (teste_normalidade$p.value > 0.05) {
          cat("Os dados parecem seguir uma distribuição normal (p > 0.05)\n")
        } else {
          cat("Os dados NÃO seguem uma distribuição normal (p < 0.05)\n")
        }
      }
    })
    
    # Renderiza mapa
    output$mapa <- renderLeaflet({
      req(dados_mapa())
      
      dados <- dados_mapa()
      
      # Cores baseadas em pontos prioritários
      cores <- ifelse(dados$captacao, "#2c7b88", "#333333")
      
      leaflet() %>%
        addTiles() %>%
        addCircleMarkers(
          data = dados,
          lng = ~X,
          lat = ~Y,
          radius = 6,
          color = cores,
          fillColor = cores,
          fillOpacity = 0.8,
          popup = ~popup,
          layerId = ~codigo
        ) %>%
        addLegend(
          position = "bottomright",
          colors = c("#2c7b88", "#333333"),
          labels = c("Pontos Captação", "Demais pontos"),
          title = "Legenda"
        ) %>%
        # Adiciona controle para voltar à visualização inicial
        addEasyButton(
          easyButton(
            icon = "fa-globe",
            title = "Visualização Inicial",
            onClick = JS("function(btn, map){ map.setView([-12.5, -55.5], 5); }")
          )
        )
    })
    
    # Observa cliques no mapa
    observeEvent(input$mapa_marker_click, {
      click <- input$mapa_marker_click
      codigo_clicado <- click$id
      
      # Atualiza a seleção no dropdown
      updateSelectInput(session, "codigo", selected = codigo_clicado)
      
      # Centraliza no ponto clicado
      leafletProxy("mapa") %>%
        setView(lng = click$lng, lat = click$lat, zoom = 14)
    })
    
    # Botão para limpar seleção
    observeEvent(input$limpar, {
      # Reseta a seleção para NULL
      updateSelectInput(session, "codigo", selected = character(0))
      
      # Volta para a visualização inicial
      leafletProxy("mapa") %>%
        clearGroup("selected") %>%
        setView(lng = -55.5, lat = -12.5, zoom = 5)
    })
    
    # Atualiza o mapa quando um novo código é selecionado
    observeEvent(input$codigo, {
      req(input$codigo, dados_mapa())
      
      dados <- dados_mapa()
      ponto <- dados[dados$codigo == input$codigo, ]
      
      if (nrow(ponto) > 0) {
        leafletProxy("mapa") %>%
          clearGroup("selected") %>%
          addCircleMarkers(
            lng = ponto$X[1],
            lat = ponto$Y[1],
            radius = 10,
            color = "grey",
            fillColor = "grey",
            fillOpacity = 1,
            group = "selected"
          ) %>%
          setView(lng = ponto$X[1], lat = ponto$Y[1], zoom = 14)
      }
    })
    
    # Informações técnicas
    output$info_tabela <- renderPrint({
      req(dados_espaciais())
      
      dados <- dados_espaciais()
      
      cat("=== Informações Técnicas ===\n")
      cat("Tabela: Monitor_NIESA_todos\n")
      cat("Número de pontos:", nrow(dados), "\n")
      cat("Sistema de referência (CRS):", st_crs(dados)$input, "\n")
      cat("Extensão geográfica:\n")
      print(st_bbox(dados))
    })
    
    # Download do gráfico
    output$downloadPlot <- downloadHandler(
      filename = function() {
        nome_amigavel <- nome_parametro(input$variavel)
        nome_sanitizado <- gsub("[^[:alnum:]]", "_", nome_amigavel)
        paste("grafico_", input$codigo, "_", nome_sanitizado, "_", format(Sys.Date(), "%Y%m%d"), ".png", sep = "")
      },
      content = function(file) {
        ggsave(file, plot = grafico_reativo(), device = "png", width = 10, height = 6, dpi = 300)
      }
    )
    
    # Debug - mostra colunas disponíveis
    output$debug_columns <- renderPrint({
      req(dados_qualidade())
      cat("Colunas disponíveis nos dados de qualidade:\n")
      print(names(dados_qualidade()))
      
      cat("\nColunas disponíveis nos dados espaciais:\n")
      if (!is.null(dados_espaciais())) {
        print(names(dados_espaciais()))
      } else {
        cat("Dados espaciais não carregados\n")
      }
    })
    
    # Debug - mostra dados da bacia
    output$debug_bacia <- renderPrint({
      req(dados_bacia())
      cat("Estrutura dos dados_bacia:\n")
      str(dados_bacia())
      
      cat("\nPrimeiras linhas:\n")
      print(head(dados_bacia()))
      
      cat("\nCódigos disponíveis:\n")
      print(unique(dados_bacia()$codigo))
    })
    
    # Fecha conexão ao sair
    onStop(function() {
      if (!is.null(conn())) {
        dbDisconnect(conn())
      }
    })
}

# Executa o aplicativo
shinyApp(ui = ui, server = server)