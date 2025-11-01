library(shiny)
library(haven)
library(dplyr)
library(sf)
library(tmap)
library(rnaturalearth)
library(rnaturalearthdata)
library(rnaturalearthhires)
library(ggplot2)
library(reshape2)
library(scales)

ui <- fluidPage(
  titlePanel("📊 Mapas Interactivos ENA - Actividades por Departamento"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Configuración"),
      selectInput(
        inputId = "anio",
        label = "Seleccionar Año:",
        choices = c("2023", "2024"),
        selected = "2024"
      ),
      
      selectInput(
        inputId = "actividad",
        label = "Filtrar por Actividad:",
        choices = c("Todas", "Agrícola", "Pecuaria", "Ninguna"),
        selected = "Todas"
      ),

      selectInput(
        inputId = "paleta",
        label = "Paleta de Colores:",
        choices = c("YlOrRd", "Blues", "Greens", "Purples", "Reds"),
        selected = "YlOrRd"
      ),
      
      hr(),
      
      actionButton("cargar", "🔄 Cargar/Actualizar Datos", 
                   class = "btn-primary btn-block"),
      
      hr(),
      p("Datos: Encuesta Nacional Agropecuaria (ENA)"),
      p("Fuente: INEI")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("🗺️ Mapa Interactivo", 
                 br(),
                 tmapOutput("mapa", height = "600px")),
        
        tabPanel("📊 Gráficas Comparativas",
                 br(),
                 fluidRow(
                   column(12, 
                          h4("Comparación 2023 vs 2024"),
                          plotOutput("grafico_barras", height = "400px"))
                 ),
                 hr(),
                 fluidRow(
                   column(6, 
                          h4("Proporción de Actividades"),
                          plotOutput("grafico_proporcion", height = "400px")),
                   column(6,
                          h4("Proporción con Conteos"),
                          plotOutput("grafico_proporcion_conteo", height = "400px"))
                 ),
                 hr(),
                 fluidRow(
                   column(6,
                          h4("Tendencia Temporal"),
                          plotOutput("grafico_lineas", height = "400px")),
                   column(6,
                          h4("Mapa de Calor"),
                          plotOutput("grafico_heatmap", height = "400px"))
                 )),
        
        tabPanel("📋 Tabla de Datos",
                 br(),
                 DT::dataTableOutput("tabla")),
        
        tabPanel("📊 Resumen Estadístico",
                 br(),
                 verbatimTextOutput("resumen"))
      )
    )
  )
)

server <- function(input, output, session) {
  recodificar_actividad <- function(df) {
    df %>%
      select(ANIO, NOMBREDD, P142_1, P142_2, P142_3) %>%
      mutate(
        ACTIVIDAD = case_when(
          P142_1 == 1 ~ "Agrícola",
          P142_2 == 1 ~ "Pecuaria",
          P142_3 == 1 ~ "Ninguna",
          TRUE ~ NA_character_
        )
      )
  }
  
  datos_procesados <- eventReactive(input$cargar, {
    
    withProgress(message = 'Procesando datos...', value = 0, {
      
      incProgress(0.2, detail = "Cargando archivos ENA...")
      data_ena_2023 <- read_sav("21_CAP1200B_ME2023.sav")
      data_ena_2024 <- read_sav("21_CAP1200B_ME2024.sav")
      
      incProgress(0.2, detail = "Recodificando variables...")
      ena_2023 <- recodificar_actividad(data_ena_2023)
      ena_2024 <- recodificar_actividad(data_ena_2024)
      ena_combinado <- bind_rows(ena_2023, ena_2024)
      
      incProgress(0.2, detail = "Calculando resúmenes...")
      departamento_resumen <- ena_combinado %>%
        group_by(NOMBREDD, ANIO, ACTIVIDAD) %>%
        summarise(Total = n(), .groups = "drop")

      resumen_general <- ena_combinado %>%
        group_by(ANIO, ACTIVIDAD) %>%
        summarise(Total = n(), .groups = "drop")
      
      incProgress(0.2, detail = "Cargando mapa de Perú...")

      peru <- ne_states(country = "Peru", returnclass = "sf")

      peru$name <- tolower(peru$name)
      departamento_resumen$NOMBREDD <- tolower(departamento_resumen$NOMBREDD)
      departamento_resumen$NOMBREDD[departamento_resumen$NOMBREDD == "lima"] <- "lima province"
      
      incProgress(0.2, detail = "Finalizando...")
      
      list(
        resumen = departamento_resumen,
        peru = peru,
        ena_combinado = ena_combinado,
        resumen_general = resumen_general
      )
    })
  }, ignoreNULL = FALSE)
  
  datos_filtrados <- reactive({
    req(datos_procesados())
    
    df <- datos_procesados()$resumen %>%
      filter(ANIO == as.numeric(input$anio))
    
    if (input$actividad != "Todas") {
      df <- df %>% filter(ACTIVIDAD == input$actividad)
    }
    
    df
  })

  mapa_con_datos <- reactive({
    req(datos_procesados(), datos_filtrados())
    
    datos_procesados()$peru %>%
      left_join(datos_filtrados(), by = c("name" = "NOMBREDD"))
  })

  output$mapa <- renderTmap({
    req(mapa_con_datos())
    
    tmap_mode("view")
    
    if (input$actividad == "Todas") {
      tm_shape(mapa_con_datos()) +
        tm_polygons("Total",
                    title = "Número de personas",
                    palette = input$paleta,
                    style = "quantile",
                    id = "name",
                    popup.vars = c("Departamento" = "name", 
                                   "Actividad" = "ACTIVIDAD",
                                   "Total" = "Total")) +
        tm_facets("ACTIVIDAD") +
        tm_layout(title = paste("ENA", input$anio, "- Todas las actividades"))
    } else {
      tm_shape(mapa_con_datos()) +
        tm_polygons("Total",
                    title = "Número de personas",
                    palette = input$paleta,
                    style = "quantile",
                    id = "name",
                    popup.vars = c("Departamento" = "name", 
                                   "Total" = "Total")) +
        tm_layout(title = paste("ENA", input$anio, "-", input$actividad))
    }
  })
  
  output$grafico_barras <- renderPlot({
    req(datos_procesados())
    
    ggplot(datos_procesados()$ena_combinado, 
           aes(x = factor(ANIO), fill = ACTIVIDAD)) +
      geom_bar(position = "dodge") +
      labs(title = "Comparación de actividades 2023 vs 2024",
           x = "Año",
           y = "Número de personas",
           fill = "Actividad") +
      theme_minimal(base_size = 14) +
      scale_fill_brewer(palette = "Set2")
  })

  output$grafico_proporcion <- renderPlot({
    req(datos_procesados())
    
    ggplot(datos_procesados()$ena_combinado, 
           aes(x = factor(ANIO), fill = ACTIVIDAD)) +
      geom_bar(position = "fill") +
      labs(title = "Proporción de actividades 2023 vs 2024",
           x = "Año",
           y = "Proporción",
           fill = "Actividad") +
      scale_y_continuous(labels = percent_format()) +
      theme_minimal(base_size = 14) +
      scale_fill_brewer(palette = "Set2")
  })

  output$grafico_proporcion_conteo <- renderPlot({
    req(datos_procesados())
    
    ggplot(datos_procesados()$ena_combinado, 
           aes(x = factor(ANIO), fill = ACTIVIDAD)) +
      geom_bar(position = "fill") +
      geom_text(stat='count', 
                aes(label = after_stat(count)), 
                position = position_fill(vjust = 0.5),
                color = "white",
                fontface = "bold") +
      labs(title = "Proporción con conteos 2023 vs 2024",
           x = "Año",
           y = "Proporción",
           fill = "Actividad") +
      scale_y_continuous(labels = percent_format()) +
      theme_minimal(base_size = 14) +
      scale_fill_brewer(palette = "Set2")
  })

  output$grafico_lineas <- renderPlot({
    req(datos_procesados())
    
    ggplot(datos_procesados()$resumen_general, 
           aes(x = ANIO, y = Total, color = ACTIVIDAD, group = ACTIVIDAD)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 4) +
      labs(title = "Tendencia de actividades 2023 vs 2024",
           x = "Año", 
           y = "Número de personas",
           color = "Actividad") +
      theme_minimal(base_size = 14) +
      scale_color_brewer(palette = "Set1") +
      scale_x_continuous(breaks = c(2023, 2024))
  })

  output$grafico_heatmap <- renderPlot({
    req(datos_procesados())
    
    tabla <- table(datos_procesados()$ena_combinado$ANIO, 
                   datos_procesados()$ena_combinado$ACTIVIDAD)
    tabla_m <- melt(tabla)
    
    ggplot(tabla_m, aes(x = Var2, y = Var1, fill = value)) +
      geom_tile(color = "white") +
      geom_text(aes(label = value), color = "white", 
                size = 6, fontface = "bold") +
      labs(title = "Mapa de calor: actividades por año",
           x = "Actividad", 
           y = "Año",
           fill = "Conteo") +
      scale_fill_gradient(low = "blue", high = "red") +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$tabla <- DT::renderDataTable({
    req(datos_filtrados())
    
    datos_filtrados() %>%
      arrange(desc(Total)) %>%
      DT::datatable(
        options = list(pageLength = 15, 
                       language = list(url = '//cdn.datatables.net/plug-ins/1.10.11/i18n/Spanish.json')),
        rownames = FALSE
      )
  })

  output$resumen <- renderPrint({
    req(datos_filtrados())
    
    cat("=== RESUMEN ESTADÍSTICO ===\n\n")
    cat("Año:", input$anio, "\n")
    cat("Actividad:", input$actividad, "\n\n")
    
    cat("Total de registros:", nrow(datos_filtrados()), "\n\n")
    
    cat("Estadísticas del Total de personas:\n")
    print(summary(datos_filtrados()$Total))
    
    cat("\n\nTop 5 Departamentos:\n")
    print(datos_filtrados() %>% 
            arrange(desc(Total)) %>% 
            select(NOMBREDD, ACTIVIDAD, Total) %>%
            head(5))

    if (input$actividad == "Todas") {
      cat("\n\n=== COMPARACIÓN 2023 vs 2024 ===\n")
      print(table(datos_procesados()$ena_combinado$ANIO, 
                  datos_procesados()$ena_combinado$ACTIVIDAD))
    }
  })
}

shinyApp(ui = ui, server = server)