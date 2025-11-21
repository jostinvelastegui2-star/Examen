library(shiny)
library(readxl)
library(dplyr)
library(ggplot2)

app_shiny <- function() {
  ui <- fluidPage(
    # Agregar CSS personalizado para colores
    tags$head(
      tags$style(HTML("
        body {
          background-color: #f5f7fa;
        }
        .navbar {
          background-color: #2c3e50 !important;
          border-radius: 8px;
          margin-bottom: 20px;
        }
        .nav-tabs > li > a {
          color: #34495e;
          font-weight: 500;
        }
        .nav-tabs > li.active > a {
          background-color: #3498db !important;
          color: white !important;
          border-color: #3498db !important;
        }
        .nav-tabs > li > a:hover {
          background-color: #ecf0f1;
        }
        h2 {
          color: #2c3e50;
          font-weight: bold;
        }
        .panel {
          background-color: white;
          border-radius: 10px;
          padding: 20px;
          box-shadow: 0 2px 4px rgba(0,0,0,0.1);
        }
        .btn-primary {
          background-color: #3498db;
          border-color: #3498db;
        }
        .btn-primary:hover {
          background-color: #2980b9;
          border-color: #2980b9;
        }
        .progress-bar {
          background-color: #27ae60;
        }
        .alert-warning {
          background-color: #f39c12;
          color: white;
          border: none;
        }
      "))
    ),

    titlePanel(
      div(style = "background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
                   padding: 20px; border-radius: 10px; color: white; text-align: center;",
          h2("📊 Aplicación de Análisis de Datos", style = "color: white; margin: 0;")
      )
    ),

    br(),

    # Panel principal con tabs
    tabsetPanel(
      id = "tabs",
      type = "pills",

      #--------------------------
      # TAB 1: Cargar archivo
      #--------------------------
      tabPanel(
        title = tagList(icon("upload"), "Cargar Archivo"),
        value = "cargar",
        br(),
        div(class = "panel",
            wellPanel(
              style = "background-color: #ecf0f1; border: 2px dashed #3498db;",
              fileInput("excel",
                        label = tagList(icon("file-excel"), "Selecciona tu archivo Excel"),
                        accept = ".xlsx",
                        buttonLabel = "Buscar...",
                        placeholder = "Ningún archivo seleccionado")
            ),
            hr(style = "border-color: #3498db;"),
            h4("Vista previa de los datos:", style = "color: #2c3e50;"),
            tableOutput("tabla")
        )
      ),

      #--------------------------
      # TAB 2: Gráfico de Barras
      #--------------------------
      tabPanel(
        title = tagList(icon("chart-bar"), "Gráfico de Barras"),
        value = "barras",
        br(),
        div(class = "panel",
            uiOutput("msg_barras"),
            plotOutput("plot_barras", height = "500px")
        )
      ),

      #--------------------------
      # TAB 3: Gráfico de Pastel
      #--------------------------
      tabPanel(
        title = tagList(icon("chart-pie"), "Gráfico de Pastel"),
        value = "pastel",
        br(),
        div(class = "panel",
            uiOutput("msg_pastel"),
            plotOutput("plot_pastel", height = "500px")
        )
      ),

      #--------------------------
      # TAB 4: Filtro por departamento
      #--------------------------
      tabPanel(
        title = tagList(icon("filter"), "Filtrar por Departamento"),
        value = "filtro",
        br(),
        div(class = "panel",
            wellPanel(
              style = "background-color: #e8f5e9;",
              uiOutput("departamento_selector")
            ),
            hr(style = "border-color: #27ae60;"),
            h4("Resultados filtrados:", style = "color: #2c3e50;"),
            tableOutput("tabla_filtrada")
        )
      )
    )
  )

  server <- function(input, output, session) {
    # === Lectura del archivo ===
    datos <- reactive({
      req(input$excel)
      read_excel(input$excel$datapath)
    })

    # Mostrar tabla cargada
    output$tabla <- renderTable({
      req(datos())
      datos()
    }, striped = TRUE, hover = TRUE, bordered = TRUE)

    # --------------------------------------------------------------
    # VALIDACIÓN DE VARIABLES (sexo y departamento)
    # --------------------------------------------------------------
    variables_ok <- reactive({
      req(datos())
      all(c("sexo", "departamento") %in% names(datos()))
    })

    # --------------------------------------------------------------
    # GRÁFICO DE BARRAS
    # --------------------------------------------------------------
    output$msg_barras <- renderUI({
      req(datos())
      if (!variables_ok()) {
        return(
          div(class = "alert alert-warning",
              style = "padding: 15px; border-radius: 8px; text-align: center;",
              icon("exclamation-triangle"),
              h4("La base de datos NO contiene las variables 'sexo' y 'departamento'.",
                 style = "color: white; margin: 10px;")
          )
        )
      } else {
        return(NULL)
      }
    })

    output$plot_barras <- renderPlot({
      req(datos())
      validate(
        need(variables_ok(), "No se puede generar el gráfico porque faltan variables.")
      )
      ggplot(datos(), aes(x = departamento, fill = sexo)) +
        geom_bar(position = "dodge") +
        scale_fill_manual(values = c("Masculino" = "#3498db", "Femenino" = "#e74c3c",
                                     "M" = "#3498db", "F" = "#e74c3c")) +
        labs(title = "Distribución por Sexo y Departamento",
             x = "Departamento",
             y = "Cantidad",
             fill = "Sexo") +
        theme_minimal(base_size = 14) +
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold", size = 18, color = "#2c3e50"),
          axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "top",
          panel.grid.major = element_line(color = "#ecf0f1"),
          panel.grid.minor = element_blank()
        )
    })

    # --------------------------------------------------------------
    # GRÁFICO DE PASTEL
    # --------------------------------------------------------------
    output$msg_pastel <- renderUI({
      req(datos())
      if (!variables_ok()) {
        return(
          div(class = "alert alert-warning",
              style = "padding: 15px; border-radius: 8px; text-align: center;",
              icon("exclamation-triangle"),
              h4("La base de datos NO contiene las variables 'sexo' y 'departamento'.",
                 style = "color: white; margin: 10px;")
          )
        )
      } else {
        return(NULL)
      }
    })

    output$plot_pastel <- renderPlot({
      req(datos())
      validate(
        need(variables_ok(), "No se puede generar el gráfico porque faltan variables.")
      )
      datos_resumen <- datos() %>%
        count(sexo) %>%
        mutate(porcentaje = round(n / sum(n) * 100, 1))

      ggplot(datos_resumen, aes(x = "", y = n, fill = sexo)) +
        geom_col(width = 1, color = "white", size = 2) +
        coord_polar(theta = "y") +
        scale_fill_manual(values = c("Masculino" = "#3498db", "Femenino" = "#e74c3c",
                                     "M" = "#3498db", "F" = "#e74c3c")) +
        geom_text(aes(label = paste0(porcentaje, "%")),
                  position = position_stack(vjust = 0.5),
                  color = "white", size = 6, fontface = "bold") +
        labs(title = "Distribución por Sexo",
             fill = "Sexo") +
        theme_void(base_size = 14) +
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold", size = 18, color = "#2c3e50"),
          legend.position = "right",
          legend.text = element_text(size = 12)
        )
    })

    # --------------------------------------------------------------
    # FILTRO POR DEPARTAMENTO
    # --------------------------------------------------------------
    output$departamento_selector <- renderUI({
      req(datos())
      if ("departamento" %in% names(datos())) {
        selectInput("filtro_dep",
                    label = tagList(icon("building"), "Seleccionar departamento:"),
                    choices = unique(datos()$departamento))
      } else {
        div(class = "alert alert-warning",
            style = "padding: 15px; border-radius: 8px; text-align: center;",
            icon("exclamation-triangle"),
            h4("La base no tiene variable 'departamento'.", style = "color: white;")
        )
      }
    })

    output$tabla_filtrada <- renderTable({
      req(datos(), input$filtro_dep)
      datos() %>% filter(departamento == input$filtro_dep)
    }, striped = TRUE, hover = TRUE, bordered = TRUE)
  }

  shinyApp(ui, server)
}

app_shiny()


