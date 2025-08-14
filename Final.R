library(haven)
library(tidyverse)
library(readxl)
library(ggplot2)
library(quantmod)
library(stats)
library(zoo)
library(xts)
library(tidyquant)
library(shiny)
library(flexdashboard)
library(shinythemes)
library(stringr)
library(purrr)
library(shinydashboard)
library(usethis)
library(renv)
library(here)
#Descarga de datos
calcular_retornos_semanales <- function(ticker) {
  tryCatch({
    datos <- getSymbols(ticker, src = "yahoo", from = "2023-01-01", auto.assign = FALSE)
    df <- data.frame(datos)
    df$date <- as.Date(rownames(df))
    col_name <- paste0(ticker, ".Close")
    df <- df %>% select(date, !!sym(col_name))
    colnames(df)[2] <- "Close"           #Se selecciona la columna de precios de cierre
    
    df <- df %>%
      mutate(log_precios = log(Close),
             Retornos = c(NA, diff(log_precios)),
             semana = floor_date(date, "week")) %>%
      group_by(semana) %>%
      summarise(
        retorno_promedio = mean(Retornos, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        ticker = ticker,
        retorno_simple = exp(retorno_promedio) - 1
      )                        #Se cálcula el retorno diario promedio semanal.
    
    df
  }, error = function(e) NULL)
}
get_datos_diarios <- function(ticker) {
  tryCatch({
    datos <- getSymbols(ticker, src = "yahoo", from = "2023-01-01", auto.assign = FALSE)
    df <- data.frame(datos)
    df$date <- as.Date(rownames(df))
    col_name <- paste0(ticker, ".Close")
    df <- df %>% select(date, !!sym(col_name))
    colnames(df)[2] <- "Close"
    
    df <- df %>%
      mutate(
        ticker = ticker,
        log_precios = log(Close),
        Retornos = c(NA, diff(log_precios)),
        semana = floor_date(date, "week")
      )
    df
  }, error = function(e) NULL)
}
# Guarda ranking por corrida
guardar_top10 <- function(top_df, pais, metric_col = NULL) {
  stopifnot(is.data.frame(top_df))
  
  # Validaciones mínimas
  req_cols <- c("semana","ticker")
  faltan <- setdiff(req_cols, names(top_df))
  if (length(faltan)) stop("Faltan columnas: ", paste(faltan, collapse=", "))
  
  # Elegir métrica si no se especifica
  if (is.null(metric_col)) {
    cand <- intersect(c("retorno_simple","retorno_promedio"), names(top_df))
    if (length(cand)) {
      metric_col <- cand[1]
    } else {
      num_cols <- names(top_df)[sapply(top_df, is.numeric)]
      num_cols <- setdiff(num_cols, c("rank"))
      if (!length(num_cols)) stop("No encontré columna numérica para rankear.")
      metric_col <- num_cols[1]
    }
  }
  if (!(metric_col %in% names(top_df))) {
    stop(sprintf("La métrica '%s' no está en el data frame. Columnas: %s",
                 metric_col, paste(names(top_df), collapse=", ")))
  }
  
  # FIX: timestamp consistente en texto (evita character vs datetime)
  ts_chr <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  
  out <- top_df %>%
    arrange(desc(.data[[metric_col]])) %>%
    mutate(
      rank         = row_number(),
      iter_time    = ts_chr,  # siempre character
      pais         = pais,
      metric_name  = metric_col,
      metric_value = .data[[metric_col]]
    ) %>%
    select(iter_time, pais, semana, ticker, metric_name, metric_value, rank) %>%
    mutate(semana = as.Date(semana))
  
  # Append respetando tipos
  if (file.exists(hist_path)) {
    old <- readr::read_csv(
      hist_path,
      show_col_types = FALSE,
      col_types = readr::cols(
        iter_time   = readr::col_character(),
        pais        = readr::col_character(),
        semana      = readr::col_date(),
        ticker      = readr::col_character(),
        metric_name = readr::col_character(),
        metric_value= readr::col_double(),
        rank        = readr::col_integer()
      )
    )
    readr::write_csv(dplyr::bind_rows(old, out), hist_path)
  } else {
    dir.create(dirname(hist_path), recursive = TRUE, showWarnings = FALSE)
    readr::write_csv(out, hist_path)
  }
  
  invisible(out)
}
# Listado de tickers
tickers <- read_xlsx("SPY.xlsx")
labels <- tickers$Ticker

#función aplicada para c/u de los tickets.
resultados <- map_dfr(labels, calcular_retornos_semanales) #En resultados se agrupan todos los cálculos hechos por cada uno de los simbolos.
ultimos <- resultados %>%
  group_by(ticker) %>%
  filter(semana == max(semana)) %>%
  ungroup()     #Se separan todos los datos solo considerando la ultima semana
#Listado de tickers chilenos
tickers_chilenos <- read_xlsx("CL_tickets.xlsx")
labels_chilenos <- tickers_chilenos$Tickets

#Aplicar la función a cada ticker chileno
resultados_chilenos <- map_dfr(labels_chilenos, calcular_retornos_semanales)
ultimos_chilenos <- resultados_chilenos %>%
  group_by(ticker) %>% 
  filter(semana == max(semana)) %>%
  ungroup()          #Replicamos el mismo proceso pero para la siguiente semana
#Se hace el ranking semanal. Así detectamos momentos en los stocks de los mercados.
TOP10_CL <- ultimos_chilenos %>% arrange(desc(retorno_promedio)) %>% slice_head(n= 10) #Se crea un ranking para acciones chilenas
TOP10_USA <- ultimos %>% arrange(desc(retorno_promedio)) %>% slice_head(n= 10)  #Se crea un ranking para acciones americanas.
#Se crea un gráfico de barras para EEUU
ggplot(TOP10_USA, aes(x = reorder(ticker, retorno_promedio), y = retorno_promedio)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() +
  labs(title = "Top 10 USA: Retorno Promedio", x = "Ticker", y = "Retorno (%)") +
  theme_minimal()
#Se crea un gráfico para Chile
ggplot(TOP10_USA, aes(x = reorder(ticker, retorno_promedio), y = retorno_promedio)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() +
  labs(title = "Top 10 Chile: Retorno Promedio", x = "Ticker", y = "Retorno (%)") +
  theme_minimal()
# Semana(completa)
hist_path <- here::here("data", "history", "rankings.csv")

ultima_semana_completa <- floor_date(Sys.Date() - 1, "week", week_start = 1)
guardar_top10(TOP10_USA, "USA",   metric_col = "retorno_promedio")
guardar_top10(TOP10_CL,  "Chile", metric_col = "retorno_promedio")

# Creamos la interfaz de usuario


ui <- fluidPage(
  titlePanel("Dashboard de Rendimiento Semanal de Acciones"),
  sidebarLayout(
    sidebarPanel(
      selectInput("pais", "Selecciona región:", choices = c("Chile", "USA")),
      checkboxInput("mostrar_todo", "Mostrar todas las acciones", value = FALSE)
    ),
    mainPanel(
      plotOutput("grafico_top"),
      tableOutput("tabla_top")
    )
  )
)

server <- function(input, output) {
  datos_seleccionados <- reactive({
    if (input$pais == "Chile") {
      if (input$mostrar_todo) {
        ultimos_chilenos
      } else {
        TOP10_CL
      }
    } else {
      if (input$mostrar_todo) {
        ultimos
      } else {
        TOP10_USA
      }
    }
  })
  
  output$grafico_top <- renderPlot({
    df <- datos_seleccionados()
    ggplot(df, aes(x = reorder(ticker, retorno_promedio), y = retorno_promedio, fill = ticker)) +
      geom_bar(stat = "identity") +
      coord_flip() +
      labs(x = "Ticker", y = "Retorno Promedio Semanal", title = paste("Top Acciones -", input$pais)) +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  output$tabla_top <- renderTable({
    datos_seleccionados() %>% select(ticker, semana, retorno_promedio, retorno_simple)
  })
}

shinyApp(ui, server)
# Guardar el entorno de trabajo
renv::snapshot()
