library(readr)
library(shiny)
library(httr)
library(lubridate)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(scales)

# --- Funció per descarregar dades històriques ---

#get_historical_data <- function(lat, lon) {
#   url <- paste0("https://archive-api.open-meteo.com/v1/archive?",
#                 "latitude=", lat,
#                 "&longitude=", lon,
#                 "&start_date=2015-01-01&end_date=2024-12-31",
#                 "&hourly=temperature_2m",
#                 "&timezone=Europe%2FBerlin")
#   res <- GET(url)
#   data <- fromJSON(rawToChar(res$content))
#   df <- data.frame(
#     datetime_raw = data$hourly$time,
#     temp = data$hourly$temperature_2m
#   ) %>%
#     mutate(
#       datetime = as.POSIXct(datetime_raw, format = "%Y-%m-%dT%H:%M", tz = "Europe/Berlin"),
#       hour = as.integer(format(datetime, "%H")),
#       date = as.Date(datetime),
#       mm_dd = format(date, "%m-%d"),
#       year = format(date, "%Y")
#     )
#   return(df)
# }

# modificar server
# server <- function(input, output) {
#   hist_data <- reactiveVal(NULL)
#   
#   observeEvent(input$calcula, {
#     if (is.null(hist_data())) {
#       hist_data(get_historical_data(lat, lon))
#     }
#     
#     df <- hist_data()

# Carrega dades csv

data <- readr::read_csv(("input/SORhorari_MT_TX_TN_GN_PP.csv")) %>%
    mutate(datetime = TIMESTAMP,
           hour = as.integer(format(datetime, "%H")),
           date = as.Date(datetime),
           mm_dd = format(date, "%m-%d"),
           year = format(date, "%Y")) %>%
  arrange(datetime)
  
  last_datetime <- max(data$datetime, na.rm = TRUE)
  last_date <- as.Date(last_datetime)
  last_hour <- as.integer(format(last_datetime, "%H"))
  
make_calendar <- function(df, year_sel, upto_hour = 23) {
    df2 <- data %>%
      mutate(month = as.integer(format(datetime, "%m")),
             day   = as.integer(format(datetime, "%d")))
    
    # Mitjana diària del YEAR seleccionat (fins a l’hora indicada)
    daily_thisyear <- df2 %>%
      filter(year == as.character(year_sel), hour <= upto_hour) %>%
      group_by(date, month, day) %>%
      summarise(temp_mean = mean(T1min_Avg, na.rm = TRUE), .groups = "drop")
    
    # Històric per comparar (altres anys), mateixa combinació mes-dia
    hist_comp <- df2 %>%
      filter(year != as.character(year_sel), hour <= upto_hour) %>%
      group_by(year, month, day) %>%
      summarise(temp_mean = mean(T1min_Avg, na.rm = TRUE), .groups = "drop")
    
    # Percentil per a cada dia del YEAR sel. vs distribució històrica del mateix mes-dia
    percentiles <- daily_thisyear %>%
      rowwise() %>%
      mutate(pct = {
        v <- hist_comp$temp_mean[hist_comp$month == month & hist_comp$day == day]
        if (length(v) >= 3 && is.finite(temp_mean)) ecdf(v)(temp_mean) * 100 else NA_real_
      }) %>%
      ungroup() %>%
      select(month, day, pct)
    
    # Graella completa (1..12 x 1..31) i marquem dies vàlids segons el mes
    grid <- expand.grid(month = 1:12, day = 1:31) %>%
      mutate(valid = day <= days_in_month(ymd(sprintf("%04d-%02d-01", year_sel, month))),
             month_lab = factor(month.abb[month], levels = month.abb))
    
    grid %>% left_join(percentiles, by = c("month","day"))
  }
  

# Coordenades SORTENY
lat <- 42.6117
lon <- 1.5710

# --- UI ---
ui <- fluidPage(
  titlePanel("Temperatura a Sorteny: selecció de data i hora"),
  sidebarLayout(
    sidebarPanel(
      dateInput("selected_date", "Selecciona la data:", value = last_date),
      sliderInput("selected_hour", "Selecciona l'hora:", min = 0, max = 23, value = last_hour),
      actionButton("calcula", "🔁 Calcula"),
      helpText("Carregant des de: csv")
    ),
    mainPanel(
      h4(textOutput("temp_actual")),
      h4(textOutput("percentil_text")),
      h4(textOutput("interpretacio_text")),
      tags$br(),
      h5(textOutput("max_temp_text")),
      h5(textOutput("min_temp_text")),
      tags$br(),
      plotOutput("grafic_temporal", height = "400px", width = "100%"),
      tags$br(),
      plotOutput("grafic_percentils", height = "400px", width = "100%"),
      tags$br(),
      plotOutput("grafic_calendari",  height = "650px", width = "100%")
      )
    )
  )

# --- SERVER ---
server <- function(input, output) {
  hist_data <- reactiveVal(data)
  
  observeEvent(input$calcula, {
    
    df <- hist_data()
    
    # Inputs de l'usuari
    consulta_data <- input$selected_date
    consulta_hora <- input$selected_hour
    consulta_mmdd <- format(consulta_data, "%m-%d")
    
    # Temperatura a la data i hora seleccionada
    valor_actual <- df %>%
      filter(date == consulta_data, hour == consulta_hora) %>%
      pull(T1min_Avg)
    
    # Temperatures històriques (excloent mateix any)
    temps_hist <- df %>%
      filter(mm_dd == consulta_mmdd,
             hour == consulta_hora,
             year != format(consulta_data, "%Y")) %>%
      pull(T1min_Avg)
    
    percentil <- ecdf(temps_hist)(valor_actual) * 100
    
    interpretacio <- case_when(
      percentil >= 90 ~ "🔥 Fa molta més calor del normal!",
      percentil >= 70 ~ "☀️ Fa més calor del que és habitual.",
      percentil >= 40 ~ "🌤️ Temperatura normal.",
      percentil >= 10 ~ "❄️ Fa més fred del que és habitual.",
      TRUE ~ "🥶 Fa molt més fred del normal!"
    )
    
    # Màxima i mínima del dia fins a l’hora seleccionada
    temps_fins_hora <- df %>%
      filter(date == consulta_data, hour <= consulta_hora)
    
    max_temp <- max(temps_fins_hora$T1min_Max, na.rm = TRUE)
    min_temp <- min(temps_fins_hora$T1min_Min, na.rm = TRUE)
    
    # ----------- GRÀFIC DE PERCENTILS -----------
    p5 <- round(quantile(temps_hist, 0.05), digits = 1)
    p50 <- round(quantile(temps_hist, 0.50), digits = 1)
    p95 <- round(quantile(temps_hist, 0.95), digits = 1)
    
    dens <- density(temps_hist)
    df_dens <- data.frame(x = dens$x, y = dens$y) %>%
      mutate(
        zona = case_when(
          x <= p5 ~ "5%",
          x <= p50 ~ "5–50%",
          x <= p95 ~ "50–95%",
          TRUE ~ "95%"
        )
      )
    
    library(scales)
    
    output$grafic_temporal <- renderPlot({
      df_dia <- df %>%
        mutate(mm_dd = format(date, "%m-%d")) %>%
        filter(mm_dd == consulta_mmdd) %>%
        group_by(year) %>%
        summarise(temp_mitjana = mean(T1min_Avg, na.rm = TRUE)) %>%
        mutate(year = as.integer(year))
      
      p5  <- round(quantile(df_dia$temp_mitjana, 0.05), digits = 1)
      p95 <- round(quantile(df_dia$temp_mitjana, 0.95), digits = 1)
      any_actual   <- max(df_dia$year)
      valor_actual <- df_dia %>% filter(year == any_actual) %>% pull(temp_mitjana)
      
      ggplot(df_dia, aes(x = year, y = temp_mitjana)) +
        geom_point(aes(color = temp_mitjana), size = 2) +
        scale_color_gradient2(low = "#2171b5", mid = "white", high = "#cb181d",
                              midpoint = mean(df_dia$temp_mitjana)) +
        # Tendència
        geom_smooth(method = "lm", se = FALSE, color = "#cb181d", linetype = "dashed", size = 0.8) +
        
        # Percentils
        geom_hline(yintercept = c(p5, p95), linetype = "dashed", color = "gray40") +
        annotate("text", x = min(df_dia$year), y = p5,  hjust = 0,
                 label = paste0("Percentil 5: ", round(p5, 1), "°C"), vjust = -1, size = 3) +
        annotate("text", x = min(df_dia$year), y = p95, hjust = 0,
                 label = paste0("Percentil 95: ", round(p95, 1), "°C"), vjust = -1, size = 3) +
        
        # Valor destacat
        geom_point(data = df_dia %>% filter(year == any_actual),
                   aes(x = year, y = temp_mitjana),
                   shape = 21, fill = "gray40", color = "black", size = 4, stroke = 1) +
        annotate("text", x = any_actual, y = valor_actual,
                 label = paste0("Temp mitjana\n", round(valor_actual, 1), "°C"), vjust = -1, hjust = 0, size = 3) +
        scale_x_continuous(
          breaks = pretty_breaks(n = 8),
          labels = label_number(accuracy = 1)
        ) +
        labs(title = paste0("Evolució històrica per al ", consulta_data, " a les ", consulta_hora, ":00"),
             x = "Any", y = "Temperatura mitjana (°C)") +
        theme_minimal()
    })
    
    output$grafic_percentils <- renderPlot({
      ggplot(df_dens, aes(x = x, y = y)) +
        geom_area(data = subset(df_dens, zona == "5%"), fill = "#2171b5", alpha = 0.6) +
        geom_area(data = subset(df_dens, zona == "5–50%"), fill = "#9ecae1", alpha = 0.6) +
        geom_area(data = subset(df_dens, zona == "50–95%"), fill = "#fcae91", alpha = 0.6) +
        geom_area(data = subset(df_dens, zona == "95%"), fill = "#cb181d", alpha = 0.6) +
        
        geom_vline(xintercept = c(p5, p50, p95), linetype = "dashed", color = "gray30") +
        geom_vline(xintercept = valor_actual, color = "black", size = 1) +
        annotate("text", x = valor_actual - 0.1, y = mean(df_dens$y),
                 label = paste0(consulta_data, " ", consulta_hora, "h", ": ", round(valor_actual, 1), "°C"), vjust = 0, angle = 90) +
        
        # Etiquetes P5, P50 i P95
        annotate("text", x = p5, y = mean(df_dens$y),
                 label = paste0("Percentil 5: ", p5), angle = 90, vjust = -0.4, size = 3.5) +
        annotate("text", x = p50, y = mean(df_dens$y),
                 label = paste0("Percentil 50: ", p50), angle = 90, vjust = -0.4, size = 3.5) +
        annotate("text", x = p95, y = mean(df_dens$y),
                 label = paste0("Percentil 95: ", p95), angle = 90, vjust = -0.4, size = 3.5) +
        
        
        labs(title = paste0("Distribució històrica per al ", consulta_data, " a les ", consulta_hora, ":00"),
             x = "Temperatura mitjana (°C)", y = NULL) +
        theme_minimal() +
        theme(axis.text.y = element_blank(),
              axis.ticks.y = element_blank())
    })
    
    # Any a visualitzar al calendari (agafem el de la data seleccionada)
    year_sel <- as.integer(format(consulta_data, "%Y"))
    
    # Construïm dades del calendari (percentils fins a l’hora seleccionada)
    cal <- make_calendar(df, year_sel = year_sel, upto_hour = consulta_hora)
    
    output$grafic_calendari <- renderPlot({
      # paleta blau-neutre-vermell tipus percentils
      pal <- c("#2166ac", "#67a9cf", "#f7f7f7", "#f4a582", "#b2182b")
      
      ggplot(cal %>% filter(valid), aes(x = day, y = month_lab, fill = pct)) +
        geom_tile(color = "white", size = 0.35, width = 0.95, height = 0.95) +
        # números dins la casella (si vols, comenta-ho per un look més net)
        geom_text(aes(label = ifelse(!is.na(pct), round(pct), "")), size = 3) +
        scale_y_discrete(limits = rev) +
        scale_fill_gradientn(
          colours = pal,
          values  = rescale(c(0, 20, 50, 80, 100)),
          limits  = c(0, 100),
          na.value = "#e6e6e6",
          name = "Percentil"
        ) +
        scale_x_continuous(breaks = c(1:31, 1), limits = c(0.5, 31.5), position = "top") +
        labs(
          title = paste0("Percentils diaris per a ", year_sel),
          subtitle = "Cada casella: percentil de la mitjana diària vs mateix mes-dia d'altres anys (colors: blau=fred, vermell=calor)",
          x = NULL, y = NULL
        ) +
        theme_minimal(base_size = 12) +
        theme(
          panel.grid = element_blank(),
          legend.position = "right",
          plot.title = element_text(face = "bold")
        )
    })
    
    # ------------ TEXTOS DE SORTIDA ------------
    output$temp_actual <- renderText({
      paste0("📌 Temperatura a les ", consulta_hora, "h del ", consulta_data, ": ", round(valor_actual, 1), " °C")
    })
    output$percentil_text <- renderText({
      paste0("📊 Percentil: ", round(percentil, 1), "%")
    })
    output$interpretacio_text <- renderText({
      paste0("💬 Interpretació: ", interpretacio)
    })
    output$max_temp_text <- renderText({
      paste0("🌡️ Màxima fins a les ", consulta_hora, "h: ", round(max_temp, 1), " °C")
    })
    output$min_temp_text <- renderText({
      paste0("❄️ Mínima fins a les ", consulta_hora, "h: ", round(min_temp, 1), " °C")
    })
  })
}

shinyApp(ui, server)

