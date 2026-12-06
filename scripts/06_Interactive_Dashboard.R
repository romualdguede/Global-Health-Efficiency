# ==============================================================================
# Project: Global Health Efficiency
# Script: 06_Interactive_Dashboard.R
# Objective: Shiny App for Results Exploration & Optional LR Test Summary Export
# ==============================================================================

library(shiny)
library(tidyverse)
library(plotly)
library(DT)
library(factoextra)
library(shinythemes)

# 1. DATA LOADING (PORTABLE PATH) ----------------------------------------------
get_project_root <- function() {
  if (requireNamespace("here", quietly = TRUE)) {
    root_try <- tryCatch(here::here(), error = function(e) NULL)
    if (!is.null(root_try) && dir.exists(file.path(root_try, "scripts"))) {
      return(normalizePath(root_try, winslash = "/", mustWork = FALSE))
    }
  }
  wd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (dir.exists(file.path(wd, "scripts"))) {
    return(wd)
  }
  if (basename(wd) == "scripts" && dir.exists(dirname(wd))) {
    return(normalizePath(dirname(wd), winslash = "/", mustWork = FALSE))
  }
  return(wd)
}

base_path <- get_project_root()
csv_path  <- file.path(base_path, "data/processed/ml_feature_matrix.csv")
out_path  <- file.path(base_path, "outputs")

if (!file.exists(csv_path)) {
  stop(paste0("Check path: ", csv_path))
}

df <- read_csv(csv_path, show_col_types = FALSE)

# Export propre de la statistique LR et de la p-value (si sfa_cd et sfa_tl existent)
if (exists("sfa_cd") && exists("sfa_tl") && !is.null(sfa_cd) && !is.null(sfa_tl)) {
  lr_out <- tryCatch({
    lr_raw <- frontier::lrtest(sfa_cd, sfa_tl)
    tibble(
      chi2_stat = as.numeric(lr_raw[2, "Chisq"]),
      df        = as.numeric(lr_raw[2, "Df"]),
      p_value   = as.numeric(lr_raw[2, "Pr(>Chisq)"])
    )
  }, error = function(e) NULL)
  
  if (!is.null(lr_out) && exists("out_path")) {
    dir.create(out_path, recursive = TRUE, showWarnings = FALSE)
    write_csv(lr_out, file.path(out_path, "sfa_lrtest_summary.csv"))
  }
}

# Determine Target Variable
target_var <- if ("dea_score" %in% names(df)) "dea_score" else "life_exp"

# Prepare clustering data (Numeric only, exclude time for cross-sectional view)
df_cluster_clean <- df %>%
  select(where(is.numeric)) %>%
  drop_na()

# 2. UI ------------------------------------------------------------------------
ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("Global Health Efficiency Dashboard 📊"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("Interactive exploration of efficiency trajectories and ML clusters."),
      
      selectInput("country", "Select Country (ISO3):",
                  choices = sort(unique(df$iso3)), selected = "CAN"),
      
      hr(),
      
      sliderInput("k_clusters", "K-Means Clusters:",
                  min = 2, max = 6, value = 4),
      
      actionButton("update", "Run Cluster Analysis", icon = icon("play"),
                   class = "btn-success"),
      
      br(), br(),
      helpText("Project: Global Health Efficiency - 2026")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Efficiency Trends",
                 plotlyOutput("time_plot"),
                 plotlyOutput("dist_plot")),
        
        tabPanel("Cluster Analysis",
                 plotlyOutput("cluster_plot")),
        
        tabPanel("Data Explorer",
                 DTOutput("raw_data"))
      )
    )
  )
)

# 3. SERVER --------------------------------------------------------------------
server <- function(input, output, session) {
  
  # --- TRENDS ---
  output$time_plot <- renderPlotly({
    req(input$country)
    
    p <- df %>%
      dplyr::filter(iso3 == input$country) %>%
      ggplot(aes(x = year, y = .data[[target_var]])) +
      geom_line(color = "#2c3e50", linewidth = 1) +
      geom_point(color = "#e74c3c", size = 2) +
      theme_minimal() +
      labs(title = paste("Efficiency Trajectory:", input$country),
           y = "Efficiency Score", x = "Year")
    
    ggplotly(p)
  })
  
  output$dist_plot <- renderPlotly({
    p <- ggplot(df, aes(x = .data[[target_var]])) +
      geom_density(fill = "#3498db", alpha = 0.5) +
      theme_minimal() +
      labs(title = "Global Efficiency Distribution",
           x = "Score", y = "Density")
    
    ggplotly(p)
  })
  
  # --- CLUSTERING ---
  output$cluster_plot <- renderPlotly({
    # CRITICAL: req() prevents the 'sample.int' error on startup
    req(input$k_clusters)
    
    # Wait for action button to avoid lag
    input$update
    
    isolate({
      # Scale data excluding the year column
      data_for_km <- df_cluster_clean %>% select(-any_of("year"))
      scaled_data <- scale(data_for_km)
      
      set.seed(2026)
      km_res <- kmeans(scaled_data, centers = as.numeric(input$k_clusters), nstart = 25)
      
      p <- fviz_cluster(km_res, data = scaled_data,
                        geom = "point",
                        ellipse.type = "t", # 95% confidence ellipse
                        palette = "Set2",
                        main = paste("Clustering Results (k =", input$k_clusters, ")")) +
        theme_minimal()
      
      ggplotly(p)
    })
  })
  
  # --- DATA TABLE ---
  output$raw_data <- renderDT({
    datatable(df, options = list(pageLength = 10, scrollX = TRUE),
              rownames = FALSE, filter = 'top')
  })
}

# 4. RUN -----------------------------------------------------------------------
shinyApp(ui = ui, server = server)