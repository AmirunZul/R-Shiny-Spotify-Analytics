# ==============================================================================
# Spotify Popularity Analysis - R Shiny Application
#
# Course: DATA VISUALIZATION & INTERACTIVE DESIGN (XBDS3014N)
# Assignment: 2
# Author: Gemini (for Student Name)
#
# This script creates an interactive Shiny dashboard to explore the relationship
# between a song's audio features and its popularity on Spotify.
# Version 2.4: Final CSS fix to ensure table text is always visible on dark themes.
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. SETUP: Load necessary libraries
# ------------------------------------------------------------------------------
# Make sure to install these packages before running:
# install.packages(c("shiny", "ggplot2", "dplyr", "plotly", "RColorBrewer", "shinythemes", "ggiraph", "shinyjs", "DT"))

library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)
library(RColorBrewer)
library(shinythemes)
library(ggiraph) # Used for interactive plots
library(shinyjs)   # Used for fade-in animation and other JS interactions
library(DT)        # Used for creating interactive tables

# ------------------------------------------------------------------------------
# 2. DATA PREPARATION: Load and clean the dataset
# ------------------------------------------------------------------------------
# Load the dataset from the CSV file. Ensure 'SpotifyFeatures.csv' is in the
# same directory as this app.R file.
tryCatch({
    spotify_data <- read.csv("SpotifyFeatures.csv", stringsAsFactors = FALSE)
}, error = function(e) {
    stop("Error: 'SpotifyFeatures.csv' not found. Please place it in the app directory.")
})


# --- Data Cleaning and Transformation ---
# The goal is to prepare the data for analysis and visualization.

# Select relevant columns and handle potential duplicates
spotify_data <- spotify_data %>%
    select(genre, artist_name, track_name, popularity, acousticness, danceability,
           duration_ms, energy, instrumentalness, liveness, loudness,
           speechiness, valence, tempo, mode, key) %>%
    distinct(track_name, artist_name, .keep_all = TRUE) # Remove duplicate tracks by the same artist

# Convert duration from milliseconds to minutes for better interpretability
spotify_data$duration_min <- spotify_data$duration_ms / 60000

# Identify numeric features for correlation and plotting
numeric_features <- c("popularity", "acousticness", "danceability", "duration_min",
                      "energy", "instrumentalness", "liveness", "loudness",
                      "speechiness", "valence", "tempo")

# Get top 15 genres by track count for cleaner visualizations
top_genres <- spotify_data %>%
    count(genre, sort = TRUE) %>%
    top_n(15) %>%
    pull(genre)

# Filter the main dataset to only include these top genres
spotify_filtered <- spotify_data %>%
    filter(genre %in% top_genres) %>%
    # Convert genre to a factor for consistent ordering in plots
    mutate(genre = factor(genre, levels = top_genres))


# ==============================================================================
# 3. USER INTERFACE (UI): Define the layout and appearance of the app
# ==============================================================================
# Design Rationale:
# - A fluidPage layout is used for a responsive design that adapts to different screen sizes.
# - The 'flatly' shinytheme provides a modern, clean, and minimalist aesthetic.
# - Custom CSS is added with high specificity to override theme issues and ensure visibility.
# - Tabsets organize the analysis into logical sections for a clear user journey.

ui <- fluidPage(
    theme = shinytheme("flatly"),
    useShinyjs(), # Initialize shinyjs to enable its features
    
    # --- Custom CSS for a more polished, professional look ---
    tags$head(
        tags$style(HTML("
            body { font-family: 'Helvetica Neue', Helvetica, Arial, sans-serif; }
            .shiny-output-error-validation { color: #d9534f; font-size: 16px; text-align: center; padding: 20px;}
            .well { background-color: #f8f9fa; border: 1px solid #dee2e6; }
            h2, h3 { color: #0275d8; font-weight: 300; }
            .nav-tabs>li>a { font-size: 16px; }

            /* CSS FIX: Make DT table visible on dark backgrounds */
            .dataTables_wrapper .dataTables_length, .dataTables_wrapper .dataTables_filter, .dataTables_wrapper .dataTables_info {
                color: #f0f0f0 !important; /* Light text for table info and labels */
            }
            
            .dataTables_wrapper .dataTables_filter input,
            .dataTables_wrapper .dataTables_length select,
            .dataTables_wrapper .form-control {
                background-color: #555 !important; /* Dark background for inputs */
                color: #fff !important;           /* Light text for inputs */
                border: 1px solid #888 !important;
            }

            .dataTable td {
                color: #f0f0f0 !important; /* Force light text color for table cells */
            }

            .dataTable thead th {
                background-color: #0275d8 !important; /* Prominent header */
                color: #ffffff !important;
            }
            
            .table-striped > tbody > tr:nth-of-type(odd) > * {
                background-color: #333 !important; /* Dark background for odd rows */
            }
            
            .table-hover > tbody > tr:hover > * {
              color: #fff !important;
              background-color: #0275d8 !important; /* Highlight on hover */
            }
        "))
    ),

    # --- Title Panel ---
    titlePanel(
      div(
        h2("Spotify Song Popularity: A Feature-Based Analysis"),
        h4("Exploring the Recipe for a Hit Song")
      )
    ),

    # --- Sidebar Layout ---
    sidebarLayout(
        # --- Sidebar Panel for User Inputs ---
        sidebarPanel(
            width = 3,
            h3("Filters & Controls"),
            
            selectInput("selected_genres",
                        "Select Genre(s):",
                        choices = top_genres,
                        selected = c("Pop", "Hip-Hop", "Rock"),
                        multiple = TRUE),
            
            sliderInput("popularity_range",
                        "Filter by Popularity Score:",
                        min = 0, max = 100,
                        value = c(0, 100)),
            
            hr(),
            
            h4("Scatter Plot Explorer"),
            selectInput("x_axis_var", "X-Axis Variable:",
                        choices = numeric_features, selected = "danceability"),
            
            selectInput("y_axis_var", "Y-Axis Variable:",
                        choices = numeric_features, selected = "popularity"),
            
            hr(),
            p("This dashboard analyzes a dataset of over 232,000 songs from Spotify.",
              style = "font-size: 12px; color: #6c757d;"),
            p("Use the controls to filter and explore the data.",
              style = "font-size: 12px; color: #6c757d;")
        ),

        # --- Main Panel for Displaying Outputs ---
        hidden(
            mainPanel(
                id = "main_content",
                width = 9,
                tabsetPanel(
                    type = "tabs",
                    
                    # --- Tab 1: Introduction ---
                    tabPanel("Introduction",
                        icon = icon("info-circle"),
                        h3("What Makes a Song a Hit?"),
                        p("This interactive application explores the fascinating question of what makes a song popular on Spotify. By analyzing the audio features of tracks, we can uncover trends that correlate with commercial success, measured by Spotify's 'popularity' score."),
                        br(),
                        h4("How to Use This Dashboard:"),
                        tags$ul(
                            tags$li("Use the filters on the left to explore the data."),
                            tags$li(strong("Genre Analysis Tab:"), "Compare popularity and audio features across genres."),
                            tags$li(strong("Feature Explorer Tab:"), "Investigate correlations between audio features.")
                        ),
                        hr(),
                        h3("Dataset Preview"),
                        p("Below is an interactive preview of the songs data. You can search, sort, and filter by column."),
                        DTOutput("data_preview_table")
                    ),
                    
                    # --- Tab 2: Genre Analysis ---
                    tabPanel("Genre Analysis",
                        icon = icon("music"),
                        h3("How Does Popularity Vary by Genre?"),
                        p("This section visualizes how popularity scores are distributed across the selected genres. The box plot shows the median, quartiles, and outliers for each genre, providing a clear comparison."),
                        plotlyOutput("popularity_by_genre_plot", height = "500px"),
                        hr(),
                        h3("Comparing Audio Feature Profiles"),
                        p("What makes a 'Pop' song sound different from a 'Rock' song? This plot shows the average value for key audio features across the selected genres, revealing the unique sonic 'fingerprint' of each."),
                        plotlyOutput("feature_comparison_plot", height = "500px")
                    ),
                    
                    # --- Tab 3: Feature Explorer ---
                    tabPanel("Feature Explorer",
                        icon = icon("chart-bar"),
                        h3("Correlation Between Audio Features"),
                        p("Which audio features are related to each other and to popularity? This correlation matrix provides a high-level overview. Darker blue indicates a strong positive correlation, while darker red indicates a strong negative correlation. Hover over a cell to see the exact correlation value."),
                        plotlyOutput("correlation_plot", height = "600px"),
                        hr(),
                        h3("Interactive Scatter Plot"),
                        p("Use the dropdowns on the left to select any two numeric variables and explore their relationship in detail. Does higher energy lead to higher popularity? Is there a link between danceability and valence (positiveness)? This tool allows you to investigate these questions yourself."),
                        girafeOutput("interactive_scatter_plot", height = "500px")
                    )
                )
            )
        )
    )
)

# ==============================================================================
# 4. SERVER LOGIC: Define how inputs are processed and outputs are generated
# ==============================================================================
server <- function(input, output) {

    # --- Reactive Data Filtering ---
    filtered_data <- reactive({
        req(input$selected_genres)
        spotify_filtered %>%
            filter(
                genre %in% input$selected_genres,
                popularity >= input$popularity_range[1],
                popularity <= input$popularity_range[2]
            )
    })
    
    # --- Show Main Content with Animation ---
    observe({
        if (!is.null(filtered_data()) && nrow(filtered_data()) > 0) {
            showElement("main_content", anim = TRUE, animType = "fade", time = 0.5)
        } else {
            hideElement("main_content")
        }
    })
    
    # --- Validation Message ---
    validation_message <- reactive({
      if(length(input$selected_genres) == 0){
        "Please select at least one genre to display the visualizations."
      } else {
        "No songs match the selected popularity range. Please adjust the filter."
      }
    })

    # --- Output for Tab 1: Data Preview Table ---
    output$data_preview_table <- renderDT({
        validate(need(nrow(filtered_data()) > 0, validation_message()))
        
        datatable(
            filtered_data()[, c("track_name", "artist_name", "genre", "popularity", "danceability", "energy", "valence")],
            options = list(
                pageLength = 10,
                autoWidth = TRUE,
                scrollX = TRUE
            ),
            rownames = FALSE,
            filter = 'top',
            class = 'cell-border stripe hover'
        )
    })

    # --- Output for Tab 2: Popularity by Genre Boxplot ---
    output$popularity_by_genre_plot <- renderPlotly({
        validate(need(nrow(filtered_data()) > 0, validation_message()))
        
        p <- ggplot(filtered_data(), aes(x = reorder(genre, popularity, median), y = popularity, fill = genre)) +
            geom_boxplot(alpha = 0.8, outlier.shape = NA) +
            geom_jitter(width = 0.2, alpha = 0.1, size = 1, color = "black") +
            scale_fill_viridis_d() +
            labs(title = "Popularity Score Distribution by Genre",
                 x = "Genre",
                 y = "Popularity Score") +
            theme_minimal(base_size = 14) +
            theme(legend.position = "none",
                  axis.text.x = element_text(angle = 45, hjust = 1),
                  plot.title = element_text(hjust = 0.5))
        
        ggplotly(p)
    })
    
    # --- Output for Tab 2: Feature Comparison Radar-style Plot ---
    output$feature_comparison_plot <- renderPlotly({
        validate(need(nrow(filtered_data()) > 0, validation_message()))
        
        features_to_compare <- c("danceability", "energy", "valence", "acousticness", "speechiness")
        
        genre_features <- filtered_data() %>%
            group_by(genre) %>%
            summarise(across(all_of(features_to_compare), mean, .names = "avg_{.col}")) %>%
            ungroup()
        
        p <- plot_ly(type = 'scatterpolar', mode = 'lines+markers', fill = 'toself')
        
        for (i in 1:nrow(genre_features)) {
            p <- p %>% add_trace(
                r = as.numeric(genre_features[i, -1]),
                theta = features_to_compare,
                name = genre_features$genre[i]
            )
        }
        
        p %>% layout(
            polar = list(radialaxis = list(visible = T, range = c(0, 1))),
            title = "Average Audio Feature Profile by Genre",
            showlegend = TRUE
        )
    })
    
    # --- Output for Tab 3: Correlation Matrix ---
    output$correlation_plot <- renderPlotly({
        validate(need(nrow(filtered_data()) > 0, validation_message()))
        
        cor_matrix <- cor(filtered_data()[, numeric_features], use = "pairwise.complete.obs")
        melted_cor <- reshape2::melt(cor_matrix)
        
        p <- ggplot(melted_cor, aes(x = Var1, y = Var2, fill = value,
                                    text = paste("Correlation:", round(value, 2)))) +
            geom_tile(color = "white") +
            scale_fill_gradient2(low = "#B22222", high = "#00008B", mid = "white",
                                 midpoint = 0, limit = c(-1, 1), name = "Correlation") +
            theme_minimal(base_size = 12) +
            theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
                  axis.title.x = element_blank(),
                  axis.title.y = element_blank(),
                  plot.title = element_text(hjust = 0.5)) +
            labs(title = "Correlation Matrix of Numeric Features")
        
        ggplotly(p, tooltip = "text")
    })
    
    # --- Output for Tab 3: Interactive Scatter Plot ---
    output$interactive_scatter_plot <- renderGirafe({
        validate(need(nrow(filtered_data()) > 0, validation_message()))
        
        scatter_data <- filtered_data() %>%
            mutate(tooltip = paste0("<b>Track:</b> ", track_name,
                                    "<br><b>Artist:</b> ", artist_name,
                                    "<br><b>Genre:</b> ", genre,
                                    "<br><b>", input$x_axis_var, ":</b> ", round(!!sym(input$x_axis_var), 2),
                                    "<br><b>", input$y_axis_var, ":</b> ", round(!!sym(input$y_axis_var), 2)))
        
        p <- ggplot(scatter_data, aes_string(x = input$x_axis_var, y = input$y_axis_var)) +
            geom_point_interactive(aes(color = genre, tooltip = tooltip, data_id = track_name), alpha = 0.6, size = 3) +
            geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed", size = 0.5) +
            scale_color_viridis_d() +
            labs(
                title = paste("Relationship between", tools::toTitleCase(input$x_axis_var), "and", tools::toTitleCase(input$y_axis_var)),
                x = tools::toTitleCase(gsub("_", " ", input$x_axis_var)),
                y = tools::toTitleCase(gsub("_", " ", input$y_axis_var)),
                color = "Genre"
            ) +
            theme_minimal(base_size = 14) +
            theme(plot.title = element_text(hjust = 0.5),
                  legend.position = "bottom")

        girafe(ggobj = p,
               options = list(
                   opts_tooltip(css = "background-color:white;color:black;padding:5px;border-radius:5px;"),
                   opts_hover(css = "fill:red;stroke:black;cursor:pointer;"),
                   opts_selection(type = "multiple", css = "fill:red;stroke:black;")
               ))
    })
}

# ==============================================================================
# 5. RUN THE APPLICATION
# ==============================================================================
shinyApp(ui = ui, server = server)
