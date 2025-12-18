# ---------------------------------------------------------
# Netflix Data Analysis Project - SHINY WEB APP (Full Extended Version)
# ---------------------------------------------------------
# This is the full Shiny app including:
# - mock dataset (portable tribble)
# - data cleaning & feature engineering
# - a Netflix-style UI theme
# - multiple analysis tabs (releases, genres, IMDB, runtime)
# - an improved recommendation engine
#
# Notes:
# - Column names use IMDB_Score (no spaces) to avoid tribble parsing issues.
# - To run with your real CSV, replace the tribble with read_csv("path/to/NetflixOriginals.csv")
# ---------------------------------------------------------

library(shiny)
library(tidyverse)
library(lubridate)
library(showtext)   # optional: for custom fonts
library(scales)     # for nicer axis formatting (optional)

# Enable showtext if available (call the function)
showtext_auto()

# Try to register a Google font (Bebas Neue) if available/possible
# If not available the code will continue with fallback fonts
safe_font_add <- function(name, family = name) {
  tryCatch({
    font_add_google(name, family)
  }, error = function(e) {
    # silent fallback
    message("Could not add Google font: ", name)
  })
}
safe_font_add("Bebas Neue", "Bebas Neue")

# Choose base font
base_font <- "sans"
if ("Bebas Neue" %in% font_families()) {
  base_font <- "Bebas Neue"
}

# ---------------------------------------------------------
# Mock Dataset (tribble) - corrected (IMDB_Score column no space)
# ---------------------------------------------------------
netflix <- tibble::tribble(
  ~Title, ~Genre, ~Premiere, ~Runtime, ~IMDB_Score, ~Language,
  "The Crown (S1)",     "Drama",        "11/4/2016",   100, 8.7, "English",
  "Extraction",         "Action",       "4/24/2020",   113, 6.7, "English",
  "Bird Box",           "Thriller",     "12/21/2018",   96, 6.6, "English",
  "Roma",               "Drama",        "12/14/2018",  135, 7.7, "Spanish",
  "Klaus",              "Animation",    "11/15/2019",   96, 8.2, "English",
  "The Irishman",       "Crime",        "11/27/2019",  209, 7.8, "English",
  "Marriage Story",     "Drama",        "11/6/2019",   137, 7.9, "English",
  "Tiger King",         "Documentary",  "3/20/2020",    45, 7.5, "English",
  "Squid Game (S1)",    "Thriller",     "9/17/2021",    60, 9.3, "Korean",
  "Dark (S3)",          "Sci-fi",       "6/27/2020",    55, 9.1, "German",
  "Da 5 Bloods",        "War",          "6/12/2020",   154, 7.2, "English",
  "Enola Holmes",       "Mystery",      "9/23/2020",   123, 6.6, "English",
  "Mank",               "Drama",        "12/4/2020",   131, 7.6, "English",
  "Trial of Chicago 7", "Drama",        "10/16/2020",  129, 7.8, "English",
  "Arcane (S1)",        "Animation",    "11/6/2021",    40, 9.5, "English",
  "The Social Dilemma", "Documentary",  "9/9/2020",     94, 7.1, "English",
  "Okja",               "Adventure",    "6/28/2017",   120, 7.3, "Korean",
  "To All the Boys",    "Romance",      "8/17/2018",   101, 7.1, "English",
  "The Platform",       "Horror",       "11/8/2019",    94, 7.0, "Spanish",
  "El Camino",          "Crime",        "10/11/2019",  122, 7.3, "English",
  "Uncut Gems",         "Thriller",     "12/12/2019",  135, 7.4, "English",
  "Beasts of No Nation", "Drama",       "10/16/2015",  137, 7.7, "English",
  "Ok Computer (S1)",   "Drama",        "7/1/2022",     50, 8.0, "English",
  "The Haunting (S1)",  "Horror",       "10/12/2018",   60, 6.5, "English",
  "Love, Death & Robots", "Animation",   "3/15/2019",    30, 8.7, "English"
)

# ---------------------------------------------------------
# Data Cleaning & Feature Engineering
# ---------------------------------------------------------
netflix <- netflix %>%
  mutate(
    # Convert Premiere to date (mdy). Use lubridate::mdy safely with potential NA
    Released = mdy(Premiere),
    # If conversion failed, try dmy (robustness)
    Released = if_else(is.na(Released), dmy(Premiere), Released)
  ) %>%
  mutate(
    Year = year(Released),
    Month = month(Released, label = TRUE, abbr = FALSE),
    Date = day(Released),
    Day = wday(Released, label = TRUE, abbr = FALSE)
  )

# Ensure a few columns are of correct types
netflix <- netflix %>%
  mutate(
    Genre = as.factor(Genre),
    Language = as.factor(Language),
    IMDB_Score = as.numeric(IMDB_Score),
    Runtime = as.numeric(Runtime)
  )

# ---------------------------------------------------------
# Netflix-style Theme for ggplot
# ---------------------------------------------------------
netflix_theme <- function() {
  theme_minimal(base_family = base_font) +
    theme(
      plot.background = element_rect(fill = "#141414", color = NA),
      panel.background = element_rect(fill = "#141414", color = NA),
      panel.grid = element_line(color = "#2b2b2b"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      text = element_text(color = "#F5F5F5", family = base_font),
      plot.title = element_text(family = base_font, size = 20, color = "#E50914", hjust = 0.5),
      plot.subtitle = element_text(family = base_font, size = 12, color = "#F5F5F5", hjust = 0.5),
      axis.text = element_text(color = "#F5F5F5"),
      axis.title = element_text(color = "#F5F5F5"),
      legend.position = "none"
    )
}

# ---------------------------------------------------------
# UI
# ---------------------------------------------------------
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      /* Page & font */
      body { background-color: #141414; color: #F5F5F5; font-family: 'sans'; }
      /* Navbar */
      .navbar { background-color: #000000; border-color: #E50914; }
      .navbar-default .navbar-brand { color: #E50914 !important; font-family: 'Bebas Neue', sans-serif; font-size: 30px; }
      .navbar-default .navbar-nav > .active > a,
      .navbar-default .navbar-nav > li > a:hover { background-color: #E50914 !important; color: #F5F5F5 !important; }
      .navbar-default .navbar-nav > li > a { color: #F5F5F5 !important; }
      /* Table styling */
      .table { color: #F5F5F5; background-color: #2d2d2d; }
      .table thead th { border-bottom: 2px solid #E50914; color: #F5F5F5; }
      /* Small helper */
      .small-muted { color: #aeb2b6; font-size: 12px; }
    "))
  ),
  
  navbarPage(
    title = div("Netflix Originals Analysis", style = "font-weight:700;"),
    id = "main_navbar",
    collapsible = TRUE,
    
    # Tab 1 - Releases Over Time
    tabPanel("Releases Over Time",
             sidebarLayout(
               sidebarPanel(
                 h4(HTML("<span style='color:#E50914;'>Global Filters</span>")),
                 sliderInput("min_imdb", "Minimum IMDB Score:",
                             min = floor(min(netflix$IMDB_Score, na.rm = TRUE)),
                             max = ceiling(max(netflix$IMDB_Score, na.rm = TRUE)),
                             value = floor(min(netflix$IMDB_Score, na.rm = TRUE)),
                             step = 0.1),
                 selectInput("selected_languages", "Filter by Language:",
                             choices = levels(netflix$Language),
                             selected = levels(netflix$Language),
                             multiple = TRUE),
                 br(),
                 helpText("Filters apply globally across tabs.")
               ),
               mainPanel(
                 fluidRow(
                   column(6, plotOutput("plot_year", height = 400)),
                   column(6, plotOutput("plot_month", height = 400))
                 ),
                 fluidRow(
                   column(6, plotOutput("plot_day", height = 400)),
                   column(6, plotOutput("plot_date", height = 400))
                 )
               )
             )
    ), # end tabPanel
    
    # Tab 2 - Genres & Languages
    tabPanel("Genres & Languages",
             fluidRow(
               column(6, plotOutput("plot_genre", height = 520)),
               column(6, plotOutput("plot_language", height = 520))
             )
    ),
    
    # Tab 3 - IMDB Score Analysis
    tabPanel("IMDB Score Analysis",
             fluidRow(
               column(12, plotOutput("plot_imdb_dist", height = 300))
             ),
             fluidRow(
               column(6, plotOutput("plot_highest_rated", height = 420)),
               column(6, plotOutput("plot_lowest_rated", height = 420))
             )
    ),
    
    # Tab 4 - Runtime & Relationships
    tabPanel("Runtime & Relationship",
             fluidRow(
               column(12, plotOutput("plot_runtime_dist", height = 300))
             ),
             fluidRow(
               column(6, plotOutput("plot_longest", height = 420)),
               column(6, plotOutput("plot_shortest", height = 420))
             ),
             fluidRow(
               column(12, plotOutput("plot_runtime_imdb", height = 420))
             )
    ),
    
    # Tab 5 - Recommendation Engine
    tabPanel("Recommendation Engine",
             sidebarLayout(
               sidebarPanel(
                 selectizeInput("movie_selection", "1. Select Movies You've Watched:",
                                choices = netflix$Title,
                                multiple = TRUE,
                                options = list(placeholder = 'Start typing movie titles...')),
                 hr(),
                 h4(HTML("<span style='color:#E50914;'>2. Your Preference Summary</span>")),
                 div(id = "recommendation_summary", class = "small-muted"),
                 br(),
                 actionButton("clear_selection", "Clear Selection", icon = icon("eraser"))
               ),
               mainPanel(
                 h3("Top 3 Recommendations Per Genre"),
                 p("Recommendations show top unwatched titles by IMDB score (subject to global filters)."),
                 br(),
                 tableOutput("recommendation_table")
               )
             )
    ) # end recommendation tab
    
  ) # end navbarPage
) # end fluidPage

# ---------------------------------------------------------
# SERVER
# ---------------------------------------------------------
server <- function(input, output, session) {
  
  # Clear selection button
  observeEvent(input$clear_selection, {
    updateSelectizeInput(session, "movie_selection", selected = character(0))
  })
  
  # Reactive filtered dataset (global filters)
  filtered_netflix <- reactive({
    req(input$min_imdb, input$selected_languages)
    netflix %>%
      filter(IMDB_Score >= input$min_imdb) %>%
      filter(Language %in% input$selected_languages)
  })
  
  # Reactive for user's selected movies (subset of filtered)
  selected_data <- reactive({
    # return empty tibble if nothing selected
    if (is.null(input$movie_selection) || length(input$movie_selection) == 0) {
      return(netflix[0, ])
    }
    filtered_netflix() %>% filter(Title %in% input$movie_selection)
  })
  
  # Recommendation Summary (HTML)
  output$recommendation_summary <- renderUI({
    data <- selected_data()
    if (nrow(data) == 0) {
      HTML("<p>Select movies you've watched to see a quick preference summary here.</p>")
    } else {
      top_genres <- data %>%
        group_by(Genre) %>%
        summarise(Count = n()) %>%
        arrange(desc(Count)) %>%
        head(3) %>%
        pull(Genre)
      
      avg_score <- round(mean(data$IMDB_Score, na.rm = TRUE), 1)
      avg_runtime <- round(mean(data$Runtime, na.rm = TRUE), 0)
      
      HTML(paste0(
        "<p><strong>Total Selected:</strong> ", nrow(data), "</p>",
        "<p><strong>Top Genres:</strong> ", paste(top_genres, collapse = ", "), "</p>",
        "<p><strong>Avg. IMDB Score:</strong> ", avg_score, "</p>",
        "<p><strong>Avg. Runtime (min):</strong> ", avg_runtime, "</p>"
      ))
    }
  })
  
  # Recommendation table (top 3 per genre, unwatched within current filtered data)
  output$recommendation_table <- renderTable({
    watched_titles <- input$movie_selection
    data_to_use <- filtered_netflix()
    
    # If no movies selected: show global top 3 per genre using current filters
    if (is.null(watched_titles) || length(watched_titles) == 0) {
      recs <- data_to_use %>%
        group_by(Genre) %>%
        slice_max(IMDB_Score, n = 3, with_ties = FALSE) %>%
        select(Genre, Title, IMDB_Score, Runtime, Language) %>%
        arrange(Genre, desc(IMDB_Score))
      
      if (nrow(recs) == 0) {
        return(data.frame(Genre = "N/A", Title = "No movies match the current filters."))
      }
      return(recs %>% rename("IMDB Score" = IMDB_Score))
    }
    
    # If the user has selected movies, recommend unwatched top 3 per genre
    unwatched <- data_to_use %>% filter(!(Title %in% watched_titles))
    
    recs <- unwatched %>%
      group_by(Genre) %>%
      slice_max(IMDB_Score, n = 3, with_ties = FALSE) %>%
      select(Genre, Title, IMDB_Score, Runtime, Language) %>%
      arrange(Genre, desc(IMDB_Score))
    
    if (nrow(recs) == 0) {
      return(data.frame(Genre = "N/A", Title = "You have watched all movies matching the current filters."))
    }
    
    recs %>% rename("IMDB Score" = IMDB_Score)
  }, digits = 1)
  
  # -----------------------
  # Plotting (use filtered_netflix())
  # -----------------------
  
  # 1. Movies Released Each Year
  output$plot_year <- renderPlot({
    data <- filtered_netflix()
    n <- data %>% filter(!is.na(Year)) %>% group_by(Year) %>% summarise(total = n(), .groups = "drop")
    if (nrow(n) == 0) {
      ggplot() + theme_void() + labs(title = "No data for selected filters")
    } else {
      ggplot(n, aes(x = Year, y = total)) +
        geom_col(aes(fill = factor(ifelse(total == max(total), "Max", "Other"))), width = 0.7) +
        scale_x_continuous(breaks = n$Year) +
        labs(title = "Netflix Movies Released Each Year (Filtered)") +
        scale_fill_manual(values = c("Max" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    }
  }, bg = "#141414")
  
  # 2. Movies Released Each Month
  output$plot_month <- renderPlot({
    data <- filtered_netflix()
    n1 <- data %>% filter(!is.na(Month)) %>% group_by(Month) %>% summarise(total = n(), .groups = "drop")
    if (nrow(n1) == 0) {
      ggplot() + theme_void() + labs(title = "No data for selected filters")
    } else {
      ggplot(n1, aes(x = Month, y = total)) +
        geom_col(aes(fill = factor(ifelse(total == max(total), "Max", "Other"))), width = 0.7) +
        labs(title = "Netflix Movies Released Each Month (Filtered)") +
        scale_fill_manual(values = c("Max" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    }
  }, bg = "#141414")
  
  # 3. Movies Released by Day of Week
  output$plot_day <- renderPlot({
    data <- filtered_netflix()
    n3 <- data %>% filter(!is.na(Day)) %>% group_by(Day) %>% summarise(total = n(), .groups = "drop")
    if (nrow(n3) == 0) {
      ggplot() + theme_void() + labs(title = "No data for selected filters")
    } else {
      ggplot(n3, aes(x = Day, y = total)) +
        geom_col(aes(fill = factor(ifelse(total == max(total), "Max", "Other"))), width = 0.7) +
        labs(title = "Netflix Movies Released by Day (Filtered)") +
        scale_fill_manual(values = c("Max" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme() +
        theme(axis.text.x = element_text(angle = 25, hjust = 1))
    }
  }, bg = "#141414")
  
  # 4. Movies Released by Date (day of month)
  output$plot_date <- renderPlot({
    data <- filtered_netflix()
    n2 <- data %>% filter(!is.na(Date)) %>% group_by(Date) %>% summarise(total = n(), .groups = "drop")
    if (nrow(n2) == 0) {
      ggplot() + theme_void() + labs(title = "No data for selected filters")
    } else {
      ggplot(n2, aes(x = Date, y = total)) +
        geom_col(aes(fill = factor(ifelse(total == max(total), "Max", "Other"))), width = 0.7) +
        labs(title = "Netflix Movies Released by Date of Month (Filtered)") +
        scale_fill_manual(values = c("Max" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme()
    }
  }, bg = "#141414")
  
  # 5. Top 5 Genres
  output$plot_genre <- renderPlot({
    data <- filtered_netflix()
    n4 <- data %>% group_by(Genre) %>% summarise(Movies = n(), .groups = "drop") %>% arrange(desc(Movies)) %>% head(5)
    if (nrow(n4) == 0) {
      ggplot() + theme_void() + labs(title = "No genre data for selected filters")
    } else {
      ggplot(n4, aes(x = reorder(Genre, -Movies), y = Movies)) +
        geom_col(aes(fill = factor(ifelse(Movies == max(Movies), "Max", "Other"))), width = 0.7) +
        labs(title = "Most Popular Genres (Top 5, Filtered)") +
        scale_fill_manual(values = c("Max" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme()
    }
  }, bg = "#141414")
  
  # 6. Top 5 Languages
  output$plot_language <- renderPlot({
    data <- filtered_netflix()
    n5 <- data %>% group_by(Language) %>% summarise(Movies = n(), .groups = "drop") %>% arrange(desc(Movies)) %>% head(5)
    if (nrow(n5) == 0) {
      ggplot() + theme_void() + labs(title = "No language data for selected filters")
    } else {
      ggplot(n5, aes(x = reorder(Language, -Movies), y = Movies)) +
        geom_col(aes(fill = factor(ifelse(Movies == max(Movies), "Max", "Other"))), width = 0.7) +
        labs(title = "Most Popular Languages (Top 5, Filtered)") +
        scale_fill_manual(values = c("Max" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme()
    }
  }, bg = "#141414")
  
  # 7. IMDB Score Distribution
  output$plot_imdb_dist <- renderPlot({
    data <- filtered_netflix()
    if (nrow(data) == 0) {
      ggplot() + theme_void() + labs(title = "No data for selected filters")
    } else {
      ggplot(data, aes(x = IMDB_Score)) +
        geom_dotplot(binwidth = 0.2, fill = "#2d2d2d", color = "#e9ecef") +
        labs(title = "IMDB Score Distribution (Filtered)") +
        netflix_theme()
    }
  }, bg = "#141414")
  
  # 8. Highest Rated Movies (Top 5)
  output$plot_highest_rated <- renderPlot({
    data <- filtered_netflix()
    n7 <- data %>% arrange(desc(IMDB_Score)) %>% head(5)
    if (nrow(n7) == 0) {
      ggplot() + theme_void() + labs(title = "No ratings for selected filters")
    } else {
      ggplot(n7, aes(x = reorder(Title, IMDB_Score), y = IMDB_Score)) +
        geom_col(aes(fill = factor(ifelse(IMDB_Score == max(IMDB_Score), "Max", "Other"))), width = 0.7) +
        coord_flip() +
        labs(title = "Highest Rated Titles (Top 5, Filtered)") +
        scale_fill_manual(values = c("Max" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme() +
        theme(axis.text.y = element_text(size = 12))
    }
  }, bg = "#141414")
  
  # 9. Lowest Rated Movies (Bottom 5)
  output$plot_lowest_rated <- renderPlot({
    data <- filtered_netflix()
    n8 <- data %>% arrange(IMDB_Score) %>% head(5)
    if (nrow(n8) == 0) {
      ggplot() + theme_void() + labs(title = "No ratings for selected filters")
    } else {
      ggplot(n8, aes(x = reorder(Title, -IMDB_Score), y = IMDB_Score)) +
        geom_col(aes(fill = factor(ifelse(IMDB_Score == min(IMDB_Score), "Min", "Other"))), width = 0.7) +
        coord_flip() +
        labs(title = "Lowest Rated Titles (Bottom 5, Filtered)") +
        scale_fill_manual(values = c("Min" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme() +
        theme(axis.text.y = element_text(size = 12))
    }
  }, bg = "#141414")
  
  # 10. Movie Runtime Distribution
  output$plot_runtime_dist <- renderPlot({
    data <- filtered_netflix()
    if (nrow(data) == 0) {
      ggplot() + theme_void() + labs(title = "No runtime data for selected filters")
    } else {
      ggplot(data, aes(x = Runtime)) +
        geom_dotplot(binwidth = 5, fill = "#2d2d2d", color = "#e9ecef") +
        labs(title = "Runtime Distribution (Minutes, Filtered)") +
        netflix_theme()
    }
  }, bg = "#141414")
  
  # 11. Longest Movies (Top 5)
  output$plot_longest <- renderPlot({
    data <- filtered_netflix()
    n10 <- data %>% arrange(desc(Runtime)) %>% head(5)
    if (nrow(n10) == 0) {
      ggplot() + theme_void() + labs(title = "No runtime data for selected filters")
    } else {
      ggplot(n10, aes(x = reorder(Title, Runtime), y = Runtime)) +
        geom_col(aes(fill = factor(ifelse(Runtime == max(Runtime, na.rm = TRUE), "Max", "Other"))), width = 0.7) +
        coord_flip() +
        labs(title = "Longest Titles (Top 5, Filtered)") +
        scale_fill_manual(values = c("Max" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme() +
        theme(axis.text.y = element_text(size = 12))
    }
  }, bg = "#141414")
  
  # 12. Shortest Movies (Bottom 5)
  output$plot_shortest <- renderPlot({
    data <- filtered_netflix()
    n11 <- data %>% arrange(Runtime) %>% head(5)
    if (nrow(n11) == 0) {
      ggplot() + theme_void() + labs(title = "No runtime data for selected filters")
    } else {
      ggplot(n11, aes(x = reorder(Title, -Runtime), y = Runtime)) +
        geom_col(aes(fill = factor(ifelse(Runtime == min(Runtime, na.rm = TRUE), "Min", "Other"))), width = 0.7) +
        coord_flip() +
        labs(title = "Shortest Titles (Bottom 5, Filtered)") +
        scale_fill_manual(values = c("Min" = "#E50914", "Other" = "#2d2d2d")) +
        netflix_theme() +
        theme(axis.text.y = element_text(size = 12))
    }
  }, bg = "#141414")
  
  # 13. Runtime vs IMDB Score (scatter + linear fit)
  output$plot_runtime_imdb <- renderPlot({
    data <- filtered_netflix()
    if (nrow(data) < 2) {
      ggplot() + theme_void() + labs(title = "Not enough data for correlation")
    } else {
      ggplot(data, aes(x = IMDB_Score, y = Runtime)) +
        geom_point(alpha = 0.9, color = "#E50914", size = 3) +
        geom_smooth(method = "lm", se = FALSE, color = "#F5F5F5") +
        labs(title = "Runtime vs IMDB Score (Filtered)", subtitle = "Points = titles; trend line = linear fit") +
        netflix_theme()
    }
  }, bg = "#141414")
  
} # end server

# ---------------------------------------------------------
# Run the Shiny App
# ---------------------------------------------------------
shinyApp(ui = ui, server = server)