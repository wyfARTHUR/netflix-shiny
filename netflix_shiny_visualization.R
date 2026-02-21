library(shiny)
library(tidyverse)
library(ggplot2)
library(shinythemes)

netflix <- readr::read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2021/2021-04-20/netflix_titles.csv",
  show_col_types = FALSE
) %>%
  mutate(
    year_added = as.integer(str_extract(date_added, "\\d{4}")),
    genre      = str_trim(str_extract(listed_in, "^[^,]+")),
    duration_n = as.integer(str_extract(duration, "\\d+"))
  ) %>%
  filter(!is.na(type), !is.na(release_year))

top_genres  <- netflix %>% count(genre, sort = TRUE) %>% slice_head(n = 12) %>% pull(genre)
top_ratings <- netflix %>% count(rating, sort = TRUE) %>% slice_head(n = 8) %>% pull(rating)

ui <- fluidPage(
  theme = shinytheme("darkly"),
  titlePanel("Netflix Content Explorer"),

  sidebarLayout(
    sidebarPanel(
      # Dynamic query 1: content type
      radioButtons("type", "Content Type:",
                   choices = c("All", "Movie", "TV Show"), selected = "All", inline = TRUE),

      # Dynamic query 2: release year range
      sliderInput("years", "Release Year Range:",
                  min = 1980, max = 2021, value = c(2000, 2021), sep = ""),

      # Dynamic query 3: genre
      selectInput("genre", "Genre:",
                  choices = c("All", top_genres), selected = "All"),

      # Dynamic query 4: rating
      selectInput("rating", "Content Rating:",
                  choices = c("All", top_ratings), selected = "All"),

      hr(),
      textOutput("n_titles")
    ),

    mainPanel(
      tabsetPanel(
        tabPanel("Titles Added Per Year", br(), plotOutput("plot_timeline")),
        tabPanel("Top Genres",            br(), plotOutput("plot_genre")),
        tabPanel("Movie Duration",        br(), plotOutput("plot_duration"))
      )
    )
  )
)

server <- function(input, output) {

  # Central reactive: all filters applied once
  filtered <- reactive({
    d <- netflix %>%
      filter(release_year >= input$years[1], release_year <= input$years[2])
    if (input$type   != "All") d <- d %>% filter(type   == input$type)
    if (input$genre  != "All") d <- d %>% filter(genre  == input$genre)
    if (input$rating != "All") d <- d %>% filter(rating == input$rating)
    d
  })

  output$n_titles <- renderText({
    paste("Titles selected:", nrow(filtered()))
  })

  # Plot 1: titles added per year, stacked by type
  output$plot_timeline <- renderPlot({
    filtered() %>%
      filter(!is.na(year_added)) %>%
      count(year_added, type) %>%
      ggplot(aes(x = year_added, y = n, fill = type)) +
      geom_col() +
      scale_fill_manual(values = c("Movie" = "#e50914", "TV Show" = "#831010")) +
      labs(title = "Number of Titles Added to Netflix Each Year",
           x = "Year Added", y = "Count", fill = NULL) +
      theme_minimal()
  })

  # Plot 2: top genres bar chart
  output$plot_genre <- renderPlot({
    filtered() %>%
      filter(!is.na(genre)) %>%
      count(genre, sort = TRUE) %>%
      slice_head(n = 10) %>%
      mutate(genre = fct_reorder(genre, n)) %>%
      ggplot(aes(x = n, y = genre, fill = type_label)) +
      geom_col(fill = "#e50914") +
      labs(title = "Top 10 Genres in Selection",
           x = "Number of Titles", y = NULL) +
      theme_minimal()
  })

  # Plot 3: movie duration histogram
  output$plot_duration <- renderPlot({
    d <- filtered() %>% filter(type == "Movie", !is.na(duration_n))
    med <- median(d$duration_n, na.rm = TRUE)
    ggplot(d, aes(x = duration_n)) +
      geom_histogram(fill = "#e50914", color = "white", bins = 40) +
      geom_vline(xintercept = med, linetype = "dashed", color = "black") +
      annotate("text", x = med + 2, y = Inf, vjust = 2, hjust = 0,
               label = paste0("Median: ", med, " min")) +
      labs(title = "Movie Runtime Distribution (minutes)",
           x = "Duration (min)", y = "Count") +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
