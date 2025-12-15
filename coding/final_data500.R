# app.R
library(shiny)
library(dplyr)
library(ggplot2)
library(readr)
library(lubridate)
library(scales)
library(DT)

# define data
all_books_final <- read_csv("/Users/malenamalka/Documents/Data_500/Data/final_data_gr2025.csv")

# basic cleaning so filters + time plot work
all_books_final <- all_books_final %>%
  mutate(
    genre = ifelse(is.na(genre) | trimws(genre) == "", "Unknown", genre),
    avg_rating = suppressWarnings(as.numeric(avg_rating)),
    Rank = suppressWarnings(as.integer(Rank)),
    currently_reading = suppressWarnings(as.integer(currently_reading)),
    want_to_read = suppressWarnings(as.integer(want_to_read)),
    publication_date = suppressWarnings(mdy(publication_date)),
    published = format(publication_date, "%m/%d/%Y")
  )

# currently reading & want to read filter set up
cr_rng <- range(all_books_final$currently_reading, na.rm = TRUE)
wtr_rng <- range(all_books_final$want_to_read, na.rm = TRUE)
rank_rng <- range(all_books_final$Rank, na.rm = TRUE)
five_rng <- range(all_books_final$five_star, na.rm = TRUE)

# start ui
ui <- navbarPage(
  "Goodreads 'Best of 2025' Dashboard",
  tabPanel(
    "Narrative",
    fluidPage(
      h2("Goodreads 'Best of 2025' — Dashboard Narrative"),
      p("This dashboard explores Goodreads 'Best of 2025' books. It helps readers understand trends and explore the Goodreads 2025 ranking list. Most importantly, it is a dashboard showing authors what features are common among top-ranked books."),
      tags$hr(),
      
      h4("Dataset"),
      tags$ul(
        tags$li("Each row of this dataset represents a book included in Goodreads' 'Best of 2025' List."),
        tags$li("Some key variables include book genre, rank, average rating of the book by users of Goodreads, number of five star ratings, page count, and popularity measures (want_to_read / currently_reading)."),
        tags$li("The dates present are the publication dates for the books.")
      ),
      
      h4("How to use the dashboard"),
      tags$ul(
        tags$li("This Dashboard contains three pages: an overview page, a genre analysis page and a ranking analysis page."),
        tags$li("Each page contains different sets of filters. With the Genre filter, choose one specific Genre or keep 'All' to compare book performance across genres"),
        tags$li("Use the popularity sliders (Currently Reading / Want to Read) to focus on more/less popular books."),
        tags$li("In the Ranking Analysis page, use Top N and the Five-star filter to study what books had the highest reader approval.")
      ),
      
      tags$hr(),
      
      fluidRow(
        column(
          width = 6,
          h4("Key insights (high level)"),
          tags$ul(
            tags$li("Most books were published towards the beginning of the year, with a strong decline starting toward the Summer months."),
            tags$li("Top ranked books were mostly ficticious genres (Like Romance, Fantasy & Fiction"),
            tags$li("Page number was around 400 pages, but it varies by genre.")
          )
        ),
        column(
          width = 6,
          h4("At-a-glance: Top genres by # of books"),
          plotOutput("narrative_top_genres", height = 300),
          helpText("This is a quick snapshot of which genres show up most often in the dataset.")
        )
      )
    )
  ),
  
  tabPanel(
    "Overview",
    fluidPage(
      
      # filters
      fluidRow(
        column(
          width = 4,
          selectInput(
            "genre_filter", "Genre",
            choices = c("All", sort(unique(all_books_final$genre))),
            selected = "All"
          )
        ),
        column(
          width = 4,
          sliderInput(
            "cr_filter",
            "Currently reading (min → max)",
            min = cr_rng[1], max = cr_rng[2],
            value = cr_rng, step = 1,
            sep = ","
          )
        ),
        column(
          width = 4,
          sliderInput(
            "wtr_filter",
            "Want to read (min → max)",
            min = wtr_rng[1], max = wtr_rng[2],
            value = wtr_rng, step = 1,
            sep = ","
          )
        )
      ),
      
      hr(),
      
      # graph row 1
      fluidRow(
        column(
          6,
          h4("Books published per month"),
          plotOutput("pubs_by_month", click = "pubs_click", height = 280),
          helpText("Click a point to see books for that month below.")
        ),
        column(
          6,
          h4("Top 10 genres by number of books"),
          plotOutput("top_genres", height = 280)
        )
      ),
      
      # graph row 2
      fluidRow(
        column(
          6,
          h4("Top 5 genres by average rating (distribution)"),
          plotOutput("avg_rating_by_genre", height = 300)
        ),
        column(
          6,
          h4("Authors that published the most books"),
          plotOutput("top_authors", height = 300)
        )
      ),
      
      
      # interactive table
      fluidRow(
        column(
          12,
          h4("Books for the month you clicked"),
          tableOutput("clicked_books")
        )
      )
    )
  ),
  tabPanel(
    "Genre Analysis",
    fluidPage(
      
      # filters
      fluidRow(
        column(
          width = 4,
          selectInput(
            "genre_filter_g", "Genre",
            choices = c("All", sort(unique(all_books_final$genre))),
            selected = "All"
          )
        ),
        column(
          width = 4,
          sliderInput(
            "cr_filter_g",
            "Currently reading (min → max)",
            min = cr_rng[1], max = cr_rng[2],
            value = cr_rng, step = 1,
            sep = ","
          )
        ),
        column(
          width = 4,
          sliderInput(
            "wtr_filter_g",
            "Want to read (min → max)",
            min = wtr_rng[1], max = wtr_rng[2],
            value = wtr_rng, step = 1,
            sep = ","
          )
        )
      ),
      
      hr(),
      
      # graph row 1
      fluidRow(
        column(
          6,
          h4("Star rating distribution (counts by 1–5 stars)"),
          plotOutput("star_dist", height = 320)
        ),
        column(
          6,
          h4("Distribution of number of pages"),
          plotOutput("pages_hist", height = 320)
        )
      ),
      # graph row 2
      fluidRow(
        column(
          4,
          h4("Rating vs Popularity"),
          plotOutput("rating_vs_popularity", height = 300)
        ),
        column(
          4,
          h4("Top Books by Five-Star Ratings"),
          plotOutput("top_books_genre", height = 300)
        ),
        column(
          4,
          h4("Rating Distribution"),
          plotOutput("rating_density_genre", height = 300)
        )
      ),
      
    )
  ),
  tabPanel(
    "Ranking Analysis",
    fluidPage(
      
      # filters
      fluidRow(
        column(
          width = 3,
          selectInput(
            "genre_filter_r", "Genre",
            choices = c("All", sort(unique(all_books_final$genre))),
            selected = "All"
          )
        ),
        column(
          width = 3,
          sliderInput(
            "cr_filter_r",
            "Currently reading (min → max)",
            min = cr_rng[1], max = cr_rng[2],
            value = cr_rng, step = 1,
            sep = ","
          )
        ),
        column(
          width = 3,
          sliderInput(
            "rank_topn_r",
            "Top N Rank (Rank ≤ N)",
            min = rank_rng[1], max = rank_rng[2],
            value = rank_rng[2], step = 1,
            sep = ","
          )
        ),
        column(
          width = 3,
          sliderInput(
            "five_filter_r",
            "Five-star ratings (min → max)",
            min = five_rng[1], max = five_rng[2],
            value = five_rng, step = 1,
            sep = ","
          )
        )
      )
      ,
      fluidRow(
        column(
          width = 6,
          downloadButton("download_rank_csv", "Download filtered Ranking data (CSV)")
        ),
        column(
          width = 6,
          downloadButton("download_clicked_genre_csv", "Download clicked genre table (CSV)")
        )
      ),
      hr(),
      
      # graph row 1
      fluidRow(
        column(
          6,
          h4("Genres most common in the Top N"),
          plotOutput("rank_genre_top", click = "rank_genre_click", height = 320),
          helpText("Click a bar to see books for that genre below.")
        ),
        column(
          6,
          h4("Page counts in the Top N"),
          plotOutput("rank_pages_dist", height = 320)
        )
      ),
      fluidRow(
        column(
          6,
          h4("Books in the clicked genre (within Top N)"),
          tableOutput("rank_genre_clicked_table")
        ),
        column(
          6,
          h4("Rank vs Five-Star Ratings"),
          plotOutput("rank_vs_five_star", height = 340)
        )
      )
      
      
    
    )
  ),
  
)


server <- function(input, output, session) {
  
  # filtered data Overview
  filtered_data <- reactive({
    df <- all_books_final
    
    # genre filter
    if (!is.null(input$genre_filter) && input$genre_filter != "All") {
      df <- df %>% filter(genre == input$genre_filter)
    }
    
    # numeric sliders
    df <- df %>%
      filter(
        is.na(currently_reading) | between(currently_reading, input$cr_filter[1], input$cr_filter[2]),
        is.na(want_to_read) | between(want_to_read, input$wtr_filter[1], input$wtr_filter[2])
      )
    
    df
  })
  
  # filtered data Genre Analysis
  filtered_data_g <- reactive({
    df <- all_books_final
    
    if (!is.null(input$genre_filter_g) && input$genre_filter_g != "All") {
      df <- df %>% filter(genre == input$genre_filter_g)
    }
    
    df <- df %>%
      filter(
        is.na(currently_reading) | between(currently_reading, input$cr_filter_g[1], input$cr_filter_g[2]),
        is.na(want_to_read) | between(want_to_read, input$wtr_filter_g[1], input$wtr_filter_g[2])
      )
    
    df
  })
  
  # filtered data Ranking Analysis
  filtered_data_r <- reactive({
    df <- all_books_final
    
    # genre filter
    if (!is.null(input$genre_filter_r) && input$genre_filter_r != "All") {
      df <- df %>% filter(genre == input$genre_filter_r)
    }
    
    # currently reading slider
    df <- df %>%
      filter(
        is.na(currently_reading) | between(currently_reading, input$cr_filter_r[1], input$cr_filter_r[2])
      )
    
    # top N rank filter (Rank <= N)
    df <- df %>%
      filter(is.na(Rank) | Rank <= input$rank_topn_r)
    
    # five-star slider
    df <- df %>%
      filter(
        is.na(five_star) | between(five_star, input$five_filter_r[1], input$five_filter_r[2])
      )
    
    df
  })
  #Narrative
  output$narrative_top_genres <- renderPlot({
    df <- all_books_final %>%
      count(genre, name = "n") %>%
      arrange(desc(n)) %>%
      slice_head(n = 8)
    
    validate(need(nrow(df) > 0, "No data available."))
    
    ggplot(df, aes(x = reorder(genre, n), y = n)) +
      geom_col(fill = "#6A51A3", width = 0.8) +
      coord_flip() +
      scale_y_continuous(labels = scales::comma) +
      labs(x = NULL, y = "Number of books") +
      theme_minimal()
  }, res = 96)
  
  #Plots - Overview
  # Purple line plot: books published each month
  output$pubs_by_month <- renderPlot({
    df <- filtered_data() %>%
      filter(!is.na(publication_date)) %>%
      mutate(month = floor_date(publication_date, "month")) %>%
      count(month, name = "n") %>%
      arrange(month)
    
    validate(need(nrow(df) > 0, "No valid publication dates after filtering."))
    
    ggplot(df, aes(x = month, y = n)) +
      geom_line(color = "purple", linewidth = 1) +
      geom_point(color = "purple", size = 2) +
      scale_x_date(date_labels = "%b %Y") +
      scale_y_continuous(labels = comma) +
      labs(x = "Month", y = "Books published") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  }, res = 96)
 
  
  # Click table: books for the month you clicked
  output$clicked_books <- renderTable({
    req(input$pubs_click)
    
    plot_df <- filtered_data() %>%
      filter(!is.na(publication_date)) %>%
      mutate(month = floor_date(publication_date, "month"))
    
    month_counts <- plot_df %>%
      count(month, name = "n") %>%
      arrange(month)
    
    clicked <- nearPoints(month_counts, input$pubs_click, threshold = 10)
    
    validate(need(nrow(clicked) > 0, "Click closer to a point on the line."))
    
    chosen_month <- clicked$month[1]
    
    plot_df %>%
      filter(month == chosen_month) %>%
      select(Title, Author, genre, published, currently_reading, want_to_read) %>%
      head(15)
  })
  
   # Bar plot: top 10 genres by number of books
  output$top_genres <- renderPlot({
    df <- filtered_data() %>%
      count(genre, name = "n") %>%
      arrange(desc(n)) %>%
      slice_head(n = 10)
    
    validate(need(nrow(df) > 0, "No data after filtering."))
    
    ggplot(df, aes(x = reorder(genre, n), y = n, fill = genre)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_y_continuous(labels = comma) +
      scale_fill_manual(
        values = c(
          "#5E3C99", "#6A51A3", "#807DBA", "#9E9AC8",
          "#BCBDDC", "#DADAEB", "#756BB1",
          "#9C9EDE", "#B2ABD2", "#54278F"
        )
      ) +
      labs(x = NULL, y = "Number of books") +
      theme_minimal()
  }, res = 96)
  
  # Boxplot: top 5 genres by avg rating
  output$avg_rating_by_genre <- renderPlot({
    base <- filtered_data() %>%
      filter(!is.na(avg_rating), !is.na(genre), trimws(genre) != "")
    
    validate(need(nrow(base) > 0, "No ratings available after filtering."))
    
    # If user selected a specific genre in the Overview filter, show that genre only
    if (!is.null(input$genre_filter) && input$genre_filter != "All") {
      df <- base %>%
        filter(genre == input$genre_filter)
      
      validate(need(nrow(df) > 0, "No ratings for the selected genre after filtering."))
      
      ggplot(df, aes(x = genre, y = avg_rating)) +
        geom_boxplot(fill = "#6A51A3", width = 0.5, outlier.alpha = 0.3) +
        scale_y_continuous(limits = c(3, 5)) +
        labs(x = NULL, y = "Average rating (3–5)") +
        theme_minimal()
      
    } else {
      
      # Otherwise: compute top 5 genres by mean rating (require at least 3 books)
      top5 <- base %>%
        group_by(genre) %>%
        summarise(
          mean_rating = mean(avg_rating, na.rm = TRUE),
          n = n(),
          .groups = "drop"
        ) %>%
        filter(n >= 3) %>%
        arrange(desc(mean_rating)) %>%
        slice_head(n = 5)
      
      validate(need(nrow(top5) > 0, "Not enough data to compute top 5 genres."))
      
      df <- base %>%
        filter(genre %in% top5$genre) %>%
        mutate(
          genre = factor(genre, levels = top5$genre[order(-top5$mean_rating)])
        )
      
      ggplot(df, aes(x = genre, y = avg_rating, fill = genre)) +
        geom_boxplot(width = 0.6, outlier.alpha = 0.3, show.legend = FALSE) +
        scale_y_continuous(limits = c(3, 5)) +
        scale_fill_manual(values = c("#5E3C99", "#6A51A3", "#807DBA", "#9E9AC8", "#BCBDDC")) +
        labs(x = NULL, y = "Average rating (3–5)") +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 20, hjust = 1))
    }
  }, res = 96)
  

    # Authors with most books barplot
  output$top_authors <- renderPlot({
    df <- filtered_data() %>%
      filter(!is.na(Author), trimws(Author) != "") %>%
      count(Author, name = "n") %>%
      arrange(desc(n)) %>%
      slice_head(n = 10)
    
    validate(need(nrow(df) > 0, "No author data available after filtering."))
    
    ggplot(df, aes(x = reorder(Author, n), y = n, fill = Author)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_y_continuous(labels = scales::comma) +
      scale_fill_manual(values = c(
        "#5E3C99", "#6A51A3", "#807DBA", "#9E9AC8", "#BCBDDC",
        "#DADAEB", "#BDBDDC", "#9E9AC8", "#807DBA", "#6A51A3"
      )) +
      labs(x = NULL, y = "Number of books") +
      theme_minimal()
  }, res = 96)
  
  # Plots - Genre Analysis
  # columns: star distributions
  output$star_dist <- renderPlot({
    df <- filtered_data_g()
    
    star_counts <- tibble::tibble(
      stars = c("1★", "2★", "3★", "4★", "5★"),
      n = c(
        sum(df$one_star,   na.rm = TRUE),
        sum(df$two_star,   na.rm = TRUE),
        sum(df$three_star, na.rm = TRUE),
        sum(df$four_star,  na.rm = TRUE),
        sum(df$five_star,  na.rm = TRUE)
      )
    )
    
    validate(need(sum(star_counts$n, na.rm = TRUE) > 0, "No star rating counts available after filtering."))
    
    ggplot(star_counts, aes(x = stars, y = n, fill = stars)) +
      geom_col(width = 0.75, show.legend = FALSE) +
      scale_y_continuous(labels = scales::comma) +
      scale_fill_manual(values = c("#F7CAD0", "#F4A6B8", "#F284B6", "#E75480", "#C2185B")) +
      labs(x = NULL, y = "Number of ratings") +
      theme_minimal()
  }, res = 96)

  # Histogram: page count distribution

  output$pages_hist <- renderPlot({
    df <- filtered_data_g() %>%
      filter(!is.na(num_pages), num_pages > 0)
    
    validate(need(nrow(df) > 0, "No page count data available after filtering."))
    
    ggplot(df, aes(x = num_pages)) +
      geom_histogram(
        bins = 30,
        fill = "#F284B6",
        color = "white",
        alpha = 0.9
      ) +
      scale_x_continuous(labels = scales::comma) +
      labs(
        x = "Number of pages",
        y = "Number of books"
      ) +
      theme_minimal()
  }, res = 96)
  
  # Scatterplot:  rating vs hype (WTR)
  output$rating_vs_popularity <- renderPlot({
    
    df <- filtered_data_g() %>%
      filter(
        !is.na(avg_rating),
        !is.na(want_to_read)
      )
    
    validate(
      need(nrow(df) > 0, "No data available for this genre and filter combination.")
    )
    
    ggplot(
      df,
      aes(
        x = avg_rating,
        y = want_to_read
      )
    ) +
      geom_point(
        color = "#D01C8B",   
        alpha = 0.6
      ) +
      scale_y_continuous(labels = comma) +
      labs(
        x = "Average Rating",
        y = "Want to Read",
        caption = "Each point represents a book"
      ) +
      theme_minimal() +
      theme(
        panel.grid.minor = element_blank()
      )
  }, res = 96)
  

  # Barplot: top 6 by amount of 5 star ratings
  output$top_books_genre <- renderPlot({
    
    df <- filtered_data_g() %>%
      filter(!is.na(five_star), five_star > 0) %>%
      arrange(desc(five_star)) %>%
      slice_head(n = 6)
    
    validate(need(nrow(df) > 0, "No five-star data available after filtering."))
    
    ggplot(df, aes(x = reorder(Title, five_star), y = five_star)) +
      geom_col(fill = "#E75480", width = 0.75) +
      coord_flip() +
      scale_y_continuous(labels = scales::comma) +
      labs(x = NULL, y = "Five-star ratings") +
      theme_minimal() +
      theme(
        axis.text.y = element_text(size = 9)
      )
    
  }, res = 96)
  
  # Density: average rating
  output$rating_density_genre <- renderPlot({
    
    df <- filtered_data_g() %>%
      filter(!is.na(avg_rating), avg_rating >= 2.5)
    
    validate(
      need(nrow(df) > 1, "Not enough rating data for this genre/filter combination.")
    )
    
    ggplot(df, aes(x = avg_rating)) +
      geom_density(
        fill = "#F284B6",     
        color = "#C2185B",    
        alpha = 0.6,
        linewidth = 1
      ) +
      scale_x_continuous(
        limits = c(2.5, 5),
        breaks = seq(2.5, 5, 0.5)
      ) +
      labs(
        x = "Average rating",
        y = "Density"
      ) +
      theme_minimal() +
      theme(panel.grid.minor = element_blank())
  }, res = 96)
  
  #Plots - Ranking Analysis
  #Genre distribution in top N
  rank_genre_counts <- reactive({
    filtered_data_r() %>%
      filter(!is.na(genre), trimws(genre) != "") %>%
      count(genre, name = "n") %>%
      arrange(desc(n)) %>%
      slice_head(n = 10)
  })
  
  
  output$rank_genre_top <- renderPlot({
    gc <- rank_genre_counts() %>%
      mutate(genre_f = reorder(genre, n))   # same ordering as the plot
    
    validate(need(nrow(gc) > 0, "No data available for this filter combination."))
    
    ggplot(gc, aes(x = genre_f, y = n, fill = genre)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_y_continuous(labels = scales::comma) +
      scale_fill_manual(values = c(
        "#67000D", "#A50F15", "#CB181D", "#EF3B2C", "#FB6A4A",
        "#FC9272", "#FCBBA1", "#FEE0D2", "#FCAE91", "#99000D"
      )) +
      labs(x = NULL, y = "Number of books in Top N") +
      theme_minimal()
  }, res = 96)
  #clicked table
  output$rank_genre_clicked_table <- renderTable({
    req(input$rank_genre_click)
    
    gc <- rank_genre_counts() %>%
      mutate(genre_f = reorder(genre, n))
    
    validate(need(nrow(gc) > 0, "No genre data to click."))
    
    # With coord_flip(), click$y corresponds to the bar "row" (1..nlevels)
    idx <- round(input$rank_genre_click$y)
    
    lvl <- levels(gc$genre_f)
    
    validate(need(!is.na(idx) && idx >= 1 && idx <= length(lvl), "Click directly on a bar."))
    
    chosen_genre <- lvl[idx]
    
    filtered_data_r() %>%
      filter(genre == chosen_genre, !is.na(Rank)) %>%
      arrange(Rank) %>%
      transmute(
        Rank,
        Title,
        Author,
        genre,
        published,
        five_star
      ) %>%
      head(25)
  })
  
  
  #page count dist in top N
  output$rank_pages_dist <- renderPlot({
    df <- filtered_data_r() %>%
      filter(!is.na(num_pages), num_pages > 0)
    
    validate(need(nrow(df) > 0, "No page count data available for this filter combination."))
    
    ggplot(df, aes(x = num_pages)) +
      geom_histogram(
        bins = 30,
        fill = "#CB181D",
        color = "white",
        alpha = 0.85
      ) +
      scale_x_continuous(labels = scales::comma) +
      labs(x = "Number of pages", y = "Number of books") +
      theme_minimal()
  }, res = 96)
  
  output$rank_vs_five_star <- renderPlot({
    df <- filtered_data_r() %>%
      filter(!is.na(Rank), !is.na(five_star), five_star >= 0)
    
    validate(need(nrow(df) > 0, "No Rank + five-star data available for this filter combination."))
    
    ggplot(df, aes(x = five_star, y = Rank)) +
      geom_point(color = "#CB181D", alpha = 0.5) +
      scale_x_continuous(labels = scales::comma) +
      scale_y_reverse() +
      labs(
        x = "Number of five-star ratings",
        y = "Rank (1 = best)"
      ) +
      theme_minimal() +
      theme(panel.grid.minor = element_blank())
  }, res = 96)
  
  # ---- Download: full filtered Ranking Analysis data ----
  output$download_rank_csv <- downloadHandler(
    filename = function() {
      paste0("ranking_analysis_filtered_top", input$rank_topn_r, ".csv")
    },
    content = function(file) {
      df <- filtered_data_r() %>%
        select(Rank, Title, Author, genre, published, five_star, num_pages, avg_rating,
               currently_reading, want_to_read)
      write.csv(df, file, row.names = FALSE)
    }
  )
  
  # helper: store the chosen genre from click
  chosen_genre_r <- reactive({
    req(input$rank_genre_click)
    gc <- rank_genre_counts() %>% mutate(genre_f = reorder(genre, n))
    idx <- round(input$rank_genre_click$y)
    lvl <- levels(gc$genre_f)
    validate(need(!is.na(idx) && idx >= 1 && idx <= length(lvl), "Click directly on a bar."))
    lvl[idx]
  })
  
  # ---- Download: clicked genre table ----
  output$download_clicked_genre_csv <- downloadHandler(
    filename = function() {
      g <- tryCatch(chosen_genre_r(), error = function(e) "clicked_genre")
      paste0("top", input$rank_topn_r, "_", g, ".csv")
    },
    content = function(file) {
      req(chosen_genre_r())
      df <- filtered_data_r() %>%
        filter(genre == chosen_genre_r(), !is.na(Rank)) %>%
        arrange(Rank) %>%
        transmute(Rank, Title, Author, genre, published, five_star)
      write.csv(df, file, row.names = FALSE)
    }
  )
  
}
#show
shinyApp(ui, server)
