# app.R — TidyTuesday (2025-10-28) Prizes Explorer
# -------------------------------------------------
# This Shiny app explores the TidyTuesday Prizes dataset.
# It includes multiple tabs, interactive filters, and download of a cleaned dataset.
#
# Repo suggestion:
#  - app.R  (this file)
#  - data/prizes.csv  (optional local cache; the app will create it once data loads)
#  - R/ (optional helper scripts)
#
# If tidytuesdayR cannot fetch data (e.g., no internet), the app will try to read data/prizes.csv.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(ggplot2)
  library(plotly)
  library(DT)
})

# ---------- Data Loading ----------
load_prizes <- function() {
  # Try tidytuesdayR first
  prizes <- NULL
  try({
    if (requireNamespace("tidytuesdayR", quietly = TRUE)) {
      tues <- tidytuesdayR::tt_load("2025-10-28")
      if (!is.null(tues$prizes)) prizes <- tues$prizes
    }
  }, silent = TRUE)
  
  # Fallback: cached CSV
  if (is.null(prizes) && file.exists("data/prizes.csv")) {
    prizes <- suppressMessages(readr::read_csv("data/prizes.csv", show_col_types = FALSE))
  }
  
  # If still NULL, try direct URL to raw CSV (kept here for convenience)
  if (is.null(prizes)) {
    url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-10-28/prizes.csv"
    tmp <- tempfile(fileext = ".csv")
    try({
      utils::download.file(url, tmp, quiet = TRUE)
      prizes <- suppressMessages(readr::read_csv(tmp, show_col_types = FALSE))
    }, silent = TRUE)
  }
  
  validate(need(!is.null(prizes),
                "Could not load dataset. Please install 'tidytuesdayR' or place data/prizes.csv in the project."))
  
  prizes
}

coalesce_col <- function(df, name) {
  # Returns the column if present, else an NA vector with that name
  if (name %in% names(df)) df[[name]] else rep(NA_character_, nrow(df))
}

clean_prizes <- function(df) {
  # Minimal, safe cleaning that tolerates missing columns
  df |> 
    mutate(
      degree_institution = coalesce_col(df, "degree_institution"),
      prize_genre        = coalesce_col(df, "prize_genre"),
      prize_alias        = coalesce_col(df, "prize_alias"),
      prize_name         = coalesce_col(df, "prize_name"),
      prize_id           = coalesce_col(df, "prize_id"),
      uk_residence       = coalesce_col(df, "uk_residence"),
      person_role        = coalesce_col(df, "person_role"),
      ethnicity_macro    = coalesce_col(df, "ethnicity_macro"),
      # Common canonicalizations
      uk_residence = dplyr::na_if(trimws(uk_residence), ""),
      person_role  = dplyr::na_if(trimws(person_role),  ""),
      prize_genre  = dplyr::na_if(trimws(prize_genre),  ""),
      ethnicity_macro = dplyr::na_if(trimws(ethnicity_macro), ""),
      degree_institution = dplyr::na_if(trimws(degree_institution), "")
    ) |> 
    distinct()
}

prizes_raw <- load_prizes()
prizes <- clean_prizes(prizes_raw)

# Ensure a local cache exists for submission convenience
try({
  if (!dir.exists("data")) dir.create("data", recursive = TRUE)
  readr::write_csv(prizes, "data/prizes.csv")
}, silent = TRUE)

# ---------- UI ----------
app_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  base_font = font_google("Inter")
)

# Build dynamic choices safely (drop NA, sort, add "All")
ch <- function(x) {
  y <- sort(unique(na.omit(x)))
  c("All", y)
}

ui <- navbarPage(
  title = "Prizes Explorer (TidyTuesday 2025-10-28)",
  theme = app_theme,
  id = "mainnav",
  
  # ---- Tab: Overview ----
  tabPanel(
    "Overview",
    sidebarLayout(
      sidebarPanel(width = 3,
                   selectInput("f_genre", "Prize genre:", choices = ch(prizes$prize_genre), selected = "All"),
                   selectInput("f_role", "Person role:", choices = ch(prizes$person_role), selected = "All"),
                   selectInput("f_uk", "UK residence:", choices = ch(prizes$uk_residence), selected = "All"),
                   selectInput("f_eth", "Ethnicity (macro):", choices = ch(prizes$ethnicity_macro), selected = "All"),
                   textInput("f_inst", "Filter institution (contains):", value = ""),
                   hr(),
                   downloadButton("dl_clean", "Download cleaned CSV", class = "btn-primary")
      ),
      mainPanel(
        fluidRow(
          column(4, class = "mb-3",
                 div(class = "p-3 bg-light rounded-3 shadow-sm",
                     h5("Unique prize IDs"),
                     h2(textOutput("k_prize_ids"))
                 )),
          column(4,
                 div(class = "p-3 bg-light rounded-3 shadow-sm",
                     h5("Prize names"),
                     h2(textOutput("k_prize_names"))
                 )),
          column(4,
                 div(class = "p-3 bg-light rounded-3 shadow-sm",
                     h5("Institutions"),
                     h2(textOutput("k_insts"))
                 ))
        ),
        h4("Records (filtered)"),
        DTOutput("tbl_overview")
      )
    )
  ),
  
  # ---- Tab: Demographics ----
  tabPanel(
    "Demographics",
    sidebarLayout(
      sidebarPanel(width = 3,
                   helpText("Counts by ethnicity and role, with optional UK residence split."),
                   checkboxInput("facet_uk", "Facet by UK residence", value = FALSE)
      ),
      mainPanel(
        h4("Ethnicity by person role"),
        plotlyOutput("plt_eth_role", height = "420px"),
        br(),
        DTOutput("tbl_eth_role")
      )
    )
  ),
  
  # ---- Tab: Institutions ----
  tabPanel(
    "Institutions",
    sidebarLayout(
      sidebarPanel(width = 3,
                   numericInput("top_n_inst", "Show top N institutions:", value = 20, min = 5, max = 100, step = 1),
                   checkboxInput("inst_by_genre", "Break out by prize genre", value = TRUE)
      ),
      mainPanel(
        h4("Top institutions by count"),
        plotlyOutput("plt_institutions", height = "480px"),
        br(),
        DTOutput("tbl_institutions")
      )
    )
  ),
  
  # ---- Tab: Prize landscape ----
  tabPanel(
    "Prize landscape",
    sidebarLayout(
      sidebarPanel(width = 3,
                   helpText("Explore counts by prize genre and name."),
                   checkboxInput("stack_names", "Stack prize names within genre", value = TRUE)
      ),
      mainPanel(
        h4("Counts by prize genre / name"),
        plotlyOutput("plt_prizes", height = "500px"),
        br(),
        DTOutput("tbl_prizes")
      )
    )
  ),
  
  # ---- Tab: About ----
  tabPanel(
    "About",
    fluidRow(
      column(8,
             br(),
             h4("About the dataset"),
             p("This app explores the TidyTuesday dataset for 2025-10-28 (Prizes).",
               "Filters allow interactive slicing by genre, role, UK residence, ethnicity, and institution."),
             p("Data source:", a("TidyTuesday 2025-10-28 readme", 
                                 href = "https://github.com/rfordatascience/tidytuesday/blob/main/data/2025/2025-10-28/readme.md", target = "_blank")),
             h5("Reproducibility"),
             tags$ul(
               tags$li("App attempts to load via tidytuesdayR; if not available, it reads data/prizes.csv."),
               tags$li("On first successful load, a cached 'data/prizes.csv' is written for submission."),
               tags$li("Use the download button on the Overview tab to export the cleaned dataset.")
             )
      )
    )
  )
)

# ---------- Server ----------
server <- function(input, output, session) {
  # Reactive filtered data
  r_prizes <- reactive({
    df <- prizes
    if (input$f_genre != "All") df <- df |> filter(.data$prize_genre == input$f_genre)
    if (input$f_role  != "All") df <- df |> filter(.data$person_role  == input$f_role)
    if (input$f_uk    != "All") df <- df |> filter(.data$uk_residence == input$f_uk)
    if (input$f_eth   != "All") df <- df |> filter(.data$ethnicity_macro == input$f_eth)
    if (!is.null(input$f_inst) && nzchar(input$f_inst)) {
      df <- df |> filter(str_detect(.data$degree_institution %||% "", regex(input$f_inst, ignore_case = TRUE)))
    }
    df
  })
  
  # KPI cards
  output$k_prize_ids   <- renderText({ r_prizes() |> distinct(prize_id) |> nrow() })
  output$k_prize_names <- renderText({ r_prizes() |> distinct(prize_name) |> nrow() })
  output$k_insts       <- renderText({ r_prizes() |> filter(!is.na(degree_institution) & nzchar(degree_institution)) |> distinct(degree_institution) |> nrow() })
  
  # Overview table
  output$tbl_overview <- renderDT({
    r_prizes() |>
      select(prize_id, prize_name, prize_genre, prize_alias, person_role, ethnicity_macro, uk_residence, degree_institution) |>
      datatable(extensions = c("Buttons"),
                options = list(scrollX = TRUE, dom = 'Bfrtip', buttons = c('copy','csv','excel')), 
                rownames = FALSE)
  })
  
  # Download cleaned CSV (entire cleaned dataset, not just filtered)
  output$dl_clean <- downloadHandler(
    filename = function() paste0("prizes_cleaned_", format(Sys.Date()), ".csv"),
    content = function(file) {
      readr::write_csv(prizes, file)
    }
  )
  
  # Demographics: Ethnicity by role (+ optional facet by UK residence)
  output$plt_eth_role <- renderPlotly({
    df <- r_prizes() |> 
      mutate(across(c(ethnicity_macro, person_role, uk_residence), ~replace_na(.x, "(Missing)"))) |> 
      count(ethnicity_macro, person_role, uk_residence, name = "n")
    
    p <- ggplot(df, aes(x = person_role, y = n, fill = ethnicity_macro)) +
      geom_col(position = position_stack()) +
      labs(x = "Person role", y = "Count", fill = "Ethnicity", title = "Counts by ethnicity and role") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")
    
    if (isTRUE(input$facet_uk)) p <- p + facet_wrap(~ uk_residence)
    
    ggplotly(p, tooltip = c("x","y","fill"))
  })
  
  output$tbl_eth_role <- renderDT({
    r_prizes() |> 
      mutate(across(c(ethnicity_macro, person_role, uk_residence), ~replace_na(.x, "(Missing)"))) |> 
      count(ethnicity_macro, person_role, uk_residence, name = "n") |>
      arrange(desc(n)) |>
      datatable(options = list(pageLength = 10), rownames = FALSE)
  })
  
  # Institutions: top N
  output$plt_institutions <- renderPlotly({
    df <- r_prizes() |> 
      mutate(degree_institution = replace_na(degree_institution, "(Missing)"))
    
    if (isTRUE(input$inst_by_genre)) {
      df <- df |> count(degree_institution, prize_genre, name = "n")
      df <- df |> group_by(degree_institution) |> mutate(total = sum(n)) |> ungroup()
      df_top <- df |> slice_max(order_by = total, n = input$top_n_inst, with_ties = FALSE)
      p <- ggplot(df_top, aes(x = reorder(degree_institution, total), y = n, fill = prize_genre)) +
        geom_col() + coord_flip() +
        labs(x = NULL, y = "Count", fill = "Prize genre", title = "Top institutions by count (stacked by genre)") +
        theme_minimal(base_size = 12) + theme(legend.position = "bottom")
      ggplotly(p, tooltip = c("x","y","fill"))
    } else {
      df <- df |> count(degree_institution, name = "n") |> slice_max(order_by = n, n = input$top_n_inst)
      p <- ggplot(df, aes(x = reorder(degree_institution, n), y = n)) +
        geom_col() + coord_flip() +
        labs(x = NULL, y = "Count", title = "Top institutions by count") +
        theme_minimal(base_size = 12)
      ggplotly(p, tooltip = c("x","y"))
    }
  })
  
  output$tbl_institutions <- renderDT({
    r_prizes() |> 
      mutate(degree_institution = replace_na(degree_institution, "(Missing)")) |>
      count(degree_institution, prize_genre, name = "n") |>
      group_by(degree_institution) |> mutate(total = sum(n)) |> ungroup() |>
      arrange(desc(total), degree_institution, prize_genre) |>
      datatable(options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  # Prize landscape: Genre / name
  output$plt_prizes <- renderPlotly({
    df <- r_prizes() |> 
      mutate(across(c(prize_genre, prize_name), ~replace_na(.x, "(Missing)")))
    
    if (isTRUE(input$stack_names)) {
      dfc <- df |> count(prize_genre, prize_name, name = "n")
      p <- ggplot(dfc, aes(x = prize_genre, y = n, fill = prize_name)) +
        geom_col() +
        labs(x = "Prize genre", y = "Count", fill = "Prize name", title = "Counts by genre (stacked by name)") +
        theme_minimal(base_size = 12) + theme(legend.position = "bottom")
      ggplotly(p, tooltip = c("x","y","fill"))
    } else {
      dfc <- df |> count(prize_genre, name = "n")
      p <- ggplot(dfc, aes(x = reorder(prize_genre, n), y = n)) +
        geom_col() + coord_flip() +
        labs(x = NULL, y = "Count", title = "Counts by prize genre") +
        theme_minimal(base_size = 12)
      ggplotly(p, tooltip = c("x","y"))
    }
  })
  
  output$tbl_prizes <- renderDT({
    r_prizes() |> 
      count(prize_genre, prize_name, name = "n") |>
      arrange(desc(n)) |>
      datatable(options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
}

# helpers
`%||%` <- function(a, b) if (!is.null(a)) a else b

shinyApp(ui, server)
