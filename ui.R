# ui.R
fluidPage(

  tags$head(
    tags$style(HTML("
      .page-nav-row { display: flex; align-items: center; gap: 6px; margin-top: 4px; }
      .page-nav-row .form-group { margin-bottom: 0; }
      .status-bar { margin-top: 8px; color: #555; font-size: 0.9em; }
      .error-banner { color: #a94442; background: #f2dede; border: 1px solid #ebccd1;
                      padding: 8px 12px; border-radius: 4px; margin-top: 6px; }
    "))
  ),

  titlePanel("Large Table Viewer"),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      # ---- Free-text search ----
      textInput("search_term", "Search",
                value = "", placeholder = "Type to filter..."),
      actionButton("search_btn", "Apply Search",
                   class = "btn-primary btn-sm"),

      tags$hr(),

      # ---- Sort controls ----
      selectInput("sort_col", "Sort by",
                  choices  = SORTABLE_COLUMNS,
                  selected = SORTABLE_COLUMNS[[1L]]),
      selectInput("sort_dir", "Direction",
                  choices  = c("Ascending" = "ASC", "Descending" = "DESC"),
                  selected = "ASC"),

      tags$hr(),

      # ---- Page size ----
      selectInput("page_size", "Rows per page",
                  choices  = PAGE_SIZE_CHOICES,
                  selected = as.character(DEFAULT_PAGE_SIZE)),

      tags$hr(),

      # ---- Page navigation (rendered server-side so total_pages is live) ----
      tags$b("Page"),
      uiOutput("page_nav_ui"),

      tags$hr(),

      # ---- Row count / error status ----
      uiOutput("status_ui")
    ),

    mainPanel(
      width = 9,
      DT::dataTableOutput("main_table"),
      div(class = "status-bar", textOutput("page_info_text"))
    )
  )
)
