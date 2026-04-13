# server.R
function(input, output, session) {

  # ---- Central reactive state ----
  # Kept in reactiveValues so page can be reset to 1 when search/sort/pagesize
  # changes, without those changes also triggering the page-fetch reactive twice.
  state <- reactiveValues(
    page        = 1L,
    total_rows  = 0L,
    total_pages = 1L,
    error_msg   = NULL
  )

  # ---- Active search term ----
  # Decoupled from the textInput via actionButton so a new Oracle query is NOT
  # fired on every keystroke — only when the user explicitly clicks Apply Search.
  active_search <- eventReactive(input$search_btn, {
    safe_search(input$search_term)
  }, ignoreNULL = FALSE, ignoreInit = FALSE)

  # ---- Reset page and recount whenever filters or display options change ----
  observeEvent(
    list(active_search(), input$sort_col, input$sort_dir, input$page_size),
    {
      state$error_msg <- NULL
      state$page      <- 1L

      count <- tryCatch(
        get_row_count(
          pool           = pool,
          search         = active_search(),
          search_columns = SEARCH_COLUMNS
        ),
        error = function(e) {
          state$error_msg <- conditionMessage(e)
          0L
        }
      )

      state$total_rows  <- count
      state$total_pages <- max(1L, ceiling(count / safe_page_size(input$page_size)))
    },
    ignoreInit = FALSE
  )

  # ---- Page navigation button handlers ----
  observeEvent(input$btn_prev, {
    state$page <- max(1L, state$page - 1L)
  })

  observeEvent(input$btn_next, {
    state$page <- min(state$total_pages, state$page + 1L)
  })

  observeEvent(input$goto_page, {
    req(input$goto_page)
    pn         <- safe_page_num(input$goto_page)
    state$page <- min(max(1L, pn), state$total_pages)
  }, ignoreInit = TRUE)

  # ---- Page navigation UI ----
  # Rendered server-side so the "of N" label reflects the live total_pages value.
  output$page_nav_ui <- renderUI({
    tagList(
      div(class = "page-nav-row",
        actionButton("btn_prev", "<", class = "btn-sm btn-default"),
        numericInput("goto_page",
                     label = NULL,
                     value = state$page,
                     min   = 1L,
                     max   = state$total_pages,
                     step  = 1L,
                     width = "70px"),
        tags$span(paste("of", state$total_pages)),
        actionButton("btn_next", ">", class = "btn-sm btn-default")
      )
    )
  })

  # ---- Fetch the current page from Oracle ----
  # This reactive fires when state$page changes OR when the count-reset observer
  # above fires (because it resets state$page to 1, which is itself a change).
  # In either case exactly one SQL query is issued and at most page_size rows
  # are returned — the full table is never held in R memory.
  page_data <- reactive({
    pg   <- state$page
    ps   <- safe_page_size(input$page_size)
    sc   <- safe_sort_column(input$sort_col)
    sd   <- safe_sort_dir(input$sort_dir)
    srch <- active_search()

    if (!is.null(state$error_msg)) return(data.frame())

    tryCatch(
      get_page(
        pool           = pool,
        page           = pg,
        page_size      = ps,
        sort_col       = sc,
        sort_dir       = sd,
        search         = srch,
        search_columns = SEARCH_COLUMNS
      ),
      error = function(e) {
        state$error_msg <- conditionMessage(e)
        data.frame()
      }
    )
  })

  # ---- Render the table ----
  # server=FALSE is correct here: page_data() already contains ONLY the current
  # page's rows (e.g. 25 rows). DT is used purely as a display widget.
  # All of DT's own pagination, search, and sorting chrome is disabled because
  # our sidebar controls drive those operations via SQL.
  output$main_table <- DT::renderDataTable({
    df <- page_data()
    DT::datatable(
      df,
      rownames = FALSE,
      options  = list(
        dom        = "t",        # table body only — no DT controls
        ordering   = FALSE,      # sorting handled by sort_col / sort_dir inputs
        paging     = FALSE,      # paging handled by btn_prev / btn_next
        searching  = FALSE,      # search handled by search_term / search_btn
        info       = FALSE,
        pageLength = nrow(df)
      )
    )
  }, server = FALSE)

  # ---- Row range label ----
  output$page_info_text <- renderText({
    if (!is.null(state$error_msg)) {
      paste("Error:", state$error_msg)
    } else if (state$total_rows == 0L) {
      "No rows match the current filter."
    } else {
      ps       <- safe_page_size(input$page_size)
      pg       <- state$page
      total    <- state$total_rows
      row_from <- (pg - 1L) * ps + 1L
      row_to   <- min(pg * ps, total)
      sprintf("Showing rows %s\u2013%s of %s total",
              format(row_from, big.mark = ","),
              format(row_to,   big.mark = ","),
              format(total,    big.mark = ","))
    }
  })

  # ---- Status / error banner ----
  output$status_ui <- renderUI({
    if (!is.null(state$error_msg)) {
      div(class = "error-banner", state$error_msg)
    } else {
      div(class = "status-bar",
          sprintf("%s rows match current filter",
                  format(state$total_rows, big.mark = ",")))
    }
  })
}
