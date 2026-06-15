## server.R — reactive logic, data ingestion, all outputs

server <- function(input, output, session) {

  # ── State ────────────────────────────────────────────────────────────────
  rv_texts    <- reactiveVal(NULL)   # normalised raw tibble
  rv_scored   <- reactiveVal(NULL)   # texts + sentiment scores
  rv_lda      <- reactiveVal(NULL)   # list(model, top_terms, error)
  rv_log      <- reactiveVal(character(0))
  rv_lda_stale <- reactiveVal(TRUE)

  log_msg <- function(msg) {
    rv_log(c(rv_log(), paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", msg)))
  }

  custom_stops <- reactive({
    raw <- input$custom_stopwords
    if (is.null(raw) || !nchar(trimws(raw))) return(character(0))
    strsplit(trimws(raw), "\n")[[1]] |> trimws() |> (\(x) x[nchar(x) > 0])()
  })

  # ── Data ingestion ───────────────────────────────────────────────────────

  # Load sample on startup and on button
  load_sample <- function() {
    path <- "data/sample_data.csv"
    df   <- read_csv(path, show_col_types = FALSE)
    df   <- normalise_texts(df)
    rv_texts(df)
    rv_lda_stale(TRUE)
    log_msg(paste("Loaded sample data:", nrow(df), "documents"))
  }

  observe({ load_sample() })

  observeEvent(input$btn_load_sample, { load_sample() })

  observeEvent(input$file_upload, {
    req(input$file_upload)
    tryCatch({
      df <- read_csv(input$file_upload$datapath, show_col_types = FALSE)
      df <- normalise_texts(df)
      rv_texts(df)
      rv_lda_stale(TRUE)
      log_msg(paste("CSV uploaded:", nrow(df), "documents from", input$file_upload$name))
    }, error = function(e) {
      log_msg(paste("CSV error:", conditionMessage(e)))
      showNotification(paste("Upload error:", conditionMessage(e)), type = "error")
    })
  })

  observeEvent(input$btn_paste, {
    req(nchar(trimws(input$text_paste)) > 0)
    tryCatch({
      df <- parse_pasted_text(input$text_paste)
      df <- normalise_texts(df)
      rv_texts(df)
      rv_lda_stale(TRUE)
      log_msg(paste("Parsed pasted text:", nrow(df), "documents"))
    }, error = function(e) {
      log_msg(paste("Paste error:", conditionMessage(e)))
    })
  })

  observeEvent(input$btn_rss, {
    req(nchar(trimws(input$rss_url)) > 0)
    withProgress(message = "Fetching RSS feed...", value = 0.5, {
      tryCatch({
        df <- fetch_rss(trimws(input$rss_url))
        df <- normalise_texts(df)
        rv_texts(df)
        rv_lda_stale(TRUE)
        log_msg(paste("RSS fetched:", nrow(df), "items from", input$rss_url))
      }, error = function(e) {
        log_msg(paste("RSS error:", conditionMessage(e)))
        showNotification(paste("RSS error:", conditionMessage(e)), type = "error")
      })
    })
  })

  # ── Analysis ─────────────────────────────────────────────────────────────

  # Sentiment — reactive on texts or re-run button
  observe({
    df <- rv_texts()
    req(!is.null(df), nrow(df) > 0)
    withProgress(message = "Scoring sentiment...", value = 0.6, {
      scored <- tryCatch(
        get_sentiment_scores(df, custom_stops()),
        error = function(e) { log_msg(paste("Sentiment error:", e$message)); NULL }
      )
      rv_scored(scored)
      log_msg(paste("Sentiment scored:", nrow(scored), "documents"))
    })
  }) |> bindEvent(rv_texts(), input$btn_reanalyse, ignoreNULL = TRUE)

  # LDA — only when texts change or re-run
  observe({
    df <- rv_texts()
    req(!is.null(df), nrow(df) >= 2, rv_lda_stale())
    withProgress(message = "Running LDA...", value = 0.7, {
      result <- tryCatch(
        run_lda(df, k = input$n_topics, custom_stopwords = custom_stops()),
        error = function(e) list(model = NULL, top_terms = NULL, error = e$message)
      )
      rv_lda(result)
      rv_lda_stale(FALSE)
      if (!is.null(result$error)) log_msg(paste("LDA:", result$error))
      else log_msg(paste("LDA complete:", input$n_topics, "topics"))
    })
  }) |> bindEvent(rv_texts(), input$btn_reanalyse, ignoreNULL = TRUE)

  # ── Helpers ──────────────────────────────────────────────────────────────

  has_dates <- reactive({
    df <- rv_scored()
    !is.null(df) && "date" %in% names(df) && any(!is.na(df$date))
  })

  output$has_dates <- reactive({ has_dates() })
  outputOptions(output, "has_dates", suspendWhenHidden = FALSE)

  # ── Sidebar summary ──────────────────────────────────────────────────────

  output$data_summary_sidebar <- renderText({
    df <- rv_texts()
    if (is.null(df)) return("No data loaded")
    paste0(nrow(df), " documents\n", length(unique(df$source)), " source(s)")
  })

  # ── Overview tab ─────────────────────────────────────────────────────────

  output$box_total <- renderInfoBox({
    df <- rv_texts()
    infoBox("Documents", if (is.null(df)) 0 else nrow(df),
            icon = icon("file-text"), color = "blue")
  })

  output$box_avg <- renderInfoBox({
    scored <- rv_scored()
    val <- if (is.null(scored)) "—" else round(mean(scored$mean_score, na.rm = TRUE), 3)
    infoBox("Avg Sentiment", val, icon = icon("chart-line"), color = "purple")
  })

  output$box_positive <- renderInfoBox({
    scored <- rv_scored()
    if (is.null(scored)) return(infoBox("Most Positive", "—", icon = icon("thumbs-up"), color = "green"))
    top <- scored |> slice_max(mean_score, n = 1) |> pull(text) |> str_trunc(60)
    infoBox("Most Positive", top, icon = icon("thumbs-up"), color = "green")
  })

  output$box_negative <- renderInfoBox({
    scored <- rv_scored()
    if (is.null(scored)) return(infoBox("Most Negative", "—", icon = icon("thumbs-down"), color = "red"))
    bot <- scored |> slice_min(mean_score, n = 1) |> pull(text) |> str_trunc(60)
    infoBox("Most Negative", bot, icon = icon("thumbs-down"), color = "red")
  })

  output$plot_distribution <- renderPlotly({
    scored <- rv_scored()
    req(!is.null(scored))
    p <- scored |>
      select(id, bing_score, afinn_score, sentimentr_score) |>
      pivot_longer(-id, names_to = "method", values_to = "score") |>
      mutate(method = recode(method,
        bing_score = "Bing", afinn_score = "AFINN", sentimentr_score = "sentimentr")) |>
      ggplot(aes(x = score, fill = method)) +
      geom_histogram(bins = 20, alpha = 0.7, position = "identity") +
      facet_wrap(~method, scales = "free_x") +
      scale_fill_manual(values = c(Bing = "#3498db", AFINN = "#e67e22", sentimentr = "#2ecc71")) +
      labs(title = "Sentiment Score Distribution by Method",
           x = "Score", y = "Count") +
      THEME_CLEAN + theme(legend.position = "none")
    ggplotly(p, tooltip = c("x", "y")) |> layout(showlegend = FALSE)
  })

  output$plot_pie <- renderPlotly({
    scored <- rv_scored()
    req(!is.null(scored))
    counts <- scored |> count(sentiment_label)
    plot_ly(counts, labels = ~sentiment_label, values = ~n, type = "pie",
            marker = list(colors = c("#2ecc71", "#e74c3c", "#95a5a6")),
            textinfo = "label+percent") |>
      layout(title = "", showlegend = TRUE,
             margin = list(t = 10, b = 10))
  })

  output$plot_timeseries <- renderPlotly({
    req(has_dates())
    scored <- rv_scored()
    req(!is.null(scored))
    ts <- scored |>
      filter(!is.na(date)) |>
      group_by(date) |>
      summarise(mean_score = mean(mean_score, na.rm = TRUE), n = n(), .groups = "drop")
    p <- ggplot(ts, aes(x = date, y = mean_score)) +
      geom_line(colour = "#3498db", linewidth = 1) +
      geom_point(aes(size = n), colour = "#3498db", alpha = 0.7) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
      labs(title = "Average Sentiment Over Time", x = NULL, y = "Mean Sentiment Score") +
      THEME_CLEAN
    ggplotly(p, tooltip = c("x", "y", "size"))
  })

  # ── Sentiment tab ─────────────────────────────────────────────────────────

  output$table_sentiment <- renderDT({
    scored <- rv_scored()
    req(!is.null(scored))
    scored |>
      select(id, date, source, text, bing_score, afinn_score, sentimentr_score,
             mean_score, sentiment_label) |>
      mutate(across(where(is.numeric), \(x) round(x, 3))) |>
      datatable(
        rownames  = FALSE,
        filter    = "top",
        options   = list(pageLength = 15, scrollX = TRUE),
        colnames  = c("ID", "Date", "Source", "Text", "Bing", "AFINN",
                      "sentimentr", "Mean", "Label")
      ) |>
      formatStyle("sentiment_label",
        color = styleEqual(c("Positive","Negative","Neutral"),
                           c("#27ae60", "#e74c3c", "#7f8c8d")),
        fontWeight = "bold")
  })

  output$download_csv <- downloadHandler(
    filename = function() paste0("sentimentscope-", Sys.Date(), ".csv"),
    content  = function(file) {
      write_csv(rv_scored() %||% tibble(), file)
    }
  )

  output$plot_afinn_hist <- renderPlotly({
    scored <- rv_scored()
    req(!is.null(scored))
    p <- ggplot(scored, aes(x = afinn_score)) +
      geom_histogram(bins = 15, fill = "#e67e22", alpha = 0.8) +
      labs(title = "AFINN Score Distribution", x = "Score", y = "Count") +
      THEME_CLEAN
    ggplotly(p)
  })

  output$plot_sr_hist <- renderPlotly({
    scored <- rv_scored()
    req(!is.null(scored))
    p <- ggplot(scored, aes(x = sentimentr_score)) +
      geom_histogram(bins = 15, fill = "#2ecc71", alpha = 0.8) +
      labs(title = "sentimentr Score Distribution", x = "Score", y = "Count") +
      THEME_CLEAN
    ggplotly(p)
  })

  # ── Topics tab ────────────────────────────────────────────────────────────

  output$topic_selector <- renderUI({
    lda <- rv_lda()
    req(!is.null(lda), !is.null(lda$top_terms))
    topics <- unique(lda$top_terms$topic)
    selectInput("selected_topic", "Topic:", choices = topics, selected = topics[1])
  })

  output$plot_topic_terms <- renderPlotly({
    lda <- rv_lda()
    req(!is.null(lda), !is.null(lda$top_terms), !is.null(input$selected_topic))
    terms <- lda$top_terms |> filter(topic == input$selected_topic) |>
      arrange(beta) |> mutate(term = factor(term, levels = term))
    p <- ggplot(terms, aes(x = beta, y = term)) +
      geom_col(fill = "#3498db", alpha = 0.85) +
      labs(title = paste("Top terms —", input$selected_topic),
           x = "Term probability (β)", y = NULL) +
      THEME_CLEAN
    ggplotly(p, tooltip = c("x", "y"))
  })

  output$lda_status <- renderText({
    lda <- rv_lda()
    if (is.null(lda))         return("LDA not yet run.")
    if (!is.null(lda$error))  return(paste("Error:", lda$error))
    n_topics <- length(unique(lda$top_terms$topic))
    paste0("LDA complete: ", n_topics, " topics extracted.")
  })

  # ── Word Cloud tab ────────────────────────────────────────────────────────

  output$wordcloud <- renderWordcloud2({
    scored <- rv_scored()
    req(!is.null(scored))

    std_stops <- stop_words
    custom    <- custom_stops()
    all_stops <- if (length(custom) > 0)
      bind_rows(std_stops, tibble(word = custom, lexicon = "custom"))
    else std_stops

    tokens <- scored |>
      select(id, text, sentiment_label) |>
      unnest_tokens(word, text) |>
      anti_join(all_stops, by = "word") |>
      filter(str_length(word) > 2, !str_detect(word, "^\\d+$"))

    if (input$wc_filter == "positive") {
      bing <- get_sentiments("bing")
      pos_words <- bing |> filter(sentiment == "positive") |> pull(word)
      tokens <- tokens |> filter(word %in% pos_words)
    } else if (input$wc_filter == "negative") {
      bing <- get_sentiments("bing")
      neg_words <- bing |> filter(sentiment == "negative") |> pull(word)
      tokens <- tokens |> filter(word %in% neg_words)
    }

    wc_data <- tokens |> count(word, sort = TRUE) |>
      filter(n >= MIN_WORD_FREQ) |>
      slice_head(n = input$wc_max_words)

    req(nrow(wc_data) > 0)
    wordcloud2(wc_data, size = 0.7, color = "random-dark")
  })

  # ── Log output ────────────────────────────────────────────────────────────

  output$ingestion_log <- renderText({
    log <- rv_log()
    if (length(log) == 0) return("No activity yet.")
    paste(rev(log), collapse = "\n")
  })
}
