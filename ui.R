## ui.R — shinydashboard layout

ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "SentimentScope"),

  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview",          tabName = "overview",   icon = icon("gauge")),
      menuItem("Sentiment Analysis",tabName = "sentiment",  icon = icon("face-smile")),
      menuItem("Topic Modelling",   tabName = "topics",     icon = icon("diagram-project")),
      menuItem("Word Cloud",        tabName = "wordcloud",  icon = icon("cloud")),
      menuItem("Upload / Settings", tabName = "settings",   icon = icon("gear"))
    ),
    hr(),
    div(style = "padding: 0 15px; font-size: 11px; color: #aaa;",
      textOutput("data_summary_sidebar")
    )
  ),

  dashboardBody(
    tags$head(tags$style(HTML("
      .box-title { font-weight: 600; }
      .info-box-number { font-size: 22px; }
      .sentiment-pos { color: #27ae60; font-weight: bold; }
      .sentiment-neg { color: #e74c3c; font-weight: bold; }
    "))),

    tabItems(

      # ── 1. Overview ─────────────────────────────────────────────────────
      tabItem(tabName = "overview",
        fluidRow(
          infoBoxOutput("box_total",    width = 3),
          infoBoxOutput("box_avg",      width = 3),
          infoBoxOutput("box_positive", width = 3),
          infoBoxOutput("box_negative", width = 3)
        ),
        fluidRow(
          box(width = 8, title = "Sentiment Distribution", status = "primary", solidHeader = TRUE,
            plotlyOutput("plot_distribution", height = "340px")),
          box(width = 4, title = "Sentiment Breakdown", status = "info", solidHeader = TRUE,
            plotlyOutput("plot_pie", height = "340px"))
        ),
        fluidRow(
          box(width = 12, title = "Sentiment Over Time",
              status = "warning", solidHeader = TRUE,
              plotlyOutput("plot_timeseries", height = "280px"),
              conditionalPanel(
                "output.has_dates === false",
                div(style = "color: grey; font-size: 12px; padding: 8px;",
                    "No date column detected — upload data with a 'date' column to see time series.")
              ))
        )
      ),

      # ── 2. Sentiment Analysis ────────────────────────────────────────────
      tabItem(tabName = "sentiment",
        fluidRow(
          box(width = 12, title = "Scored Texts", status = "primary", solidHeader = TRUE,
            div(style = "margin-bottom: 8px;",
              downloadButton("download_csv", "Download Results CSV", class = "btn-sm btn-success")
            ),
            DTOutput("table_sentiment")
          )
        ),
        fluidRow(
          box(width = 6, title = "AFINN Score Distribution", status = "info", solidHeader = TRUE,
            plotlyOutput("plot_afinn_hist", height = "260px")),
          box(width = 6, title = "sentimentr Score Distribution", status = "info", solidHeader = TRUE,
            plotlyOutput("plot_sr_hist", height = "260px"))
        )
      ),

      # ── 3. Topic Modelling ───────────────────────────────────────────────
      tabItem(tabName = "topics",
        fluidRow(
          box(width = 4, title = "Select Topic", status = "primary", solidHeader = TRUE,
            uiOutput("topic_selector"),
            hr(),
            div(style = "font-size: 12px; color: grey;",
              "LDA (Latent Dirichlet Allocation) — words are ranked by their probability (β) of belonging to the selected topic.")
          ),
          box(width = 8, title = "Top Terms", status = "info", solidHeader = TRUE,
            plotlyOutput("plot_topic_terms", height = "420px"))
        ),
        fluidRow(
          box(width = 12, title = "Topic Model Status", status = "warning",
            verbatimTextOutput("lda_status"))
        )
      ),

      # ── 4. Word Cloud ────────────────────────────────────────────────────
      tabItem(tabName = "wordcloud",
        fluidRow(
          box(width = 3, title = "Options", status = "primary", solidHeader = TRUE,
            radioButtons("wc_filter", "Show words from:",
              choices = c("All" = "all", "Positive only" = "positive", "Negative only" = "negative"),
              selected = "all"),
            sliderInput("wc_max_words", "Max words:", min = 20, max = 200, value = 80, step = 10),
            hr(),
            div(style = "font-size: 12px; color: grey;",
              "Word size represents frequency. Hover to see exact count.")
          ),
          box(width = 9, title = "Word Cloud", status = "info", solidHeader = TRUE,
            wordcloud2Output("wordcloud", height = "480px"))
        )
      ),

      # ── 5. Upload / Settings ─────────────────────────────────────────────
      tabItem(tabName = "settings",
        fluidRow(
          box(width = 6, title = "Data Input", status = "primary", solidHeader = TRUE,
            tabsetPanel(
              tabPanel("CSV Upload",
                br(),
                fileInput("file_upload", "Upload CSV file",
                  accept = c("text/csv", ".csv"), width = "100%"),
                div(style = "font-size: 12px; color: grey;",
                  "Required column: text. Optional: id, date (YYYY-MM-DD), source")
              ),
              tabPanel("Paste Text",
                br(),
                textAreaInput("text_paste",
                  "Paste text (one document per paragraph):",
                  rows = 10, width = "100%",
                  placeholder = "Paste multiple paragraphs here. Each paragraph becomes one document."),
                actionButton("btn_paste", "Analyse Pasted Text", class = "btn-primary")
              ),
              tabPanel("RSS Feed",
                br(),
                textInput("rss_url", "RSS/Atom feed URL:", width = "100%",
                  placeholder = "https://feeds.feedburner.com/TechCrunch/"),
                actionButton("btn_rss", "Fetch & Analyse Feed", class = "btn-primary"),
                br(), br(),
                div(style = "font-size: 12px; color: grey;",
                  paste("Fetches up to", MAX_RSS_ITEMS, "items. Analyses title + description per item."))
              )
            )
          ),
          box(width = 6, title = "Analysis Settings", status = "info", solidHeader = TRUE,
            sliderInput("n_topics", "Number of LDA topics:",
              min = 2, max = 10, value = DEFAULT_N_TOPICS, step = 1),
            selectInput("active_lexicon", "Primary sentiment lexicon:",
              choices = c("bing", "afinn", "sentimentr"), selected = "sentimentr"),
            textAreaInput("custom_stopwords",
              "Custom stopwords (one per line):",
              rows = 5, width = "100%",
              placeholder = "company\nproject\nteam"),
            actionButton("btn_reanalyse", "Re-run Analysis", class = "btn-warning"),
            hr(),
            actionButton("btn_load_sample", "Load Sample Data", class = "btn-default")
          )
        ),
        fluidRow(
          box(width = 12, title = "Ingestion Log", status = "warning", collapsible = TRUE,
            verbatimTextOutput("ingestion_log"))
        )
      )
    )
  )
)
