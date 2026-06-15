## global.R — libraries, constants, and shared helper functions

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(dplyr)
  library(tidytext)
  library(sentimentr)
  library(ggplot2)
  library(plotly)
  library(wordcloud2)
  library(topicmodels)
  library(tidyr)
  library(stringr)
  library(DT)
  library(readr)
  library(httr)
  library(xml2)
  library(scales)
  library(lubridate)
})

# ---------------------------------------------------------------------------
# Constants
# ---------------------------------------------------------------------------

MAX_TEXT_LENGTH  <- 10000L          # chars per document before truncation
MAX_RSS_ITEMS    <- 100L            # max RSS items fetched per feed
DEFAULT_N_TOPICS <- 4L
MIN_WORD_FREQ    <- 2L              # minimum freq to appear in word cloud
LDA_SEED         <- 42L

LEXICONS <- c("bing", "afinn", "nrc")

THEME_CLEAN <- theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(colour = "grey50", size = 11),
    axis.title    = element_text(size = 11),
    panel.grid.minor = element_blank()
  )

# ---------------------------------------------------------------------------
# Data helpers
# ---------------------------------------------------------------------------

#' Validate and normalise an uploaded or constructed text tibble.
#' Must have at minimum a non-empty `text` column.
normalise_texts <- function(df) {
  stopifnot(is.data.frame(df), "text" %in% names(df))

  df <- df %>%
    mutate(
      id     = if ("id" %in% names(df)) as.character(id) else as.character(seq_len(n())),
      text   = str_trunc(as.character(text), MAX_TEXT_LENGTH),
      source = if ("source" %in% names(df)) as.character(source) else "upload",
      date   = if ("date" %in% names(df)) suppressWarnings(as_date(date)) else NA_Date_
    ) %>%
    filter(!is.na(text), str_length(str_trim(text)) > 0) %>%
    select(id, date, source, text)

  df
}

#' Parse an RSS/Atom feed URL and return a normalised tibble.
fetch_rss <- function(url) {
  resp <- GET(url, timeout(15))
  stop_for_status(resp)

  xml  <- read_xml(content(resp, as = "text", encoding = "UTF-8"))
  ns   <- xml_ns(xml)

  # RSS 2.0
  items <- xml_find_all(xml, ".//item")
  if (length(items) == 0L) {
    # Atom
    items <- xml_find_all(xml, ".//d1:entry", ns)
  }

  items <- head(items, MAX_RSS_ITEMS)

  extract <- function(node, xpath) {
    val <- xml_find_first(node, xpath)
    if (is.na(val)) return(NA_character_)
    str_trim(xml_text(val))
  }

  tibble(
    id     = as.character(seq_along(items)),
    date   = suppressWarnings(as_date(
      vapply(items, extract, character(1), ".//pubDate | .//d1:published")
    )),
    source = url,
    text   = vapply(items, function(i) {
      title <- extract(i, ".//title | .//d1:title")
      desc  <- extract(i, ".//description | .//d1:summary | .//d1:content")
      paste(c(title, desc), collapse = " — ")
    }, character(1))
  ) %>%
    filter(!is.na(text), str_length(str_trim(text)) > 0)
}

#' Parse pasted free-text into one row per non-empty paragraph.
parse_pasted_text <- function(raw) {
  lines <- str_split(raw, "\n{2,}|\\n")[[1]]
  lines <- str_trim(lines)
  lines <- lines[str_length(lines) > 0]
  tibble(
    id     = as.character(seq_along(lines)),
    date   = NA_Date_,
    source = "paste",
    text   = lines
  )
}

# ---------------------------------------------------------------------------
# Sentiment analysis
# ---------------------------------------------------------------------------

#' Run Bing, AFINN, and sentimentr on a text tibble.
#' Returns the input tibble with added columns:
#'   bing_score, afinn_score, sentimentr_score, mean_score, sentiment_label
get_sentiment_scores <- function(df, custom_stopwords = character(0)) {
  if (nrow(df) == 0L) return(df %>% mutate(
    bing_score = NA_real_, afinn_score = NA_real_,
    sentimentr_score = NA_real_, mean_score = NA_real_,
    sentiment_label = NA_character_
  ))

  std_stops <- bind_rows(
    stop_words,
    tibble(word = custom_stopwords, lexicon = "custom")
  )

  tokens <- df %>%
    select(id, text) %>%
    unnest_tokens(word, text) %>%
    anti_join(std_stops, by = "word")

  # Bing (positive/negative)
  bing_lex <- get_sentiments("bing")
  bing_scores <- tokens %>%
    inner_join(bing_lex, by = "word") %>%
    mutate(score = if_else(sentiment == "positive", 1L, -1L)) %>%
    group_by(id) %>%
    summarise(bing_score = sum(score), .groups = "drop")

  # AFINN (-5 to +5)
  afinn_lex <- get_sentiments("afinn")
  afinn_scores <- tokens %>%
    inner_join(afinn_lex, by = "word") %>%
    group_by(id) %>%
    summarise(afinn_score = mean(value), .groups = "drop")

  # sentimentr — sentence-level, averages to document
  sr_scores <- df %>%
    mutate(sentimentr_score = vapply(text, function(t) {
      tryCatch({
        s <- sentiment_by(t)
        if (nrow(s) == 0L) return(NA_real_)
        mean(s$ave_sentiment, na.rm = TRUE)
      }, error = function(e) NA_real_)
    }, numeric(1)))

  df %>%
    left_join(bing_scores,   by = "id") %>%
    left_join(afinn_scores,  by = "id") %>%
    left_join(sr_scores %>% select(id, sentimentr_score), by = "id") %>%
    mutate(
      bing_score       = replace_na(bing_score, 0),
      afinn_score      = replace_na(afinn_score, 0),
      sentimentr_score = replace_na(sentimentr_score, 0),
      mean_score       = (scales::rescale(bing_score, to = c(-1, 1)) +
                          scales::rescale(afinn_score, to = c(-1, 1)) +
                          sentimentr_score) / 3,
      sentiment_label  = case_when(
        mean_score >  0.1 ~ "Positive",
        mean_score < -0.1 ~ "Negative",
        TRUE              ~ "Neutral"
      )
    )
}

# ---------------------------------------------------------------------------
# Topic modelling
# ---------------------------------------------------------------------------

#' Run LDA on a text tibble. Returns a list: model, top_terms tibble.
run_lda <- function(df, k = DEFAULT_N_TOPICS, custom_stopwords = character(0)) {
  if (nrow(df) < k) {
    return(list(model = NULL, top_terms = NULL,
                error = paste("Need at least", k, "documents for", k, "topics.")))
  }

  std_stops <- bind_rows(
    stop_words,
    tibble(word = custom_stopwords, lexicon = "custom")
  )

  dtm <- df %>%
    select(id, text) %>%
    unnest_tokens(word, text) %>%
    anti_join(std_stops, by = "word") %>%
    filter(str_length(word) > 2, !str_detect(word, "^\\d+$")) %>%
    count(id, word) %>%
    filter(n >= 1L) %>%
    cast_dtm(id, word, n)

  if (nrow(dtm) < k || ncol(dtm) < 5L) {
    return(list(model = NULL, top_terms = NULL,
                error = "Not enough unique terms for topic modelling after stopword removal."))
  }

  model <- tryCatch(
    LDA(dtm, k = k, control = list(seed = LDA_SEED)),
    error = function(e) NULL
  )
  if (is.null(model)) {
    return(list(model = NULL, top_terms = NULL, error = "LDA failed to converge."))
  }

  top_terms <- tidy(model, matrix = "beta") %>%
    group_by(topic) %>%
    slice_max(beta, n = 15) %>%
    ungroup() %>%
    mutate(topic = paste("Topic", topic))

  list(model = model, top_terms = top_terms, error = NULL)
}
