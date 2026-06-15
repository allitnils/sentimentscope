# SentimentScope

A production-ready R/Shiny dashboard for multi-method sentiment analysis, topic modelling, and text analytics. Ingest text from CSV uploads, direct paste, or RSS feeds — and explore sentiment, themes, and word patterns through interactive visualisations.

![R](https://img.shields.io/badge/R-%3E%3D4.2-blue) ![Shiny](https://img.shields.io/badge/Shiny-1.7%2B-brightgreen) ![License](https://img.shields.io/badge/license-MIT-lightgrey)

---

## Features

| Feature | Detail |
|---|---|
| **Multi-method sentiment** | Bing lexicon, AFINN scores, and sentimentr sentence-level scoring — run simultaneously, compared side by side |
| **Topic modelling** | Latent Dirichlet Allocation (LDA) with configurable topic count (2–10) and interactive top-terms browser |
| **Word cloud** | Interactive wordcloud2 with positive / negative / all toggle and custom stopwords |
| **Time series** | Sentiment trend over time when a `date` column is present |
| **RSS ingestion** | Paste any RSS/Atom feed URL — articles are fetched and analysed in real time |
| **CSV upload** | Upload your own data with columns `id`, `date`, `source`, `text` |
| **Export** | Download full scored results as CSV |

---

## Dashboard tabs

**1 — Overview**  
At-a-glance metrics: total texts, mean AFINN score, most positive and most negative entries. Sentiment distribution histogram across all three methods.

**2 — Sentiment Analysis**  
Searchable, sortable data table with per-sentence scores from all three lexicons. Optional time-series line chart if a `date` column is detected.

**3 — Topic Modelling**  
LDA topic browser — select a topic to see its top 15 terms as an interactive horizontal bar chart. Useful for identifying emerging themes in large corpora.

**4 — Word Cloud**  
Interactive wordcloud2. Toggle between all words, positive-sentiment words, or negative-sentiment words. Custom stopwords can be added in the Settings tab.

**5 — Upload / Settings**  
Data ingestion controls (CSV upload, text paste, RSS URL), topic count slider, lexicon selector, and custom stopword input.

---

## Installation

### Requirements

- R >= 4.2
- The following packages:

```r
install.packages(c(
  "shiny", "shinydashboard", "dplyr", "tidytext", "sentimentr",
  "ggplot2", "plotly", "wordcloud2", "topicmodels", "tidyr",
  "stringr", "DT", "readr", "httr", "xml2", "scales", "lubridate"
))
```

### Run locally

```r
shiny::runApp("path/to/sentimentscope")
```

Or from within the project directory:

```r
shiny::runApp()
```

The app opens on `http://127.0.0.1:PORT` and loads `data/sample_data.csv` automatically on startup.

---

## Input formats

### CSV upload

Your CSV must contain a `text` column. Optional but supported: `id`, `date` (ISO 8601 or `YYYY-MM-DD`), `source`.

```
id,date,source,text
1,2026-01-15,internal,"The new deployment pipeline has drastically reduced our release cycle."
2,2026-01-16,survey,"I find the remote work tooling overwhelming and unreliable."
```

### Text paste

Paste free-form text directly. Each paragraph or line break is treated as a separate document.

### RSS feed

Paste any valid RSS 2.0 or Atom feed URL. The app fetches `<title>` and `<description>` fields from each item and analyses them as individual texts.

---

## Deploy to shinyapps.io

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(name="<account>", token="<token>", secret="<secret>")
rsconnect::deployApp(appDir = "path/to/sentimentscope")
```

## Deploy to Posit Connect

```r
rsconnect::deployApp(
  appDir    = "path/to/sentimentscope",
  server    = "connect.yourorg.com",
  account   = "your-username"
)
```

---

## Project structure

```
sentimentscope/
├── global.R          ← libraries, constants, shared functions
├── ui.R              ← shinydashboard layout and all UI elements
├── server.R          ← reactive logic, data ingestion, outputs
├── data/
│   └── sample_data.csv   ← 20-row example dataset
└── DESCRIPTION           ← R package metadata for rsconnect
```

---

## Licence

MIT — fork freely, adapt to your use case.
