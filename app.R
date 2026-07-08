# ============================================================================
# Dashboard Denggi KK USM
# Live REDCap -> Shiny dashboard for dengue case notifications.
#
# Stack: tidyverse + shiny + bslib (+ REDCapR, DT, thematic, scales)
# Data : REDCap project at REDCAP_URL, read via the API token in REDCAP_TOKEN.
#
# Credentials are read from a git-ignored .Renviron file:
#   REDCAP_URL   = https://redcapkk.usm.my/api/
#   REDCAP_TOKEN = <your API token>
# See .Renviron.example. NEVER hard-code the token here.
# ============================================================================

library(shiny)
library(bslib)
library(tidyverse)   # dplyr, tidyr, stringr, ggplot2, purrr, forcats, ...
library(REDCapR)
library(DT)
library(thematic)
library(scales)

# ---- ggplot inherits the bslib theme (fonts + colours) --------------------
thematic_shiny(font = "auto")

# ---------------------------------------------------------------------------
# 1. Credentials
# ---------------------------------------------------------------------------
REDCAP_URL   <- Sys.getenv("REDCAP_URL")
REDCAP_TOKEN <- Sys.getenv("REDCAP_TOKEN")

if (!nzchar(REDCAP_URL) || !nzchar(REDCAP_TOKEN)) {
  stop(
    "REDCAP_URL and/or REDCAP_TOKEN are not set.\n",
    "Copy .Renviron.example to .Renviron, fill in your values, then restart R.",
    call. = FALSE
  )
}

# ---------------------------------------------------------------------------
# 2. Field configuration (derived from the REDCap data dictionary)
# ---------------------------------------------------------------------------
# The field literally named `gejala` is a DATE (symptom-onset). The symptom
# checkboxes are gejala3 / pendarahan / warning. Change defaults here if needed.
NAME_FIELD     <- "name"       # patient name (identifier) -> name search
DATE_FIELDS    <- c("Tarikh Laporan"      = "tarikh2",
                    "Tarikh Gejala Mula"  = "gejala")
SYMPTOM_FIELDS <- c("Gejala Pendarahan"   = "pendarahan",
                    "Gejala Umum"         = "gejala3",
                    "Tanda-tanda Amaran"  = "warning")
DEFAULT_DATE_FIELD    <- "tarikh2"       # report/notification date
DEFAULT_SYMPTOM_FIELD <- "pendarahan"    # bleeding symptoms

# Columns shown in the case table (label = display name)
TABLE_COLS <- c("ID" = "record_id", "Nama" = "name", "PTJ" = "ptj",
                "Lokasi" = "lokasi", "Tarikh Laporan" = "tarikh2",
                "Tarikh Gejala" = "gejala", "Pelapor" = "pelapor")

# ---------------------------------------------------------------------------
# 3. REDCap helpers
# ---------------------------------------------------------------------------

# Data dictionary (metadata) — static, fetched once at startup.
fetch_metadata <- function() {
  REDCapR::redcap_metadata_read(
    redcap_uri = REDCAP_URL, token = REDCAP_TOKEN, verbose = FALSE
  )$data
}

# All records as character columns (predictable: dates = "yyyy-mm-dd",
# checkboxes = "0"/"1"), guessing disabled. Uses a single API call
# (oneshot) and raises a clear error if REDCap reports failure (e.g. a
# 429 rate-limit) instead of silently returning an empty dashboard.
fetch_records <- function() {
  res <- REDCapR::redcap_read_oneshot(
    redcap_uri = REDCAP_URL, token = REDCAP_TOKEN,
    guess_type = FALSE, verbose = FALSE
  )
  if (!isTRUE(res$success)) {
    stop("REDCap gagal memulangkan rekod. ", res$outcome_messages, call. = FALSE)
  }
  as_tibble(res$data)
}

# code -> label map for a categorical/checkbox field, parsed from the
# "1, Petichae | 2, Purpura | ..." metadata string.
choice_map <- function(meta, field) {
  raw <- meta %>%
    filter(field_name == field) %>%
    pull(select_choices_or_calculations)
  if (length(raw) == 0 || is.na(raw) || !nzchar(raw)) {
    return(tibble(code = character(), label = character()))
  }
  str_split(raw, "\\s*\\|\\s*")[[1]] %>%
    tibble(pair = .) %>%
    separate(pair, into = c("code", "label"), sep = ",", extra = "merge") %>%
    mutate(across(everything(), str_trim))
}

# Turn a checkbox field into a long tibble: one row per (record x selected
# symptom), with the human-readable label. Works off the `field___<code>`
# columns that REDCap exports.
symptom_long <- function(df, meta, field) {
  cols <- names(df)[str_detect(names(df), paste0("^", field, "___"))]
  if (length(cols) == 0) return(tibble(record_id = character(), symptom = character()))
  cmap <- choice_map(meta, field)
  df %>%
    select(record_id, all_of(cols)) %>%
    pivot_longer(all_of(cols), names_to = "col", values_to = "checked") %>%
    filter(checked %in% c("1", 1, TRUE)) %>%
    mutate(code = str_remove(col, paste0("^", field, "___"))) %>%
    left_join(cmap, by = "code") %>%
    mutate(symptom = coalesce(label, code)) %>%
    select(record_id, symptom)
}

# ---------------------------------------------------------------------------
# 4. Startup data pull
# ---------------------------------------------------------------------------
# Retry a REDCap call a few times to ride out transient rate-limits (429).
with_retry <- function(fn, tries = 3, wait = 3) {
  for (i in seq_len(tries)) {
    out <- tryCatch(fn(), error = function(e) e)
    if (!inherits(out, "error")) return(out)
    if (i < tries) { message("REDCap retry ", i, ": ", conditionMessage(out)); Sys.sleep(wait) }
    else stop(out)
  }
}

message("Connecting to REDCap: ", REDCAP_URL)
META         <- with_retry(fetch_metadata)
initial_recs <- with_retry(fetch_records)
message("Loaded ", nrow(initial_recs), " records, ", nrow(META), " fields.")

# Nice labels for the symptom-group titles
sym_label <- function(field) names(SYMPTOM_FIELDS)[SYMPTOM_FIELDS == field]

# ---------------------------------------------------------------------------
# 5. UI
# ---------------------------------------------------------------------------
theme <- bs_theme(
  version   = 5,
  bootswatch = "flatly",
  primary   = "#0072B2",   # clinical blue
  secondary = "#009E73",   # teal
  base_font = font_google("Source Sans Pro"),
  heading_font = font_google("Source Sans Pro")
)

ui <- page_navbar(
  title = "Dashboard Denggi KK USM",
  theme = theme,
  fillable = TRUE,

  sidebar = sidebar(
    title = "Penapis (Filters)",
    width = 320,
    open = "desktop",

    textInput("name_search", "Cari Nama", placeholder = "Taip nama..."),

    selectInput("date_field", "Medan Tarikh", choices = DATE_FIELDS,
                selected = DEFAULT_DATE_FIELD),
    dateRangeInput("dates", "Julat Tarikh",
                   format = "dd-mm-yyyy", separator = " hingga ",
                   weekstart = 1),

    selectInput("symptom_field", "Kumpulan Gejala (carta)",
                choices = SYMPTOM_FIELDS, selected = DEFAULT_SYMPTOM_FIELD),

    hr(),
    actionButton("refresh", "Muat Semula Data",
                 icon = icon("rotate"), class = "btn-primary w-100"),
    div(class = "text-muted small mt-2", textOutput("last_sync"))
  ),

  # ---- Tab 1: Overview ----------------------------------------------------
  nav_panel(
    title = "Ringkasan",
    icon  = icon("chart-column"),

    layout_columns(
      fill = FALSE,
      col_widths = c(4, 4, 4),
      value_box("Jumlah Kes (ditapis)", textOutput("kpi_total"),
                showcase = icon("virus"), theme = "primary"),
      value_box("Julat Tarikh", textOutput("kpi_range"),
                showcase = icon("calendar-days"), theme = "secondary"),
      value_box("Gejala Terbanyak", textOutput("kpi_top"),
                showcase = icon("notes-medical"), theme = "info")
    ),

    layout_columns(
      col_widths = c(6, 6),
      row_heights = "440px",

      card(
        full_screen = TRUE,
        card_header(textOutput("chart_title", inline = TRUE)),
        card_body(plotOutput("symptom_plot"))
      ),
      card(
        full_screen = TRUE,
        card_header("Senarai Kes"),
        card_body(DT::DTOutput("case_table"))
      )
    )
  ),

  # ---- Tab 2: Epidemic curve ---------------------------------------------
  nav_panel(
    title = "Trend Wabak",
    icon  = icon("chart-line"),

    layout_columns(
      fill = FALSE,
      col_widths = c(4, 4, 4),
      value_box("Jumlah Kes (ditapis)", textOutput("epi_kpi_total"),
                showcase = icon("virus"), theme = "primary"),
      value_box("Puncak Kes", textOutput("epi_kpi_peak"),
                showcase = icon("arrow-trend-up"), theme = "secondary"),
      value_box("Purata / Tempoh", textOutput("epi_kpi_mean"),
                showcase = icon("wave-square"), theme = "info")
    ),

    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Lengkung Wabak (Epidemic Curve)"),
        div(
          class = "ms-auto",
          selectInput("epi_unit", NULL,
                      choices = c("Harian" = "day", "Mingguan" = "week",
                                  "Bulanan" = "month"),
                      selected = "week", width = "140px")
        )
      ),
      card_body(plotOutput("epi_curve"))
    )
  ),

  # ---- About --------------------------------------------------------------
  nav_spacer(),
  nav_item(
    tags$a(icon("github"), "Repo",
           href = "https://github.com/drkamarul/Laporan_Denggi_KK",
           target = "_blank")
  )
)

# ---------------------------------------------------------------------------
# 6. Server
# ---------------------------------------------------------------------------
server <- function(input, output, session) {

  records   <- reactiveVal(initial_recs)
  last_sync <- reactiveVal(Sys.time())

  # -- Refresh from REDCap -------------------------------------------------
  observeEvent(input$refresh, {
    withProgress(message = "Memuat semula data dari REDCap...", value = 0.5, {
      tryCatch({
        records(fetch_records())
        last_sync(Sys.time())
        showNotification("Data dimuat semula.", type = "message")
      }, error = function(e) {
        showNotification(paste("Gagal muat semula:", conditionMessage(e)),
                         type = "error", duration = 8)
      })
    })
  })

  output$last_sync <- renderText({
    paste0("Kemaskini: ", format(last_sync(), "%d-%m-%Y %H:%M"),
           " • ", nrow(records()), " rekod")
  })

  # -- Parsed date column (reactive to the chosen date field) --------------
  date_vec <- reactive({
    fld <- input$date_field
    df  <- records()
    if (!fld %in% names(df)) return(as.Date(character(nrow(df))))
    suppressWarnings(as.Date(as.character(df[[fld]])))
  })

  # Seed / re-seed the date range whenever the field or data changes
  observeEvent(list(input$date_field, records()), {
    d <- date_vec()
    d <- d[!is.na(d)]
    if (length(d) == 0) return()
    updateDateRangeInput(session, "dates", start = min(d), end = max(d))
  })

  # -- Filtered records ----------------------------------------------------
  filtered <- reactive({
    df <- records()
    d  <- date_vec()

    keep <- rep(TRUE, nrow(df))

    # Name filter (case-insensitive contains; NA names excluded when searching)
    q <- str_trim(input$name_search %||% "")
    if (nzchar(q)) {
      keep <- keep & str_detect(coalesce(df[[NAME_FIELD]], ""),
                                regex(q, ignore_case = TRUE))
    }

    # Date-range filter (rows with a date inside [start, end]; NA dropped)
    rng <- input$dates
    if (!is.null(rng) && all(!is.na(rng))) {
      keep <- keep & !is.na(d) & d >= rng[1] & d <= rng[2]
    }

    df[keep, , drop = FALSE]
  })

  # -- Symptom long form for the current selection -------------------------
  sym_data <- reactive({
    symptom_long(filtered(), META, input$symptom_field)
  })

  # -- KPI value boxes -----------------------------------------------------
  output$kpi_total <- renderText(scales::comma(nrow(filtered())))

  output$kpi_range <- renderText({
    rng <- input$dates
    if (is.null(rng) || any(is.na(rng))) return("—")
    paste(format(rng[1], "%d/%m/%y"), "–", format(rng[2], "%d/%m/%y"))
  })

  output$kpi_top <- renderText({
    s <- sym_data()
    if (nrow(s) == 0) return("—")
    s %>% count(symptom, sort = TRUE) %>% slice(1) %>% pull(symptom)
  })

  # -- Bar chart -----------------------------------------------------------
  output$chart_title <- renderText(paste0("Kekerapan ", sym_label(input$symptom_field)))

  output$symptom_plot <- renderPlot({
    s <- sym_data()
    validate(need(nrow(s) > 0, "Tiada gejala direkod untuk penapis semasa."))

    s %>%
      count(symptom, sort = TRUE) %>%
      mutate(symptom = fct_reorder(symptom, n)) %>%
      ggplot(aes(x = n, y = symptom)) +
      geom_col(fill = "#0072B2", width = 0.7) +
      geom_text(aes(label = n), hjust = -0.25, size = 4) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(x = "Bilangan kes", y = NULL) +
      theme_minimal(base_size = 14) +
      theme(panel.grid.major.y = element_blank(),
            panel.grid.minor.x = element_blank())
  })

  # -- Case table ----------------------------------------------------------
  output$case_table <- DT::renderDT({
    df   <- filtered()
    cols <- TABLE_COLS[TABLE_COLS %in% names(df)]
    out  <- df[, cols, drop = FALSE]
    names(out) <- names(cols)
    DT::datatable(
      out,
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE,
                     language = list(search = "Cari:", emptyTable = "Tiada data")),
      class = "compact stripe hover"
    )
  })

  # -- Epidemic curve (Tab 2) ----------------------------------------------
  # Aggregate filtered cases into a complete time series over the chosen
  # date field, by day / epidemiological week (Mon-start) / month.
  epi_series <- reactive({
    fld <- input$date_field
    df  <- filtered()
    unit <- input$epi_unit %||% "week"

    d <- suppressWarnings(as.Date(as.character(df[[fld]])))
    d <- d[!is.na(d)]
    validate(need(length(d) > 0, "Tiada tarikh sah untuk penapis semasa."))

    period <- lubridate::floor_date(d, unit = unit, week_start = 1)
    counts <- tibble(period = period) %>% count(period, name = "n")

    # Fill gaps so the curve has no missing periods
    step <- switch(unit, day = "1 day", week = "1 week", month = "1 month")
    full <- tibble(period = seq(min(counts$period), max(counts$period), by = step))
    full %>% left_join(counts, by = "period") %>% mutate(n = coalesce(n, 0L))
  })

  unit_label <- function(u) switch(u, day = "Hari", week = "Minggu Epid", month = "Bulan")

  output$epi_kpi_total <- renderText(scales::comma(nrow(filtered())))

  output$epi_kpi_peak <- renderText({
    s <- epi_series(); top <- s %>% slice_max(n, n = 1, with_ties = FALSE)
    fmt <- switch(input$epi_unit %||% "week", day = "%d/%m/%y",
                  week = "%d/%m/%y", month = "%b %Y")
    paste0(top$n, " kes (", format(top$period, fmt), ")")
  })

  output$epi_kpi_mean <- renderText({
    s <- epi_series()
    paste0(round(mean(s$n), 1), " / ", unit_label(input$epi_unit %||% "week"))
  })

  output$epi_curve <- renderPlot({
    s    <- epi_series()
    unit <- input$epi_unit %||% "week"
    date_lab <- names(DATE_FIELDS)[DATE_FIELDS == input$date_field]
    brk <- switch(unit, day = "1 week", week = "1 week", month = "1 month")
    fmt <- switch(unit, day = "%d/%m", week = "%d/%m", month = "%b %y")

    ggplot(s, aes(x = period, y = n)) +
      geom_col(fill = "#0072B2", width = switch(unit, day = 0.8, week = 5, month = 20)) +
      scale_x_date(date_breaks = brk, date_labels = fmt) +
      scale_y_continuous(breaks = scales::breaks_pretty(),
                         expand = expansion(mult = c(0, 0.08))) +
      labs(x = paste0("Tempoh (", unit_label(unit), ") — ", date_lab),
           y = "Bilangan kes") +
      theme_minimal(base_size = 14) +
      theme(panel.grid.minor = element_blank(),
            axis.text.x = element_text(angle = 45, hjust = 1))
  })
}

shinyApp(ui, server)
