# =============================================================================
# Language Diversity in the USA — interactive Shiny app
# Data: ACS 5-year (2024) Table B16001, Language Spoken at Home
#
# Deploy: run the app once locally so data/b16001_2024.rds is created, then deploy
# app.R together with the data/ folder (no API key or Census access needed at runtime).
# Setup (once):
#   install.packages(c("shiny","tidyverse","tidycensus","tigris","sf",
#                      "ggiraph","scales"))
#   tidycensus::census_api_key("YOUR_KEY", install = TRUE)
#
# Language counts are computed at startup from the cached table, so changing a
# threshold never requires re-downloading data.
# First launch downloads the data and caches it to data/b16001_2024.rds.
# =============================================================================

library(shiny)
library(tidyverse)
library(sf)
library(ggiraph)
library(scales)


# ---- Style guide (edit here) -------------------------------------------------
BASE_COLOR   <- "#861657"   # base visualization color
NATIVE_COLOR <- "#E03616"   # native North American languages
SELECT_COLOR <- "#FDB863"   # selected-state highlight
PAGE_BG      <- "#FFFFFF"   # page background
parchment    <- "#F7F4F0"   # detail-card background
parchment_dk <- "#ECE7C6"   # card borders / dividers (darker shade of parchment)
ink          <- "#420C14"   # primary text
walnut       <- "#7D4C54"   # secondary text
# Map gradient: pale lavender -> purple -> base color (leans purple, ends at base)
MAP_RAMP     <- c("#F1E8F4", "#CDB1DF", "#9A55B0", BASE_COLOR)
HEAD_FONT    <- "Montserrat, 'Helvetica Neue', Arial, sans-serif"   # titles / headings
BODY_FONT    <- "Roboto, 'Helvetica Neue', Arial, sans-serif"        # body / chart text
MAP_TEXT     <- 0.9   # text_multi for the map (theme default of 2 is sized for large static exports)
BAR_TEXT     <- 0.8   # text_multi for the bar chart (theme_lang: axis text = 12 x this, titles 14 x this)

ACS_YEAR          <- 2024
MIN_SPEAKERS_DIST <- 1000   # min speakers for a language to be "distinctive"
LOG_SCALE         <- FALSE  # lollipop axis: FALSE = linear (default), TRUE = log10
MAP_MIN_PER100K   <- 10     # map counts languages with MORE than this many speakers per 100k


# ---- Fonts for the SVG charts (ggiraph) --------------------------------------
# Registers Google Fonts so the SVG embeds them; needs internet at startup.
invisible(try(gdtools::register_gfont("Roboto"), silent = TRUE))
invisible(try(gdtools::register_gfont("Montserrat"), silent = TRUE))

# ---- Custom theme ------------------------------------------------------------
theme_lang <- function(grid_x = TRUE, grid_y = TRUE, text_multi = 2) {
  gridline_x <- if (isTRUE(grid_x)) element_line() else element_blank()
  gridline_y <- if (isTRUE(grid_y)) element_line() else element_blank()
  theme_minimal(
    base_family = "Roboto",
    ink = ink
  ) +
    theme(
      plot.margin = margin(l = 20, r = 20, t = 20, b = 20),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(
        size = 24*text_multi, face = "bold", family = "Montserrat",
        margin = margin(b = 10)
      ),
      plot.subtitle = element_text(
        size = 16*text_multi, color = walnut, face = "plain",
        margin = margin(b = 10)
      ),
      plot.caption = element_text(
        size = 12*text_multi, color = walnut, face = "italic",
        margin = margin(t = 10)
      ),
      axis.title = element_text(face = "plain", size = 14*text_multi),
      axis.title.x = element_text(margin = margin(t = 20)),
      axis.text = element_text(face = "plain", size = 12*text_multi),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = gridline_x,
      panel.grid.major.y = gridline_y,
      legend.text = element_text(face = "plain", size = 12*text_multi),
      legend.title = element_text(face = "plain", size = 14*text_multi),
      legend.background = element_rect(fill = parchment),
      legend.position = "inside",
      legend.position.inside = c(0.95, 0.05),
      legend.justification.inside = c(1, 0)
    )
}

# Slim bar legend key (a thin horizontal bar instead of a full square swatch)
draw_key_slim <- function(data, params, size) {
  grid::rectGrob(height = grid::unit(0.3, "npc"),
                 gp = grid::gpar(col = NA, fill = data$fill, lineend = "butt"))
}

# ---- Data prep ---------------------------------------------------------------
load_language_data <- function() {
  cache <- file.path("data", "b16001_2024.rds")
  if (file.exists(cache)) return(readRDS(cache))
  # Only reached when no cache is deployed: needs tidycensus, tigris + a Census API key
  options(tigris_use_cache = TRUE)
  
  raw <- tidycensus::get_acs(geography = "state", table = "B16001", year = ACS_YEAR,
                             survey = "acs5", cache_table = TRUE)
  
  meta <- tidycensus::load_variables(ACS_YEAR, "acs5", cache = TRUE) |>
    filter(str_detect(name, "^B16001_")) |>
    select(variable = name, label)
  
  # Label depth: 2 = Total, 3 = a language (or "only English"),
  # 4 = English-ability sub-rows (not used here)
  parsed <- raw |>
    filter(NAME != "Puerto Rico") |>
    inner_join(meta, by = "variable") |>
    mutate(parts = str_split(label, "!!"),
           depth = lengths(parts),
           lang  = map_chr(parts, ~ if (length(.x) >= 3) str_remove(.x[[3]], ":$")
                           else NA_character_))
  
  pop <- parsed |> filter(depth == 2) |> select(GEOID, NAME, pop5 = estimate)
  eng <- parsed |> filter(depth == 3, str_detect(lang, regex("only English", TRUE))) |>
    select(GEOID, english = estimate)
  lang_state <- parsed |>
    filter(depth == 3, !str_detect(lang, regex("only English", TRUE))) |>
    select(GEOID, NAME, lang, speakers = estimate) |>
    left_join(pop |> select(GEOID, pop5), by = "GEOID")
  
  # National totals = sum of the 50 states + DC
  lang_usa <- lang_state |>
    group_by(lang) |>
    summarise(speakers = sum(speakers), .groups = "drop") |>
    mutate(GEOID = "00", NAME = "USA", pop5 = sum(pop$pop5))
  
  flag <- function(df) {
    df |>
      mutate(per100k  = speakers / pop5 * 1e5,
             native   = str_detect(lang, "Navajo|Native North American"),
             # catch-all categories ("Other Asian languages", etc.) are not
             # single languages, so they're excluded from rankings & counts.
             # "Other Native North American" is kept on purpose.
             residual = str_detect(lang, regex("^Other|unspecified", TRUE)) & !native)
  }
  
  lang_all <- bind_rows(lang_state, lang_usa) |>
    flag() |>
    group_by(lang) |>
    mutate(usa_rate = per100k[NAME == "USA"],
           lq = per100k / usa_rate) |>
    ungroup()
  
  summ <- bind_rows(pop, tibble(GEOID = "00", NAME = "USA", pop5 = sum(pop$pop5))) |>
    left_join(bind_rows(eng, tibble(GEOID = "00", english = sum(eng$english))),
              by = "GEOID") |>
    mutate(non_eng = pop5 - english)
  
  geo <- tigris::states(cb = TRUE, resolution = "20m") |>
    filter(GEOID %in% summ$GEOID) |>
    tigris::shift_geometry() |>        # moves AK & HI into insets below the lower 48
    select(GEOID)
  
  out <- list(lang = lang_all, summ = summ, geo = geo)
  dir.create("data", showWarnings = FALSE)
  saveRDS(out, cache)
  out
}

dat       <- load_language_data()
lang_all  <- dat$lang

# Diversity counts are computed here (not cached) so thresholds are easy to change.
#   n_map = languages with MORE than MAP_MIN_PER100K speakers per 100k (map colour)
#   n_all = every language category with at least one reported speaker (detail card)
# Catch-all "Other ..." categories are not counted (except Other Native North American).
div_tbl <- lang_all |>
  group_by(NAME) |>
  summarise(n_map = sum(!residual & per100k > MAP_MIN_PER100K),
            n_all = sum(!residual & speakers > 0), .groups = "drop")
summ <- dat$summ |>
  select(-any_of(c("n_lang", "n_map", "n_all"))) |>
  left_join(div_tbl, by = "NAME")
geo  <- dat$geo |> select(GEOID) |> left_join(summ, by = "GEOID")
state_choices <- c("USA", sort(setdiff(summ$NAME, "USA")))

# ---- UI ----------------------------------------------------------------------
css <- sprintf("
@import url('https://fonts.googleapis.com/css2?family=Montserrat:wght@600;700&family=Roboto:ital,wght@0,400;0,700;1,400&display=swap');
html { font-size:112%%; }
body { background:%1$s; color:%2$s; font-family:%3$s; }
.wrap { max-width:1200px; margin:0 auto; padding:24px 16px 40px; }
h1,h2,h3,h4 { font-family:%4$s; font-weight:700; color:%2$s; margin:0; }
.title-row { display:flex; align-items:center; flex-wrap:wrap; gap:14px; }
.title-row h1 { font-size:2.3rem; }
.title-row .form-group { margin:0; }
.title-row .form-group { max-width:100%%; }
.title-row .selectize-input { font-family:%4$s; font-size:2rem; font-weight:700; color:%2$s;
  background:%1$s; border:2px solid %6$s; border-radius:4px; padding:2px 14px; box-shadow:none; }
.title-row .selectize-input .item { font-size:2rem; font-weight:700; line-height:1.25; }
.title-row .selectize-input input { font-size:1rem; }
.selectize-dropdown, .selectize-dropdown .option { font-family:%3$s; font-size:1rem; font-weight:400; color:%2$s; }
.selectize-dropdown .active { background:%8$s; color:%2$s; }
.sub { color:%6$s; font-style:normal; font-weight:400; margin:6px 0 0; font-size:1rem; }
.top { display:grid; grid-template-columns:1.95fr 1fr; gap:24px; align-items:start; margin-top:18px; }
.card-box { background:%8$s; border:2px solid %5$s; border-radius:6px; padding:clamp(12px, 1.5vw, 18px) clamp(14px, 1.7vw, 20px); }
.chart-full { margin-top:28px; }
@media (max-width:850px){ .top{ grid-template-columns:1fr; } }
.detail-head { display:flex; justify-content:space-between; align-items:center; flex-wrap:nowrap; gap:10px; }
.detail-head h3 { font-size:clamp(1.25rem, 1.9vw, 1.7rem); line-height:1.1; min-width:0; min-height:2.2em; display:flex; align-items:center; }
.detail-head .shiny-input-container { flex:0 0 auto; width:auto; }
.detail-head .form-group { margin:0; }
.shiny-options-group { display:flex; flex-wrap:nowrap; border:1.5px solid %6$s; border-radius:20px; overflow:hidden; }
.radio-inline { margin:0 !important; padding:0 !important; }
.radio-inline input { display:none; }
.radio-inline span { display:block; padding:2px 9px; font-size:.78rem; white-space:nowrap; cursor:pointer; }
.radio-inline:has(input:checked) span { background:%7$s; color:#fff; }
.stat { margin-top:14px; }
.stat-num { font-family:%4$s; font-size:clamp(1.7rem, 2.5vw, 2.2rem); font-weight:700; color:%7$s; line-height:1.1; }
.stat-lab { color:%6$s; font-size:clamp(.78rem, 1vw, .9rem); line-height:1.3; min-height:2.6em; }
.distinct { margin-top:16px; border-top:2px solid %5$s; padding-top:14px; }
.distinct h4 { font-size:clamp(1rem, 1.3vw, 1.15rem); }
.distinct .lang { font-family:%4$s; font-size:clamp(1.1rem, 1.6vw, 1.3rem); font-weight:700; color:%7$s; margin-top:6px; line-height:1.15; min-height:2.3em; }
.distinct .stat-lab { min-height:3.9em; }
.caption { margin-top:22px; font-size:.85rem; font-style:italic; color:%6$s; border-top:1px solid %6$s; padding-top:10px; }
",
               PAGE_BG, ink, BODY_FONT, HEAD_FONT, parchment_dk, walnut, BASE_COLOR, parchment)

ui <- fluidPage(
  tags$head(tags$style(HTML(css)), tags$title("Language Diversity in the USA")),
  div(class = "wrap",
      
      # Header: title + state dropdown
      div(class = "title-row",
          h1("Language Diversity in"),
          selectInput("state_pick", NULL, choices = state_choices,
                      selected = "USA", selectize = TRUE, width = "470px")),
      p(class = "sub",
        "Map shows the number of languages with more than ",
        MAP_MIN_PER100K, " speakers per 100k people. Click a state or use the dropdown."),
      
      # Map (left) + state detail card (right)
      div(class = "top",
          div(class = "map-col", girafeOutput("map", width = "100%")),
          div(class = "card-box",
              div(class = "detail-head",
                  h3(textOutput("detail_name", inline = TRUE)),
                  radioButtons("metric", NULL, inline = TRUE,
                               choices = c("Per 100k" = "per100k", "Raw #" = "raw"))),
              uiOutput("detail"))),
      
      # Lollipop chart, full width
      div(class = "chart-full",
          uiOutput("bar_title"),
          girafeOutput("bars", width = "100%")),
      
      div(class = "caption",
          "Source: U.S. Census Bureau, American Community Survey 2020\u20132024 5-Year ",
          "Estimates, Table B16001 (Language Spoken at Home by Ability to Speak English, ",
          "population 5 years and over). A \u201cspeaker\u201d is a resident age 5+ who reports ",
          "speaking that language at home, regardless of English ability. Languages are ",
          "Census groupings (e.g., \u201cChinese\u201d includes Mandarin and Cantonese); catch-all ",
          "\u201cOther\u2026\u201d categories are excluded from rankings and language counts, except ",
          "\u201cOther Native North American languages.\u201d The map counts languages with more than ",
          MAP_MIN_PER100K, " speakers per 100k residents; \u201cunique languages spoken\u201d counts every ",
          "listed language with at least one reported speaker. Per-100k rates use residents 5+. ",
          "Estimates carry margins of error, which matter most in small states.")
  )
)

# ---- Server ------------------------------------------------------------------
server <- function(input, output, session) {
  
  # Single source of truth for the selection; the map and dropdown both write to it
  selected <- reactiveVal("USA")
  
  map_sel <- function() {
    s <- input$map_selected
    if (length(s) == 0) "USA" else s[[1]]
  }
  
  # Map click -> selection. Clicking the selected state clears the map's
  # selection (ggiraph single-select toggles), which we treat as "reset to USA".
  observeEvent(input$map_selected, {
    if (!identical(map_sel(), selected())) selected(map_sel())
  }, ignoreNULL = FALSE)
  
  # Dropdown -> selection
  observeEvent(input$state_pick, {
    if (!identical(input$state_pick, selected())) selected(input$state_pick)
  })
  
  # Selection -> push to whichever control didn't originate the change
  observeEvent(selected(), {
    if (!identical(input$state_pick, selected()))
      updateSelectInput(session, "state_pick", selected = selected())
    if (!identical(map_sel(), selected()))
      session$sendCustomMessage("map_set",
                                if (selected() == "USA") character(0) else selected())
  }, ignoreInit = TRUE)
  
  # ---- Map ----
  output$map <- renderGirafe({
    g <- geo |>
      mutate(tip = sprintf("<strong>%s</strong><br>%s languages with &gt;%s speakers per 100k",
                           NAME, n_map, MAP_MIN_PER100K))
    
    # Bin the counts into equal-width steps (up to 5) for a stepped legend.
    rng   <- range(g$n_map)
    nb    <- max(1, min(5, diff(rng) + 1))
    edges <- unique(round(seq(rng[1], rng[2] + 1, length.out = nb + 1)))
    lows  <- edges[-length(edges)]
    highs <- edges[-1] - 1
    bin_labels <- ifelse(lows == highs, lows, paste0(lows, "\u2013", highs))
    g$bin <- factor(findInterval(g$n_map, edges, rightmost.closed = TRUE),
                    levels = seq_along(lows), labels = bin_labels)
    bin_cols <- scales::colour_ramp(MAP_RAMP)(seq(0, 1, length.out = length(bin_labels)))
    names(bin_cols) <- bin_labels
    
    p <- ggplot(g) +
      geom_sf_interactive(aes(fill = bin, tooltip = tip, data_id = NAME),
                          color = PAGE_BG, linewidth = 0.35,
                          key_glyph = draw_key_slim) +
      coord_sf(datum = NA, expand = FALSE) +      # datum = NA removes the lat/long graticule
      scale_fill_manual(values = bin_cols, drop = FALSE,
                        name = sprintf("Languages with >%s speakers per 100k",
                                       MAP_MIN_PER100K),
                        guide = guide_legend(nrow = 1, byrow = TRUE,
                                             title.position = "top")) +
      theme_lang(grid_x = FALSE, grid_y = FALSE, text_multi = MAP_TEXT) +
      theme(axis.text = element_blank(), axis.title = element_blank(),
            panel.grid = element_blank(),
            plot.background = element_rect(fill = NA, color = NA),
            plot.margin = margin(0, 0, 0, 0),
            # stepped legend below the map (outside the panel, covers nothing)
            legend.position = "bottom",
            legend.justification = "left",
            legend.location = "plot",
            legend.direction = "horizontal",
            legend.background = element_rect(fill = NA, color = NA),
            legend.margin = margin(8, 0, 0, 0),
            legend.title.position = "top",
            legend.title = element_text(size = 10.5 * MAP_TEXT, hjust = 0),
            legend.text = element_text(size = 9.5 * MAP_TEXT),
            legend.text.position = "bottom",
            legend.key.width = unit(38, "pt"),       # each step is its own slim bar
            legend.key.height = unit(10, "pt"),
            legend.key.spacing.x = unit(8, "pt"))    # clear gap between the steps
    
    girafe(ggobj = p, width_svg = 8, height_svg = 5.6,
           options = list(
             opts_sizing(rescale = TRUE, width = 1),
             opts_hover(css = sprintf("stroke:%s;stroke-width:1.6px;cursor:pointer;", ink)),
             opts_selection(type = "single", only_shiny = TRUE,
                            css = sprintf("fill:%s;stroke:%s;stroke-width:2px;",
                                          SELECT_COLOR, ink)),
             opts_tooltip(css = sprintf(
               "background:%s;color:%s;border:1px solid %s;padding:6px 10px;border-radius:4px;font-family:Roboto,sans-serif;font-size:15px;",
               parchment, ink, walnut), use_fill = FALSE)
           ))
  })
  
  # ---- Detail panels ----
  nm_label <- reactive(if (selected() == "USA") "the USA" else selected())
  
  output$detail_name <- renderText(selected())
  
  output$bar_title <- renderUI({
    tagList(h3(paste("Top 10 languages spoken in", nm_label())),
            p(class = "sub", if (LOG_SCALE) "Log scale for display; hover for exact numbers" else "Hover for exact numbers"))
  })
  
  output$bars <- renderGirafe({
    per100 <- input$metric == "per100k"
    d <- lang_all |>
      filter(NAME == selected(), !residual) |>
      slice_max(speakers, n = 10, with_ties = FALSE) |>
      mutate(value = if (per100) per100k else speakers,
             pos   = n():1,
             tip   = sprintf("<strong>%s</strong><br>%s %s", lang,
                             comma(round(value)),
                             if (per100) "speakers per 100k residents" else "speakers"))
    
    # Bars start at 0 (linear) or at a floor below the smallest value (log)
    if (LOG_SCALE) {
      xmin <- min(d$value) / 4
      xmax <- max(d$value) * 1.1
    } else {
      xmin <- 0
      xmax <- max(d$value) * 1.05
    }
    
    # Major ticks for the x axis, labelled 1K / 1M style
    brks <- if (LOG_SCALE) scales::breaks_log(n = 5)(c(xmin, max(d$value)))
    else scales::breaks_extended(n = 5)(c(0, max(d$value)))
    brks <- brks[brks >= xmin & brks <= xmax]
    x_lab <- scales::label_number(scale_cut = scales::cut_short_scale())
    
    p <- ggplot(d) +
      geom_rect_interactive(
        aes(xmin = xmin, xmax = value, ymin = pos - 0.36, ymax = pos + 0.36,
            fill = native, tooltip = tip, data_id = lang),
        key_glyph = draw_key_slim) +
      scale_fill_manual(values = c(`FALSE` = BASE_COLOR, `TRUE` = NATIVE_COLOR),
                        labels = c(`FALSE` = "Language",
                                   `TRUE`  = "Native North American language"),
                        name = NULL,
                        # legend only appears when the chart includes a native language
                        guide = if (any(d$native)) "legend" else "none") +
      { if (LOG_SCALE) scale_x_log10(limits = c(xmin, xmax), breaks = brks, labels = x_lab, expand = c(0, 0))
        else scale_x_continuous(limits = c(xmin, xmax), breaks = brks, labels = x_lab, expand = c(0, 0)) } +
      # language labels on the left, as y axis text (theme_lang styling)
      scale_y_continuous(breaks = d$pos, labels = d$lang,
                         limits = c(0.4, nrow(d) + 0.6), expand = c(0, 0)) +
      labs(x = if (per100) "Speakers per 100k residents" else "Speakers", y = NULL) +
      theme_lang(grid_x = TRUE, grid_y = FALSE, text_multi = BAR_TEXT) +
      theme(plot.margin = margin(5, 10, 5, 5),
            plot.background = element_rect(fill = NA, color = NA),
            # legend: no parchment fill, separate slim bars
            legend.background = element_rect(fill = NA, color = NA),
            legend.key.width = unit(1.8, "lines"),
            legend.key.spacing.y = unit(10, "pt"))
    
    girafe(ggobj = p, width_svg = 11, height_svg = 4.5,
           options = list(
             opts_sizing(rescale = TRUE, width = 1),
             opts_hover(css = "opacity:1;cursor:pointer;"),
             opts_hover_inv(css = "opacity:0.35;"),
             opts_selection(type = "none"),
             opts_tooltip(css = sprintf(
               "background:%s;color:%s;border:1px solid %s;padding:6px 10px;border-radius:4px;font-family:Roboto,sans-serif;font-size:15px;",
               parchment, ink, walnut), use_fill = FALSE)
           ))
  })
  
  output$detail <- renderUI({
    per100 <- input$metric == "per100k"
    s <- summ |> filter(NAME == selected())
    
    big <- if (per100) comma(round(s$non_eng / s$pop5 * 1e5)) else comma(s$non_eng)
    lab <- if (per100) "non-English speakers per 100k residents"
    else "non-English speakers"
    
    # "What's distinctive"
    if (selected() == "USA") {
      top <- lang_all |>
        filter(NAME == "USA", !residual, lang != "Spanish") |>
        slice_max(speakers, n = 1, with_ties = FALSE)
      dist_html <- tagList(
        div(class = "lang", top$lang),
        div(class = "stat-lab", "Most widely spoken language after English and Spanish (",
            if (per100) paste0(comma(round(top$per100k)), " per 100k") else
              paste0(comma(top$speakers), " speakers"), ")"))
    } else {
      # Only languages MORE common here than the national average (lq > 1)
      top <- lang_all |>
        filter(NAME == selected(), !residual, speakers >= MIN_SPEAKERS_DIST, lq > 1) |>
        slice_max(lq, n = 1, with_ties = FALSE)
      dist_html <- if (nrow(top) == 0) {
        tagList(div(class = "lang", "\u2014"),
                div(class = "stat-lab", "No language here is more common than the national average."))
      } else {
        tagList(
          div(class = "lang", top$lang),
          div(class = "stat-lab",
              sprintf("%.1f\u00d7 more common here than nationally (%s vs. %s per 100k)",
                      top$lq, comma(round(top$per100k)), comma(round(top$usa_rate)))))
      }
    }
    
    tagList(
      div(class = "stat", div(class = "stat-num", big), div(class = "stat-lab", lab)),
      div(class = "stat", div(class = "stat-num", s$n_all),
          div(class = "stat-lab", "Unique languages spoken")),
      div(class = "distinct", h4("What\u2019s distinctive"), dist_html)
    )
  })
}

shinyApp(ui, server)