# =============================================================================
# Language map: interactive Shiny app
# Interactive map of language spoken at home (ACS Table B16001), by state.
# Data: ACS 5-year 2020-2024 (fixed). 50 states + DC.
#
# Deploy: run the app once locally so data/b16001_2024_langmap.rds is created, then
# deploy this file together with the data/ folder (no API key or Census access is
# needed at runtime).
# Setup (once):
#   install.packages(c("shiny", "bslib", "sf", "dplyr", "stringr", "ggplot2", "ggiraph",
#                      "tidycensus", "tigris", "lwgeom"))
#   tidycensus::census_api_key("YOUR_KEY", install = TRUE)   # then restart R
#
# First launch downloads the data and caches it to data/b16001_2024_langmap.rds.
# Delete that file to rebuild it.
# =============================================================================

library(shiny)
library(bslib)
library(sf)
library(dplyr)
library(stringr)
library(ggplot2)
library(ggiraph)

# ---- Design tokens from theme_lang ---------------------------------------------

ink <- "#420C14"
walnut <- "#7D4C54"
parchment <- "#F7F4F0"
parchment_dk <- "#ECE7C6"   # card borders / dividers (darker shade of parchment)
plum <- "#861657"



# Fonts (same stacks as app.R)
HEAD_FONT <- "Montserrat, 'Helvetica Neue', Arial, sans-serif"   # titles, headings, big numbers
BODY_FONT <- "Roboto, 'Helvetica Neue', Arial, sans-serif"       # body text

tokens_css <- paste0(
  ":root {",
  " --ink: ", ink, ";",
  " --walnut: ", walnut, ";",
  " --parchment: ", parchment, ";",
  " --parchment-dk: ", parchment_dk, ";",
  " --head-font: ", HEAD_FONT, ";",
  " --body-font: ", BODY_FONT, ";",
  " }"
)

ACS_YEAR <- 2024   # fixed: ACS 5-year 2020-2024

# ---- Palettes (used by the map and the legend) -------------------------------

#BASE_COLOR <- "#1F5673"
#pal_core <- c("#A8E0FF", "#85BCDA", "#6298B7", "#417694", BASE_COLOR)
#pal <- c("#E8F3FA", pal_core, "#102B3A")

BASE_COLOR <- "#861657"
pal <- c("#F1E8F4", "#CDB1DF", "#B483C8", "#9A55B0", "#903684", "#861657", "#4A0C30")

# Red: same structure, based on #E03616. Used for Native North American languages.
BASE_NATIVE <- "#E03616"
pal_native <- c("#F8EBE7", "#F7CDC5", "#F1A596", "#EB7C68", "#E55439", BASE_NATIVE)

HIGHLIGHT <- plum   # outline color for the selected state

# Upper end of the per-100K color scale (100,000 = everyone). The lower end is always 0.
# Set to NULL to scale each language to its own largest state instead.
PER100K_MAX <- NULL

# ---- Number formatting -------------------------------------------------------
# Totals: 1,234,567. Per-100K: one decimal below 10 so small languages don't show "0".
fmt_num <- function(x, per100k = FALSE) {
  if (per100k) {
    ifelse(x < 10,
           formatC(x, format = "f", digits = 1),
           formatC(x, format = "f", digits = 0, big.mark = ","))
  } else {
    formatC(x, format = "f", digits = 0, big.mark = ",")
  }
}

# Hex color -> CSS rgba() string, e.g. with_alpha("#F5EBDC", 0.9)
with_alpha <- function(col, alpha) {
  v <- grDevices::col2rgb(col)
  sprintf("rgba(%d,%d,%d,%s)", v[1], v[2], v[3], alpha)
}

# ---- Data: downloaded once, then cached ----------------------------------------
# The cache holds the language table and the shifted state shapes, so later launches
# (and a deployed copy) only read this file. It has its own name so it can't collide
# with another app's cache in the same data/ folder.
CACHE_FILE <- file.path("data", "b16001_2024_langmap.rds")

load_language_data <- function() {
  if (file.exists(CACHE_FILE)) return(readRDS(CACHE_FILE))
  
  # Only reached when no cache is deployed: needs tidycensus, tigris + a Census API key
  if (!nzchar(Sys.getenv("CENSUS_API_KEY"))) {
    stop("No Census API key found. Run tidycensus::census_api_key(\"YOUR_KEY\", install = TRUE), ",
         "restart R, and launch again to build the data cache.")
  }
  message("Building data cache (first launch only)...")
  options(tigris_use_cache = TRUE)
  library(lwgeom)
  
  # Language rows are the second level of the label hierarchy:
  #   "Estimate!!Total:!!Spanish:"  -> 2 "!!" separators
  lang_vars <- tidycensus::load_variables(ACS_YEAR, "acs5", cache = TRUE) |>
    filter(str_detect(name, "^B16001_"),
           str_count(label, "!!") == 2,
           !str_detect(label, "Speak only English")) |>   # remove this line to include English-only
    transmute(
      variable = name,
      language = label |> str_remove("^Estimate!!Total:!!") |> str_remove(":$")
    )
  
  # geography = "state" also returns Puerto Rico; drop it so the data is 50 states + DC
  raw <- tidycensus::get_acs(geography = "state", table = "B16001",
                             year = ACS_YEAR, survey = "acs5", cache_table = TRUE) |>
    filter(NAME != "Puerto Rico")
  
  # Denominator for "per 100,000": population age 5+ (B16001_001)
  pop <- raw |> filter(variable == "B16001_001") |> select(GEOID, pop = estimate)
  
  # Geometry: only the states in the data, with Alaska and Hawaii shifted into insets
  geo <- tigris::states(cb = TRUE, year = ACS_YEAR, resolution = "20m") |>
    filter(GEOID %in% pop$GEOID) |>
    tigris::shift_geometry() |>
    select(GEOID)
  
  lang <- raw |>
    inner_join(lang_vars, by = "variable") |>
    left_join(pop, by = "GEOID") |>
    mutate(per100k = estimate / pop * 1e5) |>
    select(GEOID, NAME, language, estimate, pop, per100k)
  
  out <- list(lang = lang, geo = geo)
  dir.create("data", showWarnings = FALSE)
  saveRDS(out, CACHE_FILE)
  out
}

dat       <- load_language_data()
lang      <- dat$lang
states_sf <- dat$geo

# Dropdown order: alphabetical, with "Other and unspecified languages" last.
# "Other X languages" entries sort under X (so "Other Asian languages" falls under A)
# but keep their full label. Selectize lets people type to search.
all_langs    <- unique(lang$language)
is_unspec    <- str_detect(all_langs, "^Other and unspecified")
middle       <- all_langs[!is_unspec]
middle       <- middle[str_order(str_remove(middle, "^Other "))]
lang_choices <- c(middle, all_langs[is_unspec])

# Languages that get the red palette. Names must match the ACS labels exactly;
# entries that don't appear in the table are simply ignored.
native_languages <- c(
  "Navajo",
  "Other Native languages of North America",   # B16001's label
  "Uto-Aztecan languages", "Dakota languages", "Apache languages",
  "Aleut languages", "Ojibwa"
)
native_found <- intersect(native_languages, lang_choices)
message("Native North American languages found in this table: ",
        if (length(native_found)) paste(native_found, collapse = "; ") else "none")
if (!length(native_found)) {
  warning("None of the native_languages entries match an ACS label. ",
          "Check `lang_choices` for the exact spelling.")
}

subtitle_txt <- paste0("Source: U.S. Census Bureau, American Community Survey ",
                       ACS_YEAR - 4, "\u2013", ACS_YEAR,
                       " 5-year estimates, Table B16001")

# ---- Styling -----------------------------------------------------------------
css <- paste0(
  "@import url('https://fonts.googleapis.com/css2?family=Montserrat:wght@600;700&family=Roboto:ital,wght@0,400;0,700;1,400&display=swap');\n",
  tokens_css, " :root { --base: ", BASE_COLOR, "; }", "
  html { font-size: 112%; }
  body { background: #f4f5f7; color: var(--ink); font-family: var(--body-font); }
  h1, h2, h3, h4 { font-family: var(--head-font); font-weight: 700; color: var(--ink); margin: 0; }
  .app { max-width: 1200px; margin: 20px auto; padding: 24px; background: white; }

  /* Title and language picker: Montserrat bold (title 2.3rem, dropdown 2rem) */
  .header { display: flex; align-items: center; flex-wrap: wrap; gap: 14px; }
  .title-box { font-family: var(--head-font); font-size: 2.3rem; font-weight: 700;
               color: var(--ink); white-space: nowrap; }
  .lang-select { flex: 1 1 560px; min-width: 0; }
  .lang-select .shiny-input-container { margin-bottom: 0; }
  .lang-select .selectize-input { font-family: var(--head-font); font-size: 2rem;
               font-weight: 700; color: var(--ink); background: #fff;
               border: 2px solid var(--walnut); border-radius: 4px;
               padding: 2px 14px; box-shadow: none; height: auto; }
  .lang-select .selectize-input .item { font-size: 2rem; font-weight: 700; line-height: 1.25;
               white-space: normal; overflow: visible; text-overflow: clip; }
  .lang-select .selectize-input input { font-size: 1rem; }
  .selectize-dropdown, .selectize-dropdown .option { font-family: var(--body-font);
               font-size: 1rem; font-weight: 400; color: var(--ink); }

  /* Subtitle: 1rem, plain, walnut. Toggle: pill, same as app.R */
  .subhead { display: flex; flex-wrap: wrap; justify-content: space-between;
             align-items: center; gap: 8px 16px; margin: 10px 0 12px; }
  .subtitle { flex: 1 1 280px; min-width: 0; font-size: 1rem; font-weight: 400;
              font-style: normal; color: var(--walnut); }
  .toggle { display: flex; align-items: center; flex: 0 0 auto; }
  .toggle .shiny-input-container { margin-bottom: 0; width: auto; }
  .toggle .shiny-options-group { display: flex; flex-wrap: nowrap; gap: 0; margin: 0; padding: 0;
                                 border: 1.5px solid var(--walnut); border-radius: 20px;
                                 overflow: hidden; }
  .toggle .radio-inline { display: block !important; margin: 0 !important;
                          padding: 0 !important; min-height: 0 !important;
                          line-height: 1.3; cursor: pointer; }
  .toggle .radio-inline::before, .toggle .radio-inline::after { display: none; }
  .toggle .radio-inline input { display: none; }
  .toggle .radio-inline span { display: block; margin: 0; padding: 2px 10px;
                               font-size: .8rem; font-weight: 400; white-space: nowrap; }
  /* Fill the whole segment (the label), not just the text, so no strip is left white */
  .toggle .radio-inline:has(input:checked) { background: var(--base); }
  .toggle .radio-inline:has(input:checked) span { color: #fff; }

  .map-box { background: white; }

  .bottom { display: grid; grid-template-columns: 380px 1fr; gap: 16px; margin-top: 14px; }

  /* Detail panel: name 2.1rem, big number 2.7rem (Montserrat bold), labels 1rem walnut */
  .detail-panel { border: 2px solid var(--parchment-dk); border-radius: 6px;
                  background: var(--parchment); padding: 18px 20px; min-height: 150px; }
  .detail-name  { font-family: var(--head-font); font-size: 2.1rem; font-weight: 700;
                  line-height: 1.1; color: var(--ink); }
  .detail-label { font-size: 1rem; font-weight: 400; color: var(--walnut); }
  .detail-value { font-family: var(--head-font); font-size: 2.7rem; font-weight: 700;
                  line-height: 1.1; color: var(--base); margin: 4px 0; }
  .detail-alt   { font-size: 1rem; color: var(--walnut); }
  .detail-hint  { font-size: .85rem; font-style: italic;
                  color: var(--walnut); margin-top: 8px; }
  .detail-panel a { font-size: .85rem; cursor: pointer;
                    display: inline-block; margin-top: 8px; }

  /* Legend */
  .legend { margin-bottom: 10px; }
  .legend-bar { height: 12px; border-radius: 2px;
                box-shadow: inset 0 0 0 1px rgba(0,0,0,.12); }
  .legend-labels { display: flex; justify-content: space-between;
                   align-items: baseline; margin-top: 6px; }
  .legend-text  { font-size: .8rem; font-weight: 400; }
  .legend-title { font-size: .85rem; font-weight: 400; }

  /* Takeaway: body 1rem; fine print = caption (.85rem, italic, walnut) */
  .takeaway { padding: 4px 0; font-size: 1rem; }
  .takeaway p { margin: 0 0 8px; }
  .takeaway .fine-print { font-size: .85rem; font-style: italic; color: var(--walnut);
                          margin: 14px 0 0; padding-top: 10px;
                          border-top: 1px solid var(--walnut); }
")

# ---- UI ----------------------------------------------------------------------
ui <- fluidPage(
  # Fonts come from the @import + CSS above (same as app.R)
  theme = bs_theme(version = 5, bg = "#ffffff", fg = ink),
  tags$head(tags$style(HTML(css))),
  
  div(class = "app",
      div(class = "header",
          div(class = "title-box", "Speakers in the US:"),
          div(class = "lang-select",
              selectInput("language", NULL, choices = lang_choices,
                          selected = "Spanish", width = "100%"))),
      
      div(class = "subhead",
          div(class = "subtitle", subtitle_txt),
          div(class = "toggle",
              radioButtons("metric", NULL, inline = TRUE,
                           choices = c("Per 100K" = "per100k", "Total" = "total"),
                           selected = "per100k"))),
      
      div(class = "map-box", girafeOutput("map", width = "100%")),
      
      div(class = "bottom",
          div(class = "detail-panel", uiOutput("detail")),
          div(uiOutput("legend"),
              div(class = "takeaway", uiOutput("takeaway")))))
)

# ---- Server ------------------------------------------------------------------
server <- function(input, output, session) {
  
  per <- reactive(!identical(input$metric, "total"))
  
  # Native North American languages get the red palette
  is_native   <- reactive(input$language %in% native_languages)
  active_pal  <- reactive(if (is_native()) pal_native else pal)
  active_base <- reactive(if (is_native()) BASE_NATIVE else BASE_COLOR)
  
  # Data for the chosen language (plain data frame)
  lang_dat <- reactive({
    lang |>
      filter(language == input$language) |>
      mutate(
        value = if (per()) per100k else estimate,
        hover = paste0("<b>", NAME, "</b><br>",
                       fmt_num(estimate), " speakers<br>",
                       fmt_num(per100k, TRUE), " per 100,000 people")
      )
  })
  
  # Color-scale limits, always anchored at 0 so the lightest color means "none".
  # Total count: 0 to the language's largest state. Per 100K: 0 to PER100K_MAX.
  scale_limits <- reactive({
    top <- if (per() && !is.null(PER100K_MAX)) PER100K_MAX else max(lang_dat()$value, na.rm = TRUE)
    c(0, max(top, 1))
  })
  
  # Same data joined onto the shifted state shapes (stays an sf object)
  map_dat <- reactive({
    states_sf |>
      inner_join(lang_dat(), by = "GEOID") |>
      mutate(click_js = sprintf(
        "Shiny.setInputValue('state_click', '%s', {priority: 'event'});", GEOID))
  })
  
  # National figures: the sum of the 50 states + DC.
  us_totals <- reactive({
    us <- lang_dat()
    total <- sum(us$estimate)
    list(total = total, rate = total / sum(us$pop) * 1e5)
  })
  
  # ---- Selection: NULL = whole US, otherwise a state GEOID ----
  selected_state <- reactiveVal(NULL)
  observeEvent(input$state_click, selected_state(input$state_click))
  observeEvent(input$reset, selected_state(NULL))
  
  # ---- Map ----
  output$map <- renderGirafe({
    d   <- map_dat()
    sel <- selected_state()
    
    p <- ggplot(d) +
      geom_sf_interactive(
        aes(fill = value, tooltip = hover, data_id = GEOID, onclick = click_js),
        color = "white", linewidth = 0.3
      ) +
      scale_fill_gradientn(colours = active_pal(), limits = scale_limits(),
                           guide = "none") +
      theme_void()
    
    # Outline the selected state on top of everything else
    if (!is.null(sel)) {
      p <- p + geom_sf(data = d[d$GEOID == sel, ], inherit.aes = FALSE,
                       fill = NA, color = HIGHLIGHT, linewidth = 1.3)
    }
    
    girafe(
      ggobj = p, width_svg = 9, height_svg = 5.4,
      options = list(
        opts_sizing(rescale = TRUE, width = 1),
        opts_selection(type = "none"),     # we handle clicks ourselves
        opts_hover(css = "cursor:pointer; stroke:#222; stroke-width:1.5px; fill-opacity:0.85;"),
        opts_tooltip(opacity = 1, css = paste0(
          "background-color:", with_alpha(parchment, 0.9), "; color:", ink,
          "; font-family:Roboto, sans-serif; font-size:15px",
          "; padding:6px 10px; border:1px solid ", walnut, "; border-radius:4px;")),
        opts_toolbar(saveaspng = FALSE)
      )
    )
  })
  
  # ---- Detail panel (bottom left) ----
  output$detail <- renderUI({
    d  <- lang_dat()
    st <- selected_state()
    p  <- per()
    
    if (is.null(st)) {
      us    <- us_totals()
      name  <- "USA"
      total <- us$total
      rate  <- us$rate
    } else {
      r     <- d[d$GEOID == st, ]
      name  <- r$NAME
      total <- r$estimate
      rate  <- r$per100k
    }
    
    tagList(
      div(class = "detail-name", name),
      div(class = "detail-label",
          if (p) "Speakers per 100,000 people" else "Total speakers"),
      div(class = "detail-value", style = paste0("color:", active_base(), ";"),
          fmt_num(if (p) rate else total, p)),
      div(class = "detail-alt",
          if (p) paste(fmt_num(total), "total speakers")
          else   paste(fmt_num(rate, TRUE), "per 100,000 people")),
      if (is.null(st)) div(class = "detail-hint", "Hover a state on the map to see its numbers.")
      else actionLink("reset", "\u2190 Back to USA")
    )
  })
  
  # ---- Legend: CSS gradient from the same palette as the map ----
  output$legend <- renderUI({
    p   <- per()
    lim <- scale_limits()
    # Sample the map's own gradient (same color space as ggplot) so the legend matches it
    cols <- scales::pal_gradient_n(active_pal())(seq(0, 1, length.out = 24))
    
    div(class = "legend",
        div(class = "legend-bar",
            style = sprintf("background: linear-gradient(to right, %s);",
                            paste(cols, collapse = ", "))),
        div(class = "legend-labels",
            span(class = "legend-text", "0"),
            span(class = "legend-title",
                 if (p) "Speakers per 100,000 people" else "Total speakers"),
            span(class = "legend-text", fmt_num(lim[2], p))))
  })
  
  # ---- Takeaway text (bottom right) ----
  output$takeaway <- renderUI({
    d     <- lang_dat()
    us    <- us_totals()
    top_n <- d[which.max(d$estimate), ]
    top_r <- d[which.max(d$per100k), ]
    
    tagList(
      p(tags$b(input$language), sprintf(
        " is spoken at home by about %s people in the U.S., or %s per 100,000 residents age 5 and over.",
        fmt_num(us$total), fmt_num(us$rate, TRUE))),
      p(sprintf("%s has the most speakers (%s); %s has the highest concentration (%s per 100,000).",
                top_n$NAME, fmt_num(top_n$estimate),
                top_r$NAME, fmt_num(top_r$per100k, TRUE))),
      p(class = "fine-print",
        "\u201cSpeakers\u201d are people age 5+ who speak the language at home, regardless of how well they speak English. ",
        "U.S. figures cover the 50 states and DC. ",
        if (is_native()) "Native North American languages are shaded in red. ",
        if (per() && !is.null(PER100K_MAX))
          paste0("Per-100K shading runs from 0 to ", fmt_num(PER100K_MAX), ". "),
        "Some entries are ACS language groups (e.g., \u201cOther Indo-European languages\u201d). ",
        "Figures are survey estimates with margins of error; estimates for small languages can be noisy.")
    )
  })
}

shinyApp(ui, server)