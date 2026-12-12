# ------------------------------------------------------------------------------
# Limited English proficiency by state: tile-grid cartogram
# Source: ACS 2024 5-Year Estimates, Table B16001
#         (Language Spoken at Home by Ability to Speak English, pop. 5+)
#
# "Not proficient in English" = people 5+ who speak a language other than
# English at home AND speak English less than "very well".
# ------------------------------------------------------------------------------

# Imports ----------------------------------------------------------------------
library(tidycensus)
library(dplyr)
library(stringr)
library(ggplot2)
library(showtext)

# Load the theme (fonts, palette, theme_lang). Keep theme_languages.R in the
# same folder as this script, or adjust the path.
source("theme_languages.R")

# Census API key: get a free one at https://api.census.gov/data/key_signup.html
# then run once:  census_api_key("YOUR_KEY", install = TRUE)

# Settings you may want to tweak -----------------------------------------------
text_multi <- 1.5        # passed to theme_lang(); also scales the tile labels
pal        <- c("#F1E8F4", "#CDB1DF", "#B483C8", "#9A55B0", "#903684", "#861657")
bin_width  <- 3          # width of each legend level, in percentage points

# 1. Get the data --------------------------------------------------------------
acs_raw <- get_acs(
  geography   = "state",
  table       = "B16001",
  year        = 2024,
  survey      = "acs5",
  cache_table = TRUE
)

# Variable labels, used to find every "less than 'very well'" row
vars_b16001 <- load_variables(2024, "acs5", cache = TRUE) |>
  filter(str_starts(name, "B16001_")) |>
  select(variable = name, label)

acs <- acs_raw |>
  left_join(vars_b16001, by = "variable")

# Denominator: total population 5 years and over
totals <- acs |>
  filter(variable == "B16001_001") |>
  select(GEOID, NAME, total = estimate)

# Numerator: sum of all "Speak English less than 'very well'" rows
lep <- acs |>
  filter(str_detect(label, regex("less than", ignore_case = TRUE))) |>
  group_by(GEOID) |>
  summarise(lep = sum(estimate), .groups = "drop")

state_data <- totals |>
  left_join(lep, by = "GEOID") |>
  mutate(pct_lep = lep / total * 100)

# 2. Tile-grid layout (50 states + DC) ------------------------------------------
# Hand-built so the Northeast sits sensibly (NPR-style layout).
tile_grid <- tribble(
  ~code, ~row, ~col,
  # Row 1
  "AK", 1,  1,  "ME", 1, 11,
  # Row 2
  "WI", 2,  6,  "VT", 2, 10,  "NH", 2, 11,
  # Row 3
  "WA", 3,  2,  "ID", 3,  3,  "MT", 3,  4,  "ND", 3,  5,  "MN", 3,  6,
  "IL", 3,  7,  "MI", 3,  8,  "NY", 3,  9,  "MA", 3, 10,  "RI", 3, 11,
  # Row 4
  "OR", 4,  2,  "NV", 4,  3,  "WY", 4,  4,  "SD", 4,  5,  "IA", 4,  6,
  "IN", 4,  7,  "OH", 4,  8,  "PA", 4,  9,  "NJ", 4, 10,  "CT", 4, 11,
  # Row 5
  "CA", 5,  2,  "UT", 5,  3,  "CO", 5,  4,  "NE", 5,  5,  "MO", 5,  6,
  "KY", 5,  7,  "WV", 5,  8,  "VA", 5,  9,  "MD", 5, 10,  "DE", 5, 11,
  # Row 6
  "AZ", 6,  3,  "NM", 6,  4,  "KS", 6,  5,  "AR", 6,  6,  "TN", 6,  7,
  "NC", 6,  8,  "SC", 6,  9,  "DC", 6, 10,
  # Row 7
  "OK", 7,  5,  "LA", 7,  6,  "MS", 7,  7,  "AL", 7,  8,  "GA", 7,  9,
  # Row 8
  "HI", 8,  1,  "TX", 8,  5,  "FL", 8, 10
)

state_lookup <- tibble(
  NAME = c(state.name, "District of Columbia"),
  code = c(state.abb,  "DC")
)

grid_data <- tile_grid |>
  left_join(state_lookup, by = "code") |>
  left_join(state_data,   by = "NAME") |>
  mutate(label = sprintf("%s\n%.1f%%", code, pct_lep))

max_pct <- max(grid_data$pct_lep, na.rm = TRUE)

# 3. Binned color scale ---------------------------------------------------------
# Equal-width bins starting at 0%. The palette `pal` is stretched or shrunk
# (interpolated) to the number of bins the data needs; the last bin, which
# contains the maximum, is always #861657.
breaks <- seq(0, ceiling(max_pct / bin_width) * bin_width, by = bin_width)
n_bins <- length(breaks) - 1

bin_labels <- paste0(head(breaks, -1), "\u2013", tail(breaks, -1), "%")
bin_cols   <- if (n_bins == length(pal)) pal else colorRampPalette(pal, space = "Lab")(n_bins)
bin_cols[n_bins] <- "#861657"
names(bin_cols)  <- bin_labels

# Light text on dark tiles, dark text on light tiles (based on tile luminance)
lum <- apply(col2rgb(bin_cols), 2, \(x) sum(x * c(0.299, 0.587, 0.114)))
txt_cols <- setNames(if_else(lum < 150, white, ink), bin_labels)

grid_data <- grid_data |>
  mutate(
    bin       = cut(pct_lep, breaks = breaks, labels = bin_labels,
                    right = FALSE, include.lowest = TRUE),
    txt_color = unname(txt_cols[as.character(bin)])
  )

# 4. Plot -----------------------------------------------------------------------
p <- ggplot(grid_data, aes(x = col, y = row, fill = bin)) +
  geom_tile(color = white, linewidth = 1.5, key_glyph = "rect") +
  geom_text(
    aes(label = label, color = txt_color),
    family     = "Roboto",
    fontface   = "bold",
    size       = 12 * text_multi / .pt,
    lineheight = 0.95
  ) +
  scale_color_identity() +
  scale_fill_manual(
    values = bin_cols,
    drop   = FALSE,
    name   = "Percent of residents with limited English proficiency",
    guide  = guide_legend(nrow = 1, byrow = TRUE)
  ) +
  scale_y_reverse() +
  coord_equal() +
  labs(
    x        = NULL,
    y        = NULL,
    title    = "Where English Proficiency Is Lowest",
    subtitle = "Share of Residents age 5+ who speak English less than \"very well\"",
  ) +
  theme_lang(grid_x = FALSE, grid_y = FALSE, text_multi = text_multi) +
  theme(
    # No axes at all (theme_lang sets axis.title.x separately, so blank it too)
    axis.title   = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.text    = element_blank(),
    
    # Left-align the title and subtitle with the left edge of the map
    plot.title.position = "panel",
    plot.title    = element_text(hjust = 0),
    plot.subtitle = element_text(hjust = 0),
    
    # Bottom-right is occupied by tiles in this layout, so the legend sits
    # beneath the map instead of inside it.
    legend.position       = "bottom",
    legend.justification  = "left",
    legend.location       = "panel",          # align the legend with the map
    legend.title.position = "top",
    legend.text.position  = "bottom",
    legend.background     = element_blank(),
    legend.key            = element_blank(),
    legend.key.width      = unit(0.9, "in"),  # slim rectangles, one per level
    legend.key.height     = unit(0.2, "in"),
    legend.key.spacing.x  = unit(0.05, "in"),
    legend.title          = element_text(size = 14 * text_multi),
    legend.text           = element_text(hjust = 0.5)
  )

# 5. Save -----------------------------------------------------------------------
showtext_opts(dpi = 300)

ggsave(
  "Visualization_2.png",
  plot   = p,
  width  = 14,
  height = 11,
  dpi    = 300,
  bg     = white
)

p