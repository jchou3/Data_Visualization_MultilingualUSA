

# Imports
library(ggplot2)
library(showtext)

# Load Desired Fonts
font_add_google(name = "Roboto", family = "Roboto")
font_add_google(name = "Montserrat", family = "Montserrat")

showtext_auto()

# Palette
pumpkin <- "#FDB863"
cardinal <- "#E03616"
baltic <- "#1F5673"
sky <- "#A8E0FF"
plum <- "#861657"
spring <- "#CFFFB0"
parchment <- "#F7F4F0"
silver <- "#C0C4BB"
tea <- "#D2E3BF"
ash <- "#818479"
ink <- "#420C14"
walnut <- "#7D4C54"
white <- "#FFFFFF"

base_palette = c(baltic, sky, plum, spring, tea)
fixed_palette = c(
  "Navajo" = cardinal,
  "English" = pumpkin
)


# Theme Function Testing
theme_lang <- function(grid_x = TRUE, grid_y = TRUE, text_multi = 2) {
  
  gridline_x <- if (isTRUE(grid_x)){
    element_line()
  } else {
    element_blank()
  }

  gridline_y <- if (isTRUE(grid_y)){
    element_line()
  } else {
    element_blank()
  }
  
  theme_minimal(
    base_family = "Roboto",
    ink = ink
  ) +
    theme(
      plot.margin = margin(l = 20, r = 20, t = 20, b = 20),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(
        size = 24*text_multi,
        face = "bold",
        family = "Montserrat",
        margin = margin(b = 10)
      ),
      plot.subtitle = element_text(
        size = 16*text_multi,
        color = walnut,
        face = "plain",
        margin = margin(b = 10)
      ),
      plot.caption = element_text(
        size = 12*text_multi,
        color = walnut,
        face = "italic",
        margin = margin(t = 10)
      ),
      axis.title = element_text(
        face = "plain",
        size = 14*text_multi
      ),
      axis.title.x = element_text(
        margin = margin(t = 20)
      ),
      axis.text = element_text(
        face = "plain",
        size = 12*text_multi
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = gridline_x,
      panel.grid.major.y = gridline_y,
      
      legend.text = element_text(
        face = "plain",
        size = 12*text_multi
      ),
      legend.title = element_text(
        face = "plain",
        size = 14*text_multi
      ),
      legend.background = element_rect(
        fill = parchment
      ),
      legend.position = "inside",
      legend.position.inside = c(0.95, 0.05),
      legend.justification.inside = c(1, 0)

    )
}





