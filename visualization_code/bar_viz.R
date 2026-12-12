library(tidyverse)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(httr2)
library(jsonlite)
source("theme_languages.R")

# Pull data from the Census ACS 5-year API
# Requires a free key: https://api.census.gov/data/key_signup.html
# Add CENSUS_API_KEY=your_key to your .Renviron file, then restart R

api_key <- Sys.getenv("CENSUS_API_KEY")
if (api_key == "") stop("CENSUS_API_KEY is not set")

year <- 2024
base_url <- paste0("https://api.census.gov/data/", year, "/acs/acs5")

# Request every column in table B16001 for all states
response <- request(base_url) %>%
  req_url_query(get = "group(B16001)", `for` = "state:*", key = api_key) %>%
  req_perform() %>%
  resp_body_string() %>%
  fromJSON()

# The first row of the response holds the column names
acs <- as_tibble(response[-1, ], .name_repair = "minimal")
names(acs) <- response[1, ]

# Keep the 50 states and DC (drop Puerto Rico), then keep estimate columns only
acs <- acs %>%
  filter(state != "72") %>%
  select(matches("^B16001_\\d{3}E$"))

# Look up the descriptive label for each variable code
variables <- fromJSON(paste0(base_url, "/groups/B16001.json"))$variables
languages <- map_chr(names(acs), ~ variables[[.x]]$label)

# Clean column names
languages <- str_remove_all(languages, '"')

languages <- sub(
  "^Estimate!!Total:?!!",
  "",
  languages
)

languages <- sub(
  ":?$",
  "",
  languages
)

languages <- sub(
  ":!!",
  " ",
  languages
)

names(acs) <- languages
names(acs)[names(acs) == "Estimate!!Total"] <- "Total"

acs <- acs %>%
  mutate(across(everything(), as.numeric))%>%
  summarise(across(where(is.numeric), sum, na.rm = TRUE))%>%
  select(-`Speak only English`, -`Total`)


# Reformat Data

lang_summary <- acs %>%
  pivot_longer(
    cols = everything(),
    names_to = "name",
    values_to = "speakers"
  ) %>%
  mutate(
    name = str_remove(name, '"$'),
    measure = case_when(
      str_ends(name, " Speak English very well") ~ "very_well",
      str_ends(name, " Speak English less than very well") ~ "less_than_very_well",
      TRUE ~ "total"
    ),
    Language = case_when(
      measure == "total" ~ name,
      measure == "very_well" ~ str_remove(name, " Speak English very well$"),
      measure == "less_than_very_well" ~ str_remove(name, " Speak English less than very well$")
    )
  )%>%
  select(-name)%>%
  pivot_wider(
    names_from = measure,
    values_from = speakers
  )



# Get top 20 languages spoken
top20 <- lang_summary %>%
  slice_max(total, n = 20)

# Create plot
after <- top20 %>%
  select(Language, very_well, less_than_very_well, total) %>%
  pivot_longer(
    cols = c(very_well, less_than_very_well),
    names_to = "English_proficiency",
    values_to = "speakers"
  ) %>%
  mutate(
    English_proficiency = factor(
      English_proficiency,
      levels = c("very_well", "less_than_very_well")
    )
  )%>%
  ggplot(aes(
    x = speakers,
    y = reorder(Language, total),
    fill = English_proficiency
  )) +
  geom_col() +
  scale_x_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = "M"
    )
  ) +
  labs(
    x = "Number of speakers (Millions)",
    y = "",
    fill = "English proficiency",
    title = "Limited English Proficiency among US Language Communities",
    subtitle = "Top 20 most commonly spoken non-English languages in the U.S by English Proficiency",
  ) +
  scale_fill_manual(values = c(
    very_well = pumpkin,
    less_than_very_well = plum),
    labels = c(very_well = "Speak English 'Very Well'", less_than_very_well = "Speak English 'Less than Very Well'")
  ) +
  theme_lang(grid_y = FALSE, text_multi = 3)

ggsave("Visualization_3.png", plot = after, width = 18, height = 8)