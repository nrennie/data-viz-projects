# Load packages -----------------------------------------------------------

library(tidyverse)
library(showtext)
library(ggtext)
library(nrBrand)
library(glue)
library(ggview)
library(patchwork)
library(ggchicklet)


# Load data ---------------------------------------------------------------

tt_data <- read_csv("https://raw.githubusercontent.com/nrennie/tidytuesday/refs/heads/main/data/all_weeks.csv") |>
  filter(year == 2026)


# Load fonts --------------------------------------------------------------

font_add_google("Oswald")
font_add_google("Nunito")
showtext_auto()
showtext_opts(dpi = 300)
title_font <- "Oswald"
body_font <- "Nunito"


# Define colours and fonts-------------------------------------------------

bg_col <- "#151C28"
text_col <- "#F2F4F8"
highlight_col <- "#7F055F"


# Data wrangling ----------------------------------------------------------

## Charts -----------------------------------------------------------------

n_charts <- tt_data |>
  nrow()

## Datasets ---------------------------------------------------------------

n_datasets <- 4


## Over time --------------------------------------------------------------

tt_time <- tt_data |>
  select(-(year:code_type)) |>
  rowSums() |>
  as.data.frame() |>
  as_tibble() |>
  rename(n = 1) |>
  mutate(
    date = tt_data$week,
    date = ymd(date)
  )


## Languages --------------------------------------------------------------

tt_lang <- tt_data |>
  count(code_type) |>
  mutate(p = round(100 * n / sum(n))) |>
  mutate(code_type = paste0(code_type, " ", p, "%"))


## Packages ---------------------------------------------------------------

n_package <- tt_data |>
  select(-(year:code_type)) |>
  colSums() |>
  enframe() |>
  arrange(desc(value)) |>
  slice_max(value) |>
  pull(name)


## Packages 2 -------------------------------------------------------------

n_package2 <- tt_data |>
  select(-(year:code_type)) |>
  colSums() |>
  enframe() |>
  filter(value == 1) |>
  nrow()


# Define text -------------------------------------------------------------

social <- nrBrand::social_caption(
  bg_colour = bg_col,
  icon_colour = text_col,
  font_colour = text_col,
  font_family = body_font,
  mastodon = NA,
  bluesky = NA,
  linkedin = NA
)
title <- "TidyTuesday"
st <- "Wrapped"
cap <- source_caption(source = NA, graphic = social) |>
  str_remove(fixed("**Data**: NA<br>")) |> 
  str_remove(fixed("**Graphic**: "))


# Plot --------------------------------------------------------------------

layout <- "
AABB
AABB
CCCC
CCCC
DDDD
EEFF
EEFF
"


## Charts -----------------------------------------------------------------

pA <- ggplot() +
  geom_rrect(
    data = data.frame(x = 1, y = 1),
    mapping = aes(
      xmin = x - 0.5, xmax = x + 0.5,
      ymin = y - 0.5, ymax = y + 0.5
    ),
    fill = nrBrand::royal_plum
  ) +
  annotate("text",
    x = 0.55, y = 1.45, label = "Charts created",
    family = title_font,
    colour = colorTools::blackOrWhite(nrBrand::royal_plum),
    size = 4,
    hjust = 0,
    vjust = 1
  ) +
  annotate("text",
    x = 1, y = 1, label = n_charts,
    family = body_font,
    fontface = "bold",
    colour = colorTools::blackOrWhite(nrBrand::royal_plum),
    size = 16,
    hjust = 0.5,
    vjust = 0.5
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg_col, colour = bg_col)
  )


## Datasets ---------------------------------------------------------------

pB <- ggplot() +
  geom_rrect(
    data = data.frame(x = 1, y = 1),
    mapping = aes(
      xmin = x - 0.5, xmax = x + 0.5,
      ymin = y - 0.5, ymax = y + 0.5
    ),
    fill = nrBrand::stormy_teal
  ) +
  annotate("text",
    x = 0.55, y = 1.45, label = "Datasets curated",
    family = title_font,
    colour = colorTools::blackOrWhite(nrBrand::stormy_teal),
    size = 4,
    hjust = 0,
    vjust = 1
  ) +
  annotate("text",
    x = 1, y = 1, label = n_datasets,
    family = body_font,
    fontface = "bold",
    colour = colorTools::blackOrWhite(nrBrand::stormy_teal),
    size = 16,
    hjust = 0.5,
    vjust = 0.5
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg_col, colour = bg_col)
  )


## Over time --------------------------------------------------------------

pC <- ggplot() +
  geom_area(
    data = tt_time,
    mapping = aes(x = date, y = n),
    fill = nrBrand::turquoise_surf,
    alpha = 0.1
  ) +
  geom_line(
    data = tt_time,
    mapping = aes(x = date, y = n),
    colour = nrBrand::turquoise_surf,
    linewidth = 1,
    lineend = "round"
  ) +
  annotate("text",
    x = tt_time$date[1],
    y = max(tt_time$n) + 1.5,
    label = "Number of packages used",
    family = title_font,
    colour = "white",
    size = 4,
    hjust = 0,
    vjust = 0.5
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg_col, colour = bg_col)
  )


## Languages --------------------------------------------------------------

pD <- tt_lang |>
  ggplot(mapping = aes(x = "1", y = n, fill = code_type)) +
  geom_col() +
  coord_flip(clip = "off") +
  scale_x_discrete(expand = expansion(c(0, 0), c(0, 0.8))) +
  guides(fill = guide_legend(reverse = TRUE)) +
  annotate("text",
    x = 1.7,
    y = 0,
    label = "Languages",
    family = title_font,
    colour = "white",
    size = 4,
    hjust = 0,
    vjust = 0.5
  ) +
  nrBrand::scale_fill_nr_d("default") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg_col, colour = bg_col),
    legend.text = element_text(family = body_font, colour = text_col),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.key.size = unit(0.3, "cm")
  )


## Packages ---------------------------------------------------------------

pE <- ggplot() +
  geom_rrect(
    data = data.frame(x = 1, y = 1),
    mapping = aes(
      xmin = x - 0.5, xmax = x + 0.5,
      ymin = y - 0.5, ymax = y + 0.5
    ),
    fill = nrBrand::saffron
  ) +
  annotate("text",
    x = 0.55, y = 1.45, label = "Most used package",
    family = title_font,
    colour = colorTools::blackOrWhite(nrBrand::saffron),
    size = 4,
    hjust = 0,
    vjust = 1
  ) +
  annotate("text",
    x = 0.6, y = 1, label = n_package,
    family = body_font,
    fontface = "bold",
    colour = colorTools::blackOrWhite(nrBrand::saffron),
    size = 6,
    hjust = 0,
    vjust = 0.5
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg_col, colour = bg_col)
  )

## Packages 2 -------------------------------------------------------------

pF <- ggplot() +
  geom_rrect(
    data = data.frame(x = 1, y = 1),
    mapping = aes(
      xmin = x - 0.5, xmax = x + 0.5,
      ymin = y - 0.5, ymax = y + 0.5
    ),
    fill = nrBrand::turquoise_surf
  ) +
  annotate("text",
    x = 0.55, y = 1.45, label = "Packages used once",
    family = title_font,
    colour = colorTools::blackOrWhite(nrBrand::turquoise_surf),
    size = 4,
    hjust = 0,
    vjust = 1
  ) +
  annotate("text",
    x = 1, y = 1, label = n_package2,
    family = body_font,
    fontface = "bold",
    colour = colorTools::blackOrWhite(nrBrand::turquoise_surf),
    size = 16,
    hjust = 0.5,
    vjust = 0.5
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = bg_col, colour = bg_col)
  )


# Join --------------------------------------------------------------------

(pA + pB + pC + pD + pE + pF +
  plot_layout(design = layout) +
  plot_annotation(title = title, subtitle = st, caption = cap) &
  theme(
    plot.title = element_text(
      hjust = 0.4, colour = text_col, family = title_font,
      face = "bold", size = rel(1.6),
      margin = margin(t = 5)
    ),
    plot.subtitle = element_text(
      hjust = 0.6, colour = text_col, family = body_font,
      face = "italic", size = rel(1.3),
      margin = margin(t = 0, b = 0)
    ),
    plot.caption = element_textbox_simple(
      hjust = 0.5, halign = 0.5,
      colour = text_col, family = body_font
    ),
    plot.background = element_rect(fill = bg_col, colour = bg_col)
  )) +
  canvas(
    width = 3, height = 6,
    units = "in", bg = bg_col,
    dpi = 300
  ) -> p


# Save --------------------------------------------------------------------

save_ggplot(
  plot = p,
  file = "tidytuesday-wrapped/images/tidytuesday-wrapped-2026.png"
)
