# Load packages -----------------------------------------------------------

library(tidyverse)
library(showtext)
library(ggtext)
library(nrBrand)
library(glue)
library(ggview)


# Load data ---------------------------------------------------------------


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

source("daylight/data.R")


# Define text -------------------------------------------------------------

social <- nrBrand::social_caption(
  bg_colour = bg_col,
  icon_colour = text_col,
  font_colour = text_col,
  font_family = body_font,
  mastodon = NA
)
title <- "From now on, there's a little more light each day"
st <- "Sunset and sunrise times for Edinburgh, UK between Summer Solstice 2026 and Summer Solstice 2027."
cap <- source_caption(source = "sunrise-sunset.org", graphic = social)


# Annotations -------------------------------------------------------------

ws <- plot_data |>
  slice_min(Hours)


# Plot --------------------------------------------------------------------

ggplot() +
  geom_rect(
    data = plot_data,
    mapping = aes(
      xmin = Date - 0.5,
      xmax = Date + 0.5,
      ymin = Sunset,
      ymax = Sunrise,
      fill = RoundHours
    )
  ) +
  geom_step(
    data = plot_data,
    mapping = aes(x = Date - 0.5, y = Sunrise),
    colour = alpha(text_col, 0.5),
    linewidth = 0.5
  ) +
  geom_step(
    data = plot_data,
    mapping = aes(x = Date, y = Sunset),
    colour = alpha(text_col, 0.5),
    linewidth = 0.5
  ) +
  geom_vline(
    xintercept = ws$Date,
    colour = alpha(text_col, 0.5)
  ) +
  geom_textbox(
    data = data.frame(
      x = ws$Date, y = as_hms("03:00:00"),
      label = glue("**Winter Solstice**<br>{format(ws$Date, '%d %B %Y')}<br>{ws$Hours} hours of daylight")
    ),
    mapping = aes(x = x, y = y, label = label),
    colour = text_col,
    box.colour = "transparent",
    fill = "transparent",
    hjust = 0,
    size = 3,
    maxwidth = 0.5
  ) +
  scale_x_date() +
  scale_y_reverse(
    limits = c(86400, 0),
    breaks = seq(0, 86400, by = 2 * 7200),
    labels = function(x) scales::label_time()(hms::as_hms(abs(x)))
  ) +
  scale_fill_viridis_c(option = "B") +
  labs(
    title = title,
    subtitle = st,
    caption = cap
  ) +
  coord_cartesian(expand = FALSE) +
  theme_minimal(base_size = 10, base_family = body_font) +
  theme(
    legend.position = "none",
    plot.margin = margin(5, 10, 5, 5),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.background = element_rect(fill = bg_col, colour = bg_col),
    panel.background = element_rect(fill = bg_col, colour = bg_col),
    plot.title = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = 5, t = 5),
      family = title_font,
      face = "bold",
      size = rel(1.5)
    ),
    plot.subtitle = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = 10, t = 0),
      family = body_font
    ),
    plot.caption = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = 0, t = 10),
      family = body_font
    ),
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_text(
      colour = alpha(text_col, 0.7)
    )
  ) +
  canvas(
    width = 3, height = 3 * (16/9),
    units = "in", bg = bg_col,
    dpi = 300
  ) -> p


# Save --------------------------------------------------------------------

save_ggplot(
  plot = p,
  file = "daylight/daylight_mobile.png"
)
