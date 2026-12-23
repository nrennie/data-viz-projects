library(gtrendsR)
library(tidyverse)
library(showtext)
library(ggtext)
library(nrBrand)
library(glue)
library(ggview)


# Data --------------------------------------------------------------------

output1620 <- gtrends(
  keyword = "gift returns",
  time = "2016-01-01 2020-12-31",
  onlyInterest = TRUE
) |>
  as_tibble()
output2125 <- gtrends(
  keyword = "gift returns",
  time = "2021-01-01 2025-12-31",
  onlyInterest = TRUE
) |>
  as_tibble()
output <- rbind(output1620$interest_over_time, output2125$interest_over_time)

plot_data <- output |>
  as_tibble() |>
  mutate(
    year = year(date),
    week = isoweek(date)
  ) |>
  group_by(week) |>
  summarise(hits = median(hits)) |>
  mutate(hits = scales::rescale(hits, to = c(0, 100), from = c(0, max(hits))))


# Load fonts --------------------------------------------------------------

font_add_google("Berkshire Swash", "Berkshire")
font_add_google("Source Sans 3")
font_add("FA",
  regular = "fonts/Font Awesome 6 Free-Solid-900.otf"
)
showtext_auto()
showtext_opts(dpi = 300)
title_font <- "Berkshire"
body_font <- "Source Sans 3"


# Define colours and fonts-------------------------------------------------

bg_col <- "#F2F4F8"
text_col <- "#151C28"
highlight_col <- "#B10021"


# Text --------------------------------------------------------------------

social <- nrBrand::social_caption(
  bg_colour = bg_col,
  icon_colour = alpha(text_col, 0.7),
  font_colour = alpha(text_col, 0.7),
  font_family = body_font,
  mastodon = NA
)
title <- "Didn't like your Christmas gift?"
st <- "Google searches for *'gift returns'* tend to peak around **Christmas**."
cap <- source_caption(source = "Google Trends (via gtrendsR)", graphic = social, note = "Search popularity is calculated as the median number of hits per calendar week worldwide, averaged over 2016 to 2025.")


# Snow --------------------------------------------------------------------

snow_col_palette <- c("grey95", "grey90", "grey85")
n <- 50
x_range <- seq(0, 52, by = 0.5)
y_range <- seq(0, 100, by = 0.5)
snowflakes <- data.frame(
  x = sample(x_range, n),
  y = sample(y_range, n),
  col = sample(snow_col_palette, size = n, replace = TRUE),
  size = runif(n, 3, 10)
)
snowflakes2 <- data.frame(
  x = sample(x_range, n),
  y = sample(y_range, n),
  col = sample(snow_col_palette, size = n, replace = TRUE),
  size = runif(n, 3, 10)
)


# Plot --------------------------------------------------------------------

xmas <- isoweek(ymd(20221225))

ggplot() +
  geom_textbox(
    data = snowflakes,
    mapping = aes(
      x = x, y = y,
      size = I(size), colour = I(col),
      label = "<span style='font-family:\"FA\";'>&#xf2dc;</span>"
    ),
    fill = "transparent",
    box.colour = "transparent",
    inherit.aes = FALSE
  ) +
  geom_area(
    data = plot_data,
    mapping = aes(x = week, y = hits),
    fill = highlight_col,
    alpha = 0.2
  ) +
  geom_line(
    data = plot_data,
    mapping = aes(x = week, y = hits),
    colour = highlight_col
  ) +
  geom_vline(
    xintercept = xmas,
    colour = alpha(text_col, 0.5)
  ) +
  geom_textbox(
    data = snowflakes2,
    mapping = aes(
      x = x, y = y,
      size = I(size), colour = I(alpha(col, 0.4)),
      label = "<span style='font-family:\"FA\";'>&#xf2dc;</span>"
    ),
    fill = "transparent",
    box.colour = "transparent",
    inherit.aes = FALSE
  ) +
  geom_textbox(
    data = data.frame(x = 49, y = 70, label = st),
    mapping = aes(x = x, y = y, label = label),
    hjust = 1, halign = 1,
    family = body_font,
    colour = text_col,
    box.colour = "transparent",
    fill = alpha(bg_col, 0.4)
  ) +
  labs(
    x = "Weeks before Christmas",
    tag = title,
    caption = cap
  ) +
  scale_x_continuous(
    labels = \(value) abs(value - xmas),
    breaks = seq(1, 51, by = 5)
  ) +
  scale_y_continuous(
    limits = c(0, 105), position = "right",
    breaks = c(5, 95),
    labels = c("Lower\nsearch\npopularity\n\u2193", "\u2191\n Higher\nsearch\npopularity")
  ) +
  coord_cartesian(expand = FALSE) +
  theme_minimal(base_size = 11, base_family = body_font) +
  theme(
    legend.position = "none",
    plot.margin = margin(10, 10, 10, 10),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.background = element_rect(fill = bg_col, colour = bg_col),
    panel.background = element_rect(fill = bg_col, colour = bg_col),
    axis.line.y.left = element_blank(),
    axis.text.y.left = element_blank(),
    plot.tag.position = c(0.05, 0.9),
    plot.tag = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = 5, t = 5),
      family = title_font,
      face = "bold",
      size = rel(1.8),
      maxwidth = 0.5
    ),
    plot.caption = element_textbox_simple(
      colour = alpha(text_col, 0.7),
      size = rel(0.65),
      hjust = 0,
      halign = 0,
      margin = margin(b = 0, t = 10),
      family = body_font
    ),
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_text(
      colour = alpha(text_col, 0.7)
    ),
    axis.title.x = element_text(
      hjust = 1,
      size = rel(0.9), colour = alpha(text_col, 0.7)
    ),
    axis.text.y.right = element_text(
      colour = alpha(text_col, 0.7),
      hjust = 0
    )
  ) +
  canvas(
    width = 4, height = 6,
    units = "in", bg = bg_col,
    dpi = 300
  ) -> p


# Save --------------------------------------------------------------------

save_ggplot(
  plot = p,
  file = "christmas-gift-returns/christmas-gift-returns.png"
)
