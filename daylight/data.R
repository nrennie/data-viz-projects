library(tidyverse)
library(rvest)
library(glue)
library(hms)

get_year_data <- function(year) {
  url_year <- glue("https://sunrise-sunset.org/gb/edinburgh/{year}")
  
  raw_html <- read_html(url_year)
  
  raw_tbl <- raw_html |> 
    html_elements("#month") |>
    html_table() 
  
  clean_data <- raw_tbl[[1]] |> 
    select(Day, starts_with("Sunrise"), starts_with("Sunset"), `Day Length`) |> 
    select(-contains("Variation")) |> 
    rename(Date = Day,
           Sunrise = starts_with("Sunrise"),
           Sunset = starts_with("Sunset"),
           Hours = `Day Length`) |> 
    mutate(
      Date = paste(Date, year),
      Date = mdy(Date)
    ) |> 
    filter_out(is.na(Date)) |> 
    mutate(
      across(
        -Date, hms::parse_hms
      )
    )
  return(clean_data)
}

all_data <- map(.x = c(2026, 2027),
    .f = ~get_year_data(.x)) |> 
  bind_rows()

plot_data <- all_data |> 
  mutate(
    Year = year(Date)
  ) |> 
  group_by(Year) |> 
  mutate(max_hours_date = Date[which.max(Hours)]) |> 
  ungroup() |> 
  filter_out(
    Year == 2026 & Date < max_hours_date
  ) |> 
  filter_out(
    Year == 2027 & Date > max_hours_date
  ) |> 
  mutate(
    RoundHours = hour(floor_hms(Hours, 60*60))
  )

  
