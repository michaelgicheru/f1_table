library(tidyverse)
library(httr2)
library(gt)
library(glue)

req <- request("https://api.jolpi.ca/ergast/f1/") |>
  req_url_path_append("2025/driverstandings")
req_2 <- request("https://flagcdn.com/en/codes.json")

resp <- req |> req_perform()
resp2 <- req_2 |> req_perform()

raw <- jsonlite::fromJSON(resp_body_string(resp))
raw_standings <- raw$MRData$StandingsTable$StandingsLists$DriverStandings[[
  1
]] |>
  unnest(cols = c("Driver")) |>
  unnest(cols = c("Constructors"), names_sep = "_") |>
  janitor::clean_names()
raw_codes <- resp_body_json(resp2) |>
  unlist()

raw_codes <- setNames(names(raw_codes), raw_codes)
numeric_columns <- c("position", "points", "wins", "permanent_number")

team_codes <- c(
  "McLaren" = "#FF8000",
  "Red Bull" = "#3671C6",
  "Mercedes" = "#27F4D2",
  "Ferrari" = "#E80020",
  "Williams" = "#64C4FF",
  "RB F1 Team" = "#6692FF",
  "Sauber" = "#52E252",
  "Aston Martin" = "#229971",
  "Haas F1 Team" = "#B6BABD",
  "Alpine F1 Team" = "#0093CC"
)

countries <- c(
  "Australian" = "Australia",
  "British" = "England",
  "Dutch" = "Netherlands",
  "Monegasque" = "Monaco",
  "Italian" = "Italy",
  "Thai" = "Thailand",
  "French" = "France",
  "German" = "Germany",
  "Spanish" = "Spain",
  "Canadian" = "Canada",
  "New Zealander" = "New Zealand",
  "Japanese" = "Japan",
  "Brazilian" = "Brazil",
  "Argentine" = "Argentina"
)

clean_standings <- raw_standings |>
  select(
    -position_text,
    -url,
    -constructors_url,
    -driver_id,
    -constructors_constructor_id,
    -date_of_birth,
  ) |>
  distinct(position, .keep_all = TRUE) |>
  mutate(across(all_of(numeric_columns), ~ as.integer(.x))) |>
  mutate(
    team_color = team_codes[constructors_name],
    nationality = countries[nationality]
  ) |>
  mutate(,
    country = paste0(
      '<img src="https://flagcdn.com/w40/',
      tolower(raw_codes[nationality]),
      '.png" style="width: 32px; height: auto; border-radius: 2px;">'
    ),
    driver_name = paste0(
      '<div style="color: white; font-weight: 500; line-height: 1.3;">',
      '<div style="font-size: 11px; opacity: 0.9;">',
      given_name,
      '</div>',
      '<div style="font-size: 14px; font-weight: bold;">',
      family_name,
      '</div>',
      '</div>'
    )
  ) |>
  select(-given_name, -family_name, -constructors_nationality, -nationality) |>
  relocate(
    driver_name,
    country,
    position,
    code,
    permanent_number,
    .before = everything()
  )

clean_standings |>
  gt() |>
  tab_header(title = md(glue("**{year(Sys.time())} F1 Driver Standings**"))) |>
  cols_label(
    driver_name = "DRIVER",
    position = "POS",
    code = "CODE",
    permanent_number = "NUMBER",
    points = "POINTS",
    wins = "WINS",
    country = "NATIONALITY",
    constructors_name = "CONSTRUCTORS"
  ) |>
  cols_hide(team_color) |>
  tab_style(
    style = list(
      cell_fill(color = "#E10600"),
      cell_text(color = "white", weight = "bold", size = px(16))
    ),
    locations = cells_title(groups = c("title"))
  ) |>
  tab_style(
    style = list(
      cell_fill(color = "#15151E"), # F1 black
      cell_text(color = "white", weight = "bold", size = px(12))
    ),
    locations = cells_column_labels()
  ) |>
  tab_style(
    style = cell_fill(color = from_column(column = "team_color")),
    locations = cells_body()
  ) |>
  # Style position column
  tab_style(
    style = cell_text(color = "white", weight = "bold", size = px(14)),
    locations = cells_body(columns = everything())
  ) |>
  fmt_markdown(columns = driver_name) |>
  fmt_markdown(columns = country) |>
  cols_width(
    position ~ px(60),
    country ~ px(120),
    driver_name ~ px(120),
    constructors_name ~ px(120),
    points ~ px(60),
    wins ~ px(60),
    code ~ px(60),
    permanent_number ~ px(60)
  ) |>
  tab_options(
    table.border.top.color = "#E10600",
    table.border.top.width = px(3),
    table.border.bottom.color = "#15151E",
    table.border.bottom.width = px(3),
    column_labels.border.bottom.color = "#E10600",
    column_labels.border.bottom.width = px(2),
    table.font.size = px(12),
    table.font.names = c(
      "Titillium Web",
      "Inter",
      "Roboto",
      "Helvetica Neue",
      "Arial",
      "sans-serif"
    ),
    data_row.padding = px(10)
  ) |>
  opt_css(
    css = "@import url('https://fonts.googleapis.com/css2?family=Titillium+Web:wght@400;600;700&display=swap');"
  ) |>
  cols_align(
    align = "center",
    columns = c(
      country,
      position,
      permanent_number,
      wins,
      constructors_name,
      points
    )
  )
