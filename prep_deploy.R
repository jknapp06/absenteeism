library(pins)
library(tidyverse)

# Define source and destination boards
local_board <- board_folder("C:/Users/JKnapp/OneDrive - Solano County Office of Education/cde_data_pipeline/data/pins")
app_board <- board_folder("data/pins", versioned = FALSE)

# Transfer and process the pins
ca_absent_raw <- pin_read(local_board, "ca_attendance")
ca_dash <- pin_read(local_board, "ca_dashboard_full")

# Extract colors and deduplicate, renaming color to dash_color
dash_colors <- ca_dash |>
  filter(indicator == "absenteeism") |>
  distinct(cds, reporting_year, demographic_name = student_group_long, dash_color = color) |>
  group_by(cds, reporting_year, demographic_name) |>
  slice(1) |>
  ungroup()

# Calculate diffs and join colors BEFORE the app loads
ca_absent_app <- ca_absent_raw |>
  arrange(cds, demographic_name, charter_school, dass, reporting_year) |>
  group_by(cds, demographic_name, charter_school, dass) |>
  mutate(absent_rate_diff = chronic_absenteeism_rate - lag(chronic_absenteeism_rate)) |>
  ungroup() |>
  left_join(dash_colors, by = c("cds", "reporting_year", "demographic_name")) |>
  mutate(academic_year = fct_rev(as_factor(academic_year)))

# Write the unified, deploy-ready pin
pin_write(app_board, ca_absent_app, name = "ca_attendance_app", type = "parquet")