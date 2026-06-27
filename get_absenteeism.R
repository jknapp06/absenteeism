library(tidyverse)

absent_links = c(
  "https://www3.cde.ca.gov/demo-downloads/attendance/chronicabsenteeism25.txt",
  "https://www3.cde.ca.gov/demo-downloads/attendance/chronicabsenteeism24.txt",
  "https://www3.cde.ca.gov/demo-downloads/attendance/chronicabsenteeism23.txt",
  "https://www3.cde.ca.gov/demo-downloads/attendance/chronicabsenteeism22.txt",
  "https://www3.cde.ca.gov/demo-downloads/attendance/chronicabsenteeism21.txt"
)

absent_data <- tibble()

for (url in absent_links) {
  absent_raw <- read_tsv(url) |>
    janitor::clean_names()

  absent_data <-
    bind_rows(absent_data, absent_raw)
}
