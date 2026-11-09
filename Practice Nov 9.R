library(tidyverse)
library(jsonlite)

data <- read_csv("/Users/shivkhanna888/Documents/illinois-stat440-fa26/chicago-bicycle-involved-crashes2026.csv", show_col_types = FALSE)

grouped <- data |>
  count(vehicle_type, name = "crash_count", sort = TRUE)

write_csv(grouped, "crashes_by_group.csv")
write_json(grouped, "crashes_by_group.json", pretty = TRUE)

