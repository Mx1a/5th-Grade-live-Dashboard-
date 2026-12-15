library(tidyverse)
library(readxl)

# 1. Read the raw scores sheet
scores <- read_csv("diagnostic_scores.csv", show_col_types = FALSE)

# 2. Points possible for each part
points <- c(facts_A = 40, mult_B = 4, division_C = 3,
            fractions_D = 5, order_ops_E = 2)

# 3. Long format: one row per student per part
scores_long <- scores |>
  pivot_longer(-student, names_to = "part", values_to = "score") |>
  mutate(possible = points[part],
         percent  = score / possible)

# 4. Check: class average percent per part
scores_long |>
  group_by(part) |>
  summarize(avg_percent = mean(percent))

# Swap names for S01, S02, ... and save a shareable copy
scores_anon <- scores |>
  mutate(student = sprintf("S%02d", row_number()))

write_csv(scores_anon, "diagnostic_scores.csv")