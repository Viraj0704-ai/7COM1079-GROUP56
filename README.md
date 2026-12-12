# 7COM1079-GROUP56
Adding Dataset DS117

# 7COM1079 - Group 56 - Analysis.R
# RQ: Do players who played score a different mean number of FPL points
#     in home matches than in away matches?
# Packages: tidyverse and base R

library(tidyverse)

# Saving all console output to Rscript.log (as the template asks)
sink("Rscript.log", split = TRUE)

# 1. Loading data
fpl <- read_csv("cleaned_merged_seasons.csv", show_col_types = FALSE)

# 2. Keep only appearances (players who actually played) and the two variables needed
d <- fpl %>%
  filter(minutes > 0) %>%
  select(was_home, total_points) %>%
  mutate(venue = if_else(was_home, "Home", "Away"))

# 3. Descriptive statistics
d %>%
  group_by(venue) %>%
  summarise(n = n(), mean = mean(total_points), sd = sd(total_points),
            median = median(total_points)) %>%
  print()

sink()  # stop writing to Rscript.log
