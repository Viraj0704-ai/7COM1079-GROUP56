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

# 4. Visualisation 1 (main plot): boxplot of points by venue
p1 <- ggplot(d, aes(x = venue, y = total_points, fill = venue)) +
  geom_boxplot() +
  labs(title = "FPL points per appearance: home vs away",
       x = "Match venue", y = "Total points per appearance",
       fill = "Venue")
print(p1)
ggsave("plot_boxplot.png", p1, width = 6, height = 4, dpi = 300)

# 5. Visualisation 2 (supplementary): histogram of points, faceted by venue
p2 <- ggplot(d, aes(x = total_points, fill = venue)) +
  geom_histogram(binwidth = 1, colour = "white") +
  facet_wrap(~venue) +
  labs(title = "Distribution of points per appearance",
       x = "Total points per appearance", y = "Number of appearances",
       fill = "Venue")
print(p2)
ggsave("plot_histogram.png", p2, width = 6, height = 4, dpi = 300)

# 6. Hypothesis test: Welch two-sample t-test (H0: mu_home = mu_away)
home <- d %>% filter(venue == "Home") %>% pull(total_points)
away <- d %>% filter(venue == "Away") %>% pull(total_points)
result <- t.test(home, away, alternative = "two.sided", var.equal = FALSE)
print(result)

# 7. Decision at 5% significance level
if (result$p.value < 0.05) {
  cat("p < 0.05: reject H0\n")
} else {
  cat("p >= 0.05: fail to reject H0\n")
}

sink()  # stop writing to Rscript.log


Rscript.log output result

indexing cleaned_merged_seasons.csv [----------] 5.06GB/s, eta:  0s
indexing cleaned_merged_seasons.csv [=======--] 61.58MB/s, eta:  0s
indexing cleaned_merged_seasons.csv [========-] 62.39MB/s, eta:  0s
indexing cleaned_merged_seasons.csv [========-] 62.31MB/s, eta:  0s
indexing cleaned_merged_seasons.csv [=========] 64.45MB/s, eta:  0s
                                                                   
# A tibble: 2 × 5
  venue     n  mean    sd median
  <chr> <int> <dbl> <dbl>  <dbl>
1 Away  21979  2.83  2.90      2
2 Home  21967  3.21  3.14      2

	Welch Two Sample t-test

data:  home and away
t = 12.925, df = 43667, p-value < 2.2e-16
alternative hypothesis: true difference in means is not equal to 0
95 percent confidence interval:
 0.3166803 0.4298926
sample estimates:
mean of x mean of y 
 3.205217  2.831930 

p < 0.05: reject H0

