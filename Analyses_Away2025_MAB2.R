# Use a user-writable library
Sys.setenv(R_LIBS_USER = Sys.getenv("R_LIBS_USER"))
dir.create(Sys.getenv("R_LIBS_USER"), recursive = TRUE, showWarnings = FALSE)
.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))

# Install packages if needed
required_packages <- c("readxl", "dplyr", "purrr", "lme4", "sjPlot", "ggeffects", "ggplot2", "scales")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

set.seed(1029)
library(readxl)
library(dplyr)
library(purrr)
library(lme4)
library(sjPlot)
library(ggeffects)
library(ggplot2)

# Read and clean data - remove matches with missing sorting data
d <- read_excel("Away_Data_2025_MAB2.xlsx")
d <- d %>% filter(!is.na(Sorted_Cups) & !is.na(Not_Sorted))

# Convert wide format to long format - each cup gets one row with 1=sorted, 0=not sorted
ld <- d %>%
  pmap_dfr(function(...) {
    args <- list(...)
    tibble(
      Match_Number = args[['Match_Number']],
      Opponent = args[['Opponent']],
      Condition = args[['Condition']],
      Sold_Cups = args[['Sold_Cups']],
      Sorted_Cups = args[['Sorted_Cups']],
      Not_Sorted = args[['Not_Sorted']],
      Littered_Cups = args[['Littered_Cups']],
      Away_Spectators = args[['Away_Spectators']],
      Result = args[['Result']],
      Game_Score = args[['Weather']],
      Sorting_Decision = c(rep(1, args[['Sorted_Cups']]), rep(0, args[['Not_Sorted']]))
    )
  })

# Prepare variables for analysis
ld$Match_Number <- as.factor(ld$Match_Number)
ld$Condition <- as.factor(ld$Condition)
ld$Condition <- relevel(ld$Condition, ref = "Control")

# Main analysis: multilevel logistic regression with random intercept for each match
m <- glmer(Sorting_Decision ~ Condition + (1 | Match_Number), 
           data = ld, 
           family = binomial)
summary(m)
tab_model(m)

# Visualize predicted probabilities by condition
plot(ggpredict(m, terms = "Condition"))

# Calculate and plot sorting rate over time by condition
plot_data <- d %>%
  filter(!is.na(Sorted_Cups) & !is.na(Not_Sorted)) %>%
  mutate(Sorting_Rate = Sorted_Cups / (Sorted_Cups + Not_Sorted))

p1 <- ggplot(plot_data, aes(x = Match_Number, y = Sorting_Rate, color = Condition, group = 1)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Match Number", y = "Sorting Rate", color = "Condition") +
  theme_minimal()

p1

ggsave("Sorting_Rate_Over_Time.png", plot = p1, width = 7.5, height = 5, dpi = 600)

# Bar chart comparing conditions with 95% CI
pred_df <- as.data.frame(ggpredict(m, terms = "Condition"))

p2 <- ggplot(pred_df, aes(x = x, y = predicted)) +
  geom_col(fill = "steelblue", alpha = 0.7) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Condition", y = "Predicted Sorting Probability", 
       title = "Sorting Behavior by Condition") +
  theme_minimal()

p2
ggsave("Predicted_Sorting_Probability.png", plot = p2, width = 6, height = 4, dpi = 600)

# Robustness check: exclude Vålerenga match
table(ld$Opponent)
ld1 <- subset(ld, ld$Opponent != "Vålerenga")
m2 <- glmer(Sorting_Decision ~ Condition + (1 | Match_Number), 
            data = ld1, 
            family = binomial)

# Compare models with and without Vålerenga
tab_model(m, m2, dv.labels = c("All Matches", "Excluding Vålerenga"))

