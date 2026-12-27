# 04_figures.R
# Purpose: Forest plot of the combined logistic regression model.

# Load ----
library(tidyverse)

model_results <- read_csv("output/model_results.csv", show_col_types = FALSE)

combined_results <- filter(model_results, model == "Combined")

# Lookup table: raw term -> readable label and group ----
# Each label states the comparison, so the reference category is visible.
lookup <- tribble(
  ~term,                           ~label,                                     ~group,
  "sexmale",                       "Male (vs female)",                         "Sex and age",
  "age_groupyoung adult",          "Aged 20–24 (vs 15–19)",                    "Sex and age",
  "education2secondary or higher", "Secondary or higher (vs primary or less)", "Education and information",
  "internet_12myes",               "Used internet in last 12 months (vs not)", "Education and information",
  "marital_everever in union",     "Ever in union (vs never)",                 "Partnership and sexual activity",
  "sex_activityrecently active",   "Sexually active, last 4 weeks (vs never had sex)", "Partnership and sexual activity",
  "sex_activitynot recently",      "Sexually active, not recently (vs never had sex)", "Partnership and sexual activity",
  "residenceurban",                "Urban (vs rural)",                         "Residence and wealth",
  "wealthpoorer",                  "Poorer (vs poorest)",                      "Residence and wealth",
  "wealthmiddle",                  "Middle (vs poorest)",                      "Residence and wealth",
  "wealthricher",                  "Richer (vs poorest)",                      "Residence and wealth",
  "wealthrichest",                 "Richest (vs poorest)",                     "Residence and wealth",
  "provincecentral",               "Central",                                  "Province (vs Lusaka)",
  "provincecopperbelt",            "Copperbelt",                               "Province (vs Lusaka)",
  "provinceeastern",               "Eastern",                                  "Province (vs Lusaka)",
  "provinceluapula",               "Luapula",                                  "Province (vs Lusaka)",
  "provincemuchinga",              "Muchinga",                                 "Province (vs Lusaka)",
  "provincenorthern",              "Northern",                                 "Province (vs Lusaka)",
  "provincenorth western",         "North-Western",                            "Province (vs Lusaka)",
  "provincesouthern",              "Southern",                                 "Province (vs Lusaka)",
  "provincewestern",               "Western",                                  "Province (vs Lusaka)"
)

# Add labels and groups to the results ----
combined_results <- left_join(combined_results, lookup, by = "term")

# Check: any term without a label? Should return 0 rows.
filter(combined_results, is.na(label))

# Set the display order ----
# ggplot draws the y-axis from the bottom up, so reverse the lookup order
# to show rows top to bottom as listed above.
combined_results <- combined_results |>
  mutate(label = factor(label, levels = rev(lookup$label)),
         group = factor(group, levels = unique(lookup$group)))

# Forest plot ----
forest_combined <- ggplot(combined_results,
                          aes(x = estimate, y = label)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high),
                  colour = "#1b6ca8") +
  scale_x_log10() +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  labs(title    = "Characteristics associated with never having been tested for HIV",
       subtitle = "Young people aged 15–24 who visited a health facility in the past 12 months, Zambia 2024",
       x        = "Adjusted odds ratio (95% CI, log scale)",
       y        = NULL,
       caption  = "Survey-weighted logistic regression, ZDHS 2024.\nOdds ratios above 1 indicate higher odds of never having been tested.") +
  theme_minimal() +
  theme(strip.text.y = element_text(angle = 0, hjust = 0),
        plot.title.position = "plot")

forest_combined

# Save ----
ggsave("output/forest_combined.png", forest_combined,
       width = 10, height = 7, dpi = 300, bg = "white")