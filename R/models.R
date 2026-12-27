library(tidyverse)
library(survey)

options(survey.lonely.psu = "adjust")

men <- read_rds("data/clean/men_youth.rds")   
women <- read_rds("data/clean/women_youth.rds") 


women_design <- svydesign(ids= ~cluster,
                          strata= ~ strata,
                          weights= ~ wt,
                          data= women,
                          nest = TRUE
                         )

men_design <- svydesign(ids= ~cluster,
                        strata= ~ strata,
                        weights= ~ wt,
                        data= men,
                        nest = TRUE
                       )
visitors_wn <- subset (women_design, visited_12m==1)
visitors_mn <- subset (men_design, visited_12m==1)


model_women <- svyglm (never_tested ~ age_group + residence + education2 + province + wealth + marital_group + sex_activity + ever_birth + modern_fp + internet_12m, 
                       design = visitors_wn, 
                       family = quasibinomial())
summary(model_women)

library(car)

exp(coef(model_women))
exp(confint(model_women))

cbind(OR = exp(coef(model_women)), exp(confint(model_women)))

library(broom)
tidy(model_women, exponentiate = TRUE, conf.int = TRUE)
vif(model_women)


model_men <- svyglm (never_tested ~ age_group + residence + education2 + province + wealth + marital_ever + sex_activity + circumcision + internet_12m, 
                       design = visitors_mn, 
                       family = quasibinomial())

summary(model_men)
exp(coef(model_men))
exp(confint(model_men))

cbind(OR = exp(coef(model_men)), exp(confint(model_men)))
tidy(model_men, exponentiate = TRUE, conf.int = TRUE)
vif(model_men)

combined <- bind_rows(women, men)
combined <- mutate (combined, sex = fct_relevel(sex, "female"))

combined_design <- svydesign(ids= ~cluster,
                        strata= ~ strata,
                        weights= ~ wt,
                        data= combined,
                        nest = TRUE
                        )
visitor_combined <- subset (combined_design, visited_12m==1)
model_combined <- svyglm(never_tested ~ sex + age_group + residence + education2 + province + wealth + marital_ever + sex_activity + internet_12m, 
                         design = visitor_combined, 
                         family = quasibinomial()
                         )
summary(model_combined)
exp(coef(model_combined))
exp(confint(model_combined))

cbind(OR = exp(coef(model_combined)), exp(confint(model_combined)))
tidy(model_combined, exponentiate = TRUE, conf.int = TRUE)
vif(model_combined)

model_combined_pr <- svyglm(never_tested ~ sex + age_group + residence + education2 + province + wealth + marital_ever + sex_activity + internet_12m, 
                         design = visitor_combined, 
                         family = quasipoisson(link = "log")
)

tidy(model_combined_pr, exponentiate = TRUE, conf.int = TRUE)


model_men_pr <- svyglm (never_tested ~ age_group + residence + education2 + province + wealth + marital_ever + sex_activity + circumcision + internet_12m, 
                     design = visitors_mn, 
                     family = quasipoisson(link = "log"))
tidy(model_men_pr, exponentiate = TRUE, conf.int = TRUE)


model_women_pr <- svyglm (never_tested ~ age_group + residence + education2 + province + wealth + marital_group + sex_activity + ever_birth + modern_fp + internet_12m, 
                       design = visitors_wn, 
                       family = quasipoisson(link = "log"))
tidy(model_women_pr, exponentiate = TRUE, conf.int = TRUE)


results <- bind_rows(
  tidy(model_women, exponentiate = TRUE, conf.int = TRUE) |> mutate(model = "Women"),
  tidy(model_men, exponentiate = TRUE, conf.int = TRUE) |> mutate(model = "Men"),
  tidy(model_combined, exponentiate = TRUE, conf.int = TRUE) |> mutate(model = "Combined"),
  
) |>
  filter(term != "(Intercept)")

write_csv(results, "output/model_results.csv")