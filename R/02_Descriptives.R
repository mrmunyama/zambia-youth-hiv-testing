library(tidyverse)
library(survey)


mr <- read_rds("data/clean/men_youth.rds")   
ir <- read_rds("data/clean/women_youth.rds") 

options(survey.lonely.psu = "adjust")

women_design <- svydesign(ids= ~cluster,
                          strata= ~ strata,
                          weights= ~ wt,
                          data= ir,
                          nest = TRUE
                          )

men_design <- svydesign(ids= ~cluster,
                        strata= ~ strata,
                        weights= ~ wt,
                        data= mr,
                        nest = TRUE
                       )

visitors_wn <- subset(women_design, visited_12m==1)
svymean(~never_tested, visitors_wn)
confint(svymean(~never_tested, visitors_wn))

svyby(~never_tested, ~age_group, visitors_wn, svymean)
confint(svyby(~never_tested, ~age_group, visitors_wn, svymean))

res_w <- svyby(~never_tested, ~age_group, visitors_wn, svymean)
ci_w <- confint(res_w)

women_tab <- tibble(
  sex = "Female",
  age_group = res_w$age_group,
  est   = res_w$never_tested * 100,
  low   = ci_w[, 1] * 100,
  high  = ci_w[, 2] * 100
) |> mutate(result = sprintf("%.1f (%.1f–%.1f)", est, low, high))


visitors_mn <- subset(men_design, visited_12m==1)
svymean(~never_tested, visitors_mn)
confint(svymean(~never_tested, visitors_mn))
svyby(~never_tested, ~age_group, visitors_mn, svymean)
confint(svyby(~never_tested, ~age_group, visitors_mn, svymean))

res_m <- svyby(~never_tested, ~age_group, visitors_mn, svymean)
ci_m <- confint(res_m)

men_tab <- tibble(
  sex = "Male",
  age_group = res_m$age_group,
  est   = res_m$never_tested * 100,
  low   = ci_m[, 1] * 100,
  high  = ci_m[, 2] * 100
)|> mutate(result = sprintf("%.1f (%.1f–%.1f)", est, low, high))

table_1 <- bind_rows(men_tab, men_tab) |>
  mutate(age_group = fct_recode(age_group,
                                "Adolescent (15–19)"  = "adolescent",
                                "Young adult (20–24)" = "young adult"))|>
           select(sex, age_group, result)


visitors_mn_alt <- subset(men_design, visited_12m_alt==1)
svymean(~never_tested, visitors_mn_alt)
confint(svymean(~never_tested, visitors_mn_alt))
svyby(~never_tested, ~age_group, visitors_mn_alt, svymean)
confint(svyby(~never_tested, ~age_group, visitors_mn_alt, svymean))

dir.create("output")
write_csv(table1, "output/table1.csv")

