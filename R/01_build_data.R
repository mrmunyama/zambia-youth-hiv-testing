library(tidyverse)
library(haven)      # reads Stata (.DTA) files
library(labelled)   # searches and displays variable labels

ir <- read_dta("data/raw/ZMIR81FL.DTA")   # women aged 15-49

women <- ir |>
  filter(v012 >=15, v012 <= 24) |>
  mutate (sex = "female",
    age = v012,
          age_group= if_else(v012 <= 19, "adolescent", "young adult"),
          never_tested = if_else(v781==0, 1, 0),
          visited_12m = if_else(v394==1, 1, 0), 
          province = as_factor(v024),
          residence = as_factor(v025),
          education = as_factor(v106),
          wealth = as_factor(v190),
          marital_group = case_when(  v501 == 0 ~ "never in union" ,
                                      v501 %in% c(1, 2) ~ "currently in union" ,
                                      v501 %in% c(3,4,5) ~ "formerly in union",
                                      .default = NA),
          marital_ever = if_else (v501 == 0, "never in union", "ever in union"),
          sex_activity = case_when ( v536 == 0 ~ "never had sex" ,
                                     v536 == 1 ~ "recently active" ,
                                     v536 %in% c(2,3) ~ "not recently"),
          ever_birth = if_else (v201 == 0, "no", "yes"),
          modern_fp = if_else(v364 == 1, "yes", "no"),
          internet_12m = if_else(v171a == 1, "yes", "no"),
          wt = v005/1000000, 
          cluster = v021, 
          strata = v022
          ) |>
    select(sex, age, age_group, never_tested, visited_12m, province,residence, education, wealth, marital_group, marital_ever, sex_activity, ever_birth, modern_fp, internet_12m, wt, cluster,strata)
  
nrow(women)                  # 5,889
ncol(women)                  # 18
count(women, sex_activity)   # 1,661 / 2,192 / 2,036, with no NA row
count(women, never_tested)   # compare with your earlier v781 counts
