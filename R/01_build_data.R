library(tidyverse)
library(haven)      # reads Stata (.DTA) files
library(labelled)   # searches and displays variable labels

ir <- read_dta("data/raw/ZMIR81FL.DTA")   # women aged 15-49
mr <- read_dta("data/raw/ZMMR81FL.DTA") 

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
          education2 = case_when (
            v106 %in% c(0,1) ~ "primary or less",
            v106 %in% c(2,3) ~ "secondary or higher",
            .default = NA
          ),
          wt = v005/1000000, 
          cluster = v021, 
          strata = v022
          ) |>
        mutate (age_group = fct_relevel(age_group, "adolescent"),
                 residence = fct_relevel(residence, "rural"),
                 wealth = fct_relevel(wealth, "poorest"),
                 marital_group = fct_relevel(marital_group, "never in union"),
                 marital_ever = fct_relevel(marital_ever, "never in union"), 
                 sex_activity = fct_relevel(sex_activity, "never had sex"),
                 ever_birth = fct_relevel(ever_birth, "no"),
                 modern_fp = fct_relevel(modern_fp, "no"),
                 internet_12m = fct_relevel(internet_12m, "no"), 
                education2 = fct_relevel(education2, "primary or less"),
                province = fct_relevel(province, "lusaka"), 
                )|>
                  
  select(sex, age, age_group, never_tested, visited_12m, province,residence, education, education2, wealth, marital_group, marital_ever, sex_activity, ever_birth, modern_fp, internet_12m, wt, cluster,strata)
  
nrow(women)                  # 5,889
ncol(women)                  # 18
count(women, sex_activity)   # 1,661 / 2,192 / 2,036, with no NA row
count(women, never_tested)   # compare with your earlier v781 counts



men <- mr |>
  filter(mv012 >=15, mv012 <= 24) |>
  mutate (sex = "male",
          age = mv012,
          age_group= if_else(mv012 <= 19, "adolescent", "young adult"),
          never_tested = if_else(mv781==0, 1, 0),
          visited_12m = case_when(sm112a >= 101 & sm112a <= 299 ~ 1,   
                                  sm112a >= 301 & sm112a <= 312 ~ 1,   
                                  sm112a >= 313 & sm112a <= 398 ~ 0,   
                                  sm112a >= 401 & sm112a <= 499 ~ 0,   
                                  sm112a == 995 ~ 0,                   
                                  .default = NA  ),
          visited_12m_alt = if_else(sm112a == 401, 1, visited_12m),  # Sensitivity version: "1 year ago" (401) counted as visited
          province = as_factor(mv024),
          residence = as_factor(mv025),
          education = as_factor(mv106),
          wealth = as_factor(mv190),
          marital_ever = if_else (mv501 == 0, "never in union", "ever in union"),
          sex_activity = case_when ( mv536 == 0 ~ "never had sex" ,
                                     mv536 == 1 ~ "recently active" ,
                                     mv536 == 3 ~ "not recently"),
          circumcision = case_when(mv483 == 0 ~ "not circumcised", 
                                   mv483e == 1 ~ "medical", 
                                   mv483d == 1 ~ "traditional",
                                   .default = NA),
          internet_12m = if_else(mv171a == 1, "yes", "no"),
          education2 = case_when (
            mv106 %in% c(0,1) ~ "primary or less",
            mv106 %in% c(2,3) ~ "secondary or higher",
            .default = NA
          ),
          wt = mv005/1000000, 
          cluster = mv021, 
          strata = mv022
  ) |>
  mutate (age_group = fct_relevel(age_group, "adolescent"),
          residence = fct_relevel(residence, "rural"),
          wealth = fct_relevel(wealth, "poorest"),
          marital_ever = fct_relevel(marital_ever, "never in union"), 
          sex_activity = fct_relevel(sex_activity, "never had sex"),
         circumcision= fct_relevel (circumcision, "not circumcised"),
          internet_12m = fct_relevel(internet_12m, "no"),
         education2 = fct_relevel(education2, "primary or less"),
         province = fct_relevel(province, "lusaka")) |>
  select(sex, age, age_group, never_tested, visited_12m, visited_12m_alt, province, residence, education, education2, wealth, marital_ever, sex_activity, circumcision, internet_12m, wt, cluster,strata)


nrow(men)                    
ncol(men)                    
count(men, visited_12m)      
count(men, circumcision)     


# Save ----
write_rds(women, "data/clean/women_youth.rds")
write_rds(men,   "data/clean/men_youth.rds")
