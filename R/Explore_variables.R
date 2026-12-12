# 00_explore_variables.R
# Purpose: Find and check the variables needed for the analysis
#          in the ZDHS 2024 women's (IR) and men's (MR) files.
# Note:    Exploration only. The analysis pipeline starts in 01_build_data.R.
#          All counts below are unweighted.

# Load ----
library(tidyverse)
library(haven)      # reads Stata (.DTA) files
library(labelled)   # searches and displays variable labels

ir <- read_dta("data/raw/ZMIR81FL.DTA")   # women aged 15-49
mr <- read_dta("data/raw/ZMMR81FL.DTA")   # men aged 15-59

# Size of the files ----
nrow(ir)   # 13,951 women (rows = people)
nrow(mr)   # 12,585 men
ncol(ir)   # 6,140 variables (columns = questions and derived measures)

# Search for variables: women ----
look_for(ir, "self")
look_for(ir, "test")              # found v781: ever been tested for HIV
look_for(ir, "health facility")   # found v394: visited health facility in last 12 months
look_for(ir, "kit")               # found v856: knowledge and use of HIV self-test kits

# Search for variables: men ----
look_for(mr, "self")
look_for(mr, "test")              # found mv781 (ever tested) and mv856 (self-test kits)
look_for(mr, "health facility")   # no recent-visit question found
look_for(mr, "visit")             # found sm112a: last time visited a healthcare facility
look_for(mr, "facility")

# Confirm there is no men's version of the women's facility question ----
"mv394" %in% names(mr)            # FALSE: the standard variable does not exist
look_for(mr, "12 months")         # nothing about facility visits
View(look_for(mr, "health"))      # only sm112a is relevant

# Full label and codes of the men's facility variable ----
var_label(mr$sm112a)    # "last time visited a healthcare facility"
val_labels(mr$sm112a)   # 1xx days, 2xx weeks, 3xx months, 4xx years,
# 995 never visited, 998 don't know
# sm112a is country-specific ("s" prefix) and records time since last visit,
# so a "visited in the last 12 months" variable must be constructed for men.

# Does "ever tested" already include self-testing? ----
count(mr, mv781, mv856)
count(ir, v781, v856)
# Only 27 men and 6 women who have used a self-test kit say they were never
# tested, so self-testers are already counted in "ever tested".
# Decision: self-testing dropped as a main angle.
# Note: among the never-tested, 89% of women and 84% of men had never heard
# of self-test kits (all ages). Possible supporting statistic.

# Missed opportunities: women aged 15-24 ----
count(filter(ir, v012 >= 15, v012 <= 24), v394, v781)
# 5,889 women aged 15-24. Of 4,030 who visited a facility, 984 never tested (24%).
# Of 1,859 who did not visit, 894 never tested (48%).
# 984 of 1,878 never-tested young women (52%) had visited a facility.

# Missed opportunities: adolescent women aged 15-19 ----
count(filter(ir, v012 >= 15, v012 <= 19), v394, v781)
# Of 2,105 visitors aged 15-19, 865 never tested (41%).
# By subtraction, visitors aged 20-24: 119 of 1,925 never tested (6%).
# 865 of 984 missed young women (88%) are aged 15-19.
# Likely explanation: routine antenatal HIV testing among older women.
# To test: include "has given birth" in the regression.

# Variables noted for later (men) ----
# mv766a / mv766b: number of sexual partners in last 12 months
# mv763a: had any STI in last 12 months
# mv481: covered by health insurance
# Men aged 15-24: construct facility visit in last 12 months ----
mr_youth <- filter(mr, mv012 >= 15, mv012 <= 24)
nrow(mr_youth)

count(mr_youth, sm112a)


mr_youth <- mutate(mr_youth, visited_12m = case_when(
  sm112a >= 101 & sm112a <= 299 ~ 1,   # days or weeks ago: within the year
  sm112a >= 301 & sm112a <= 312 ~ 1,   # 1 to 12 months ago
  sm112a >= 313 & sm112a <= 398 ~ 0,   # more than 12 months ago
  sm112a >= 401 & sm112a <= 499 ~ 0,   # years ago
  sm112a == 995 ~ 0,                   # never visited
  .default = NA                        # 399 (months unknown), 998 (don't know)
))

count(mr_youth, visited_12m)
count(mr_youth, visited_12m, mv781)

mr_youth <- mutate(mr_youth, age_group = if_else(mv012 <= 19, "adolescent", "young adult"))
count(mr_youth, age_group)

mr_youth <- mutate(mr_youth, visited_12m_alt = if_else (sm112a == 401, 1, visited_12m))

mr_youth |>
  filter(visited_12m == 1) |>
  count(age_group, mv781) |>
  group_by(age_group) |>
  mutate (pct = n/sum(n) * 100)

mr_youth |>
  filter(visited_12m_alt == 1) |>
  count(mv781) |>
  mutate (pct = n/sum(n) * 100)

ir_youth <- filter(ir, v012>= 15, v012<=24)
ir_youth <- mutate (ir_youth, age_group= if_else(v012 <= 19, "adolescent", "young adult"))

ir_youth |>
  filter(v394 == 1) |>
  count(age_group, v781) |>
  group_by(age_group) |>
  mutate (pct= n/sum(n) * 100)

ir_youth <- mutate(ir_youth, wt = v005/1000000)

ir_youth |>
  filter(v394 == 1) |>
  count(age_group, v781, wt = wt) |>
  group_by(age_group) |>
  mutate (pct= n/sum(n) * 100) |> 
  ungroup()

mr_youth <- mutate (mr_youth, wt = mv005/1000000)

mr_youth |>
  filter(visited_12m == 1) |>
  count(age_group, mv781, wt = wt) |>
  group_by(age_group) |>
  mutate (pct = n/sum(n) * 100)


look_for(ir_youth, "region", "internet", "birth", "education", "wealth", "marital", "age first sex", "sexual activity", "contraceptive", "circumcised")
look_for(ir_youth, "residence")
look_for(ir_youth, "marital")
look_for(ir_youth, "children ever born")
look_for(ir_youth, "first sex")
look_for(ir_youth, "recent sex")
look_for(ir_youth, "contraceptive")
count(ir_youth, v501)

ir_youth <- mutate(ir_youth, marital_group = case_when(
  v501 == 0 ~ "never in union" ,
  v501 %in% c(1, 2) ~ "currently in union" ,
  v501 %in% c(3,4,5) ~ "formerly in union",
  .default = NA
))

ir_youth <- mutate(ir_youth, marital_ever = if_else(v501 == 0, "never in union", "ever in union"))
count(ir_youth, marital_group)


ir_youth <- mutate(ir_youth, sex_activity = case_when (
  v536 == 0 ~ "never had sex" ,
  v536 == 1 ~ "recently active" ,
  v536 %in% c(2,3) ~ "not recently"
))
count(ir_youth, sex_activity)


ir_youth <- mutate (ir_youth, ever_birth = if_else (v201 == 0, "no", "yes"))
ir_youth <- mutate (ir_youth, modern_fp = if_else (v364 == 1, "yes", "no"))
ir_youth <- mutate (ir_youth, internet_12m = if_else(v171a == 1, "yes", "no"))

look_for(mr_youth, "region")
look_for(mr_youth, "residence")
look_for(mr_youth, "education")
look_for(mr_youth, "wealth")
look_for(mr_youth, "marital")
look_for(mr_youth, "recent sex")
look_for(mr_youth, "internet")
look_for(mr_youth, "circumcised")

mr_youth <- mutate(mr_youth, circumcision = case_when(
mv483 == 0 ~ "not circumcised", 
mv483e == 1 ~ "medical", 
mv483d == 1 ~ "traditional",
.default = NA
))


mr_youth <- mutate(mr_youth, marital_group = case_when(
  mv501 == 0 ~ "never in union" ,
  mv501 %in% c(1, 2) ~ "currently in union" ,
  mv501 %in% c(3,4,5) ~ "formerly in union",
  .default = NA
))
count(mr_youth, marital_group)
mr_youth <- mutate(mr_youth, marital_ever = if_else(mv501 == 0, "never in union", "ever in union"))

mr_youth <- mutate(mr_youth, sex_activity = case_when (
  mv536 == 0 ~ "never had sex" ,
  mv536 == 1 ~ "recently active" ,
  mv536 == 3 ~ "not recently"
))
count(mr_youth, sex_activity)


mr_youth <- mutate (mr_youth, internet_12m = if_else(mv171a == 1, "yes", "no"))
count(mr_youth, internet_12m)
