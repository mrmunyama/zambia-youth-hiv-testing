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
