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


visitors_mn <- subset(men_design, visited_12m==1)
svymean(~never_tested, visitors_mn)
confint(svymean(~never_tested, visitors_mn))
svyby(~never_tested, ~age_group, visitors_mn, svymean)
confint(svyby(~never_tested, ~age_group, visitors_mn, svymean))


visitors_mn_alt <- subset(men_design, visited_12m_alt==1)
svymean(~never_tested, visitors_mn_alt)
confint(svymean(~never_tested, visitors_mn_alt))
svyby(~never_tested, ~age_group, visitors_mn_alt, svymean)
confint(svyby(~never_tested, ~age_group, visitors_mn_alt, svymean))

