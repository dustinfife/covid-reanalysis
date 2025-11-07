#devtools::install_github("dustinfife/flexplot")
devtools::load_all("~/Documents/R Packages/flexplot")
require(LongituRF)
require(flexifiers)
require(lme4)
require(party)
require(tidyverse)

d = read.csv("data/covid_formatted.csv", stringsAsFactors = T) %>%
  select(-c(Progress:a5, comments, response_n, news_current, wave_f)) %>%
  select(-c(c6, blm1:zip, minority:child_age, gender_other, income, f4,
            SES_n, depressed, anxiety, finance, age_current,
            education, income_precentile, education_precentile, gender_current,
            strength_f, party, party_w1, party_dem,
            gender.Male, gender.Female, gender.NA, gender.Other, gender_f)) %>%
  rename('close_tested_pos' = 'pos1',
         'tested_pos' = 'pos2',
         'tested_pos_num' = 'pos3',
         'flu_past' = 'flu1',
         'flu_future' = 'flu2',
         'covid_threatening' = 'attitude_covid') %>%
  mutate(ses = scale(ses),
         tested_pos_num = ifelse(is.na(tested_pos_num), 0, tested_pos_num)) %>%
  drop_na

sort(names(d))

# Convert factors/characters to numeric dummy codes
# (MERF's forest backend doesn't handle factors well)
d_numeric = d %>%
  mutate_if(is.factor, ~as.numeric(as.factor(.)))

# Identify grouping variable and response
y = d_numeric$vac_covid
clusters = d_numeric$id

# Random-effect design matrix (random intercepts)
Z = model.matrix(~ wave, data = d_numeric)
X = d_numeric %>% select(-vac_covid)

# set.seed(2025)
# 
# merf_fit = MERF(X, y, id = d$id, Z, time=d$wave, sto="none")
# vi = merf_fit$forest$importance %>%
#   data.frame %>% 
#   arrange(IncNodePurity)
# vi
# save(merf_fit, vi, file="data/merf.rdata")

