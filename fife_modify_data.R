require(tidyverse)
source("functions.R")
d = read.csv("data/covid_formatted.csv", stringsAsFactors = T) %>%
  rename('vac_covid_1' = 'c4',
         'vac_covid_2' = 'c5',
         'thr_covid_1' = 'c1',
         'thr_covid_2' = 'c2',
         'thr_covid_3' = 'c3',
         'vac_1' = 'v1',
         'vac_2' = 'v2',
         'vac_3' = 'v3',
         'vac_4' = 'v4',
         'vac_5' = 'v5',
         'vac_6' = 'v6',
         'vac_7' = 'v7',
         'vac_8' = 'v8',
         'vac_9' = 'v9',
         'vac_10' = 'v10', 
         'close_tested_pos' = 'pos1',
         'tested_pos' = 'pos2',
         'tested_pos_num' = 'pos3',
         'flu_past' = 'flu1',
         'flu_future' = 'flu2',
         'covid_threatening' = 'attitude_covid') %>%
  select(c(id, wave, age, ses, party_n, 
           vac_1:vac_10, thr_covid_1:thr_covid_3, vac_covid_1:vac_covid_2,
           covid_threatening, vac_covid, vac_general, flu_future, flu_past)) %>%
  mutate(ses_scaled = scale(ses),
         covid_thr_scaled = scale(covid_threatening), 
         vac_covid_scaled = scale(vac_covid), 
         vac_gen_scaled = scale(vac_general), 
         party_num = as.numeric(party_n)) 

d_wide = d %>%
  pivot_wider(
    id_cols = c(id, ses, ses_scaled, party_num), 
    names_from = wave, 
    values_from = c(vac_covid_1:vac_covid_2, thr_covid_1: thr_covid_3,
                    vac_1:vac_10), 
    names_glue = "{.value}_w{wave}"
  )

# model3 = build_sem_model(waves = 1:6)
# cat(model3)
# require(lavaan)
# fit3 = growth(model3, data = d_wide, missing = "fiml", estimator = "MLR")

save(d, d_wide, fit3, file="data/fife_data.rdat")
