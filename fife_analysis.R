#devtools::install_github("dustinfife/flexplot")
devtools::load_all("~/Documents/R Packages/flexplot")
#require(flexplot)
require(flexifiers)
require(lme4)
require(party)
require(tidyverse)

d = read.csv("data/covid_formatted.csv", stringsAsFactors = T) %>%
  select(-c(Progress:a5, comments, response_n, news_current)) %>%
  select(-c6) %>%
  rename('close_tested_pos' = 'pos1',
         'tested_pos' = 'pos2',
         'tested_pos_num' = 'pos3',
         'flu_past' = 'flu1',
         'flu_future' = 'flu2',
         'covid_threatening' = 'attitude_covid') %>%
  select(-(babs1:babo8)) %>% 
  drop_na(vac_covid, ses) %>%
  mutate(vac_covid = scale(vac_covid),
         ses = scale(ses))
table(d$covid_threatening)
str(d)
# First use CAS to make data independent (ish)
mod = lmer(vac_covid~wave + (wave | id), data=d)
d$cov_vac_adj = flexplot:::cas_adjustment(d, model = mod, adjust = "all")
# rfmod = cforest(cov_vac_adj~., data=d %>%
#                                       select(-c(vac_covid, date, wave_f))
#                 )
# estmod = estimates(rfmod)
# save(rfmod, estmod, file = "data/rf_data.rdat")
#load("data/rf_data.rdat")
#estmod


#wave:age + wave:ses
mod1 = lmer(vac_covid~wave*party_n + (wave | id), data=d)
cluster_adjusted_scatter(vac_covid~wave + party_n |age + ses, data=d,
                         random = ~(wave | id), 
                         adjust_re = ~(wave | id), bins=2) %>%
  modify_smooth(method="lm")

cluster_adjusted_scatter(vac_covid~ses + party_n, data=d,
                         random = ~(wave | id), 
                         adjust_re = ~(wave | id), bins=2) %>%
  modify_smooth(method="lm")

mod = lmer(vac_covid~wave*party_n*ses + age + (wave | id), data=d)
cluster_adjusted_scatter(vac_covid~wave + party_n | ses, data=d,
                         object = mod, 
                         adjust_re = ~(wave | id), bins=6) %>%
  modify_smooth(method="lm")

## how much does SES matter?
full = lmer(vac_covid~wave*party_n*ses + age + (wave | id), data=d)
red  = lmer(vac_covid~wave*party_n*ses       + (wave | id), data=d)
model.comparison(full, red)

full = lmer(vac_covid~wave*party_n + ses*party_n + (wave | id), data=d)
red  = lmer(vac_covid~wave*party_n               + (wave | id), data=d)
model.comparison(full, red)
compare.fits(vac_covid~ses  | wave, data=d, full, red, bins=6, clusters=1000, jitter=c(.4, .4), alpha = .1)
estimates(full)
cluster_adjusted_scatter(vac_covid~wave|party_n, data=d,
                         object = full,
                         adjust_re = ~(wave | id), ghost.line="gray")
cluster_adjusted_scatter(vac_covid~ses|party_n, data=d,
                         object = full,
                         adjust_re = ~(wave | id), ghost.line="grey")

visualize(full, plot="model", formula = vac_covid~ses|party_n, sample=100)
visualize(full, plot="residuals")

  # wave, covid_threatening, vac_general, flu_future, child_current flu_explanation
mod1 = lmer(vac_covid~wave*party_n + (wave | id), data=d)
cluster_adjusted_scatter(vac_covid~wave|party_n, data=d,
                        object = mod1,
                         adjust_re = ~(wave | id))
cluster_adjusted_scatter(vac_covid~covid_threatening | wave, data=d,
                         random = ~(wave | id), 
                         bins=6,
                         adjust_re = ~(wave | id), method="lm")

# should covid_threatening have it's own thang?
mod1 = lmer(vac_covid~wave*covid_threatening + (wave + covid_threatening| id), data=d)
visualize(mod1, plot="model", formula = vac_covid~covid_threatening + id, sample=1000)
mod2 = lmer(vac_covid~wave*covid_threatening + (wave | id), data=d)
model.comparison(mod1, mod2)
  # yes it should

mod1 = lmer(vac_covid~wave*covid_threatening*party_n + (wave + covid_threatening| id), data=d)
cluster_adjusted_scatter(vac_covid~covid_threatening + party_n | wave, data=d,
                         object = mod1, 
                         bins=6,
                         adjust_re = ~(wave + covid_threatening | id), method="lm")

cluster_adjusted_scatter(vac_covid~wave + party_n | covid_threatening , data=d,
                         object = mod1, 
                         bins=6,
                         adjust_re = ~(wave + covid_threatening | id), method="lm")



cluster_adjusted_scatter(vac_covid~covid_threatening | wave, data=d,
                         random = ~(wave | id), 
                         bins=6,
                         adjust_re = ~(wave | id), method="lm")


cluster_adjusted_scatter(vac_covid~covid_threatening | wave, data=d,
                         random = ~(wave | id), 
                         bins=6,
                         adjust_re = ~(wave | id), method="lm")






mod1 = lmer(vac_covid~wave*covid_threatening + (wave | id), data=d)
cluster_adjusted_scatter(vac_covid~covid_threatening | wave, data=d,
                         object = mod1, bins=6,
                         adjust_re = ~(wave | id))

cluster_adjusted_scatter(vac_covid~covid_threatening | wave, data=d,
                         random = ~(wave | id), bins=6,
                         adjust_re = ~(wave | id))


flexplot(wave ~ covid_threatening, data=d)
cluster_adjusted_scatter(vac_covid~covid_threatening | wave, data=d,
                        random = ~(wave + covid_threatening |id), bins=6,
                        adjust_re = ~(wave + covid_threatening | id))
  # nothing there. Nix covid_threatening


m2 = lmer(vac_covid ~ wave * party_n + (wave + covid_threatening | id), data = d)
pred_wave = predict(m2, re.form = ~(wave | id), allow.new.levels = T)
pred_all  = predict(m2, re.form = ~(wave + covid_threatening | id), allow.new.levels = T)
pred_fixed = predict(m2, re.form = NA)
d$y_adj = d$vac_covid - (pred_wave - pred_fixed)
flexplot(y_adj~covid_threatening | wave, data=d)



cluster_adjusted_scatter(vac_covid~vac_general | wave, data=d,
                         random = ~(wave |id), bins=6, method="lm")
# nothing there. Nix vac_general

cluster_adjusted_scatter(vac_covid~flu_future | wave, data=d,
                         random = ~(wave |id), bins=6, method="lm", 
                         adjust = "intercept")

mod1 = lmer(vac_covid~wave*flu_future + (wave + flu_future| id), data=d)
visualize(mod1, plot="model", formula = vac_covid~flu_future + id | wave,sample = 100)
# nothing there. Nix vac_general




visualize(mod1, plot="model", formula = vac_covid~wave + id | party_n, sample = 100)

flexplot(cov_vac_adj~wave, data=d, ghost.line="grey")
flexplot(cov_vac_adj~wave | party_n, data=d, ghost.line="grey", method="lm")
flexplot(cov_vac_adj~attitude_covid, data=d, ghost.line="grey")
flexplot(cov_vac_adj~vac_general, data=d, ghost.line="grey")
flexplot(cov_vac_adj~flu_future, data=d, ghost.line="grey")
flexplot(cov_vac_adj~child_current, data=d, ghost.line="grey")
  # they're practically the same, so probably no need to do anymore

flexplot(cov_vac_adj~wave | attitude_covid, data=d, ghost.line="grey")
flexplot(cov_vac_adj~attitude_covid | wave, data=d, ghost.line="grey")
flexplot(cov_vac_adj~wave | vac_general, data=d, ghost.line="grey", method="lm")
flexplot(cov_vac_adj~vac_general | wave, data=d, ghost.line="grey", 
         bins=6, 
         ghost.reference = list(wave=1), 
         method="lm")
  # that's interesting!
d$news_current


