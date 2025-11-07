#devtools::install_github("dustinfife/flexplot")
devtools::load_all("~/Documents/R Packages/flexplot")
source("functions.R")
require(flexifiers)
require(lme4)
require(party)
require(tidyverse)
require(lavaan)

# id, wave, age, ses, covid_threatening, vac_covid, party_n,
# flu_past, flu_future, vac_general
load("data/fife_data.rdat")


# strength                                  5.694890e-03   18.77891798
# ses                                       6.566978e-03   29.44154228
# wave                                      2.645442e-03   39.77100235
# age                                       1.019378e-02   48.22694357
# id                                        8.574910e-03   51.73204940
# party_n                                   2.079417e-02   54.60614879
# flu_past                                  1.944405e-02  116.85413909
# covid_threatening                         5.308634e-02  160.42151047
# flu_future                                1.964725e-01  552.41539493
# vac_general                               2.411554e-01  610.42974034

# vac_general, flu_future, covid_threatening, flu_past, party_n
cluster_adjusted_scatter(vac_covid~vac_general | wave, 
                         data=d, 
                         random = ~(vac_general + wave | id), bins=6)
  ## ogive! relationship there! (and there should be a random slope)

cluster_adjusted_scatter(vac_covid~flu_future | wave, 
                         data=d, 
                         random = ~(flu_future + wave | id), bins=6) %>%
  modify_smooth(method="cubic")


cluster_adjusted_scatter(vac_covid~covid_threatening | wave, 
                         data=d, 
                         random = ~(covid_threatening + wave | id), 
                         bins=6,
                         ghost.line="grey") %>%
  modify_smooth(method="cubic")
  # these are all really the same thing, aren't they?
  # either that or they're obvious and uninteresting

cluster_adjusted_scatter(vac_covid~flu_past | wave, 
                         data=d, 
                         random = ~(flu_past + wave | id), 
                         bins=6,
                         ghost.line="grey") 
  # a somewhat weak relationship....maybe not worth pursuing

  ### if we "control" for these variables, are we simply controlling for the very
  ### thing we're trying to model?
  ### unless you want to treat covid as something above and beyond?

cluster_adjusted_scatter(vac_covid~party_n | wave, 
                         data=d, 
                         random = ~(wave | id), 
                         bins=6,
                         ghost.line="grey") 
  # hmmm....it seems the RF may not be the best....
  # then again these are main effects

cluster_adjusted_scatter(vac_covid~covid_threatening |  wave + party_n, 
                         data=d, 
                         random = ~(wave | id), 
                         bins=6, ghost.line="black", alpha = .1, 
                         ghost.reference = list(wave=1, party_n = "Democrat")) 


cluster_adjusted_scatter(vac_covid~covid_threatening |  wave + party_n, 
                         data=d, 
                         random = ~(wave | id), 
                         bins=6, ghost.line="black", alpha = .1, 
                         ghost.reference = list(wave=1, party_n = "Republican")) 
  # have I found a three-way interaction in the wild???

# threat is interacting with wave; 
cluster_adjusted_scatter(vac_covid~covid_threatening + party_n|  wave, 
                         data=d, 
                         random = ~(wave | id), 
                         bins=6, alpha = .1) 
# party is interacting with wave;
# threat and party is, but not in all waves

full = lmer(vac_covid~covid_threatening*party_n*wave + 
              (wave + covid_threatening | id), data=d)

# do we need a random slope?
visualize(full, plot="model", formula = vac_covid~covid_threatening + id, sample = 900)
reduced = lmer(vac_covid~covid_threatening*party_n*wave + (wave  | id), data=d)
model.comparison(full, reduced)
  # yes we do!

# do we need that threeway interaction?
reduced = lmer(vac_covid~covid_threatening*party_n +
                          covid_threatening*wave + 
                          party_n*wave + 
                 (wave + covid_threatening | id), data=d)
compare.fits(vac_covid~covid_threatening |  wave + party_n, 
             data=d, full, reduced, clusters=500, bins=6)
# it looks pretty close
model.comparison(full, reduced)
  # it's ambiguous, but probably not a major effect. Let's drop it

final = reduced

visualize(final, plot="residuals")
  ## pretty pyramids and diamonds!
summary(final)

cluster_adjusted_scatter(vac_covid~wave + party_n|  covid_threatening, 
                         data=d, 
                         random = ~(wave + covid_threatening | id), 
                         bins=3, alpha = .1) 



# cluster_adjusted_scatter(vac_covid~ses | wave, 
#                          data=d, 
#                          random = ~( wave| id), 
#                          bins=6,
#                          ghost.line="grey") %>%
#   modify_smooth(method="quadratic")
# 
# # what's with that high ses/low vaccine person?
# d %>% arrange(id, wave) %>% dplyr::filter(ses>2.5 & vac_covid<4) %>%
#   select(flu_past:covid_threatening, news.MSNBC, race.Asian) 
#   # strength = how strong their political opinions are (2 = highest)
# 
# 
# 
# #ok...let's do age, ses, party_n, and covid_threatening
# k = d %>% select(id, wave, age, ses, covid_threatening, vac_covid, party_n,
#                  flu_past, flu_future, vac_general) %>%
#   mutate(covid_threatening = scale(covid_threatening), 
#          vac_covid = scale(vac_covid))
# # which need random effects?
# # which CAN be random effects?
# head(k)
#   # not age, not party, not ses
#   # let's evaluate covid_threatening
# mod = lmer(vac_covid~ covid_threatening  + 
#              (covid_threatening  | id), data=d)
# visualize(mod, plot="model", formula = vac_covid ~ covid_threatening + id , sample = 100, bins=6)
#   # there probably should be a random intercept, but let's see in context with a model comparison
# 
# full    = lmer(vac_covid~ses + age + I(age^2) + wave:party_n + covid_threatening + 
#              (covid_threatening + wave | id), data=d)
# reduced = lmer(vac_covid~ses + age + I(age^2) + wave:party_n + covid_threatening + 
#               ( wave                   | id), data=d)
# 
# model.comparison(full, reduced)
#   # yes, we should keep it
# 
# p = cluster_adjusted_scatter(vac_covid~covid_threatening + party_n | wave, 
#                          data = k, 
#                          random = ~(wave + covid_threatening | id),
#                          bins = 6, alpha = .2) #%>%
# flexifiers:::remove_geom(p, "GeomSmooth")
#   # looks like a possible threeway interaction
# 
# full    = lmer(vac_covid~wave:party_n + covid_threatening +  
#                  (covid_threatening + wave | id), data=k)
# 
# cluster_adjusted_scatter(vac_covid~covid_threatening + party_n | wave, 
#                          data = k, 
#                          object = full, 
#                          bins = 6, alpha = .2)
# cluster_adjusted_scatter(vac_covid~wave + party_n | covid_threatening, 
#                          data = d, 
#                          object = full, 
#                          random = ~(wave | id), 
#                          bins = 3, alpha = .2)
# 
# full    = lmer(vac_covid~wave*party_n  +  covid_threatening +
#                  (covid_threatening + wave | id), data=d)
# reduced = lmer(vac_covid~wave + party_n  +  covid_threatening +
#                  (covid_threatening + wave | id), data=d)
# model.comparison(full, reduced)
# 
# cluster_adjusted_scatter(vac_covid~wave + party_n | covid_threatening, 
#                          data=d, 
#                          random = ~(covid_threatening + wave | id),  
#                          bins=6,
#                          ghost.line="grey")  %>% flexifiers:::remove_geom("GeomSmooth")
# 
# full    = lmer(vac_covid~wave*party_n*covid_threatening +
#                  (covid_threatening + wave | id), data=k)
# reduced = lmer(vac_covid~wave*party_n  +  covid_threatening +
#                  (covid_threatening + wave | id), data=k)
# model.comparison(full, reduced)
# 
# summary(full)
# 
# 
# 
# cluster_adjusted_scatter(vac_covid~covid_threatening + party_n | wave, 
#                          object = full, 
#                          bins=6,
#                          ghost.line="grey") #%>%
# 
# reduced    = lmer(vac_covid~wave:party_n + 
#                     covid_threatening:party_n + 
#                     covid_threatening:wave + 
#                     (covid_threatening + wave | id), data=k)
# compare.fits(vac_covid~covid_threatening  | wave + party_n, data=k, full, reduced, clusters=100, bins=6)
# model.comparison(full, reduced)
#   # whoa! I found a three-way interaction in the wild!
# visualize(full, plot="residuals")
# 
# cluster_adjusted_scatter(vac_covid~strength + party_n | wave, 
#                          data=d, 
#                          random = ~( | id), 
#                          bins=6,
#                          ghost.line="grey") %>%
#   modify_smooth(method="quadratic")
# 
# 
# 
# 
# d$strength
# head(d)
# # good candidate for polynomial!
# 
# 
# library(lme4)
# 
# library(splines)
# m_spline = lmer(vac_covid ~ ns(vac_general, df = 4) + (vac_general |id), data = d)
# cluster_adjusted_scatter(vac_covid~vac_general , 
#                          object = m_spline)
# 
# library(ggplot2)
# 
# 
# 
# 
# 
# cluster_adjusted_scatter(vac_covid~flu_future_f, 
#                          data=d %>% mutate(flu_future_f = factor(flu_future, ordered=T)), 
#                          random = ~(flu_future | id))
#   ## best to model that as a factor
# # 
# # 
# # 
# # require(splines)
# # mod = lmer(vac_covid~vac_general + I(vac_general^2) + (vac_general | id), data=d %>% mutate(vac_general = scale(vac_general)))
# # visualize(mod, plot="model", sample = 100)
# # visualize(mod)
# # 
# # 
# # 
# # 
# # 
# # # 1. Define the nonlinear function
# # logistic_fun = deriv(
# #   expr = ~ Asym / (1 + exp(-(vac_general - xmid)/scal)),
#   namevec = c("Asym", "xmid", "scal"),
#   function.arg = c("vac_general", "Asym", "xmid", "scal")
# )
# 
# # 2. Fit the nonlinear mixed model
# m_logistic = nlmer(
#   vac_covid ~ logistic_fun(vac_general, Asym, xmid, scal) ~ (Asym | id),
#   data = d,
#   start = c(Asym = 5.8, xmid = 4.5, scal = 1)
# )
# pars = fixef(m_logistic)
# pars
# # Asym, xmid, scal
# 
# newdat = data.frame(
#   vac_general = seq(min(d$vac_general, na.rm = TRUE),
#                     max(d$vac_general, na.rm = TRUE),
#                     length.out = 100)
# )
# 
# newdat$pred = pars["Asym"] / (1 + exp(-(newdat$vac_general - pars["xmid"]) / pars["scal"]))
# 
# 
# 
# ggplot(d, aes(vac_general, vac_covid)) +
#   geom_point(alpha = .3) +
#   geom_line(data=newdat, aes(y = pred), color = "red", size = 1)
