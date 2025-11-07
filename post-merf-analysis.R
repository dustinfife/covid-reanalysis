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


# Predicted latent variable scores for each person and wave
pred_sem = as.data.frame(lavPredict(fit3, type = "lv"))
pred_sem$id = d_wide$id[lavInspect(fit3, "case.idx")]

# Merge predictions with original data (for party/threat info)
d_pred = left_join(d_wide, pred_sem, by = "id")

# 1. Recreate flexplot's bin structure for covid_threatening
break.me = flexplot_break_me(
  data = d,
  predictors = c("wave", "party_n", "covid_threatening"),
  given = "covid_threatening",
  axis = c("wave", "covid_threatening"),
  bins = 6
)

breaks = flexplot_create_breaks(
  break.me = break.me,
  breaks = NULL,
  data = d,
  labels = NULL,
  bins = 6
)

# 2. Use the same cut points flexplot uses
cutpoints = breaks$covid_threatening
cutlabels = label_bins(NULL, breaks$covid_threatening)

# 3. Apply the same cut to your own dataset
d_long_pred = d_pred %>%
  pivot_longer(
    cols = starts_with("covid_intent_w"),
    names_to = "wave",
    values_to = "pred_intent"
  ) %>%
  mutate(
    wave = as.numeric(gsub("covid_intent_w", "", wave)),
    threat_bin = cut(covid_threat_w1, breaks = cutpoints, labels = cutlabels, include.lowest = TRUE)
  ) %>%
  dplyr::filter(!is.na(threat_bin))

# ---- Plot individual model-implied trajectories ----
p = ggplot(d_long_pred, aes(x = wave, y = pred_intent, color = factor(party_num))) +
  geom_line(aes(group = id), col = "grey", alpha = 0.15) +  # each person's predicted line
  stat_summary(fun = mean, geom = "line", size = 1.2,
               aes(linetype = factor(party_num))) +
  facet_grid(as.formula(~threat_bin),labeller = custom.labeler)+ 
  scale_color_manual(
    values = c("1" = "#E15759", "2" = "#4E79A7"),
    labels = c("Democrat", "Republican")
  ) +
  scale_linetype_manual(
    values = c("1" = "solid", "2" = "dashed"),
    labels = c("Democrat", "Republican")
  ) +
  labs(
    x = "Wave",
    y = "Covid Vaccination Intention",
    color = "Party",
    linetype = "Party"
  ) +
  theme_bw(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "right"
  ) 
  modify_labels(p, x="Wave", col_panels = "Perceived \nCovid Threat")

k = d_long_pred %>%
  rename('covid_threatening_binned' = 'threat_bin')

k %>% select(wave, pred_intent, party_num, covid_threatening_binned)
k$party_num = factor(k$party_num,
                     levels = c(1, 2),
                     labels = c("Democrat", "Republican"))



k$covid_threatening
mod = lmer(vac_covid~wave*party_n*covid_threatening + (wave + covid_threatening | id), data=d)
cluster_adjusted_scatter(vac_covid~wave + party_n | covid_threatening, 
                         data=d, 
                         alpha = .1,
                         object = mod,
                         bins=6,
                         smooth=F) +
  stat_summary(data=k, 
               aes(x=wave, y=pred_intent, color = factor(party_num), linetype = factor(party_num)),
               fun=mean, geom="line", size=1.2, inherit.aes = F) +
  scale_color_manual(
    values = c("1" = "#E15759", "2" = "#4E79A7"),
    labels = c("Democrat", "Republican")
  ) +
  scale_linetype_manual(
    values = c("1" = "solid", "2" = "dashed"),
    labels = c("Democrat", "Republican")
  ) +
  labs(
    x = "Wave",
    y = "Covid Vaccination Intention",
    color = "Party",
    linetype = "Party"
  )
   %>% 
  modify_smooth(color = c("#E15759", "#4E79A7")) %>%
  modify_labels(x="Wave", col_panels = "Perceived \nCovid Threat")








head(d_long)

predictions = lavPredict(fit3)
d_pred = bind_cols(d_wide, as.data.frame(lavPredict(fit3)))


fs = lavPredict(fit3, type = "lv")  # works because i & s are latent
d_pred = d_wide %>%
  bind_cols(as.data.frame(fs)[, c("i", "s")]) %>%
  mutate(
    pred_intent_w1 = i + 0*s,
    pred_intent_w2 = i + 1*s,
    pred_intent_w3 = i + 2*s
  )


lavNames(fit3)
?lavNames

d_pred = d_wide %>%
  bind_cols(as.data.frame(pred_sem) %>%
              select(starts_with("covid_intent_w"))) %>%
  rename_with(~ paste0("pred_", .), starts_with("covid_intent_w"))


# 
# # create a plot of the growth curve model
# idx = lavInspect(fit3, "case.idx")
# preds = as.data.frame(lavPredict(fit3)) %>%
#   tibble(id = idx) 
# 
# # add an index column to your data
# d_wide = d_wide %>% mutate(case = row_number())
# 
# # join
# d_pred = left_join(d_wide, preds, by = "id") %>%
#   pivot_longer(
#     cols = starts_with("covid_intent_w"),
#     names_to = "wave",
#     values_to = "pred_intent"
#   ) %>%
#   mutate(
#     wave = as.numeric(gsub("covid_intent_w", "", wave)),
#     threat_bin = cut_number(covid_threat_w1, 6)
#   ) %>% 
#   dplyr::filter(!is.na(threat_bin))
# 
# ggplot(d_long, aes(x = wave, y = pred_intent, color = factor(party_num))) +
#   geom_line(aes(group = id), color = "grey80", alpha = 0.3) +
#   stat_summary(fun = mean, geom = "line", aes(linetype = factor(party_num)), size = 1) +
#   facet_grid(~ threat_bin) +
#   scale_color_manual(values = c("1" = "#E15759", "2" = "#4E79A7"), 
#                      labels = c("Democrat", "Republican")) +
#   scale_linetype_manual(values = c("1" = "solid", "2" = "dashed"), 
#                         labels = c("Democrat", "Republican")) +
#   labs(
#     x = "Wave",
#     y = "Predicted COVID vaccination intention (SEM)",
#     color = "Party",
#     linetype = "Party"
#   ) +
#   theme_bw(base_size = 13) +
#   theme(
#     panel.grid.minor = element_blank(),
#     legend.position = "right"
#   )




sem_effects_i = parameterEstimates(fit3) |> dplyr::filter(lhs=="i" & op=="~")
sem_effects_s = parameterEstimates(fit3) |> dplyr::filter(lhs=="s" & op=="~")
sem_effects_mn = parameterEstimates(fit3) |> dplyr::filter((lhs=="s" | lhs == "i") & op=="~1")

sem_effects = rbind(sem_effects_i, sem_effects_s, sem_effects_mn)

d_scaled = d %>%
  mutate(across(c(vac_covid, covid_threatening,  wave),
                ~ scale(.x, center = TRUE, scale = TRUE)[,1]))
full = lmer(vac_covid ~ wave * party_n + covid_threatening + vac_general +
              covid_threatening:wave +
              vac_general:wave +
              ses + (covid_threatening + wave | id), data = d_scaled)
summary(full)



# Extract SEM paths (intercept and slope)
sem_params = parameterEstimates(fit3) %>%
  filter(op == "~", lhs %in% c("i", "s")) %>%
  mutate(
    effect_type = ifelse(lhs == "i", "Intercept (Mean[i])", "Slope (Mean[s]) / wave"),
    Predictor = rhs
  ) %>%
  select(effect_type, Predictor, SEM_Est = est, SEM_SE = se)

# --- MAP SEM variable names to match lmer predictors ---
sem_params = sem_params %>%
  mutate(Predictor = recode(Predictor,
                            "vac_belief_w1" = "vac_general",
                            "covid_threat_w1" = "covid_threatening",
                            "ses_scaled" = "ses",
                            "party_n" = "party_nRepublican"))

# Extract lmer fixed effects
lmer_params = summary(full)$coefficients %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Predictor") %>%
  rename(LMER_Est = Estimate, LMER_SE = `Std. Error`, t.value = `t value`) %>%
  mutate(effect_type = ifelse(grepl("^wave", Predictor), "Slope (Mean[s]) / wave", "Intercept (Mean[i])")) %>%
  select(effect_type, Predictor, LMER_Est, LMER_SE, t.value)

# --- Combine SEM and lmer estimates ---
compare_tbl = full_join(sem_params, lmer_params, by = c("effect_type", "Predictor")) %>%
  arrange(effect_type, Predictor)

# --- Pretty display ---
kable(compare_tbl,
      caption = "Comparison of SEM and Mixed Model Estimates (standardized coefficients; direction and significance aligned)",
      digits = 3,
      align = "lccccc")

summary(full)

fscores = lavPredict(fit3, type = "lv")


summary(full)


fixef(full)




param = parameterEstimates(fit3) %>% 
  filter(lhs %in% c("i","s") & op == "~1")


mu_i = param$est[param$lhs == "i" & param$op == "~1"]
mu_s = param$est[param$lhs == "s" & param$op == "~1"]

pred_means = data.frame(
  time = 0:2,
  mean_intent = mu_i + mu_s * 0:2
)

library(ggplot2)
ggplot(pred_means, aes(time, mean_intent)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  labs(x = "Wave", y = "Predicted mean intention",
       title = "Average latent growth in vaccination intention") +
  theme_minimal()

















summary(fit3, fit.measures = TRUE, standardized = TRUE)


param = parameterEstimates(fit3)
mu_i = param$est[param$lhs == "i" & param$op == "~1"]
mu_s = param$est[param$lhs == "s" & param$op == "~1"]

pred_means = data.frame(
  time = 0:2,
  mean_intent = mu_i + mu_s * 0:2
)

library(ggplot2)
ggplot(pred_means, aes(time, mean_intent)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  labs(x = "Wave", y = "Predicted mean intention",
       title = "Model-implied average growth curve") +
  theme_minimal()




require(lavaan)

# try three waves first
model_lines = strsplit(model, "\n")[[1]]
model_sub = paste(
  grep("_w[4-6]", model_lines, value = TRUE, invert = TRUE),
  collapse = "\n"
)
#cat(model_sub)
fit3 = lavaan(model_sub, data = d_wide, missing = "fiml", estimator = "MLR")

fit = lavaan(model, data = d_wide, missing = "fiml", estimator = "MLR")
summary(fit, fit.measures = TRUE, standardized = TRUE)

sort(colMeans(is.na(d_wide)))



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

cluster_adjusted_scatter(vac_covid~age | wave, 
                         data=d, 
                         random = ~(age | id), 
                         bins=6,
                         ghost.line="grey") %>%
  modify_smooth(method="quadratic")
  # good candidate for polynomial!

cluster_adjusted_scatter(vac_covid~ses | wave, 
                         data=d, 
                         random = ~( wave| id), 
                         bins=6,
                         ghost.line="grey") %>%
  modify_smooth(method="quadratic")

# what's with that high ses/low vaccine person?
d %>% arrange(id, wave) %>% dplyr::filter(ses>2.5 & vac_covid<4) %>%
  select(flu_past:covid_threatening, news.MSNBC, race.Asian) 
  # strength = how strong their political opinions are (2 = highest)



#ok...let's do age, ses, party_n, and covid_threatening
k = d %>% select(id, wave, age, ses, covid_threatening, vac_covid, party_n,
                 flu_past, flu_future, vac_general) %>%
  mutate(covid_threatening = scale(covid_threatening), 
         vac_covid = scale(vac_covid))
# which need random effects?
# which CAN be random effects?
head(k)
  # not age, not party, not ses
  # let's evaluate covid_threatening
mod = lmer(vac_covid~ covid_threatening  + 
             (covid_threatening  | id), data=d)
visualize(mod, plot="model", formula = vac_covid ~ covid_threatening + id , sample = 100, bins=6)
  # there probably should be a random intercept, but let's see in context with a model comparison

full    = lmer(vac_covid~ses + age + I(age^2) + wave:party_n + covid_threatening + 
             (covid_threatening + wave | id), data=d)
reduced = lmer(vac_covid~ses + age + I(age^2) + wave:party_n + covid_threatening + 
              ( wave                   | id), data=d)

model.comparison(full, reduced)
  # yes, we should keep it

p = cluster_adjusted_scatter(vac_covid~covid_threatening + party_n | wave, 
                         data = k, 
                         random = ~(wave + covid_threatening | id),
                         bins = 6, alpha = .2) #%>%
flexifiers:::remove_geom(p, "GeomSmooth")
  # looks like a possible threeway interaction

full    = lmer(vac_covid~wave:party_n + covid_threatening +  
                 (covid_threatening + wave | id), data=k)

cluster_adjusted_scatter(vac_covid~covid_threatening + party_n | wave, 
                         data = k, 
                         object = full, 
                         bins = 6, alpha = .2)
cluster_adjusted_scatter(vac_covid~wave + party_n | covid_threatening, 
                         data = d, 
                         object = full, 
                         random = ~(wave | id), 
                         bins = 3, alpha = .2)

full    = lmer(vac_covid~wave*party_n  +  covid_threatening +
                 (covid_threatening + wave | id), data=d)
reduced = lmer(vac_covid~wave + party_n  +  covid_threatening +
                 (covid_threatening + wave | id), data=d)
model.comparison(full, reduced)

cluster_adjusted_scatter(vac_covid~wave + party_n | covid_threatening, 
                         data=d, 
                         random = ~(covid_threatening + wave | id),  
                         bins=6,
                         ghost.line="grey")  %>% flexifiers:::remove_geom("GeomSmooth")

full    = lmer(vac_covid~wave*party_n*covid_threatening +
                 (covid_threatening + wave | id), data=k)
reduced = lmer(vac_covid~wave*party_n  +  covid_threatening +
                 (covid_threatening + wave | id), data=k)
model.comparison(full, reduced)

summary(full)



cluster_adjusted_scatter(vac_covid~covid_threatening + party_n | wave, 
                         object = full, 
                         bins=6,
                         ghost.line="grey") #%>%

reduced    = lmer(vac_covid~wave:party_n + 
                    covid_threatening:party_n + 
                    covid_threatening:wave + 
                    (covid_threatening + wave | id), data=k)
compare.fits(vac_covid~covid_threatening  | wave + party_n, data=k, full, reduced, clusters=100, bins=6)
model.comparison(full, reduced)
  # whoa! I found a three-way interaction in the wild!
visualize(full, plot="residuals")

cluster_adjusted_scatter(vac_covid~strength + party_n | wave, 
                         data=d, 
                         random = ~( | id), 
                         bins=6,
                         ghost.line="grey") %>%
  modify_smooth(method="quadratic")




d$strength
head(d)
# good candidate for polynomial!


library(lme4)

library(splines)
m_spline = lmer(vac_covid ~ ns(vac_general, df = 4) + (vac_general |id), data = d)
cluster_adjusted_scatter(vac_covid~vac_general , 
                         object = m_spline)

library(ggplot2)





cluster_adjusted_scatter(vac_covid~flu_future_f, 
                         data=d %>% mutate(flu_future_f = factor(flu_future, ordered=T)), 
                         random = ~(flu_future | id))
  ## best to model that as a factor
# 
# 
# 
# require(splines)
# mod = lmer(vac_covid~vac_general + I(vac_general^2) + (vac_general | id), data=d %>% mutate(vac_general = scale(vac_general)))
# visualize(mod, plot="model", sample = 100)
# visualize(mod)
# 
# 
# 
# 
# 
# # 1. Define the nonlinear function
# logistic_fun = deriv(
#   expr = ~ Asym / (1 + exp(-(vac_general - xmid)/scal)),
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
