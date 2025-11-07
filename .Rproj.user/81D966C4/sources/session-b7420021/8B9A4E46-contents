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


# mixed model plot --------------------------------------------------------
mod = lmer(vac_covid~covid_threatening*party_n +
             covid_threatening*wave + 
             party_n*wave + (wave + covid_threatening | id), data=d)
p1 = cluster_adjusted_scatter(vac_covid~wave + party_n | covid_threatening, 
                              data=d, 
                              alpha = .1,
                              object = mod,
                              bins=6,
                              smooth=F) +
  scale_color_manual(
    values = c( "#E15759", "#4E79A7"),
    labels = c("Democrat", "Republican")
  ) +
  scale_linetype_manual(
    values = c("Democrat" = "solid", "Republican" = "dashed")
  ) +
  labs(
    x = "Wave",
    y = "Covid Vaccination Intention",
    color = "Party",
    linetype = "Party", 
    title = "Mixed Model Fits"
  ) + guides(shape = "none")  
p1 %>%   modify_labels(x="Wave", col_panels = "Perceived \nCovid Threat")



# Show the SEM plot -------------------------------------------------------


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

# 3. Apply the same cut 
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
    linetype = "Party", 
    title = "SEM Fits"
  ) +
  theme_bw(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "right"
  ) 
modify_labels(p, x="Wave", col_panels = "Perceived \nCovid Threat")
p



# Overlay the two fits ----------------------------------------------------

k = d_long_pred %>%
  rename('covid_threatening_binned' = 'threat_bin')

k %>% select(wave, pred_intent, party_num, covid_threatening_binned)
k$party_num = factor(k$party_num,
                     levels = c(1, 2),
                     labels = c("Democrat", "Republican"))

k$covid_threatening
mod = lmer(vac_covid~wave*party_n*covid_threatening + (wave + covid_threatening | id), data=d)
p = cluster_adjusted_scatter(vac_covid~wave + party_n | covid_threatening, 
                             data=d, 
                             alpha = .1,
                             object = mod,
                             bins=6,
                             smooth=F) +
  stat_summary(data=k %>% rename('party_n' = 'party_num'), 
               aes(x=wave, y=pred_intent, color = factor(party_n), linetype = factor(party_n)),
               fun=mean, geom="line", size=1.2, inherit.aes = F) +
  scale_color_manual(
    values = c( "#E15759", "#4E79A7"),
    labels = c("Democrat", "Republican")
  ) +
  scale_linetype_manual(
    values = c("Democrat" = "solid", "Republican" = "dashed")
  ) +
  labs(
    x = "Wave",
    y = "Covid Vaccination Intention",
    color = "Party",
    linetype = "Party", 
    title = "Mixed Model (Thin) vs. SEM (Thick)"
  )+ guides(shape = "none")  

p %>%   modify_labels(x="Wave", col_panels = "Perceived \nCovid Threat")

names(pred_sem)
sem_means <- aggregate(pred_sem[, paste0("covid_intent_w", 1:6)],
                       by = list(party = d_wide$party_num), mean, na.rm = TRUE)

lmer_means <- aggregate(predict(mod, re.form = NA),
                        by = list(party = d$party_n, wave = d$wave), mean, na.rm = TRUE)

