source("Load and Organize Data.R")
library(psych)

#create panel variables
dat$wave2_rep <- case_when(dat$wave==2 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=2 | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave3_rep <- case_when(dat$wave==3 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=3 | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave4_rep <- case_when(dat$wave==4 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=4 | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave5_rep <- case_when(dat$wave==5 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=5 | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave6_rep <- case_when(dat$wave==6 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=6 | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)

dat$wave2_dem <- case_when(dat$wave==2 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=2 | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave3_dem <- case_when(dat$wave==3 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=3 | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave4_dem <- case_when(dat$wave==4 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=4 | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave5_dem <- case_when(dat$wave==5 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=5 | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave6_dem <- case_when(dat$wave==6 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                           (dat$wave!=6 | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)

dat$wave2_rep_ch <- case_when(dat$wave>=2 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                              (!(dat$wave>=2) | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave3_rep_ch <- case_when(dat$wave>=3 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                              (!(dat$wave>=3) | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave4_rep_ch <- case_when(dat$wave>=4 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                              (!(dat$wave>=4) | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave5_rep_ch <- case_when(dat$wave>=5 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                              (!(dat$wave>=5) | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave6_rep_ch <- case_when(dat$wave>=6 & dat$party_dem==0 & is.na(dat$party_dem)==FALSE ~ 1, 
                              (!(dat$wave>=6) | dat$party_dem!=0) & is.na(dat$party_dem)==FALSE ~ 0)

dat$wave_2_dem_ch <- case_when(dat$wave>=2 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                               (!(dat$wave>=2) | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave_3_dem_ch <- case_when(dat$wave>=3 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                               (!(dat$wave>=3) | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave_4_dem_ch <- case_when(dat$wave>=4 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                               (!(dat$wave>=4) | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave_5_dem_ch <- case_when(dat$wave>=5 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                               (!(dat$wave>=5) | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)
dat$wave_6_dem_ch <- case_when(dat$wave>=6 & dat$party_dem==1 & is.na(dat$party_dem)==FALSE ~ 1, 
                               (!(dat$wave>=6) | dat$party_dem!=1) & is.na(dat$party_dem)==FALSE ~ 0)

dat$wave2 <- ifelse(dat$wave==2, 1, 0)
dat$wave3 <- ifelse(dat$wave==3, 1, 0)
dat$wave4 <- ifelse(dat$wave==4, 1, 0)
dat$wave5 <- ifelse(dat$wave==5, 1, 0)
dat$wave6 <- ifelse(dat$wave==6, 1, 0)

dat$wave2_ch <- ifelse(dat$wave>=2, 1, 0)
dat$wave3_ch <- ifelse(dat$wave>=3, 1, 0)
dat$wave4_ch <- ifelse(dat$wave>=4, 1, 0)
dat$wave5_ch <- ifelse(dat$wave>=5, 1, 0)
dat$wave6_ch <- ifelse(dat$wave>=6, 1, 0)

####general demographics####

summary(dat$age[dat$wave==1])
sd(dat$age[dat$wave==1])

table(dat$gender[dat$wave==1])

#race
dat$races_n <- rowSums(dat[,c("race.White", "race.American Indian or Alaska Native", "race.Black or African American", "race.Asian", "race.Not listed (please specify)", "race.Native Hawaiian or Pacific Islander")])

race <- dat %>%
  dplyr::filter(wave==1) %>%
  group_by(races_n) %>%
  summarise(`race.White` = sum(`race.White`),
            `race.American Indian or Alaska Native` = sum(`race.American Indian or Alaska Native`),
            `race.Black or African American` = sum(`race.Black or African American`),
            `race.Hispanic, Latino, or Spanish origin` = sum(`race.Hispanic, Latino, or Spanish origin`),
            `race.Asian` = sum(`race.Asian`),
            `race.Not listed (please specify)` = sum(`race.Not listed (please specify)`),
            `race.Native Hawaiian or Pacific Islander` = sum(`race.Native Hawaiian or Pacific Islander`)) %>%
  pivot_longer(names_to = "race", values_to = "count", names_prefix = "race.", cols = -races_n) %>%
  dplyr::filter(races_n==1) %>%
  mutate(n_participants = length(unique(dat$id[dat$wave==1 & dat$race.NA==0 & dat$races_n!=0])),
         race_prop = count/n_participants)
sum(dat$races_n[dat$wave==1 & dat$race.NA==0]>1)/length(unique(dat$id[dat$wave==1 & dat$race.NA==0 & dat$races_n!=0]))

#Demographic checks between Democrats and Republicans
summary(dat$age[dat$wave==1 & dat$party_dem==0])
sd(dat$age[dat$wave==1 & dat$party_dem==0], na.rm = TRUE)
summary(dat$age[dat$wave==1 & dat$party_dem==1])
sd(dat$age[dat$wave==1 & dat$party_dem==1], na.rm = TRUE)
t.test(dat$age[dat$wave==1 & dat$party_dem==0],
       dat$age[dat$wave==1 & dat$party_dem==1])

chisq.test(table(dat$party_n[dat$wave==1], dat$gender[dat$wave==1]))

summary(dat$ses[dat$wave==1 & dat$party_dem==0])
sd(dat$ses[dat$wave==1 & dat$party_dem==0], na.rm = TRUE)
summary(dat$ses[dat$wave==1 & dat$party_dem==1])
sd(dat$ses[dat$wave==1 & dat$party_dem==1], na.rm = TRUE)
t.test(dat$ses[dat$wave==1 & dat$party_dem==0],
       dat$ses[dat$wave==1 & dat$party_dem==1])

t.test(dat$party[dat$wave==1],
       dat$party[dat$wave==2])
t.test(dat$party[dat$wave==1],
       dat$party[dat$wave==3])
t.test(dat$party[dat$wave==1],
       dat$party[dat$wave==4])
t.test(dat$party[dat$wave==1],
       dat$party[dat$wave==5])
t.test(dat$party[dat$wave==1],
       dat$party[dat$wave==6])

####Robustness Checks####
# dat <- dat[dat$response_N==6,]
# 
# quantile(dat$`Duration.(in.seconds)`, probs = seq(0, 1, by = 0.1))
# dat <- dat[dat$`Duration.(in.seconds)`>=180,]

####general results####

#all
m1 <- feols(vac_covid ~ wave | id, data = dat)
summary(m1)

require(lme4)
mod = lmer(vac_covid ~ wave + (wave | id), data=dat)
cluster_adjusted_scatter(vac_covid~wave, object = mod)

wave*party_n
mod = lmer(vac_covid ~ wave*party_n + (wave | id), data=dat)
cluster_adjusted_scatter(vac_covid~wave + party_n, object = mod)



m2 <- feols(vac_general ~ wave | id, data = dat)
summary(m2)

m3 <- feols(flu2 ~ wave | id, data = dat)
summary(m3)

#COVID-19 Vaccination Attitudes
cor(dat$c4[is.na(dat$c4)==FALSE & is.na(dat$c5)==FALSE], 
    dat$c5[is.na(dat$c4)==FALSE & is.na(dat$c5)==FALSE])
cor(dat$c4[is.na(dat$c4)==FALSE & is.na(dat$c6)==FALSE], 
    dat$c6[is.na(dat$c4)==FALSE & is.na(dat$c6)==FALSE])

summary(dat$vac_covid[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
sd(dat$vac_covid[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$vac_covid[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$vac_covid[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2))

summary(dat$vac_covid[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
sd(dat$vac_covid[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$vac_covid[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$vac_covid[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2))

t <- t.test(dat$vac_covid[dat$party_dem==0 & dat$wave==1],
            dat$vac_covid[dat$party_dem==1 & dat$wave==1])
paste0("t = ", round(t$statistic, 2), ", p ", ifelse(t$p.value<.001, "< .001", paste0("= ", round(t$p.value, 3))))

d <- t2d(t = t$statistic, 
    n1 = length(dat$vac_covid[dat$party_dem==0 & dat$wave==1 & is.na(dat$vac_covid)==FALSE]),
    n2 = length(dat$vac_covid[dat$party_dem==1 & dat$wave==1 & is.na(dat$vac_covid)==FALSE]))

round(d.ci(d,
           n1 = length(dat$vac_covid[dat$party_dem==0 & dat$wave==1 & is.na(dat$vac_covid)==FALSE]),
           n2 = length(dat$vac_covid[dat$party_dem==1 & dat$wave==1 & is.na(dat$vac_covid)==FALSE])), 2)

m4 <- feols(vac_covid ~ wave:party_n + wave:age + wave:ses | id, data = dat)
summary(m4)

m <- feols(vac_covid ~ wave*party_n + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(vac_covid ~ wave:party_n*strength + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(vac_covid ~ wave:party_n:gender_f + wave:age + wave:ses | id, data = dat)
summary(m)

#General Vaccination Attitudes
# dat$vac_general <- rowMeans(dat[,paste0("v", c(1:4, 6:10))])
# ltm::cronbach.alpha(dat[,paste0("v", c(1:4, 6:10))], na.rm = TRUE)

d = dat %>%
  select(vac_covid, vac_general, flu2, wave, party_n, age, ses, id, f1:f3) %>%
  rename(trust_media = f1, trust_local_gov = f2, trust_fed_gov = f3) %>%
  mutate(id = factor(id)) %>%
  drop_na(vac_covid)

mod = lmer(vac_covid~wave + I(wave^3) + party_n + party_n:wave + party_n:I(wave^3) +
             (wave | id), data=d)
cluster_adjusted_scatter(vac_covid~wave | party_n, data=d, object=mod, ghost.line="grey")


## maybe try RF?
mod = lmer(vac_covid~wave + (wave | id), data=d)
d$cov_vac_adj = cas_adjustment(d, model = mod, adjust = "all")

require(party)
rfmod = cforest(cov_vac_adj~., data=d %>% select(-vac_covid))
estmod = estimates(rfmod)





head(d)

ltm::cronbach.alpha(dat[,paste0("v", 1:10)], na.rm = TRUE)

summary(dat$vac_general[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
sd(dat$vac_general[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$vac_general[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$vac_general[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2))

summary(dat$vac_general[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
sd(dat$vac_general[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$vac_general[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$vac_general[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2))

t <- t.test(dat$vac_general[dat$party_dem==0 & dat$wave==1],
            dat$vac_general[dat$party_dem==1 & dat$wave==1])
paste0("t = ", round(t$statistic, 2), ", p ", ifelse(t$p.value<.001, "< .001", paste0("= ", round(t$p.value, 3))))

d <- t2d(t = t$statistic, 
         n1 = length(dat$vac_general[dat$party_dem==0 & dat$wave==1 & is.na(dat$vac_general)==FALSE]),
         n2 = length(dat$vac_general[dat$party_dem==1 & dat$wave==1 & is.na(dat$vac_general)==FALSE]))

round(d.ci(d,
           n1 = length(dat$vac_general[dat$party_dem==0 & dat$wave==1 & is.na(dat$vac_general)==FALSE]),
           n2 = length(dat$vac_general[dat$party_dem==1 & dat$wave==1 & is.na(dat$vac_general)==FALSE])), 2)

m5 <- feols(vac_general ~ wave:party_n + wave:age + wave:ses | id, data = dat)
summary(m5)

m <- feols(vac_general ~ wave*party_n + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(vac_general ~ wave:party_n*strength + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(vac_general ~ wave:party_n:gender_f + wave:age + wave:ses | id, data = dat)
summary(m)

#Flu Shot Intentions
summary(dat$flu2[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
sd(dat$flu2[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$flu2[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$flu2[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2))

summary(dat$flu2[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
sd(dat$flu2[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$flu2[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$flu2[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2))

t <- t.test(dat$flu2[dat$party_dem==0 & dat$wave==1],
            dat$flu2[dat$party_dem==1 & dat$wave==1])
paste0("t = ", round(t$statistic, 2), ", p ", ifelse(t$p.value<.001, "< .001", paste0("= ", round(t$p.value, 3))))

d <- t2d(t = t$statistic, 
         n1 = length(dat$flu2[dat$party_dem==0 & dat$wave==1 & is.na(dat$flu2)==FALSE]),
         n2 = length(dat$flu2[dat$party_dem==1 & dat$wave==1 & is.na(dat$flu2)==FALSE]))

round(d.ci(d,
           n1 = length(dat$flu2[dat$party_dem==0 & dat$wave==1 & is.na(dat$flu2)==FALSE]),
           n2 = length(dat$flu2[dat$party_dem==1 & dat$wave==1 & is.na(dat$flu2)==FALSE])), 2)

m6 <- feols(flu2 ~ wave:party_n + wave:age + wave:ses | id, data = dat)
summary(m6)

m <- feols(flu2 ~ wave*party_n + wave:age + wave:ses | id, data = dat)
summary(m)

m7 <- feols(flu2 ~ wave:party_n*strength + wave:age + wave:ses | id, data = dat)
summary(m7)

m <- feols(flu2 ~ wave:party_n:gender_f + wave:age + wave:ses | id, data = dat)
summary(m)

#Perceived Threat of COVID-19
ltm::cronbach.alpha(dat[,paste0("c", 1:3)], na.rm = TRUE)

summary(dat$attitude_covid[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
sd(dat$attitude_covid[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$attitude_covid[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$attitude_covid[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2))

summary(dat$attitude_covid[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
sd(dat$attitude_covid[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$attitude_covid[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$attitude_covid[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2))

t <- t.test(dat$attitude_covid[dat$party_dem==0 & dat$wave==1],
            dat$attitude_covid[dat$party_dem==1 & dat$wave==1])
paste0("t = ", round(t$statistic, 2), ", p ", ifelse(t$p.value<.001, "< .001", paste0("= ", round(t$p.value, 3))))

d <- t2d(t = t$statistic, 
         n1 = length(dat$attitude_covid[dat$party_dem==0 & dat$wave==1 & is.na(dat$attitude_covid)==FALSE]),
         n2 = length(dat$attitude_covid[dat$party_dem==1 & dat$wave==1 & is.na(dat$attitude_covid)==FALSE]))

round(d.ci(d,
           n1 = length(dat$attitude_covid[dat$party_dem==0 & dat$wave==1 & is.na(dat$attitude_covid)==FALSE]),
           n2 = length(dat$attitude_covid[dat$party_dem==1 & dat$wave==1 & is.na(dat$attitude_covid)==FALSE])), 2)

m8 <- feols(attitude_covid ~ wave:party_n + wave:age + wave:ses | id, data = dat)
summary(m8)

m <- feols(attitude_covid ~ wave*party_n + wave:age + wave:ses | id, data = dat)
summary(m)

m9 <- feols(attitude_covid ~ wave:party_n*strength + wave:age + wave:ses | id, data = dat)
summary(m9)

m <- feols(attitude_covid ~ wave:party_n:gender_f + wave:age + wave:ses | id, data = dat)
summary(m)

####Trust in Broad Institutions####

ltm::cronbach.alpha(dat[,paste0("f", 1:3)], na.rm = TRUE)

#Media
summary(dat$f1[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
sd(dat$f1[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$f1[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$f1[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2))

summary(dat$f1[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
sd(dat$f1[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$f1[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$f1[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2))

t <- t.test(dat$f1[dat$party_dem==0 & dat$wave==1],
            dat$f1[dat$party_dem==1 & dat$wave==1])
paste0("t = ", round(t$statistic, 2), ", p ", ifelse(t$p.value<.001, "< .001", paste0("= ", round(t$p.value, 3))))

d <- t2d(t = t$statistic, 
         n1 = length(dat$f1[dat$party_dem==0 & dat$wave==1 & is.na(dat$f1)==FALSE]),
         n2 = length(dat$f1[dat$party_dem==1 & dat$wave==1 & is.na(dat$f1)==FALSE]))

round(d.ci(d,
           n1 = length(dat$f1[dat$party_dem==0 & dat$wave==1 & is.na(dat$f1)==FALSE]),
           n2 = length(dat$f1[dat$party_dem==1 & dat$wave==1 & is.na(dat$f1)==FALSE])), 2)

m10 <- feols(f1 ~ wave:party_n + wave:age + wave:ses | id, data = dat)
summary(m10)

m <- feols(f1 ~ wave*party_n + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(f1 ~ wave:party_n*strength + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(f1 ~ wave:party_n:gender_f + wave:age + wave:ses | id, data = dat)
summary(m)

#Local Government
summary(dat$f2[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
sd(dat$f2[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$f2[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$f2[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2))

summary(dat$f2[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
sd(dat$f2[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$f2[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$f2[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2))

t <- t.test(dat$f2[dat$party_dem==0 & dat$wave==1],
            dat$f2[dat$party_dem==1 & dat$wave==1])
paste0("t = ", round(t$statistic, 2), ", p ", ifelse(t$p.value<.001, "< .001", paste0("= ", round(t$p.value, 3))))

d <- t2d(t = t$statistic, 
         n1 = length(dat$f2[dat$party_dem==0 & dat$wave==1 & is.na(dat$f2)==FALSE]),
         n2 = length(dat$f2[dat$party_dem==1 & dat$wave==1 & is.na(dat$f2)==FALSE]))

round(d.ci(d,
           n1 = length(dat$f2[dat$party_dem==0 & dat$wave==1 & is.na(dat$f2)==FALSE]),
           n2 = length(dat$f2[dat$party_dem==1 & dat$wave==1 & is.na(dat$f2)==FALSE])), 2)

m11 <- feols(f2 ~ wave:party_n + wave:age + wave:ses | id, data = dat)
summary(m11)

m <- feols(f2 ~ wave*party_n + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(f2 ~ wave:party_n*strength + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(f2 ~ wave:party_n:gender_f + wave:age + wave:ses | id, data = dat)
summary(m)

#Federal Government
summary(dat$f3[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
sd(dat$f3[dat$party_dem==1 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$f3[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$f3[dat$party_dem==1 & dat$wave==1], na.rm = TRUE), 2))

summary(dat$f3[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
sd(dat$f3[dat$party_dem==0 & dat$wave==1], na.rm = TRUE)
paste0("M = ", round(mean(dat$f3[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2), ", SD = ", round(sd(dat$f3[dat$party_dem==0 & dat$wave==1], na.rm = TRUE), 2))

t <- t.test(dat$f3[dat$party_dem==0 & dat$wave==1],
            dat$f3[dat$party_dem==1 & dat$wave==1])
paste0("t = ", round(t$statistic, 2), ", p ", ifelse(t$p.value<.001, "< .001", paste0("= ", round(t$p.value, 3))))

d <- t2d(t = t$statistic, 
         n1 = length(dat$f3[dat$party_dem==0 & dat$wave==1 & is.na(dat$f3)==FALSE]),
         n2 = length(dat$f3[dat$party_dem==1 & dat$wave==1 & is.na(dat$f3)==FALSE]))

round(d.ci(d,
           n1 = length(dat$f3[dat$party_dem==0 & dat$wave==1 & is.na(dat$f3)==FALSE]),
           n2 = length(dat$f3[dat$party_dem==1 & dat$wave==1 & is.na(dat$f3)==FALSE])), 2)

m12 <- feols(f3 ~ wave:party_n + wave:age + wave:ses | id, data = dat)
summary(m12)

m <- feols(f3 ~ wave*party_n + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(f3 ~ wave:party_n*strength + wave:age + wave:ses | id, data = dat)
summary(m)

m <- feols(f3 ~ wave:party_n:gender_f + wave:age + wave:ses | id, data = dat)
summary(m)

####News by party####

news_by_party <- dat %>%
  dplyr::filter(wave==1 & is.na(party)==FALSE & news.NA==0) %>%
  group_by(party_n) %>%
  summarise(`sum.Fox News` = sum(`news.Fox News`),
            `sum.Facebook or Instagram` = sum(`news.Facebook or Instagram`),
            `sum.CNN` = sum(`news.CNN`),
            `sum.MSNBC` = sum(`news.MSNBC`),
            `sum.NPR` = sum(`news.NPR`),
            `sum.Twitter` = sum(`news.Twitter`),
            `sum.CBS News` = sum(`news.CBS News`),
            `sum.NBC News` = sum(`news.NBC News`),
            `sum.USA Today` = sum(`news.USA Today`),
            `sum.The Wall Street Journal` = sum(`news.The Wall Street Journal`),
            `sum.ABC News` = sum(`news.ABC News`),
            `sum.The New York Times` = sum(`news.The New York Times`),
            `sum.The Washington Post` = sum(`news.The Washington Post`),
            `sum.Other` = sum(`news.Other`),
            `sum.Los Angeles Times` = sum(`news.Los Angeles Times`),
            `sum.HuffPost` = sum(`news.HuffPost`)) %>%
  pivot_longer(names_to = "news", values_to = "count", names_prefix = "sum.", cols = -party_n) %>%
  pivot_wider(names_from = "party_n", values_from = "count") %>%
  mutate(Democrat_length = sum(dat$party_dem[dat$wave==1 & is.na(dat$party_dem)==FALSE & dat$news.NA==0]==1),
         Republican_length = sum(dat$party_dem[dat$wave==1 & is.na(dat$party_dem)==FALSE & dat$news.NA==0]==0),
         Democrat_prop = Democrat/Democrat_length,
         Republican_prop = Republican/Republican_length)

chisq.test(table(dat$party_n[dat$wave==1 & dat$news.NA==0], dat$`news.Fox News`[dat$wave==1 & dat$news.NA==0]))
chisq.test(table(dat$party_n[dat$wave==1 & dat$news.NA==0], dat$news.CNN[dat$wave==1 & dat$news.NA==0]))

####Heterogeneity by demographic factors####

dat$education_b <- ifelse(dat$education_precentile>=0.5, 1, 0)
dat$income_b <- ifelse(dat$income_precentile>=0.5, 1, 0)
dat$ses_b <- ifelse(dat$ses>=6, 1, 0)

vars <- c("education_b", "income_b", "ses_b", "minority", "child", "party_n", 
          "race.Black or African American", "race.Not listed (please specify)", "race.White", "race.Asian", "race.Hispanic, Latino, or Spanish origin", "race.American Indian or Alaska Native", "race.Native Hawaiian or Pacific Islander",
          "gender.Male", "gender.Female", "gender.Other")

results_het <- data.frame()
for (i in vars) {

  dat[[paste0(i, "_f")]] <- as.factor(dat[[i]])
  
  m_general <- feols(formula(paste0("vac_general ~ wave:`", paste0(i, "_f"), "` | id")), data = dat)
  m_covid <- feols(formula(paste0("vac_covid ~ wave:`", paste0(i, "_f"), "` | id")), data = dat)
  
  res_general <- data.frame(t(r2(m_general)))
  res_covid <- data.frame(t(r2(m_covid)))
  
  res_general$var_name <- i
  res_covid$var_name <- i
  
  res_general$outcome <- "vac_general"
  res_covid$outcome <- "vac_covid"
  
  results_het <- bind_rows(results_het, res_general, res_covid)
  
  rm(m_general, m_covid, res_general, res_covid)
  dat[[paste0(i, "_f")]] <- NULL
}
rm(i, vars)

results_het <- results_het[order(results_het$outcome, -results_het$war2),]
write.csv(results_het, "results/table_het.csv", row.names = FALSE, na = "")

####Regression Table####

reg_table_se <- esttable(m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, digits = 3, coefstat = "se")
reg_table_confint <- esttable(m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, digits = 3, coefstat = "confint")

write.csv(reg_table_se, "results/reg_table_se.csv", na = "")
write.csv(reg_table_confint, "results/reg_table_confint.csv", na = "")

####Plots####

dat$wave_fd <- factor(dat$wave, labels = c("1\nMar", "2\nApr", "3\nMay", "4\nJun", "5\nJul", "6\nAug"), levels = 1:6)

#figure 1
fig_1 <- dat %>%
  # dplyr::filter(response_N==4) %>%
  dplyr::filter(is.na(party_n)==FALSE) %>%
  pivot_longer(names_to = "vars", values_to = "vals", cols = c("vac_covid", "vac_general", "flu2")) %>%
  mutate(vars = factor(vars, labels = c("A. COVID-19 Vaccination Attitudes",
                                        "B. General Vaccination Attitudes",
                                        "C. Flu Shot Intentions"), 
                       levels = c("vac_covid",
                                  "vac_general",
                                  "flu2"))) %>%
  group_by(vars, wave_fd, party_n) %>%
  dplyr::filter(is.na(vals)==FALSE) %>%
  summarise(vals_n = n(),
            vals_mean = mean(vals),
            vals_se = sd(vals)/sqrt(vals_n)) %>%
  ggplot(aes(x = wave_fd, y = vals_mean, color = party_n, linetype = party_n, group = interaction(vars, party_n))) + 
  geom_point(stat="identity", position = position_dodge(width=0.2)) + 
  geom_line(stat="identity", position = position_dodge(width=0.2)) + 
  geom_errorbar(aes(ymin = vals_mean-qt(0.025, df = vals_n-1)*vals_se, ymax = vals_mean+qt(0.025, df = vals_n-1)*vals_se), width=0.2, size=0.6, position=position_dodge(width=0.2)) +
  facet_wrap(~ vars, scales = "free_y", ncol = 3, labeller = label_wrap_gen(width = 50)) + 
  scale_color_manual(values = c("#0015BC", "#E9141D")) + 
  # ggtitle("Constructs and Measures") + #subtitle = "All scale responses from 1 to 7"
  ylab("Response") + xlab("Wave") + 
  theme_bw() + theme(text = element_text(size = 12, family = "Times New Roman"), plot.subtitle = element_text(size = 10), plot.title = element_text(hjust = 0.5), legend.position = "bottom", legend.title = element_blank(), strip.text = element_text(hjust = 0))
plot(fig_1)
ggsave(filename = paste0("results/Fig 1.tiff"), width = 7.5, height = 3.5, dpi = 300)

#figure 2
fig_2 <- dat %>%
  # dplyr::filter(response_N==4) %>%
  dplyr::filter(is.na(party_n)==FALSE) %>%
  pivot_longer(names_to = "vars", values_to = "vals", cols = c("attitude_covid")) %>%
  mutate(vars = factor(vars, labels = c("A. Perceived Threat of COVID-19"), 
                       levels = c("attitude_covid"))) %>%
  group_by(vars, wave_fd, party_n) %>%
  dplyr::filter(is.na(vals)==FALSE) %>%
  summarise(vals_n = n(),
            vals_mean = mean(vals),
            vals_se = sd(vals)/sqrt(vals_n)) %>%
  ggplot(aes(x = wave_fd, y = vals_mean, color = party_n, linetype = party_n, group = interaction(vars, party_n))) + 
  geom_point(stat="identity", position = position_dodge(width=0.2)) + 
  geom_line(stat="identity", position = position_dodge(width=0.2)) + 
  geom_errorbar(aes(ymin = vals_mean-qt(0.025, df = vals_n-1)*vals_se, ymax = vals_mean+qt(0.025, df = vals_n-1)*vals_se), width=0.2, size=0.6, position=position_dodge(width=0.2)) +
  # facet_wrap(~ vars, scales = "free_y", ncol = 3, labeller = label_wrap_gen(width = 50)) + 
  scale_color_manual(values = c("#0015BC", "#E9141D")) + 
  # ggtitle("Constructs and Measures") + #subtitle = "All scale responses from 1 to 7"
  ylab("Response") + xlab("Wave") + 
  theme_bw() + theme(text = element_text(size = 12, family = "Times New Roman"), plot.subtitle = element_text(size = 10), plot.title = element_text(hjust = 0.5), legend.position = "bottom", legend.title = element_blank(), strip.text = element_text(hjust = 0))
plot(fig_2)
ggsave(filename = paste0("results/Fig 2.tiff"), width = 4, height = 3.5, dpi = 300)

#figure 3
fig_3 <- dat %>%
  # dplyr::filter(response_N==4) %>%
  dplyr::filter(is.na(party_n)==FALSE) %>%
  pivot_longer(names_to = "vars", values_to = "vals", cols = c("f1", "f2", "f3")) %>%
  mutate(vars = factor(vars, labels = c("A. Trust: Media",
                                        "B. Trust: Local Government",
                                        "C. Trust: Federal Government"), 
                       levels = c("f1",
                                  "f2",
                                  "f3"))) %>%
  group_by(vars, wave_fd, party_n) %>%
  dplyr::filter(is.na(vals)==FALSE) %>%
  summarise(vals_n = n(),
            vals_mean = mean(vals),
            vals_se = sd(vals)/sqrt(vals_n)) %>%
  ggplot(aes(x = wave_fd, y = vals_mean, color = party_n, linetype = party_n, group = interaction(vars, party_n))) + 
  geom_point(stat="identity", position = position_dodge(width=0.2)) + 
  geom_line(stat="identity", position = position_dodge(width=0.2)) + 
  geom_errorbar(aes(ymin = vals_mean-qt(0.025, df = vals_n-1)*vals_se, ymax = vals_mean+qt(0.025, df = vals_n-1)*vals_se), width=0.2, size=0.6, position=position_dodge(width=0.2)) +
  facet_wrap(~ vars, scales = "free_y", ncol = 3, labeller = label_wrap_gen(width = 50)) + 
  scale_color_manual(values = c("#0015BC", "#E9141D")) + 
  # ggtitle("Constructs and Measures") + #subtitle = "All scale responses from 1 to 7"
  ylab("Response") + xlab("Wave") + 
  theme_bw() + theme(text = element_text(size = 12, family = "Times New Roman"), plot.subtitle = element_text(size = 10), plot.title = element_text(hjust = 0.5), legend.position = "bottom", legend.title = element_blank(), strip.text = element_text(hjust = 0))
plot(fig_3)
ggsave(filename = paste0("results/Fig 3.tiff"), width = 7.5, height = 3.5, dpi = 300)

####Attrition Table####

wave2_ids <- dat$id[dat$wave==2]
wave3_ids <- dat$id[dat$wave==3]
wave4_ids <- dat$id[dat$wave==4]
wave5_ids <- dat$id[dat$wave==5]
wave6_ids <- dat$id[dat$wave==6]

vars_for_table_num <- c("vac_covid", "vac_general", "flu2", "f1", "f2", "f3", "attitude_covid", "party", "age")
vars_for_table_categ <- c("gender")

dat_wave1 <- dat[dat$wave==1,]

dat_long <- dat %>%
  dplyr::filter(wave==1) %>%
  mutate(attrite.wave1 = FALSE, 
         attrite.wave2 = case_when(id %in% wave2_ids ~ FALSE, !(id %in% wave2_ids) ~ TRUE, TRUE ~ NA),
         attrite.wave3 = case_when(id %in% wave3_ids ~ FALSE, !(id %in% wave3_ids) ~ TRUE, TRUE ~ NA),
         attrite.wave4 = case_when(id %in% wave4_ids ~ FALSE, !(id %in% wave4_ids) ~ TRUE, TRUE ~ NA),
         attrite.wave5 = case_when(id %in% wave5_ids ~ FALSE, !(id %in% wave5_ids) ~ TRUE, TRUE ~ NA),
         attrite.wave6 = case_when(id %in% wave6_ids ~ FALSE, !(id %in% wave6_ids) ~ TRUE, TRUE ~ NA)) %>%
  pivot_longer(names_to = "attrite.wave", values_to = "attrite", names_prefix = "attrite.wave", names_transform = list(attrite.wave = as.integer), cols = paste0("attrite.wave", 1:6)) %>%
  pivot_longer(names_to = "variable.names", values_to = "variable.values", cols = all_of(c(vars_for_table_num, vars_for_table_categ))) %>%
  dplyr::filter(is.na(variable.values)==FALSE) 

#table for continuous variables
table <- dat_long %>%
  dplyr::filter(!(variable.names %in% vars_for_table_categ)) %>%
  group_by(attrite.wave, attrite, variable.names) %>%
  summarise(n = n(),
            mean = mean(variable.values),
            sd = sd(variable.values))

table$test_baseline <- NA

for (attrite.wave in 2:6) {
  for (attrite in c(TRUE, FALSE)) {
    for (variable.names in vars_for_table_num) {
      
      test <- t.test(dat_long$variable.values[dat_long$attrite.wave==attrite.wave & dat_long$attrite==attrite & dat_long$variable.names==variable.names], 
                     dat_long$variable.values[dat_long$attrite.wave==1 & dat_long$attrite==FALSE & dat_long$variable.names==variable.names])
      table$test_baseline[table$attrite.wave==attrite.wave & table$attrite==attrite & table$variable.names==variable.names] <- test$p.value
      
    }
  }
}
#check: t.test(dat$vac_general[dat$wave==1], dat$vac_general[dat$wave==1 & dat$id %in% dat$id[dat$wave==4]])

table$test_within_wave <- NA

for (attrite.wave in 2:6) {
  for (variable.names in vars_for_table_num) {
    
    test <- t.test(dat_long$variable.values[dat_long$attrite.wave==attrite.wave & dat_long$attrite==TRUE & dat_long$variable.names==variable.names], 
                   dat_long$variable.values[dat_long$attrite.wave==attrite.wave & dat_long$attrite==FALSE & dat_long$variable.names==variable.names])
    table$test_within_wave[table$attrite.wave==attrite.wave & table$variable.names==variable.names] <- test$p.value
    
  }
}
#check: t.test(dat$vac_general[dat$wave==1 & !(dat$id %in% dat$id[dat$wave==4])], dat$vac_general[dat$wave==1 & dat$id %in% dat$id[dat$wave==4]])

table_wide <- table %>%
  pivot_longer(names_to = "stat_name", values_to = "stat", cols = c("n", "mean", "sd", "test_baseline", "test_within_wave")) %>%
  unite(col = "new_colnames", attrite, stat_name, sep = "_") %>%
  pivot_wider(names_from = "new_colnames", values_from = "stat")

summary(table_wide$FALSE_test_within_wave==table_wide$TRUE_test_within_wave) #check
table_wide$TRUE_test_within_wave <- NULL
names(table_wide)[names(table_wide)=="FALSE_test_within_wave"] <- "test_within_wave"

table_wide$test_baseline_char <- case_when(table_wide$FALSE_test_baseline<.001 ~ "***", table_wide$FALSE_test_baseline<.01 ~ "**", table_wide$FALSE_test_baseline<.05 ~ "*", TRUE ~ "")
table_wide$test_within_wave_char <- case_when(table_wide$test_within_wave<.001 ~ "†††", table_wide$test_within_wave<.01 ~ "††", table_wide$test_within_wave<.05 ~ "†", TRUE ~ "")

table_wide$in_sample_mean_sd <- paste0(format(round(table_wide$FALSE_mean, 2), nsmall = 2, trim = TRUE), " (", format(round(table_wide$FALSE_sd, 2), nsmall = 2, trim = TRUE), ")", table_wide$test_baseline_char)
table_wide$out_of_sample_mean_sd <- paste0(format(round(table_wide$TRUE_mean, 2), nsmall = 2, trim = TRUE), " (", format(round(table_wide$TRUE_sd, 2), nsmall = 2, trim = TRUE), ")", table_wide$test_within_wave_char)
table_wide$out_of_sample_mean_sd[table_wide$out_of_sample_mean_sd=="NA (NA)"] <- ""

write.csv(table_wide[order(table_wide$variable.names, table_wide$attrite.wave),c("variable.names", "attrite.wave", 
                                                                                 "in_sample_mean_sd", "FALSE_n", 
                                                                                 "out_of_sample_mean_sd", "TRUE_n")], 
          "results/table_wide.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")

#table for categorical variables
table_cat <- dat_long %>%
  dplyr::filter(variable.names %in% vars_for_table_categ) %>%
  group_by(attrite.wave, attrite, variable.names, variable.values) %>%
  summarise(n = n(),
            .groups = "drop_last") %>%
  mutate(n_total = sum(n),
         prop = n/n_total) %>%
  pivot_longer(names_to = "stat_name", values_to = "stat", cols = c("n", "n_total", "prop")) %>%
  unite(col = "new_colnames", attrite, stat_name, sep = "_") %>%
  pivot_wider(names_from = "new_colnames", values_from = "stat", values_fill = 0)

table_cat$test_within_wave <- NA

for (attrite.wave in 2:6) {
  for (variable.names in vars_for_table_categ) {
    
    test <- chisq.test(matrix(c(table_cat$TRUE_n[table_cat$attrite.wave==attrite.wave & table_cat$variable.names==variable.names],
                                table_cat$FALSE_n[table_cat$attrite.wave==attrite.wave & table_cat$variable.names==variable.names]), nrow = 2, byrow = TRUE))
    table_cat$test_within_wave[table_cat$attrite.wave==attrite.wave & table_cat$variable.names==variable.names] <- test$p.value
    
  }
}

table_cat$test_baseline <- NA

for (attrite.wave in 2:6) {
  for (variable.names in vars_for_table_categ) {
    
    test <- chisq.test(matrix(c(table_cat$FALSE_n[table_cat$attrite.wave==attrite.wave & table_cat$variable.names==variable.names],
                                table_cat$FALSE_n[table_cat$attrite.wave==1 & table_cat$variable.names==variable.names]), nrow = 2, byrow = TRUE))
    table_cat$test_baseline[table_cat$attrite.wave==attrite.wave & table_cat$variable.names==variable.names] <- test$p.value
    
  }
}
#check: table(dat$gender[dat$wave==1]) ; table(dat$gender[dat$wave==2])

table_cat$test_baseline_char <- case_when(table_cat$test_baseline<.05 ~ "**", table_cat$test_baseline<.1 ~ "*", TRUE ~ "")
table_cat$test_within_wave_char <- case_when(table_cat$test_within_wave<.05 ~ "††", table_cat$test_within_wave<.1 ~ "†", TRUE ~ "")

table_cat$in_sample_prop <- paste0(format(round(table_cat$FALSE_prop, 4), nsmall = 4, trim = TRUE), table_cat$test_baseline_char)
table_cat$out_of_sample_prop <- paste0(format(round(table_cat$TRUE_prop, 4), nsmall = 4, trim = TRUE), table_cat$test_within_wave_char)

table_cat$variable.values <- case_when(table_cat$variable.names=="gender" & table_cat$variable.values==0 ~ "Male",
                                       table_cat$variable.names=="gender" & table_cat$variable.values==1 ~ "Female",
                                       table_cat$variable.names=="gender" & table_cat$variable.values==2 ~ "Other")

write.csv(table_cat[order(table_cat$variable.names, table_cat$attrite.wave),c("variable.names", "attrite.wave", "variable.values",
                                                                              "in_sample_prop", "FALSE_n", 
                                                                              "out_of_sample_prop", "TRUE_n")], 
          "results/table_cat.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")

####Summary Table####

table <- dat %>%
  pivot_longer(names_to = "vars", values_to = "vals", cols = c(paste0("c", 4:5), paste0("v", 1:10), paste0("c", 1:3), "vac_covid", "vac_general", "flu2", "attitude_covid", "f1", "f2", "f3", "age", "gender.Female", "party", "ses")) %>%
  group_by(vars, wave_f) %>%
  summarise(entry = paste0(format(round(mean(vals, na.rm = TRUE), 2), nsmall = 2, trim = TRUE), " (", format(round(sd(vals, na.rm = TRUE), 2), nsmall = 2, trim = TRUE), ")")) %>%
  pivot_wider(names_from = wave_f, values_from = entry)
write.csv(table, "results/table_included.csv", row.names = FALSE, na = "")

table_gender <- dat %>%
  group_by(wave_f) %>%
  summarise(male = mean(gender.Male),
            female = mean(gender.Female),
            other = mean(gender.Other),
            na = mean(gender.NA)) %>%
  mutate(total = male+female+other+na)

####ANOVA Table####

vars <- c("vac_covid", "vac_general", "flu2", "attitude_covid", "f1", "f2", "f3")
waves <- 1:6

anova_res <- data.frame()

for (v in vars) {
  for (w in waves) {
    dat_temp <- dat[dat$wave==w,]
    dat_temp_dem <- dat_temp[dat_temp$party_dem==1,]
    dat_temp_rep <- dat_temp[dat_temp$party_dem==0,]
    
    mean_dem <- mean(dat_temp_dem[[v]], na.rm = TRUE)
    se_dem <- sd(dat_temp_dem[[v]], na.rm = TRUE)/sqrt(length(dat_temp_dem[[v]][is.na(dat_temp_dem[[v]])==FALSE]))
    
    mean_rep <- mean(dat_temp_rep[[v]], na.rm = TRUE)
    se_rep <- sd(dat_temp_rep[[v]], na.rm = TRUE)/sqrt(length(dat_temp_rep[[v]][is.na(dat_temp_rep[[v]])==FALSE]))
    
    p_val <- summary(aov(formula = formula(paste0(v, " ~ party_n")), data = dat_temp))[[1]]$`Pr(>F)`[1]
    res_temp <- data.frame(vars = v, waves = w, mean_dem = mean_dem, se_dem = se_dem, mean_rep = mean_rep, se_rep = se_rep, p_values = p_val)
    
    anova_res <- bind_rows(anova_res, res_temp)
    rm(res_temp, dat_temp, dat_temp_dem, dat_temp_rep, mean_dem, se_dem, mean_rep, se_rep, p_val)
  }
}
rm(v, w, vars, waves)

# anova_res <- anova_res %>%
#   pivot_wider(names_from = waves, names_prefix = "Wave ", values_from = p_values)

anova_res$dem <- paste0(round(anova_res$mean_dem, 2), " (", round(anova_res$se_dem, 3), ")")
anova_res$rep <- paste0(round(anova_res$mean_rep, 2), " (", round(anova_res$se_rep, 3), ")")
anova_res$p <- ifelse(anova_res$p_values<.001, "<.001", round(anova_res$p_values, 3))

write.csv(anova_res, "results/table_anova.csv", row.names = FALSE, na = "")
