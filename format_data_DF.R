library(dplyr)
library(tidyr)
library(openxlsx)
library(data.table)
library(ggplot2)
library(fixest)
library(lfe)

d_original = map_dfr(1:6, function(w) {
  read.xlsx("data/All Results.xlsx", sheet = paste0("wave ", w), colNames = TRUE) %>%
    mutate(across(everything(), as.character)) %>%
    drop_na(id) %>%
    mutate(wave = w) %>%
    filter(!(w %in% c(4, 5) & id == "A_WORKER_ID"))
  })
d = d_original %>%
  group_by(wave, id) %>%
  mutate(response_n_wave = n()) %>% 
  ungroup() %>%
  dplyr::filter(!(id %in% id[response_n_wave!=1 & wave==1])) %>% 
  #removes participants who had duplicate responses in wave 1 from all waves: c("A1AD0XP7UTCMY2", "A2XW91EHCZ3T3V", "A309E9ZYRIL8X2")data/covid_formatted.csv
  dplyr::filter(response_n_wave==1) %>% #removes participants who had duplicate responses in waves 2-6 from corresponding wave
  select(-response_n_wave) %>%
  group_by(id) %>%
  mutate(response_n = 1:n(),
         response_N = n()) %>%
  mutate(party = case_when(party=="Strongly Republican" ~ 1,
                           party=="Republican" ~ 2,
                           party=="Somewhat more Republican" ~ 3,
                           party=="Somewhat more Democratic" ~ 4,
                           party=="Democratic" ~ 5,
                           party=="Strongly Democratic" ~ 6)) %>%
  mutate(across(c(v2, v3, v6, v6, v8), ~ 8-as.numeric(as.character(.x))))
d_original$pos3
,
         pos3 = ifelse(pos3=="Four ", 4, as.numeric(as.character(pos3))))

#all(unique(dat$id[dat$wave>1]) %in% unique(dat$id[dat$wave==1])) #check

d$pos3
dat$RecordedDate = as.POSIXct(dat$RecordedDate*(60*60*24), origin = "1899-12-30", tz = "GMT")
dat$date = as.Date(dat$RecordedDate)

dat$age =  ifelse(dat$age=="38`", 38, dat$age)
dat$age = as.numeric(dat$age)
dat$age =  ifelse(dat$age>200, NA, dat$age)

dat$zip =  ifelse(dat$zip=="789+41*-6", NA, dat$zip)
dat$zip = as.numeric(dat$zip)

#copy zip, SES, minority, child, child_age, age, gender, and party affiliation to all waves
zip_dat = dat[,c("zip", "id")]
zip_dat = zip_dat[is.na(zip_dat$zip)==FALSE,]
zip_dat = zip_dat[duplicated(paste0(as.character(zip_dat$zip), "_", zip_dat$id))==FALSE,]
dat$zip = NULL
dat = merge(x = dat, y = zip_dat, by = "id", all.x = TRUE)
rm(zip_dat)

ses_dat = dat[,c("ses", "id", "wave")]  %>%
  dplyr::filter(is.na(ses)==FALSE) %>%
  group_by(id) %>%
  summarise(ses = ses[which.min(wave)]) #use earliest available wave
names(dat)[names(dat)=="ses"] = "ses_current"
dat = merge(x = dat, y = ses_dat, by = "id", all.x = TRUE)
rm(ses_dat)

minority_dat = dat[,c("minority", "id", "wave")]  %>%
  dplyr::filter(is.na(minority)==FALSE) %>%
  group_by(id) %>%
  summarise(minority = minority[which.min(wave)]) #use earliest available wave
names(dat)[names(dat)=="minority"] = "minority_current"
dat = merge(x = dat, y = minority_dat, by = "id", all.x = TRUE)
rm(minority_dat)

child_dat = dat[,c("child", "id", "wave")]  %>%
  dplyr::filter(is.na(child)==FALSE) %>%
  group_by(id) %>%
  summarise(child = child[which.min(wave)]) #use earliest available wave
names(dat)[names(dat)=="child"] = "child_current"
dat = merge(x = dat, y = child_dat, by = "id", all.x = TRUE)
rm(child_dat)

child_age_dat = dat[,c("child_age", "id", "wave")]  %>%
  dplyr::filter(is.na(child_age)==FALSE) %>%
  group_by(id) %>%
  summarise(child_age = child_age[which.min(wave)]) #use earliest available wave
names(dat)[names(dat)=="child_age"] = "child_age_current"
dat = merge(x = dat, y = child_age_dat, by = "id", all.x = TRUE)
rm(child_age_dat)

age_dat = dat[,c("age", "id", "wave")]  %>%
  dplyr::filter(is.na(age)==FALSE) %>%
  group_by(id) %>%
  summarise(age = age[which.min(wave)]) #use earliest available wave
names(dat)[names(dat)=="age"] = "age_current"
dat = merge(x = dat, y = age_dat, by = "id", all.x = TRUE)
rm(age_dat)

gender_dat = dat[,c("gender", "id", "wave")]  %>%
  dplyr::filter(is.na(gender)==FALSE) %>%
  group_by(id) %>%
  summarise(gender = gender[which.min(wave)]) #use earliest available wave
names(dat)[names(dat)=="gender"] = "gender_current"
dat = merge(x = dat, y = gender_dat, by = "id", all.x = TRUE)
rm(gender_dat)

#create gender dummy variables
dat = dat %>%
  mutate(gender_names = gender,
         gender_value = 1) %>%
  pivot_wider(names_from = gender_names, values_from = gender_value, values_fill = 0, names_prefix = "gender.")

dat$gender = case_when(dat$gender=="Male" ~ 0,
                        dat$gender=="Female" ~ 1,
                        dat$gender=="Other" ~ 2)

#create party variables
party_dat = dat[c("party", "id", "wave")] %>%
  pivot_wider(names_from = wave, values_from = party, names_prefix = "party_w")

check_party = function(x) {
  if (all(is.na(x))) {
    return(NA)
  } 
  x = x[is.na(x)==FALSE]
  if (length(x)==1) {
    return(NA)
  } else {
    x = ifelse(x<=3, 0, 1)
    if (all(x==0) | all(x==1)) {
      return(TRUE)
    } else {
      return(FALSE)
    }
  }
}

party_dat$check_party = apply(party_dat[,names(party_dat)[!(names(party_dat) %in% "id")]], 1, FUN = check_party)
mean(party_dat$check_party, na.rm = TRUE)

dat = merge(x = dat, y = party_dat[,c("id", "party_w1")], by = "id", all.x = TRUE)
rm(party_dat)

dat$party_dem = as.factor(ifelse(dat$party_w1<=3, 0, ifelse(dat$party_w1>=4, 1, NA)))
dat$party_n = as.factor(ifelse(dat$party_w1<=3, "Republican", ifelse(dat$party_w1>=4, "Democrat", NA)))
dat$strength = case_when(dat$party_w1 %in% c(3, 4) ~ 0, dat$party_w1 %in% c(2, 5) ~ 1, dat$party_w1 %in% c(1, 6) ~ 2, TRUE ~ NA_real_)
dat$strength_f = as.factor(dat$strength)

#education and income
dat$education = factor(dat$education, levels = c("Less than high school degree", "High school graduate (high school diploma or equivalent including GED)", "Some college but no degree", "Associate degree in college (2-year)", "Bachelor's degree in college (4-year)", "Master's degree", "Doctoral degree", "Professional degree (JD, MD)"))
dat$income = factor(dat$income, c("Less than $9,999", "$10,000 to $19,999", "$20,000 to $29,999", "$30,000 to $39,999", "$40,000 to $49,999", "$50,000 to $59,999", "$60,000 to $69,999", "$70,000 to $79,999", "$80,000 to $89,999", "$90,000 to $99,999", "$100,000 to $149,999", "$150,000 or more"))

education_dat = dat[,c("education", "id", "wave")]  %>%
  dplyr::filter(is.na(education)==FALSE) %>%
  group_by(id) %>%
  summarise(education = education[which.min(wave)]) %>% #use earliest available wave
  mutate(education_precentile = percent_rank(education))
names(dat)[names(dat)=="education"] = "education_current"
dat = merge(x = dat, y = education_dat, by = "id", all.x = TRUE)
rm(education_dat)

income_dat = dat[,c("income", "id", "wave")]  %>%
  dplyr::filter(is.na(income)==FALSE) %>%
  group_by(id) %>%
  summarise(income = income[which.min(wave)]) %>% #use earliest available wave
  mutate(income_precentile = percent_rank(income))
names(dat)[names(dat)=="income"] = "income_current"
dat = merge(x = dat, y = income_dat, by = "id", all.x = TRUE)
rm(income_dat)

#create constructs
dat$vac_covid = rowMeans(dat[,paste0("c", 4:5)])
dat$vac_general = rowMeans(dat[,paste0("v", 1:10)])
dat$attitude_covid = rowMeans(dat[,paste0("c", 1:3)])

#create factors
dat$wave_f = as.factor(dat$wave)
dat$gender_f = as.factor(dat$gender)
dat$SES_n = case_when(dat$ses>=6 ~ "high SES",
                       dat$ses<=5 ~ "low SES",
                       TRUE ~ NA_character_)
dat$disruption = factor(dat$disruption, levels =  c("March", "April", "May", "June", "July", "August"))

#disaggregate news
news_dat = dat[,c("news", "id", "wave")]  %>%
  dplyr::filter(is.na(news)==FALSE) %>%
  group_by(id) %>%
  summarise(news = news[which.min(wave)]) #use earliest available wave
names(dat)[names(dat)=="news"] = "news_current"
dat = merge(x = dat, y = news_dat, by = "id", all.x = TRUE)
rm(news_dat)

dat = dat %>%
  separate_rows(news, sep = ",") %>%
  mutate(news_value = 1) %>%
  pivot_wider(names_from = news, values_from = news_value, values_fill = list(news_value = 0), names_prefix = "news.")

#disaggregate race
race_dat = dat[,c("race", "id", "wave")]  %>%
  dplyr::filter(is.na(race)==FALSE) %>%
  group_by(id) %>%
  summarise(race = race[which.min(wave)]) #use earliest available wave
names(dat)[names(dat)=="race"] = "race_current"
dat = merge(x = dat, y = race_dat, by = "id", all.x = TRUE)
rm(race_dat)

dat = dat %>%
  mutate(race = gsub("Hispanic, Latino, or Spanish origin", "Hispanic; Latino; or Spanish origin", race)) %>%
  separate_rows(race, sep = ",") %>%
  mutate(race = gsub("Hispanic; Latino; or Spanish origin", "Hispanic, Latino, or Spanish origin", race)) %>%
  mutate(race_value = 1) %>%
  pivot_wider(names_from = race, values_from = race_value, values_fill = list(race_value = 0), names_prefix = "race.")
str(dat)
