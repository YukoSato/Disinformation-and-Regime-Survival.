#------------------------------------------------------------------------------#
# Purpose: Replication for Disinformation and Regime Survival (robustness check)
# Author: Yuko Sato
# Date last edited: April. 19, 2024
#------------------------------------------------------------------------------#

## Tables B2-B14 & Table C2
library(tidyverse)
library(brglm)
library(GJRM)
library(here)
library(sandwich)
library(lmtest)
library(dplyr)
library(stargazer)
library(MASS)

# load pre-processed data
load("data/disinfo_v13.Rda")

# Disaggregate the sample: Democracy vs. Autocracy 
df1_suba <- df_disinfo %>% filter(v2x_regime < 2)
df1_subd <- df_disinfo %>% filter(v2x_regime > 1)

## Robustness check

## Table B2: 2WFE Models without Covariates

## (1) Democratization onset
## Exclude the countries without multiple observations
dfa_2fe <-df1_suba %>%
  filter(if_all(c(dem_ep_onset, v2smgovdom), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  filter(n()>1)%>%
  ungroup()


dem1pa_2fe <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom  + as.factor(country_name) 
                           + as.factor(year), 
                           data = dfa_2fe, family = binomial(link = "probit"),
                           method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                           pl=T)
#Clustered SEs
dem1pa_2fe_cl <-  coeftest(dem1pa_2fe, vcov = vcovCL(dem1pa_2fe, cluster = dfa_2fe[, "country_name"]),
                           type = "HC1", fix = T, cadjust = T)
dem1pa_2fe_cl
logLik(dem1pa_2fe_cl)
nobs(dem1pa_2fe_cl)

## 2WFE-OLS: Democratization
dem_2ols <- lm(dem_ep_onset~ v2smgovdom + as.factor(country_name)+ as.factor(year), data = dfa_2fe)
#Clustered SEs
dem_2ols_cl <-  coeftest(dem_2ols, vcov = vcovCL(dem_2ols, cluster = dfa_2fe[, "country_name"]),
                         type = "HC1", fix = T, cadjust = T)
dem_2ols_cl
nobs(dem_2ols_cl)
summary(dem_2ols)

##  (2) Autocratization Onset
## Exclude the countries without multiple observations
dfd_2fe <-df1_subd %>%
  filter(if_all(c(dem_ep_onset, v2smgovdom), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  filter(n()>1)%>%
  ungroup()

aut1pd_2fe <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom  + as.factor(country_name) 
                           + as.factor(year) , 
                           data = dfd_2fe, family = binomial(link = "probit"),
                           method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                           pl=T)
#Clustered SEs
aut1pd_2fe_cl <-  coeftest(aut1pd_2fe, vcov = vcovCL(aut1pd_2fe, cluster = dfd_2fe[, "country_name"]),
                           type = "HC1", fix = T, cadjust = T)
aut1pd_2fe_cl
logLik(aut1pd_2fe_cl)
nobs(aut1pd_2fe_cl)

## 2WFE-OLS: Autocratization
aut_2ols <- lm(aut_ep_onset~ v2smgovdom + as.factor(country_name)+ as.factor(year), data = dfd_2fe)
#Clustered SEs
aut_2ols_cl <-  coeftest(aut_2ols, vcov = vcovCL(aut_2ols, cluster = dfd_2fe[, "country_name"]),
                         type = "HC1", fix = T, cadjust = T)
aut_2ols_cl
nobs(aut_2ols_cl)
summary(aut_2ols)

# export table 
stargazer(dem1pa_2fe_cl, dem_2ols_cl, aut1pd_2fe_cl, aut_2ols_cl,
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(2, 2),
          covariate.labels=c("\textbf{Disinformation}"),
          omit=c("country_name","e_regionpol", "year"),
          model.numbers = TRUE,
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B3: Two-Step Model: The Effect of Disnformation on Regime Change

## two-level selection model
## Democratization in autocracies 
df1_suba_ep <- df_disinfo%>% 
  filter(dem_ep_prch==1 | v2x_regime < 2)%>% 
  mutate(r1 = case_when(e_regionpol ==2 ~ 1, TRUE ~ 0), ## Baseline effect: Eastern Europe and post Soviet Union
         r2 = case_when(e_regionpol ==3 ~ 1, TRUE ~ 0),
         r3 = case_when(e_regionpol ==4 ~ 1, TRUE ~ 0),
         r4 = case_when(e_regionpol ==5 ~ 1, TRUE ~ 0),
         r5 = case_when(e_regionpol ==6 ~ 1, TRUE ~ 0),
         r6 = case_when(e_regionpol ==7 ~ 1, TRUE ~ 0),
         r7 = case_when(e_regionpol ==8 ~ 1, TRUE ~ 0),
         r8 = case_when(e_regionpol ==9 ~ 1, TRUE ~ 0),
         r9 = case_when(e_regionpol ==10 ~ 1, TRUE ~ 0))%>% 
  filter(if_all(c(dem_ep, v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration), ~ !is.na(.x))) 

sum(df1_suba_ep$dem_ep, na.rm = T) ##345
sum(df1_suba_ep$democratization, na.rm = T) ##37

dem2 <- gjrm(list(as.factor(dem_ep) ~ v2smgovdom + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) + log(pop)  
                  + v2smgovfilcap  + v2x_polyarchy.99PT 
                  + year_2000 + I(year_2000^2)+ r1 + r2+ r3 + r4 + r5 + r6 + r7 + r8+ r9, 
                  as.factor(democratization) ~ v2smgovdom  + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) + log(pop) 
                  + v2smgovfilcap + v2x_polyarchy.99PT 
                  + dem_duration + I(dem_duration^2) + year_2000 + I(year_2000^2) + r1 + r2+ r3 + r4 + r5 + r6 + r7 + r8+ r9),
             data = df1_suba_ep, Model = "BSS", BivD = "C0",
             margins = c("probit", "probit"))
summary(dem2)
conv.check(dem2)                          
mean(dem2$theta)
summary(dem2)
logLik(dem2)
print.gjrm(dem2)

## Need to adjust standard error
selection_m1 <- adjCov(dem2, id =df1_suba_ep$COWcode)
summary(selection_m1)

print.gjrm(selection_m1)

## Democratic breakdown in democracies
df1_subd_ep <- df_disinfo %>% filter(aut_ep_prch==1 | v2x_regime > 1)%>% 
  mutate(r1 = case_when(e_regionpol ==2 ~ 1, TRUE ~ 0),
         r2 = case_when(e_regionpol ==3 ~ 1, TRUE ~ 0),
         r3 = case_when(e_regionpol ==4 ~ 1, TRUE ~ 0),
         r4 = case_when(e_regionpol ==5 ~ 1, TRUE ~ 0),
         r5 = case_when(e_regionpol ==6 ~ 1, TRUE ~ 0),
         r6 = case_when(e_regionpol ==7 ~ 1, TRUE ~ 0),
         r7 = case_when(e_regionpol ==8 ~ 1, TRUE ~ 0),
         r8 = case_when(e_regionpol ==9 ~ 1, TRUE ~ 0),
         r9 = case_when(e_regionpol ==10 ~ 1, TRUE ~ 0))%>% 
  filter(if_all(c(aut_ep, v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration), ~ !is.na(.x))) 

sum(df1_subd_ep$aut_ep, na.rm = T) ##352
sum(df1_subd_ep$dem_breakdown, na.rm = T) ##23

aut2 <- gjrm(list(as.factor(aut_ep) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth  + log(percp) 
                  + log(pop)  + v2smgovfilcap
                  + v2x_polyarchy.99PT 
                  + year_2000 + I(year_2000^2)+ r1 + r2+ r3 + r4 + r5 + r6 + r7 + r8+ r9, 
                  as.factor(dem_breakdown) ~ v2smgovdom +internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) + log(pop)  + v2smgovfilcap 
                  + v2x_polyarchy.99PT
                  + aut_duration + I(aut_duration^2) + year_2000 + I(year_2000^2) + r1 + r2+ r3 + r5 + r6 + r7 + r8+ r9),
             data = df1_subd_ep, Model = "BSS", BivD = "C0",
             margins = c("probit", "probit"))
summary(aut2)
logLik(aut2)
conv.check(aut2)                          
mean(aut2$theta)

## Need to adjust standard error
selection_m2 <- adjCov(aut2, id = df1_subd_ep$COWcode)
summary(selection_m2)


## Table B4: Identifying Regime Transformation with Lower/Higher Thresholds

## I. ERT with a lower threshold (an overall change of +/- 0.075 units on the EDI)
## 1. Democratization Episode Onset 
## Autocracy
## Regional FE + Year trend 
dem1l<- brglm::brglm(as.factor(dem_ep_onsetl) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                         + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                         + year_2000 + I(year_2000^2), 
                         data = df1_suba, family = binomial(link = "probit"),
                         method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                         pl=T)
#Clustered SEs
dem1l_cl <-  coeftest(dem1l, vcov = vcovCL(dem1l, cluster = df1_suba[, "country_name"]),
                         type = "HC1", fix = T, cadjust = T)
dem1l_cl
logLik(dem1l_cl)
nobs(dem1l_cl)

## 2. Autocratization Episode Onset 
## Democracy
aut1l <- brglm::brglm(as.factor(aut_ep_onsetl) ~ v2smgovdom  + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                         + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                         + year_2000 + I(year_2000^2), 
                         data = df1_subd, family = binomial(link = "probit"),
                         method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                         pl=T)
#Clustered SEs
aut1l_cl <-  coeftest(aut1l, vcov = vcovCL(aut1l, cluster = df1_subd[, "country_name"]),
                         type = "HC1", fix = T, cadjust = T)
aut1l_cl
logLik(aut1l_cl)
nobs(aut1l_cl)


## II. ERT with a higher threshold (an overall change of +/- 0.125 units on the EDI)
## 1. Democratization Episode Onset in Autocracies
## Regional FE + Year trend 
dem1h<- brglm::brglm(as.factor(dem_ep_onseth) ~ v2smgovdom   + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                     + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                     + year_2000 + I(year_2000^2), 
                     data = df1_suba, family = binomial(link = "probit"),
                     method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                     pl=T)
#Clustered SEs
dem1h_cl <-  coeftest(dem1h, vcov = vcovCL(dem1h, cluster = df1_suba[, "country_name"]),
                      type = "HC1", fix = T, cadjust = T)
dem1h_cl
logLik(dem1h_cl)
nobs(dem1h_cl)

## 2. Autocratization Episode Onset in Democracies
aut1h <- brglm::brglm(as.factor(aut_ep_onseth) ~ v2smgovdom  + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                      + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                      + year_2000 + I(year_2000^2), 
                      data = df1_subd, family = binomial(link = "probit"),
                      method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                      pl=T)
#Clustered SEs
aut1h_cl <-  coeftest(aut1h, vcov = vcovCL(aut1h, cluster = df1_subd[, "country_name"]),
                      type = "HC1", fix = T, cadjust = T)
aut1h_cl
logLik(aut1h_cl)
nobs(aut1h_cl)

# export table 
stargazer(dem1l_cl, aut1l_cl, dem1h_cl, aut1h_cl,
          column.labels   = c("Dem. Onset", "Aut. Onset", "Dem. Onset", "Aut. Onset"),
          column.separate = c(1, 1,1,1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Internet Penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)



## Table B5:  Duration model (Beck et al. 1998)
## 1. Democratization Episode Onset in Autocracy
## Regional FE + Year trend 
dem1du <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                       + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2) + dem_spell + I(dem_spell^2) + I(dem_spell^3), 
                       data = df1_suba, family = binomial(link = "logit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
dem1du_cl <-  coeftest(dem1du, vcov = vcovCL(dem1du, cluster = df1_suba[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
dem1du_cl
logLik(dem1du_cl)
nobs(dem1du_cl)

## 2. Autocratization Episode Onset in Democracies
aut1du <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2) + aut_spell + I(aut_spell^2) + I(aut_spell^3), 
                       data = df1_subd, family = binomial(link = "logit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
aut1du_cl <-  coeftest(aut1du, vcov = vcovCL(aut1du, cluster = df1_subd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
aut1du_cl
logLik(aut1du_cl)
nobs(aut1du_cl)


# export table 
stargazer(dem1du_cl, aut1du_cl, 
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(1, 1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Internet Penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B6: Residual as DV (McGrath 2015)
## 1. Democratization Episode Onset in Autocracies
dem2rea <- glm(as.factor(dem_residual)~ v2smgovdom + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
               + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ year_2000 + I(year_2000^2) + as.factor(e_regionpol), 
               family = binomial, data = df1_suba)

dem2rea_c <- coeftest(dem2rea, vcov = vcovCL(dem2rea, cluster = df1_suba$country_name))
dem2rea_c
logLik(dem2rea_c)
nobs(dem2rea_c)

## 2. Autocratization Episode Onset in Democraces 
aut2red <- glm(as.factor(aut_residual) ~ v2smgovdom + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp)  
               + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT  + year_2000 + I(year_2000^2) + as.factor(e_regionpol), 
              family = binomial, data = df1_subd)

aut2red_c <- coeftest(aut2red, vcov = vcovCL(aut2red, cluster = df1_subd$country_name))
aut2red_c
logLik(aut2red_c)
nobs(aut2red_c)


# export table 
stargazer(dem2rea_c,aut2red_c, 
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(1, 1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Internet Penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B7: Different Lags of the Disinformation Variable
## 1. Democratization Episode Onset in Autocracies 
## t
dt <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp)   
                   + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_suba, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
dt_cl <-  coeftest(dt, vcov = vcovCL(dt, cluster = df1_suba[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
dt_cl
logLik(dt_cl)
nobs(dt_cl)

## t-1
d1<- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom_l1 + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT   + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_suba, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
d1_cl <-  coeftest(d1, vcov = vcovCL(d1, cluster = df1_suba[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)

## t-2
d2 <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom_l2 + internet_penetoration + v2xed_ed_inpt  + gdpgrowth + log(percp) 
                   + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_suba, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
d2_cl <-  coeftest(d2, vcov = vcovCL(d2, cluster = df1_suba[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
d2_cl
logLik(d2_cl)
nobs(d2_cl)

## t-3
d3 <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom_l3 + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp)  
                   + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT  + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_suba, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
d3_cl <-  coeftest(d3, vcov = vcovCL(d3, cluster = df1_suba[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
d3_cl
logLik(d3_cl)
nobs(d3_cl)

## t-4
d4 <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom_l4 + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp)  
                   + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_suba, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
d4_cl <-  coeftest(d4, vcov = vcovCL(d4, cluster = df1_suba[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
d4_cl
logLik(d4_cl)
nobs(d4_cl)

## t-5
d5 <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom_l5 + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)  + v2smgovfilcap+ v2x_polyarchy.99PT  + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_suba, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
d5_cl <-  coeftest(d5, vcov = vcovCL(d5, cluster = df1_suba[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
d5_cl
logLik(d5_cl)
nobs(d5_cl)

## 2. Autocratization Episode Onset in Democracies
## t
at <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                   + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT  + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_subd, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
at_cl <-  coeftest(at, vcov = vcovCL(at, cluster = df1_subd[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
at_cl
logLik(at_cl)
nobs(at_cl)

## t-1
a1 <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom_l1 + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                   + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ reg_polyarchy + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_subd, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)

#Clustered SEs
a1_cl <-  coeftest(a1, vcov = vcovCL(a1, cluster = df1_subd[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
a1_cl
logLik(a1_cl)
nobs(a1_cl)

## t-2
a2 <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom_l2 + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp)
                   + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_subd, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
a2_cl <-  coeftest(a2, vcov = vcovCL(a2, cluster = df1_subd[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
a2_cl
logLik(a2_cl)
nobs(a2_cl)

## t-3
a3 <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom_l3 + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_subd, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
a3_cl <-  coeftest(a3, vcov = vcovCL(a3, cluster = df1_subd[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
a3_cl
logLik(a3_cl)
nobs(a3_cl)

## t-4
a4 <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom_l4 + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_subd, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
a4_cl <-  coeftest(a4, vcov = vcovCL(a4, cluster = df1_subd[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
d4_cl
logLik(d4_cl)
nobs(d4_cl)


## t-5
a5 <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom_l5 + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                   + year_2000 + I(year_2000^2), 
                   data = df1_subd, family = binomial(link = "probit"),
                   method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                   pl=T)
#Clustered SEs
a5_cl <-  coeftest(a5, vcov = vcovCL(a5, cluster = df1_subd[, "country_name"]),
                   type = "HC1", fix = T, cadjust = T)
a5_cl
logLik(a5_cl)
nobs(a5_cl)

# export table
stargazer(dt_cl, d1_cl, d2_cl, d3_cl, d4_cl, d5_cl, at_cl, a1_cl, a2_cl, a3_cl, a4_cl, a5_cl, 
          column.labels   = c("Aut. Onset", "Dem. Onset" ),
          column.separate = c(6,6),
          model.numbers = TRUE,
          keep = 'v2smgovdom',
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B8: Change in the disinformation instead of the level 
## 1. Democratization onset in Autocracies
## Regional FE + Year trend 
dem1ca <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom_c1 + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_suba, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
dem1ca_cl <-  coeftest(dem1ca, vcov = vcovCL(dem1ca, cluster = df1_suba[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
dem1ca_cl
logLik(dem1ca_cl)
nobs(dem1ca_cl)

## 2. Autocratization Episode Onset in Democracies
aut1cd <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom_c1 + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_subd, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
aut1cd_cl <-  coeftest(aut1cd, vcov = vcovCL(aut1cd, cluster = df1_subd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
aut1cd_cl
logLik(aut1cd_cl)
nobs(aut1cd_cl)

# export table
stargazer(dem1ca_cl,aut1cd_cl,
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(1, 1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Internet Penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B9:  Including state capacity control
## 1. Democratization onset in Autocracies
## Regional FE + Year trend 
dem1capa <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom  +capacity + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                       + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_suba, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
dem1capa_cl <-  coeftest(dem1capa, vcov = vcovCL(dem1capa, cluster = df1_suba[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
dem1capa_cl
logLik(dem1capa_cl)
nobs(dem1capa_cl)

## 2. Autocratization Episode Onset in Democracies
aut1capd <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom +capacity + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                       + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_subd, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
aut1capd_cl <-  coeftest(aut1capd, vcov = vcovCL(aut1capd, cluster = df1_subd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
aut1capd_cl
logLik(aut1capd_cl)
nobs(aut1capd_cl)

# export table
stargazer(dem1capa_cl,aut1capd_cl, 
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(1, 1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","State capacity", "Internet Penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B10: Including state repression capacity control
## 1. Democratization onset in Autocracies
## Regional FE + Year trend 
dem1rcapa <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom  +KILL + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                         + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT  + as.factor(e_regionpol) 
                         + year_2000 + I(year_2000^2), 
                         data = df1_suba, family = binomial(link = "probit"),
                         method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                         pl=T)
#Clustered SEs
dem1rcapa_cl <-  coeftest(dem1rcapa, vcov = vcovCL(dem1rcapa, cluster = df1_suba[, "country_name"]),
                         type = "HC1", fix = T, cadjust = T)
dem1rcapa_cl
logLik(dem1rcapa_cl)
nobs(dem1rcapa_cl)

## 2. Autocratization Episode Onset in Democracies
aut1rcapd <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom +KILL + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                         + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                         + year_2000 + I(year_2000^2), 
                         data = df1_subd, family = binomial(link = "probit"),
                         method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                         pl=T)
#Clustered SEs
aut1rcapd_cl <-  coeftest(aut1rcapd, vcov = vcovCL(aut1rcapd, cluster = df1_subd[, "country_name"]),
                         type = "HC1", fix = T, cadjust = T)
aut1rcapd_cl
logLik(aut1rcapd_cl)
nobs(aut1rcapd_cl)

# export table
stargazer(dem1rcapa_cl,aut1rcapd_cl, 
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(1, 1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Repression capacity", "Internet penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B11: Government Social Media Alternatives
## 1. Democratization onset in Autocracies
## Regional FE + Year trend 
dem1soa <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom + v2smgovsmalt + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp)   
                        + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT  + as.factor(e_regionpol) 
                        + year_2000 + I(year_2000^2), 
                        data = df1_suba, family = binomial(link = "probit"),
                        method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                        pl=T)
#Clustered SEs
dem1soa_cl <-  coeftest(dem1soa, vcov = vcovCL(dem1soa, cluster = df1_suba[, "country_name"]),
                        type = "HC1", fix = T, cadjust = T)
dem1soa_cl
logLik(dem1soa_cl)
nobs(dem1soa_cl)


## 2. Autocratization Episode Onset in Democracies
aut1sod <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + v2smgovsmalt + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                        + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                        + year_2000 + I(year_2000^2), 
                        data = df1_subd, family = binomial(link = "probit"),
                        method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                        pl=T)
#Clustered SEs
aut1sod_cl <-  coeftest(aut1sod, vcov = vcovCL(aut1sod, cluster = df1_subd[, "country_name"]),
                        type = "HC1", fix = T, cadjust = T)
aut1sod_cl
logLik(aut1sod_cl)
nobs(aut1sod_cl)

# export table
stargazer(dem1soa_cl, aut1sod_cl,
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(1, 1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Social media control", "Internet penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B12: Control for legislative & judicial constraints 
## 1. Democratization onset in Autocracies
## Regional FE + Year trend 
dem1cona <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom +  v2x_jucon + v2xlg_legcon + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)    
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_suba, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
dem1cona_cl <-  coeftest(dem1cona, vcov = vcovCL(dem1cona, cluster = df1_suba[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
dem1cona_cl
logLik(dem1cona_cl)
nobs(dem1cona_cl)

## 2. Autocratization Episode Onset in Democracies
aut1cond <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom +  v2x_jucon + v2xlg_legcon + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_subd, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
aut1cond_cl <-  coeftest(aut1cond, vcov = vcovCL(aut1cond, cluster = df1_subd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
aut1cond_cl
logLik(aut1cond_cl)
nobs(aut1cond_cl)

# export table
stargazer(dem1cona_cl, aut1cond_cl,
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(1, 1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Judicial constraints on executive","Legislative constraints on executive", "Internet penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B13: Control for coup
## 1. Democratization onset in Autocracies
## Regional FE + Year trend 
dem1coupa <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom + coup + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp)   
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_suba, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
dem1coupa_cl <-  coeftest(dem1coupa, vcov = vcovCL(dem1coupa, cluster = df1_suba[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
dem1coupa_cl
logLik(dem1coupa_cl)
nobs(dem1coupa_cl)

## 2. Autocratization Episode Onset in Democracies
aut1coupd <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + coup + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_subd, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
aut1coupd_cl <-  coeftest(aut1coupd, vcov = vcovCL(aut1coupd, cluster = df1_subd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
aut1coupd_cl
logLik(aut1coupd_cl)
nobs(aut1coupd_cl)

# export table
stargazer(dem1coupa_cl, aut1coupd_cl, 
          column.labels   = c("Aut. Onset", "Dem. Onset"),
          column.separate = c(1, 1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Coup", "Internet penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table B14: Without Russia, China, and US
df2_ex <- df_disinfo %>% filter(country_name != "China" & country_name !="Russia" & country_name !="United States of America")
df2_ex_suba <- df2_ex %>% filter(v2x_regime < 2)
df2_ex_subd <- df2_ex %>% filter(v2x_regime > 1)

## 1. Democratization onset in Autocracies
## Regional FE + Year trend 
dem1ex <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df2_ex_suba, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
dem1ex_cl <-  coeftest(dem1ex, vcov = vcovCL(dem1ex, cluster = df2_ex_suba[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
dem1ex_cl
logLik(dem1ex_cl)
nobs(dem1ex_cl)

## 2. Autocratization Episode Onset in Democracies
aut1ex <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df2_ex_subd, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
aut1ex_cl <-  coeftest(aut1ex, vcov = vcovCL(aut1ex, cluster = df2_ex_subd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
aut1ex_cl
logLik(aut1ex_cl)
nobs(aut1ex_cl)

# export table
stargazer(dem1ex_cl, aut1ex_cl,
          column.labels   = c("Dem. Onset","Aut. Onset"),
          column.separate = c( 1,1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}", "Internet penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock"),
          omit=c("e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table C2: Alternative data (Mechanisms)
#(1) Democratic Mobilization
## In Autocracies
mmda <- glm.nb(protest_process_total~  v2smgovdom+ internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
                     + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ reg_polyarchy + as.factor(country_name) 
                     + as.factor(year), data = df1_suba)
summary(mmda)
mmda_c <- coeftest(mmda, vcov = vcovCL(mmda, cluster = df1_suba$country_name))
mmda_c
logLik(mmda_c)
nobs(mmda_c)

## In Democracies
mmdd <- glm.nb(protest_process_total~  v2smgovdom+ internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
               + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ reg_polyarchy + as.factor(country_name) 
               + as.factor(year), data = df1_subd)
summary(mmdd)
mmdd_c <- coeftest(mmdd, vcov = vcovCL(mmdd, cluster = df1_subd$country_name))
mmdd_c
logLik(mmdd_c)
nobs(mmdd_c)

#(2) Polarization (Only democracies)
poldm <- lm(affpol ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt  + gdpgrowth + log(percp)   
            + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT+ reg_polyarchy + as.factor(country_name) 
            + as.factor(year), 
            data = df1_subd)
summary(poldm)
nobs(poldm)
poldm_c <- coeftest(poldm, vcov = vcovCL(poldm, cluster = df1_subd$country_name))
poldm_c
nobs(poldm_c)

stargazer(mmda_c,mmdd_c, poldm_c, 
          column.labels   = c("Dem. Mobilization","Polarization"),
          column.separate = c( 2,1),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Internet penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock", "Regional democracy levels"),
          omit=c("country_name", "year", "e_regionpol"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


# clear
rm(list=ls())
