#------------------------------------------------------------------------------#
# Purpose: Replication for Disinformation and Regime Survival (mechanism)
# Author: Yuko Sato
# Date last edited: April 18, 2024
#------------------------------------------------------------------------------#

## Table 3: Mechanisms
## Table C1: Instrument Variable Approach (Mechanism)

library(tidyverse)
library(here)
library(sandwich)
library(lmtest)
library(dplyr)
library(stargazer)
library(ivreg)

# load pre-processed data
load("data/disinfo_v13.Rda")

# Disaggregate the sample: Democracy vs. Autocracy (drop observations without multiple observations per countries)
df1_suba <- df_disinfo  %>% filter(v2x_regime < 2)
dfa_fe <-df1_suba %>%
  filter(if_all(c(v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration, reg_polyarchy), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  filter(n()>1)%>%
  ungroup()

df1_subd <- df_disinfo  %>% filter(v2x_regime > 1)
dfd_fe <-df1_subd %>%
  filter(if_all(c(v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration, reg_polyarchy), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  filter(n()>1)%>%
  ungroup()

## Table 3: Mechanisms

#(1) Democratic Mobilization
## In Autocracies
moba <- lm(v2cademmob ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
           + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT  + reg_polyarchy + as.factor(country_name) 
           + as.factor(year), 
           data = dfa_fe)
summary(moba)
nobs(moba)
moba_c <- coeftest(moba, vcov = vcovCL(moba, cluster = dfa_fe$country_name))
moba_c

## In Democracies
mobd <- lm(v2cademmob ~ v2smgovdom  + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
           + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT  + reg_polyarchy  + as.factor(country_name) 
           + as.factor(year), 
           data = dfd_fe)
summary(mobd)
nobs(mobd)
mobd_c <- coeftest(mobd, vcov = vcovCL(mobd, cluster = dfd_fe$country_name))
mobd_c

#(2) Autocratic Mobilization
## In Autocracies
amoba <- lm(v2caautmob ~ v2smgovdom + internet_penetoration+ v2xed_ed_inpt + gdpgrowth + log(percp) 
            + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy  + as.factor(country_name) 
            + as.factor(year), 
            data = dfa_fe)
summary(amoba)
nobs(amoba)
amoba_c <- coeftest(amoba, vcov = vcovCL(amoba, cluster = dfa_fe$country_name))
amoba_c

## In Democracies
amobd <- lm(v2caautmob ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
            + log(pop)  + v2smgovfilcap +  v2x_polyarchy.99PT + reg_polyarchy  + as.factor(country_name) 
            + as.factor(year), 
            data = dfd_fe)
summary(amobd)
nobs(amobd)
amobd_c <- coeftest(amobd, vcov = vcovCL(amobd, cluster = dfd_fe$country_name))
amobd_c

#(3) Polarization
## In Autocracies
pola <- lm(v2cacamps ~v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)
           + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT   + reg_polyarchy  + as.factor(country_name) 
           + as.factor(year), 
           data = dfa_fe)
summary(pola)
nobs(pola)
pola_c <- coeftest(pola, vcov = vcovCL(pola, cluster = dfa_fe$country_name))
pola_c

## In Democracies
pold <- lm(v2cacamps ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
           + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT  + reg_polyarchy + as.factor(country_name) 
           + as.factor(year), 
           data = dfd_fe)
summary(pold)
nobs(pold)
pold_c <- coeftest(pold, vcov = vcovCL(pold, cluster = dfd_fe$country_name))
pold_c


# export table (Table 3: Mechanisms)
stargazer(moba_c,mobd_c, amoba_c, amobd_c, pola_c, pold_c, 
          column.labels   = c("Dem. Mobilization", "Aut. Mobilization","Polarization" ),
          column.separate = c(2, 2, 2),
          covariate.labels=c("\textbf{Disinformation}","Internet Penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock","Regional democracy levels"),
          omit=c("country_name","year"),
          model.numbers = TRUE,
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## Table C1: Instrument Variable Approach (Mechanisms)

## (1) 2WFE-2SLS: Democratic Mobilization

dfa <- dfa_fe %>%
  filter(if_all(c(CT1500, mean_internet_penetoration), ~ !is.na(.x))) 

dfd <- dfd_fe %>%
  filter(if_all(c(CT1500, mean_internet_penetoration), ~ !is.na(.x))) 

## In Autocracies
moba_2sls <- ivreg(v2cademmob~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy + as.factor(country_name)+ as.factor(year) | v2smgovdom + CT1500*mean_internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
                   + log(pop)+ v2smgovfilcap + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year), data = dfa)
nobs(moba_2sls)
moba_2sls_cl <- coeftest(moba_2sls, vcov = vcovCL(moba_2sls, cluster = dfa$country_name))
moba_2sls_cl
summary(moba_2sls, diagnostic = TRUE)

## extract components from ivreg stage 1
## First stage
first_stage_a <- lm(internet_penetoration ~ CT1500*mean_internet_penetoration + v2smgovdom + v2xed_ed_inpt + gdpgrowth + log(percp) 
                  + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year), data = dfa)
dfa$first_stage_pred <- predict(first_stage_a, newdata = dfa)

# Second Stage
moba_second_stage <- lm(v2cademmob~ v2smgovdom + first_stage_pred + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) , data = dfa)
moba_second_cl <-  coeftest(moba_second_stage, vcov = vcovCL(moba_second_stage, cluster = dfa[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)

## In Democracies
mobd_2sls<- ivreg(v2cademmob~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                  + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy + as.factor(country_name)+ as.factor(year) | v2smgovdom + CT1500*mean_internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                  + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy + as.factor(country_name)+ as.factor(year), data = dfd)
nobs(mobd_2sls)
mobd_2sls_cl <- coeftest(mobd_2sls, vcov = vcovCL(mobd_2sls, cluster = dfd$country_name))
mobd_2sls_cl
summary(mobd_2sls, diagnostic = TRUE)

## extract components from ivreg stage 1
## Fist stage
first_stage_d <- lm(internet_penetoration ~ CT1500*mean_internet_penetoration + v2smgovdom + v2xed_ed_inpt + gdpgrowth + log(percp) 
                  + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year), data = dfd)
dfd$first_stage_pred <- predict(first_stage_d, newdata = dfd)

# Second Stage 
mobd_second_stage <- lm(v2cademmob~ v2smgovdom + first_stage_pred + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) , data = dfd)
mobd_second_cl <-  coeftest(mobd_second_stage, vcov = vcovCL(mobd_second_stage, cluster = dfd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)


## (2) 2WFE-2SLS: Autocratic Mobilization

## In Autocracies
amoba_2sls <- ivreg(v2caautmob ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                    + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy + as.factor(country_name)+ as.factor(year) | v2smgovdom + CT1500*mean_internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
                    + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy + as.factor(country_name)+ as.factor(year), data = dfa)
nobs(amoba_2sls)
amoba_2sls_cl <- coeftest(amoba_2sls, vcov = vcovCL(amoba_2sls, cluster = dfa$country_name))
amoba_2sls_cl
summary(amoba_2sls, diagnostic = TRUE)

## extract components from ivreg stage 1
# Second Stage 
amoba_second_stage <- lm(v2caautmob~ v2smgovdom + first_stage_pred + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) , data = dfa)
amoba_second_cl <-  coeftest(amoba_second_stage, vcov = vcovCL(amoba_second_stage, cluster = dfa[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)

## In Democracies
amobd_2sls<- ivreg(v2caautmob~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy + as.factor(country_name)+ as.factor(year) | v2smgovdom + CT1500*mean_internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy + as.factor(country_name)+ as.factor(year), data = dfd)
nobs(amobd_2sls)
amobd_2sls_cl <- coeftest(amobd_2sls, vcov = vcovCL(amobd_2sls, cluster = dfd$country_name))
amobd_2sls_cl
summary(amobd_2sls, diagnostic = TRUE)

## extract components from ivreg 
# Second Stage 
amobd_second_stage <- lm(v2caautmob~ v2smgovdom + first_stage_pred + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) , data = dfd)
amobd_second_cl <-  coeftest(amobd_second_stage, vcov = vcovCL(amobd_second_stage, cluster = dfd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)


## (3) 2WFE-2SLS: Polarization

## In Autocracies
pola_2sls <- ivreg(v2cacamps~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) | v2smgovdom + CT1500*mean_internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year), data = dfa)
nobs(pola_2sls)
pola_2sls_cl <- coeftest(pola_2sls, vcov = vcovCL(pola_2sls, cluster = dfa$country_name))
pola_2sls_cl
nobs(pola_2sls_cl)
summary(pola_2sls, diagnostic = TRUE)

## extract components from ivreg 
# Second Stage 
pola_second_stage <- lm(v2cacamps~ v2smgovdom + first_stage_pred + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) , data = dfa)
pola_second_cl <-  coeftest(pola_second_stage, vcov = vcovCL(pola_second_stage, cluster = dfa[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)


## In Democracies
pold_2sls <- ivreg(v2cacamps~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                   + log(pop)+ v2smgovfilcap + v2x_polyarchy.99PT+ reg_polyarchy + as.factor(country_name)+ as.factor(year) | v2smgovdom + CT1500*mean_internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap + v2x_polyarchy.99PT + reg_polyarchy + as.factor(country_name)+ as.factor(year), data = dfd)
nobs(pold_2sls)
pold_2sls_cl <- coeftest(pold_2sls, vcov = vcovCL(pold_2sls, cluster = dfd$country_name))
pold_2sls_cl
summary(pold_2sls, diagnostic = TRUE)

## extract components from ivreg 
# Second Stage 
pold_second_stage <- lm(v2cacamps~ v2smgovdom + first_stage_pred + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) , data = dfd)
pold_second_cl <-  coeftest(pold_second_stage, vcov = vcovCL(pold_second_stage, cluster = dfd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)


# Create latex table (Table C1: Instrument Variable Approach (Mechanism))
stargazer(first_stage_a,  first_stage_d, first_stage_a,  first_stage_d, first_stage_a,  first_stage_d,
          type = "latex",
          keep=c("CT1500","mean_internet_penetoration", "CT1500*mean_internet_penetoration"),
          covariate.labels=c("Comm.tech. in 1500 CE", "Ave. Internet penetration", "Comm.tech. in 1500 CE*Ave. Internet penetration"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)

stargazer(moba_second_cl, mobd_second_cl, amoba_second_cl, amobd_second_cl, pola_second_cl, pold_second_cl, 
          column.labels   = c("Dem. Mobilization", "Aut. Mobilization","Polarization" ),
          column.separate = c(2, 2, 2),
          model.numbers = TRUE,
          covariate.labels=c("\textbf{Disinformation}","Internet Penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock","Regional democracy levels"),
          omit=c("country_name","year"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


# clear
rm(list=ls())

