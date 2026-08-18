#------------------------------------------------------------------------------#
# Purpose: Replication for Disinformation and Regime Survival (main analysis)
# Author: Yuko Sato 
# Date last edited: April 18, 2024
#------------------------------------------------------------------------------#

## Table 1: The Effect of Disinformation on Democratization and Autocratization 
## Figure 2: Predicted Probabilities (Democratization and Autocratization)
## Table B1: Comparison of Marginal Effects of Disinformation Variable on Regime Transformation using Probit and Linear Probability Models with FE
## Table 2: Instrument Variable Approach 

library(tidyverse)
library(ggplot2)
library(brglm)
library(here)
library(sandwich)
library(lmtest)
library(dplyr)
library(stargazer)
library(ivreg)
library(margins)
library(data.table)

# load pre-processed data
load("data/disinfo_v13.Rda")

# Disaggregate the sample: Democracy vs. Autocracy
df1_suba <- df_disinfo %>% filter(v2x_regime < 2)
df1_subd <- df_disinfo %>% filter(v2x_regime > 1)

## 1. Democratization Episode Onset in Autocracy
## (1) Probit: Regional FE + Year trend 
dem1pa <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                       + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_suba, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
dem1pa_cl <-  coeftest(dem1pa, vcov = vcovCL(dem1pa, cluster = df1_suba[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
dem1pa_cl
logLik(dem1pa_cl)
nobs(dem1pa_cl)

## Predicted Probabilities (Left-side of Figure 2)
# recode some variables
df1_suba_plot <- df1_suba %>% 
  mutate(region_factor = as.factor(e_regionpol),
         region_factor = relevel(region_factor, ref=1),
         year_sq = year_2000^2)

df1_suba_plot  <- as.data.frame(df1_suba_plot)

fit1 <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom  + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                       + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + region_factor + year_2000 + year_sq,
                       data = df1_suba_plot, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)


dem_onset <-  sjPlot::plot_model(fit1, type = "eff",
                                 ci.lvl=0.95,
                                 terms = c("v2smgovdom"),
                                 vcov.fun = "vcovCL", 
                                 vcov.type = "HC0",
                                 vcov.args = "cluster = df1_suba_plot$COWcode",
                                 alpha = 0.3)  +
  ylab("Pr(Demoocratization Onset)") + xlab("Disinformation") + theme_bw() +
  theme(text = element_text(size = 20),
        axis.text.x = element_text(size = 15)) +
  scale_y_continuous(limits = c(0,.25), breaks = seq(0,.25,.05))+
  scale_x_continuous(limits = c(-3.5,3.5), breaks = seq(-3.5,3.5,.5)) + ggtitle("") +
  geom_rug(data = df1_suba_plot, aes(x = v2smgovdom, y = 0), alpha = .25, position = "jitter", sides = "b")

dem_onset

ggsave(filename = here("figs/pp_dema.pdf"),
       dpi = "retina",
       width = 9,
       height = 6)

## (2) Probit: Country and Year FEs 

## Exclude the countries without multiple observations
dfa_fe <-df1_suba %>%
  filter(if_all(c(dem_ep_onset, v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration, reg_polyarchy), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  filter(n()>1)%>%
  ungroup()


dem1pa_fe <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                       + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy  + as.factor(country_name) 
                       + as.factor(year), 
                       data = dfa_fe, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
dem1pa_fe_cl <-  coeftest(dem1pa_fe, vcov = vcovCL(dem1pa_fe, cluster = dfa_fe[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
dem1pa_fe_cl
logLik(dem1pa_fe_cl)
nobs(dem1pa_fe_cl)
uniqueN(dfa_fe, by = c("country_name")) ##88

## (3) 2WFE-OLS: Democratization
dem_ols <- lm(dem_ep_onset~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)+ reg_polyarchy
              + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(country_name)+ as.factor(year), data = dfa_fe)
#Clustered SEs
dem_ols_cl <-  coeftest(dem_ols, vcov = vcovCL(dem_ols, cluster = dfa_fe[, "country_name"]),
                        type = "HC1", fix = T, cadjust = T)
dem_ols_cl
nobs(dem_ols_cl)
summary(dem_ols)

## Effect Size
# v2smgovdom  -0.0391211  0.0177522

## Comparing AME (Table A3 Models 2&3)
## Exclude the countries without variation in DV
dfa_fe2 <-df1_suba %>%
  filter(if_all(c(dem_ep_onset, v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration, reg_polyarchy), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  mutate(ave_dem_ep = mean(dem_ep_onset))%>%
  filter(ave_dem_ep!=0 & n()>1)%>%
  ungroup()

dem_ols2 <- lm(dem_ep_onset~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)+ reg_polyarchy
              + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(country_name)+ as.factor(year), data = dfa_fe2)
#Clustered SEs
dem_ols_cl2 <-  coeftest(dem_ols2, vcov = vcovCL(dem_ols2, cluster = dfa_fe2[, "country_name"]),
                        type = "HC1", fix = T, cadjust = T)
dem_ols_cl2
nobs(dem_ols_cl2)
uniqueN(dfa_fe2, by = c("country_name")) ##32

## Effect Size
# v2smgovdom -0.1189030  0.0417443

dem1pa_fe2 <- brglm::brglm(as.factor(dem_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                          + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy  + as.factor(country_name) 
                          + as.factor(year), 
                          data = dfa_fe2, family = binomial(link = "probit"),
                          method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                          pl=T)
#Clustered SEs
dem1pa_fe_cl2 <-  coeftest(dem1pa_fe2, vcov = vcovCL(dem1pa_fe2, cluster = dfa_fe2[, "country_name"]),
                          type = "HC1", fix = T, cadjust = T)
dem1pa_fe_cl2
logLik(dem1pa_fe_cl2)
nobs(dem1pa_fe_cl2)

##Coefficient
## v2smgovdom -0.7345363   0.1260997

## Calculate AME
m <- margins(dem1pa_fe2)
summary(m)
## v2smgovdom AME -0.1231 0.0458

## 2. Autocratization Episode Onset 
## Democracy
## (1) Probit: Regional FE + Year trend 
aut1pd <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                       + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + as.factor(e_regionpol) 
                       + year_2000 + I(year_2000^2), 
                       data = df1_subd, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
aut1pd_cl <-  coeftest(aut1pd, vcov = vcovCL(aut1pd, cluster = df1_subd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
aut1pd_cl
logLik(aut1pd_cl)
nobs(aut1pd_cl)

## Predicted probabilities (Right-side of Figure 2)
# recode some variables
df1_subd_plot <- df1_subd %>% 
  mutate(region_factor = as.factor(e_regionpol),
         region_factor = relevel(region_factor, ref=1),
         year_sq = year_2000^2)

df1_subd_plot  <- as.data.frame(df1_subd_plot)

fit2 <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)   
                     + log(pop)  + v2smgovfilcap + v2x_polyarchy.99PT + region_factor + year_2000 + year_sq,
                     data = df1_subd_plot, family = binomial(link = "probit"),
                     method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                     pl=T)

aut_onset <-  sjPlot::plot_model(fit2, type = "eff",
                                 ci.lvl=0.95,
                                 terms = c("v2smgovdom"),
                                 vcov.fun = "vcovCL", 
                                 vcov.type = "HC0",
                                 vcov.args = "cluster = df1_subd_plot$country_name",
                                 alpha = 0.3)  +
  ylab("Pr(Autocratization Onset)") + xlab("Disinformation") + theme_bw()  +
  theme(text = element_text(size = 20),
        axis.text.x = element_text(size = 15)) +
  scale_y_continuous(limits = c(0,.25), breaks = seq(0,.25,.05))+
  scale_x_continuous(limits = c(-3.5,3.5), breaks = seq(-3.5,3.5,.5)) + ggtitle("") +
  geom_rug(data = df1_subd_plot, aes(x = v2smgovdom, y = 0), alpha = .25, position = "jitter", sides = "b")

aut_onset

ggsave(filename = here("figs/pp_autd.pdf"),
       dpi = "retina",
       width = 9,
       height = 6)


##  (2) Probit: Country and Year FEs 
## Exclude countries without multiple observations
dfd_fe <-df1_subd %>%
  filter(if_all(c(aut_ep_onset, v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration, reg_polyarchy), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  filter(n()>1)%>%
  ungroup()

aut1pd_fe <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                       + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy  + as.factor(country_name) 
                       + as.factor(year) , 
                       data = dfd_fe, family = binomial(link = "probit"),
                       method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                       pl=T)
#Clustered SEs
aut1pd_fe_cl <-  coeftest(aut1pd_fe, vcov = vcovCL(aut1pd_fe, cluster = dfd_fe[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
aut1pd_fe_cl
logLik(aut1pd_fe_cl)
nobs(aut1pd_fe_cl)
uniqueN(dfd_fe, by = c("country_name")) ##92

## (3) 2WFE-OLS: Autocratization
aut_ols <- lm(aut_ep_onset~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) + reg_polyarchy
              + log(pop)+ v2smgovfilcap + v2x_polyarchy.99PT + as.factor(country_name)+ as.factor(year), data = dfd_fe)
#Clustered SEs
aut_ols_cl <-  coeftest(aut_ols, vcov = vcovCL(aut_ols, cluster = dfd_fe[, "country_name"]),
                        type = "HC1", fix = T, cadjust = T)
aut_ols_cl
nobs(aut_ols_cl)
summary(aut_ols)

## Comparing AME (Table A3 Models 5&6)
## Excluding countries with no variations in DV
dfd_fe2 <-df1_subd %>%
  filter(if_all(c(aut_ep_onset, v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration, reg_polyarchy), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  mutate(ave_aut_ep = mean(aut_ep_onset))%>%
  filter(ave_aut_ep!=0 & n()>1)%>%
  ungroup()

aut_ols2 <- lm(aut_ep_onset~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) + reg_polyarchy
              + log(pop)+ v2smgovfilcap + v2x_polyarchy.99PT + as.factor(country_name)+ as.factor(year), data = dfd_fe2)
#Clustered SEs
aut_ols_cl2 <-  coeftest(aut_ols2, vcov = vcovCL(aut_ols2, cluster = dfd_fe2[, "country_name"]),
                        type = "HC1", fix = T, cadjust = T)
aut_ols_cl2
nobs(aut_ols_cl2)
uniqueN(dfd_fe2, by = c("country_name")) ##34

##Effect size
#v2smgovdom  0.1832102  0.0695172 

aut1pd_fe2 <- brglm::brglm(as.factor(aut_ep_onset) ~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                          + log(pop)  + v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy  + as.factor(country_name) 
                          + as.factor(year) , 
                          data = dfd_fe2, family = binomial(link = "probit"),
                          method = "brglm.fit", control.brglm = brglm.control(br.maxit = 1000, br.trace = T),
                          pl=T)
#Clustered SEs
aut1pd_fe_cl2 <-  coeftest(aut1pd_fe2, vcov = vcovCL(aut1pd_fe2, cluster = dfd_fe2[, "country_name"]),
                          type = "HC1", fix = T, cadjust = T)
aut1pd_fe_cl2
logLik(aut1pd_fe_cl2)
nobs(aut1pd_fe_cl2)

## Calculate AME
m <- margins(aut1pd_fe2)
summary(m)
## v2smgovdom AME 0.1617 0.0444 

# export table (Table 1: The Effect of Disinformation on Democratization and Autocratization)
stargazer(dem1pa_cl, dem1pa_fe_cl, dem_ols_cl, aut1pd_cl, aut1pd_fe_cl, aut_ols_cl,
          column.labels   = c("Dem. Onset", "Aut. Onset"),
          column.separate = c(2, 2),
          covariate.labels=c("\textbf{Disinformation}","Internet Penetration", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock","$t$","$t^2$","Regional democracy levels"),
          omit=c("country_name","e_regionpol", "year"),
          model.numbers = TRUE,
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)


## 2. Sensitivity test: IVs 
## (1) 2WFE-2SLS: Democratization
dem_2sls <- ivreg(dem_ep_onset~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                  + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) | 
                    v2smgovdom +CT1500*mean_internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                  + log(pop)+ v2smgovfilcap + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year), data = dfa_fe)
dem_2sls_cl <-  coeftest(dem_2sls, vcov = vcovCL(dem_2sls, cluster = dfa_fe[, "country_name"]),
                         type = "HC1", fix = T, cadjust = T)
dem_2sls_cl
nobs(dem_2sls_cl)
summary(dem_2sls, diagnostic = TRUE) ## F-statistics

## extract components from ivreg stage 1
# First Stage
dfa <- df1_suba %>%
  filter(if_all(c(dem_ep_onset, v2smgovdom, CT1500, mean_internet_penetoration, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  filter(n()>1)%>%
  ungroup()
uniqueN(dfa, by = c("country_name")) ##54

first_stage_dem <- lm(internet_penetoration ~ CT1500*mean_internet_penetoration + v2smgovdom + v2xed_ed_inpt + gdpgrowth + log(percp) 
                  + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year), data = dfa)
dfa$first_stage_pred <- predict(first_stage_dem, newdata = dfa)

# Second Stage
second_stage_dem <- lm(dem_ep_onset~ v2smgovdom + first_stage_pred + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) , data = dfa)
second_cl_dem <-  coeftest(second_stage_dem, vcov = vcovCL(second_stage_dem, cluster = dfa[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
summary(second_stage_dem)

## (2) 2WFE-2SLS: Autocratization
aut_2sls <- ivreg(aut_ep_onset~ v2smgovdom + internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp) 
                  + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) | 
                    v2smgovdom +CT1500*mean_internet_penetoration + v2xed_ed_inpt + gdpgrowth + log(percp)  
                  + log(pop)+ v2smgovfilcap   + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year), data = dfd_fe)
aut_2sls_cl <-  coeftest(aut_2sls, vcov = vcovCL(aut_2sls, cluster = dfd_fe[, "country_name"]),
                         type = "HC1", fix = T, cadjust = T)
aut_2sls_cl
nobs(aut_2sls_cl)
summary(aut_2sls, diagnostic = TRUE)

## extract components from ivreg stage 1
# First Stage 
dfd <- df1_subd %>%
  filter(if_all(c(aut_ep_onset, v2smgovdom, CT1500, mean_internet_penetoration, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration), ~ !is.na(.x))) %>%
  group_by(country_name)%>%
  filter(n()>1)%>%
  ungroup()
uniqueN(dfd, by = c("country_name")) ##66

first_stage_aut <- lm(internet_penetoration ~ CT1500*mean_internet_penetoration + v2smgovdom + v2xed_ed_inpt + gdpgrowth + log(percp) 
                  + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year), data = dfd)
dfd$first_stage_pred <- predict(first_stage_aut, newdata = dfd)

# Second Stage
second_stage_aut <- lm(aut_ep_onset~ v2smgovdom + first_stage_pred + v2xed_ed_inpt + gdpgrowth + log(percp) 
                   + log(pop)+ v2smgovfilcap  + v2x_polyarchy.99PT + reg_polyarchy+ as.factor(country_name)+ as.factor(year) , data = dfd)
second_cl_aut <-  coeftest(second_stage_aut, vcov = vcovCL(second_stage_aut, cluster = dfd[, "country_name"]),
                       type = "HC1", fix = T, cadjust = T)
summary(second_stage_aut)

# Create latex table (Table 2: Instrument Variable Approach)
stargazer(first_stage_dem,  first_stage_aut,
          type = "latex",
          keep=c("CT1500","mean_internet_penetoration", "CT1500*mean_internet_penetoration"),
          covariate.labels=c("Comm.tech. in 1500 CE", "Ave. Internet penetration", "Comm.tech. in 1500 CE*Ave. Internet penetration"),
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)

stargazer(second_cl_dem,  second_cl_aut,
          type = "latex",
          covariate.labels=c("\textbf{Disinformation}","Internet Penetration (Predicted)", " Indoctrination potential"," GDP growth",
                             "GDP per capita (log)","Population (log)", "Internet filtering capacity",
                             "Democratic stock","Regional democracy levels"),
          omit=c("country_name","year"),
          model.numbers = TRUE,
          digits = 3,
          digits.extra = 0,
          column.sep.width = "4pt",
          no.space = TRUE)

# clear
rm(list=ls())
