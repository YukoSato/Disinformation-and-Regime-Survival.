#------------------------------------------------------------------------------#
# Purpose: Replication for Disinformation and Regime Survival (discriptive statistics)
# Author: Yuko Sato 
# Date last edited: April 18, 2024
#------------------------------------------------------------------------------#

## Figure 1: Correlation between Disinformation and the Level of Electoral Democracy
## Table A1: Descriptive Statistics
## Table A2: List of the Autocratization and Democratization Episodes Included in the Models

library(tidyverse)
library(ggplot2)
library(here)
library(dplyr)
library(modelr)
library(ggrepel)
library(psych)
library(xtable)

# load pre-processed data
load("data/disinfo_v13.Rda")


## Descriptive Statistics ##
## Correlation between Disinformation and Polyarchy
## Disinformation domestic
m1 <- lm(v2x_polyarchy ~ v2smgovdom, data = df_disinfo)
df21<- df_disinfo%>%
  add_residuals(m1)

a<-quantile(df_disinfo$v2smgovdom, probs = c(.01, .99), na.rm = TRUE)  
b<-quantile(df21$resid, probs = c(.01, .99), na.rm = TRUE)  

df21<- df_disinfo%>%
  add_residuals(m1)%>%
  mutate(epi = case_when(aut_ep == 1 & v2x_regime  > 1 ~ 1,
                         dem_ep == 1 & v2x_regime < 2~ 2,
                         T ~ 0))%>% 
  mutate(label = case_when(aut_ep == 1 & v2x_regime  > 1 & resid > b[2] ~ 1,
                           dem_ep == 1 & v2x_regime < 2 & resid < b[1] ~ 2,
                           v2smgovdom > a[2] ~3,
                           v2smgovdom < a[1] ~3,
                           T ~ 0))%>%
  mutate(labels = ifelse(label != 0, paste0(country_name," ", year), NA))%>% 
  group_by(country_name, label)%>%
  mutate(labels = ifelse(year !=max(year), NA, labels))%>% 
  mutate(epi = factor(epi)) %>% 
  ungroup()%>% 
  select(country_name, year, v2x_regime, v2smgovdom, v2x_polyarchy, epi, label, labels, resid)


dom21 <- ggplot(df21,  aes(x = v2smgovdom, y = v2x_polyarchy, shape = epi, color = epi,
                           label = labels, fill = epi)) +
  geom_point(aes(colour = epi), alpha = 0.8) +
  scale_shape_manual("", values = c(21, 22, 23), labels = c("No Change", "Democratization", "Autocratization")) +
  scale_color_manual("", values = c("#8ba1a1", "#504b65","#78130D"),  labels = c("No Change", "Democratization", "Autocratization")) +
  scale_fill_manual("", values = c("#8ba1a1", "#504b65", "#78130D"), labels = c("No Change", "Democratization", "Autocratization")) +
  geom_text_repel(show.legend = FALSE, size = 4, box.padding = 2, min.segment.length = 0, max.overlaps = Inf) + 
  scale_x_continuous("Government Disinfomation Domestic", breaks = seq(-3.5,3.5, by =.5),  limits = c(-3.5,3.5)) +
  scale_y_continuous("Electoral Democracy Index", breaks = seq(0,1, by = .25),  limits = c(0, 1))+
  theme_bw() +
  theme(panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "white"),
        panel.grid.major.y = element_line(colour = "#E8E8E8", size = 0.2),
        panel.grid.major.x = element_line(colour = "#E8E8E8", size = 0.2),
        plot.background = element_blank(),
        legend.position="bottom",
        axis.line = element_line(colour = "black")) + 
  geom_smooth(data = df21, mapping = aes(x = v2smgovdom, y = v2x_polyarchy, group=1), 
              method = 'gam')
dom21

ggsave(filename = here("figs/des_dom.pdf"),
       dpi = "retina",
       width = 10,
       height = 8)


# Table A1: descriptive statistics ----
df_disinfo$log_percp <- log(df_disinfo$percp) 
df_disinfo$log_pop <- log(df_disinfo$pop) 

vars1 <- c("aut_ep_onset", "dem_ep_onset","v2cacamps","v2cademmob", "v2caautmob", "v2smgovdom", "internet_penetoration", "v2xed_ed_inpt", "gdpgrowth", "log_percp",
           "log_pop", "v2smgovfilcap",  "v2x_polyarchy.99PT", "reg_polyarchy")

# Disaggregate the sample: Democracy vs. Autocracy
df1_suba <- df_disinfo %>% filter(v2x_regime < 2)
df1_subd <- df_disinfo %>% filter(v2x_regime > 1)

dsc <- df1_suba %>% 
  filter(if_all(c(v2smgovdom, internet_penetoration, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, reg_polyarchy), ~ !is.na(.x))) %>%
  select(all_of(vars1))%>%
  describe(fast=T) %>%
  tibble::rownames_to_column("indicator") %>%
  select(indicator,
         obs = n,
         max, min, mean, sd) 

print.xtable(xtable(dsc, digits=2), include.rownames = F)

dsc <- df1_subd %>% 
  filter(if_all(c(v2smgovdom, internet_penetoration, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, reg_polyarchy), ~ !is.na(.x))) %>%
  select(all_of(vars1))%>%
  describe(fast=T) %>%
  tibble::rownames_to_column("indicator") %>%
  select(indicator,
         obs = n,
         max, min, mean, sd) 

print.xtable(xtable(dsc, digits=2), include.rownames = F)


## Table A2 (all episodes excluding uncensored cases) ----
eps_aut <- df_disinfo %>%
  filter(aut_ep ==1 & aut_ep_prch==1 & aut_ep_start_year > 1999) %>%
  filter(if_all(c(v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration), ~ !is.na(.x))) %>%
  select(Country = country_name, Start=aut_ep_start_year, End=aut_ep_end_year, Outcome=aut_ep_outcome) %>%
  unique() %>%
  mutate(Outcome = case_when(Outcome == 1 ~ "Democratic breakdown",
                             Outcome == 2 ~ "Preempted democrtic breakdown",
                             Outcome == 3 ~ "Diminished democracy",
                             Outcome == 4 ~ "Averted regression",
                             Outcome == 5 ~ "Regressed autocracy",
                             Outcome == 6 ~ "Ongoing episodes")) %>%
  arrange(Start, Country) %>%
  ungroup() %>%
  mutate(n = row_number())

eps_dem <- df_disinfo %>%
  filter(dem_ep ==1 & dem_ep_prch==1  & dem_ep_start_year > 1999) %>%
  filter(if_all(c(v2smgovdom, v2xed_ed_inpt, gdpgrowth, percp, v2x_polyarchy.99PT, 
                  pop, v2smgovfilcap, internet_penetoration), ~ !is.na(.x))) %>%
  select(Country = country_name, Start =dem_ep_start_year, End=dem_ep_end_year, Outcome=dem_ep_outcome) %>%
  unique() %>%
  mutate(Outcome = case_when(Outcome == 1 ~ "Democratic transition",
                             Outcome == 2 ~ "Preempted democratic transition",
                             Outcome == 3 ~ "Stabilized electoral autocracy",
                             Outcome == 4 ~ "Reverted liberalization",
                             Outcome == 5 ~ "Deepened democracy",
                             Outcome == 6 ~ "Ongoing episodes")) %>%
  ##arrange(Country, Start) %>%
  arrange(Start, Country) %>%
  ungroup() %>%
  mutate(n = row_number())

eps <- eps_dem  %>%
  full_join(eps_aut, "n") %>%
  select(-n) %>%
  xtable(digits=0) 

eps

# clean up workspace
rm(list = ls())

