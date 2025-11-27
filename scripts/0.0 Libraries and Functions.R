
# Load Packages -----------------------------------------------------------

# Some may no longer be needed, but rather than sort out which, all
# are included
library(rethinking)
library(patchwork)
library(openxlsx)
library(metafor)
library(tidyverse)
library(rstan)
library(cmdstanr)
library(brms)
library(bayestestR)
library(janitor)
library(emmeans)


# Load functions ----------------------------------------------------------

hdi_interval = function(x, prob=.95)
{
  temp = HPDI(x, prob=prob)
  names(temp) = c('lb', 'ub')
  temp = c(med = median(x), temp)
  
  return(temp)
}


# Useful Global Variables -------------------------------------------------

figure_expanse = seq(0,30,5)
figure_end_points = c(0, 30)
