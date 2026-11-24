library(tidyverse)
library(lme4)
library(lmerTest)
library(parameters)

df = read_csv("S4/1-intervention_effect/data/df_intervention.csv")

df$cond = factor(df$cond, levels = c("outgroup", "ingroup")) 
contrasts(df$cond) = contr.sum(2) / 2 # Effect coding --> facilitates interpretation of the main effect as across-group difference (0.5 vs -0.5)
df$group = factor(df$group, levels = c("treatment", "control"))
contrasts(df$group) = contr.sum(2) / 2 # Effect coding (0.5 vs -0.5)

mod_will_main = lmer(will ~ cond + group + (1 | p_id) + (1|c_id),
     data = df,
     control = lmerControl(optimizer = "bobyqa")) 

mod_will_main_sum = summary(mod_will_main)
mod_will_main_sum

mod_will_int = lmer(will ~ cond * group + (1 | p_id) + (1|c_id),
     data = df,
     control = lmerControl(optimizer = "bobyqa")) 

mod_will_int_sum = summary(mod_will_int)
confint(mod_will_int) %>% round(2)
mod_will_int_sum
standardize_parameters(mod_will_int)