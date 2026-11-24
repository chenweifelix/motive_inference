library(tidyverse)
library(lme4)
library(emmeans)

df = read_csv("S4/1-intervention_effect/data/df_intervention.csv")
     
df$cond = factor(df$cond, levels = c("outgroup", "ingroup")) 
contrasts(df$cond) = contr.sum(2) / 2 # Effect coding --> facilitates interpretation of the main effect as across-group difference (0.5 vs -0.5) 
df$group = factor(df$group, levels = c("treatment", "control"))
contrasts(df$group) = contr.sum(2) / 2 # Effect coding (0.5 vs -0.5) 

# Modeling ------
## Basic model -----
## Basic model with random intercepts for p_id and c_id
mod_c_hedonic = glmer(contra_hedonic ~ cond * group + (1 | p_id) + (1|c_id),
                       data = df,
                       family = binomial,
                       control = glmerControl(optimizer = "bobyqa"))
write_rds(mod_c_hedonic, "S4/1-intervention_effect/out/mod/mod_c_hedonic.rds")
mod_sum_c_hedonic = summary(mod_c_hedonic)
confint(mod_c_hedonic, method = "Wald") %>% round(2)
mod_sum_c_hedonic$coefficients %>% exp() %>% (function(x) x[,1]) # Extracting the odds ratio 


mod_behav = glmer(behavioral ~ cond * group + (1 | p_id) + (1|c_id),
                  data = df ,
                  family = binomial,
                  control = glmerControl(optimizer = "bobyqa"))
write_rds(mod_behav, "S4/1-intervention_effect/out/mod/mod_behav.rds")
mod_sum_behav = summary(mod_behav)
confint(mod_behav, method = "Wald") %>% round(2)
mod_sum_behav$coefficients %>% exp() %>% (function(x) x[,1]) # Extracting the odds ratio 

# Check other motives 
# Hedonic 
mod_hedonic = glmer(hedonic ~ cond * group + (1 | p_id) + (1|c_id),
                    data = df,
                    family = binomial,
                    control = glmerControl(optimizer = "bobyqa"))
mod_sum_hedonic = summary(mod_hedonic)
mod_sum_hedonic$coefficients %>% exp() %>% (function(x) x[,1]) # Extracting the odds ratio 

# Reputational
mod_reputational = glmer(reputational ~ cond * group + (1 | p_id) + (1|c_id),
                          data = df,
                          family = binomial,
                          control = glmerControl(optimizer = "bobyqa"))
mod_sum_reputational = summary(mod_reputational)
mod_sum_reputational$coefficients %>% exp() %>% (function(x) x[,1]) # Extracting the odds ratio

