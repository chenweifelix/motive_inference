library(tidyverse)
library(lme4)
library(lmerTest)
library(emmeans)
library(huxtable)
library(hausekeep)

df = read_csv("S3/2-partisan_bias/data/df_inference.csv")

# Modeling ------
mod_will_cond = lmer(will ~  hedonic + contra_hedonic + reputational + behavioral + cond + (1 | p_id) + (1 | c_id), data = df)
mod_sum_will_cond = summary(mod_will_cond)
confint(mod_will_cond) %>% round(2)
summaryh(mod_will_cond)

mod_will_cond_int = lmer(will ~  cond + contra_hedonic*cond + behavioral*cond + (1 | p_id) + (1 | c_id), data = df)
mod_sum_will_cond_int = summary(mod_will_cond_int)
summaryh(mod_will_cond_int)
emmeans(mod_will_cond_int, 
         specs = pairwise ~ behavioral | cond ,
         adjust = "BH") %>% 
    summary()

mod_will_cond_aut_mot = lmer(will ~  
                            hedonic + contra_hedonic + reputational + behavioral +   
                             aut_hedonic + aut_contra_hedonic + aut_reputational + aut_behavioral + 
                             cond +
                             (1 | p_id) + (1 | c_id),
                             data = df)
mod_sum_will_cond_aut_mot = summary(mod_will_cond_aut_mot)
summaryh(mod_will_cond_aut_mot)


# Including cov ----
lmer(will ~ 
    cond + 
    hedonic + contra_hedonic + reputational + behavioral + 
    aut_hedonic + aut_contra_hedonic + aut_reputational + aut_behavioral + 
    age + gender + party_id + sm_use_poli +    
    (1 | p_id) + (1 | c_id), data = df) %>% 
    summaryh

lmer(will ~ 
    cond + 
    hedonic + contra_hedonic + reputational + behavioral + 
    aut_hedonic + aut_contra_hedonic + aut_reputational + aut_behavioral + 
    age + gender + party_id + sm_use_poli +    
    (1 | p_id) + (1 | c_id), data = df) %>% 
    confint() %>% round(2)
