# libraries ----
library(tidyverse)
library(lme4)
# Data ----- 
df = read_csv("S1/4-partisan_bias/data/df_inference.csv")

# MODELING -----
# Hedonic
ml_logic_hedonic = glmer(hedonic ~ cond + (1 | id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))

mod_ml_logit_hedonic = summary(ml_logic_hedonic)

# Contra-hedonic 
ml_logit_c_hedonic = glmer(contra_hedonic ~ cond + (1 | id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))

mod_ml_logit_c_hedonic = summary(ml_logit_c_hedonic)
write_rds(ml_logit_c_hedonic, "S1/4-partisan_bias/out/mod/ml_logit_c_hedonic.rds")

# Reputational 
ml_logic_reputational = glmer(reputational ~ cond + (1 | id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))

mod_ml_logic_reputational = summary(ml_logic_reputational)

# Behavioral 
ml_logit_behav = glmer(behavioral ~ cond + (1 | id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
write_rds(ml_logit_behav, "S1/4-partisan_bias/out/mod/ml_logit_behav.rds")
mod_ml_logit_behav =  summary(ml_logit_behav)

# Adjut p 
adj_p_vals = 
  p.adjust(
    c(mod_ml_logit_hedonic$coefficients[2, 4],
      mod_ml_logit_c_hedonic$coefficients[2, 4],
      mod_ml_logic_reputational$coefficients[2, 4], 
      mod_ml_logit_behav$coefficients[2, 4]), 
    method = "holm", n = 4) %>% round(4)

# CI 
hedonic_ci = confint(ml_logic_hedonic, method = "Wald", parm = "condoutgroup") %>% round(2) %>% as.numeric()
c_hedonic_ci = confint(ml_logit_c_hedonic, method = "Wald", parm = "condoutgroup") %>% round(2) %>% as.numeric()
reputational_ci = confint(ml_logic_reputational, method = "Wald", parm = "condoutgroup") %>% round(2) %>% as.numeric()
behav_ci = confint(ml_logit_behav, method = "Wald", parm = "condoutgroup") %>% round(2) %>% as.numeric()

bind_rows(
  mod_ml_logit_hedonic$coefficients %>% as_tibble %>% slice(2) %>% select(1:2) %>% mutate(across(everything(), ~ round(.x, 2)), p_val = adj_p_vals[1], OR = exp(Estimate), ci_low = hedonic_ci[1], ci_high = hedonic_ci[2]) %>% mutate(motive = "Hedonic", .before = 1),
  mod_ml_logit_c_hedonic$coefficients %>% as_tibble %>% slice(2) %>% select(1:2) %>% mutate(across(everything(), ~ round(.x, 2)), p_val = adj_p_vals[2], OR = exp(Estimate), ci_low = c_hedonic_ci[1], ci_high = c_hedonic_ci[2]) %>% mutate(motive = "Contra-hedonic", .before = 1),
  mod_ml_logic_reputational$coefficients %>% as_tibble %>% slice(2) %>% select(1:2) %>% mutate(across(everything(), ~ round(.x, 2)), p_val = adj_p_vals[3], OR = exp(Estimate), ci_low = reputational_ci[1], ci_high = reputational_ci[2]) %>% mutate(motive = "Reputational", .before = 1),
  mod_ml_logit_behav$coefficients %>% as_tibble %>% slice(2) %>% select(1:2) %>% mutate(across(everything(), ~ round(.x, 2)), p_val = adj_p_vals[4], OR = exp(Estimate), ci_low = behav_ci[1], ci_high = behav_ci[2]) %>% mutate(motive = "Behavioral", .before = 1)
)

# Analyses in SI ------
## Covariate ------
## All ----
ml_logic_hedonic_cov_all = glmer(hedonic ~ cond + age + gender + party_id + sm_use_poli + (1|id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logic_hedonic_cov_all = summary(ml_logic_hedonic_cov_all)

ml_logit_c_hedonic_cov_all = glmer(contra_hedonic ~ cond + party_id +  age + gender + sm_use_poli + (1|id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logit_c_hedonic_cov_all = summary(ml_logit_c_hedonic_cov_all)


ml_logic_reputational_cov_all = glmer(reputational ~ cond  + gender + sm_use_poli + party_id + age + (1|id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa")) 
mod_ml_logic_reputational_cov_all = summary(ml_logic_reputational_cov_all) 

ml_logit_behav_cov_all = glmer(behavioral ~ cond + age + gender + party_id + sm_use_poli + (1|id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logit_behav_cov_all =  summary(ml_logit_behav_cov_all) 

adj_p_vals = 
  p.adjust(
    c(mod_ml_logic_hedonic_cov_all$coefficients[2, 4],
      mod_ml_logit_c_hedonic_cov_all$coefficients[2, 4],
      mod_ml_logic_reputational_cov_all$coefficients[2, 4], 
      mod_ml_logit_behav_cov_all$coefficients[2, 4]), 
    method = "holm", n = 4) %>% round(4)

bind_rows(
  mod_ml_logic_hedonic_cov_all$coefficients %>% as_tibble(rownames = "rownames") %>% slice(-1) %>% select(1:3, 5) %>% mutate(motive = "hedonic", .before = 1) %>% mutate(OR = exp(Estimate), across(c(3:5), ~ round(.x, 2)), p = ifelse(rownames == "condoutgroup", adj_p_vals[1], `Pr(>|z|)`)) %>% select(-`Pr(>|z|)`), 
  mod_ml_logit_c_hedonic_cov_all$coefficients %>% as_tibble(rownames = "rownames") %>% slice(-1) %>% select(1:3, 5) %>% mutate(motive = "contra-hedonic", .before =1) %>% mutate(OR = exp(Estimate), across(c(3:5), ~ round(.x, 2)), p = ifelse(rownames == "condoutgroup", adj_p_vals[2], `Pr(>|z|)`)) %>% select(-`Pr(>|z|)`),
  mod_ml_logic_reputational_cov_all$coefficients %>% as_tibble(rownames = "rownames") %>% slice(-1) %>% select(1:3, 5) %>% mutate(motive = "reputational", .before = 1) %>% mutate(OR = exp(Estimate), across(c(3:5), ~ round(.x, 2)), p = ifelse(rownames == "condoutgroup", adj_p_vals[3], `Pr(>|z|)`)) %>% select(-`Pr(>|z|)`),
  mod_ml_logit_behav_cov_all$coefficients %>% as_tibble(rownames = "rownames") %>% slice(-1) %>% select(1:3, 5) %>% mutate(motive = "behavioral", .before = 1) %>% mutate(OR = exp(Estimate), across(c(3:5), ~ round(.x, 2)), p = ifelse(rownames == "condoutgroup", adj_p_vals[4], `Pr(>|z|)`)) %>% select(-`Pr(>|z|)`)
)

## By party 
library(emmeans)
# Hedonic 
ml_logic_hedonic_by_party = glmer(hedonic ~ cond*party2 + (1 | id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logic_hedonic_by_party = summary(ml_logic_hedonic_by_party)

# Contra-hedonic 
ml_logit_c_hedonic_by_party = glmer(contra_hedonic ~ cond*party2 + (1 | id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logit_c_hedonic_by_party = summary(ml_logit_c_hedonic_by_party)

# Reputational
ml_logic_reputational_by_party = glmer(reputational ~ cond*party2 + (1 | id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logic_reputational_by_party = summary(ml_logic_reputational_by_party)

# Behavioral 
ml_logit_behav_by_party = glmer(behavioral ~ cond*party2 + (1 | id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logit_behav_by_party =  summary(ml_logit_behav_by_party)
