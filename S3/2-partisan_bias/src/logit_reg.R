library(tidyverse)
library(lme4)
library(emmeans)

df = read_csv("S3/2-partisan_bias/data/df_inference.csv")
df = df %>% mutate(c_id = factor(c_id)) %>%
  droplevels()
# Modeling ------
## Basic model -----
## Basic model with random intercepts for p_id and c_id
mod_hedonic = glmer(hedonic ~ cond + (1 | p_id) + (1 | c_id),
                    data = df,
                    family = binomial,
                    control = glmerControl(optimizer = "bobyqa"))
mod_sum_hedonic = summary(mod_hedonic)

mod_c_hedonic = glmer(contra_hedonic ~ cond + (1 | p_id) + (1 | c_id),
                       data = df,
                       family = binomial,
                       control = glmerControl(optimizer = "bobyqa"))
write_rds(mod_c_hedonic, "S3/2-partisan_bias/out/mod/mod_c_hedonic.rds")
mod_sum_c_hedonic = summary(mod_c_hedonic)

mod_repu = glmer(reputational ~ cond + (1 | p_id) + (1 | c_id),
                data = df,
                family = binomial,
                control = glmerControl(optimizer = "bobyqa"))
mod_sum_repu = summary(mod_repu)

mod_behav = glmer(behavioral ~ cond + (1 | p_id) + (1 | c_id),
                  data = df,
                  family = binomial,
                  control = glmerControl(optimizer = "bobyqa"))
write_rds(mod_behav, "S3/2-partisan_bias/out/mod/mod_behav.rds")
mod_sum_behav = summary(mod_behav)


# Adjut p 
adj_p_vals = 
  p.adjust(
    c(mod_sum_hedonic$coefficients[2, 4],
      mod_sum_c_hedonic$coefficients[2, 4],
      mod_sum_repu$coefficients[2, 4], 
      mod_sum_behav$coefficients[2, 4]), 
    method = "holm", n = 4) %>% round(4)
adj_p_vals

# CI 
hedonic_ci = confint(mod_hedonic, method = "Wald", parm = "condoutgroup") %>% round(2) %>% as.numeric()
c_hedonic_ci = confint(mod_c_hedonic, method = "Wald", parm = "condoutgroup") %>% round(2) %>% as.numeric()
reputational_ci = confint(mod_repu, method = "Wald", parm = "condoutgroup") %>% round(2) %>% as.numeric()
behav_ci = confint(mod_behav, method = "Wald", parm = "condoutgroup") %>% round(2) %>% as.numeric()

bind_rows(
  mod_sum_hedonic$coefficients %>% as_tibble %>% slice(2) %>% select(1:2) %>% mutate(across(everything(), ~ round(.x, 2)), p_val = adj_p_vals[1], OR = exp(Estimate), ci_low = hedonic_ci[1], ci_high = hedonic_ci[2]) %>% mutate(motive = "Hedonic", .before = 1),
  mod_sum_c_hedonic$coefficients %>% as_tibble %>% slice(2) %>% select(1:2) %>% mutate(across(everything(), ~ round(.x, 2)), p_val = adj_p_vals[2], OR = exp(Estimate), ci_low = c_hedonic_ci[1], ci_high = c_hedonic_ci[2]) %>% mutate(motive = "Contra-hedonic", .before = 1),
  mod_sum_repu$coefficients %>% as_tibble %>% slice(2) %>% select(1:2) %>% mutate(across(everything(), ~ round(.x, 2)), p_val = adj_p_vals[3], OR = exp(Estimate), ci_low = reputational_ci[1], ci_high = reputational_ci[2]) %>% mutate(motive = "Reputational", .before = 1),
  mod_sum_behav$coefficients %>% as_tibble %>% slice(2) %>% select(1:2) %>% mutate(across(everything(), ~ round(.x, 2)), p_val = adj_p_vals[4], OR = exp(Estimate), ci_low = behav_ci[1], ci_high = behav_ci[2]) %>% mutate(motive = "Behavioral", .before = 1)
)

# Including cov 
# Modeling ------
## All covs -----
glmer(hedonic ~ 
      cond + aut_hedonic +
      party_id + age + gender + sm_use_poli + 
      (1 | p_id) + (1 | c_id),
      data = df,
      family = binomial,
      control = glmerControl(optimizer = "bobyqa")) %>% 
  summary -> mod_ml_logic_hedonic_cov_all
glmer(contra_hedonic ~ 
      cond + age + sm_use_poli + 
      party_id + gender + aut_contra_hedonic + 
       (1 | p_id) + (1 | c_id),
      data = df,
      family = binomial,
      control = glmerControl(optimizer = "bobyqa")) %>% 
  summary -> mod_ml_logit_c_hedonic_cov_all

glmer(reputational ~ 
      party_id + age + gender + sm_use_poli + 
      aut_reputational + cond + 
      (1 | p_id) + (1 | c_id),
      data = df,
      family = binomial,
      control = glmerControl(optimizer = "bobyqa")) %>%
  summary -> mod_ml_logic_reputational_cov_all

glmer(behavioral ~ 
      gender + age + sm_use_poli +
      aut_behavioral + 
      party_id + cond + 
      (1 | p_id) + (1 | c_id),
      data = df,
      family = binomial,
      control = glmerControl(optimizer = "bobyqa")) %>% 
  summary -> mod_ml_logit_behav_cov_all

adj_p_vals = 
  p.adjust(
    c(mod_ml_logic_hedonic_cov_all$coefficients[2, 4],
      mod_ml_logit_c_hedonic_cov_all$coefficients[2, 4],
      mod_ml_logic_reputational_cov_all$coefficients[2, 4], 
      mod_ml_logit_behav_cov_all$coefficients[2, 4]), 
    method = "holm", n = 4) %>% round(4)

process_df = function(df, p_pos = 1){
  df %>% 
    mutate(OR = exp(Estimate), 
           across(c(3:5), ~ round(.x, 2)), 
           p = ifelse(rownames == "condoutgroup", adj_p_vals[p_pos], `Pr(>|z|)`)) %>%
    select(-`Pr(>|z|)`) %>% 
    relocate(p, .before = OR) %>% 
    mutate(order = case_when(rownames == "condoutgroup" ~ 1, 
                             str_starts(rownames, "aut_") ~ 2, 
                             rownames == "age" ~ 3, 
                             rownames == "gender" ~ 4, 
                             rownames == "party_id" ~ 5,
                             rownames == "sm_use_poli" ~ 6)) %>% 
    arrange(order) %>%
    select(-order) 
}

bind_rows(
  mod_ml_logic_hedonic_cov_all$coefficients %>% as_tibble(rownames = "rownames") %>% slice(-1) %>% select(1:3, 5) %>% mutate(motive = "hedonic", .before = 1) %>% process_df(p_pos = 1),
  mod_ml_logit_c_hedonic_cov_all$coefficients %>% as_tibble(rownames = "rownames") %>% slice(-1) %>% select(1:3, 5) %>% mutate(motive = "contra-hedonic", .before =1) %>% process_df(p_pos = 2),
  mod_ml_logic_reputational_cov_all$coefficients %>% as_tibble(rownames = "rownames") %>% slice(-1) %>% select(1:3, 5) %>% mutate(motive = "reputational", .before = 1) %>% process_df(p_pos = 3),
  mod_ml_logit_behav_cov_all$coefficients %>% as_tibble(rownames = "rownames") %>% slice(-1) %>% select(1:3, 5) %>% mutate(motive = "behavioral", .before = 1) %>% process_df(p_pos = 4)
) %>% 
  print(n = Inf) 

# By party -------
library(emmeans)
df$cond = factor(df$cond, 
                          levels = c("ingroup", "outgroup"))
# Hedonic -----
ml_logit_hedonic_by_party = glmer(hedonic ~ cond*p_party + (1 | p_id) + (1 | c_id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logit_hedonic_by_party = summary(ml_logit_hedonic_by_party)
sim_eff_hedonic = emmeans(ml_logit_hedonic_by_party, pairwise ~ cond | p_party)
contrast(sim_eff_hedonic, "revpairwise", adjust = "BH")
exp(-1.156) %>% round(2)
exp(0.301) %>% round(2)
# Contra-hedonic -----
ml_logit_c_hedonic_by_party = glmer(contra_hedonic ~ cond*p_party + (1 | p_id) + (1 | c_id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logit_c_hedonic_by_party = summary(ml_logit_c_hedonic_by_party)
sim_eff_c_hedonic = emmeans(ml_logit_c_hedonic_by_party, pairwise ~ cond | p_party) 
contrast_hedoinc = contrast(sim_eff_c_hedonic, "revpairwise", adjust = "BH")
contrast_hedoinc
exp(1.1960) %>% round(2)
exp(0.0278) %>% round(2)
# Reputational -----
ml_logit_repu_by_party = glmer(reputational ~ cond*p_party + (1 | p_id) + (1 | c_id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logit_repu_by_party = summary(ml_logit_repu_by_party)
sim_eff_reputational = emmeans(ml_logit_repu_by_party, pairwise ~ cond | p_party)
contrast(sim_eff_reputational, "revpairwise", adjust = "BH")
exp(1.1731) %>% round(2)
exp(-0.0597) %>% round(2)

# Behavioral -----
ml_logit_behav_by_party = glmer(behavioral ~ cond*p_party + (1 | p_id) + (1 | c_id), 
                data = df, 
                family = binomial, 
                control = glmerControl(optimizer = "bobyqa"))
mod_ml_logit_behav_by_party =  summary(ml_logit_behav_by_party)
sim_eff_behav = emmeans(ml_logit_behav_by_party, pairwise ~ cond | p_party)
contrast(sim_eff_behav, "revpairwise", adjust = "BH")
exp(-0.988) %>% round(2)
exp(-0.151) %>% round(2)
