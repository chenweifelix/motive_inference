library(tidyverse)
library(rstatix)
library(parameters)
library(lme4)
library(lmerTest)

df = read_csv("S4/1-intervention_effect/data/df_intervention.csv")

df_ind = 
    df %>% 
    group_by(p_id) %>% 
    summarize(group = first(group), 
              poli_sec = first(poli_sec)) 

# Treatment main effect
df_ind %>% t_test(poli_sec ~ group, detailed = T)
df_ind %>% cohens_d(poli_sec ~ group)
df_ind %>% group_by(group) %>% 
    summarize(mean_poli_sec = mean(poli_sec, na.rm = TRUE), 
              sd_poli_sec = sd(poli_sec, na.rm = TRUE), 
              n = n())

func_group_gap = function(df, var, remove_id = T){
     out = 
          df %>%
          group_by(p_id) %>%
          summarize(
          ingroup_sum = sum({{var}}[cond == "ingroup"], na.rm = TRUE),
          outgroup_sum = sum({{var}}[cond == "outgroup"], na.rm = TRUE),
          diff = outgroup_sum - ingroup_sum, 
          sum = ingroup_sum + outgroup_sum
          ) %>%
          select(p_id, ingroup_sum, outgroup_sum, diff, sum) 
      col_names = c(
              paste0("in_sum_", deparse(substitute(var))),
              paste0("out_sum_", deparse(substitute(var))),
              paste0("group_gap_", deparse(substitute(var))),
              paste0("group_sum_", deparse(substitute(var)))
              )
    if (remove_id){
        out = out %>% select(-p_id)
        }
      else {
         col_names = c("p_id", col_names)
      }

     colnames(out) = col_names
     return(out)
}

df_ind = 
  df_ind %>% left_join(
  bind_cols(
     func_group_gap(df, hedonic, F),
     func_group_gap(df, contra_hedonic),
     func_group_gap(df, reputational),
     func_group_gap(df, behavioral)
     ), 
     by = "p_id"
)

df_ind %>% 
    select(contains("contra_hedonic"), contains("behavioral")) %>%
    select(contains("group_gap"), contains("group_sum")) %>%  
    cor_mat() %>%
    cor_mark_significant() 

df_ind_include_c = 
    df_ind %>% select(-poli_sec, -group) %>%
    left_join(df, by = "p_id") 

mixed_mod_poli_sec = lmer(poli_sec ~ 
    group + 
    group_sum_contra_hedonic + group_sum_behavioral + 
    group_gap_contra_hedonic + group_gap_behavioral + 
    (1 | c_id),
   data = df_ind_include_c) 
summary(mixed_mod_poli_sec)
confint(mixed_mod_poli_sec) %>% round(2)
standardize_parameters(mixed_mod_poli_sec)

# Note: 
# There's a singulairty issue with the model, specifically related to the random
# effects of comments. 
# And yet we still opted to included it because (1) we wanted the reuslts to 
# generalize to all the comments instead of the ones selected in the study, and
# (2) we believed that each comments should have its own random intercept, (i.e., 
# having their unique effect on the outcome variable). 
# See Judd et al., (2012; JPSP) for more discussion on this issue.

# Including covariates
mod_poli_sec_cov = lmer(poli_sec ~ 
    group + 
    group_gap_contra_hedonic + group_gap_behavioral +
    group_sum_contra_hedonic + group_sum_behavioral + 
    age + gender + party_id + sm_use_poli + 
    (1|c_id),
   data = df_ind_include_c) 
summary(mod_poli_sec_cov)
hausekeep::summaryh(mod_poli_sec_cov)
standardize_parameters(mod_poli_sec_cov)
