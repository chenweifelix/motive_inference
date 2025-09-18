library(tidyverse)
library(lme4)
library(lmerTest)
library(rstatix)
library(emmeans)
library(hausekeep)
library(parameters)

df = read_csv("S3/2-partisan_bias/data/df_inference.csv")

# Quantify the tendency to infer a motive 
func_group_gap = function(df, var, keep_id = F){
     out = 
          df %>%
          group_by(p_id) %>%
          summarize(
          ingroup_sum = sum({{var}}[cond == "ingroup"], na.rm = TRUE),
          outgroup_sum = sum({{var}}[cond == "outgroup"], na.rm = TRUE),
          diff = outgroup_sum - ingroup_sum, # Partisan gap
          sum = ingroup_sum + outgroup_sum # Overall tendency 
          ) %>%
          select(p_id, ingroup_sum, outgroup_sum, diff, sum) 

     colnames(out) = c(
                    "p_id",
                    paste0("in_sum_", deparse(substitute(var))),
                    paste0("out_sum_", deparse(substitute(var))),
                    paste0("party_gap_", deparse(substitute(var))),
                    paste0("ind_sum_", deparse(substitute(var)))
                    )
     if (!keep_id){
           out = out %>% select(-p_id)
           return(out)
     }
     else{
          return(out)
     }
}

# Quantify the tendency to mis-infer motives (ougroup - ingroup)
func_compare = function(x, y) { 
     case_when((x == 0 & y == "yes") ~ 1, 
               (x == 0 & y == "no") ~  0,
               (x == 1 & y == "no") ~ -1,
               (x == 1 & y == "yes") ~ 0
               ) 
}

# Compare between observer and author 
df = 
     df %>% 
     mutate(acc_hedonic = func_compare(hedonic, aut_hedonic), 
            acc_contra_hedonic = func_compare(contra_hedonic, aut_contra_hedonic), 
            acc_reputational = func_compare(reputational, aut_reputational), 
            acc_behavioral = func_compare(behavioral, aut_behavioral)) 

# Compare across partisans of the target 
df_ind = 
     bind_cols(
     func_group_gap(df, hedonic, T),
     func_group_gap(df, contra_hedonic),
     func_group_gap(df, reputational),
     func_group_gap(df, behavioral)
)

# Include ind-level variables
df =  
     df_ind %>% 
     full_join(df, by = "p_id")

# Correlation  
df %>% 
     group_by(p_id) %>%
     summarise(across(everything(), first)) %>% 
     select(contains("party_gap"), contains("ind")) %>% 
     cor_mat() %>%
     cor_mark_significant() 

# Modeling ------
mod_poli_sec = 
     lmer(poli_sec ~ 
          party_gap_hedonic + party_gap_contra_hedonic + party_gap_reputational + party_gap_behavioral +
          ind_sum_hedonic + ind_sum_contra_hedonic + ind_sum_reputational + ind_sum_behavioral +
          (1|c_id), 
          data = df)
summary(mod_poli_sec)
confint(mod_poli_sec) %>% round(2)
standardize_parameters(mod_poli_sec)

# Including cov -------

lmer(poli_sec ~ 
     party_gap_hedonic + party_gap_contra_hedonic + party_gap_reputational + party_gap_behavioral +
     ind_sum_hedonic + ind_sum_contra_hedonic + ind_sum_reputational + ind_sum_behavioral +
     age + gender + party_id + sm_use_poli + 
     (1|c_id), 
     data = df) %>% 
     summaryh
