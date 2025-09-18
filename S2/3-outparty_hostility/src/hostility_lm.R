# libraries ----
library(tidyverse)
library(rstatix)
library(hausekeep)
library(parameters)
# Descriptive ----- 
df = read_csv("S2/2-partisan_bias/data/df_inference.csv")
df_ind = 
    df %>% 
    filter(cond == "outgroup") %>% 
    select(id, party2, othering:feeling_diff, gender, age, party_id, sm_use_poli) 

psych::alpha(df_ind %>% select(othering:morlization))

func_group_gap = function(df, var, remove_id = T){
     out = 
          df %>%
          group_by(id) %>%
          summarize(
          ingroup_sum = sum({{var}}[cond == "ingroup"], na.rm = TRUE),
          outgroup_sum = sum({{var}}[cond == "outgroup"], na.rm = TRUE),
          diff = outgroup_sum - ingroup_sum, 
          sum = ingroup_sum + outgroup_sum
          ) %>%
          select(id, ingroup_sum, outgroup_sum, diff, sum) 
      col_names = c(
              paste0("in_sum_", deparse(substitute(var))),
              paste0("out_sum_", deparse(substitute(var))),
              paste0("group_gap_", deparse(substitute(var))),
              paste0("group_sum_", deparse(substitute(var)))
              )
    if (remove_id){
        out = out %>% select(-id)
        }
      else {
         col_names = c("id", col_names)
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
     by = "id"
)


df_ind %>% 
  select(contains("group_sum"), willing, poli_sectar, feeling_diff) %>% 
  cor_mat() %>% 
  cor_mark_significant()

df_ind %>% 
  select(contains("group_gap"), willing, poli_sectar, feeling_diff) %>% 
  cor_mat() %>% 
  cor_mark_significant()

df_ind %>% 
  select(contains("group_gap"), contains("group_sum")) %>% 
  cor_mat() %>% 
  cor_mark_significant()

# MODELING -----
mod_poli_sec = lm(poli_sectar ~ 
   group_sum_hedonic + group_sum_contra_hedonic + group_sum_reputational + group_sum_behavioral +
   group_gap_hedonic + group_gap_contra_hedonic + group_gap_reputational + group_gap_behavioral, 
   data = df_ind) 
summaryh(mod_poli_sec)
confint(mod_poli_sec) %>% round(2)
standardize_parameters(mod_poli_sec)

# Including cov ----
lm(poli_sectar ~ 
   group_gap_hedonic + group_gap_contra_hedonic + group_gap_reputational + group_gap_behavioral + 
   group_sum_hedonic + group_sum_contra_hedonic + group_sum_reputational + group_sum_behavioral +
   party_id + age + gender + sm_use_poli, 
   data = df_ind) %>% summaryh
