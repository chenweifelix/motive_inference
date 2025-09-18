library(tidyverse)
library(brms)

fit = read_rds("S4/2-willingness/out/will_med.rds")

post = as_draws_df(fit)

post = post %>%
  mutate(
    ind1 = b_contrahedonic_grouptreatment * b_will_contra_hedonic,
    ind2 = b_behavioral_grouptreatment * b_will_behavioral,
    total_indirect = ind1 + ind2,
    total_effect = total_indirect + b_will_grouptreatment
  )

posterior_summary = post %>%
  select(b_contrahedonic_grouptreatment, b_behavioral_grouptreatment, b_will_contra_hedonic, b_will_behavioral, ind1, ind2, total_indirect, b_will_grouptreatment, total_effect) %>%
  summarise(across(everything(), list(
    mean = ~mean(.),
    lower = ~quantile(., 0.025),
    upper = ~quantile(., 0.975)
  ))) %>%
  pivot_longer(everything(), names_to = "parameter", values_to = "value") %>% 
  separate(parameter, into = c("param", "stat"), sep = "_(?=[^_]+$)") %>%
  pivot_wider(names_from = stat, values_from = value) %>%
  select(param, lower, mean, upper)

posterior_summary
