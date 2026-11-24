library(tidyverse)
library(brms)

fit = read_rds("S4/2-willingness/out/will_med.rds")

post = as_draws_df(fit)

posterior_summary = post %>%
  select(b_contrahedonic_grouptreatment, b_behavioral_grouptreatment, b_will_contra_hedonic, b_will_behavioral) %>%
  summarise(across(everything(), list(
    mean = ~mean(.),
    lower = ~quantile(., 0.025),
    upper = ~quantile(., 0.975)
  ))) %>%
  pivot_longer(everything(), names_to = "parameter", values_to = "value") %>% 
  separate(parameter, into = c("param", "stat"), sep = "_(?=[^_]+$)") %>%
  pivot_wider(names_from = stat, values_from = value) %>%
  select(param, lower, mean, upper)

# Compute indirect effects (G-computation) -----

# Use the observations included in the fitted model
d0 = fit$data # Control 
d1 = fit$data # Treatment

# Counterfactual treatment assignments
d0$group = factor("control", levels = levels(fit$data$group))
d1$group = factor("treatment", levels = levels(fit$data$group))

# Posterior draws
post = as_draws_df(fit)

# Predicted mediator probabilities under control and treatment
# re_formula = NULL retains fitted participant/comment random effects

p_contra_0 = posterior_epred(
  fit, newdata = d0,
  resp = "contrahedonic",
  re_formula = NULL
)

p_contra_1 = posterior_epred(
  fit, newdata = d1,
  resp = "contrahedonic",
  re_formula = NULL
)

p_behav_0 = posterior_epred(
  fit, newdata = d0,
  resp = "behavioral",
  re_formula = NULL
)

p_behav_1 = posterior_epred(
  fit, newdata = d1,
  resp = "behavioral",
  re_formula = NULL
)

# Average probability changes, computed for every posterior draw
delta_contra = rowMeans(p_contra_1 - p_contra_0)
delta_behav = rowMeans(p_behav_1 - p_behav_0)

# Indirect effects in willingness-score units
ind1 = delta_contra * post$b_will_contra_hedonic
ind2 = delta_behav * post$b_will_behavioral

total_indirect = ind1 + ind2

# Additive decomposition for Gaussian outcome specification
direct = post$b_will_grouptreatment
total_effect = direct + total_indirect

# Posterior summaries
effects = list(
  contra_hedonic_ind = ind1,
  behavioral_ind = ind2,
  total_indirect = total_indirect,
  direct = direct,
  total_effect = total_effect
)

ind_effects = t(sapply(effects, function(x) {
  c(
    mean = mean(x),
    lower = unname(quantile(x, .025)),
    upper = unname(quantile(x, .975))
  )
}))

posterior_summary = 
  posterior_summary %>% bind_rows(
  tibble(
    param = rownames(ind_effects),
    lower = ind_effects[, "lower"],
    mean = ind_effects[, "mean"],
    upper = ind_effects[, "upper"]
  ))

write_csv(posterior_summary, "S4/2-willingness/out/posterior_summary.csv")
