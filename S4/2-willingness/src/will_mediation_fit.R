library(tidyverse)
library(brms)

df = read_csv("S4/1-intervention_effect/data/df_intervention.csv")

df$group = factor(df$group, levels = c("control", "treatment"))  # Reference = control
df$cond = factor(df$cond)  
df$p_id = factor(df$p_id)
df$c_id = factor(df$c_id)

# Mediator models: logistic regression
m_contra = bf(contra_hedonic ~ group + cond + (1 |p_id) + (1 |c_id), family = bernoulli())
m_behavioral = bf(behavioral ~ group + cond + (1 |p_id) + (1 |c_id), family = bernoulli())

# Outcome model: continuous willingness
m_will = bf(will ~ group + cond + contra_hedonic + behavioral + (1 |p_id) + (1 |c_id))

# Mediation
fit = brm(
  m_contra + m_behavioral + m_will + set_rescor(FALSE),
  data = df,
  chains = 4,
  cores = 4,
  iter = 4000,
  backend = "cmdstanr", 
  seed = 1234
)

fit %>% write_rds("S4/2-willingness/out/will_med.rds")
