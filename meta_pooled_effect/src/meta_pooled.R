library(tidyverse)
library(ggpubr)
library(emmeans)
library(lme4)
library(metafor)
library(scales)
library(patchwork)

mod_s1_ch = read_rds("S1/4-partisan_bias/out/mod/ml_logit_c_hedonic.rds") 
mod_s2_ch = read_rds("S2/2-partisan_bias/out/mod/ml_logit_c_hedonic.rds")
mod_s3_ch = read_rds("S3/2-partisan_bias/out/mod/mod_c_hedonic.rds")
mod_s1_behav = read_rds("S1/4-partisan_bias/out/mod/ml_logit_behav.rds")
mod_s2_behav = read_rds("S2/2-partisan_bias/out/mod/ml_logit_behav.rds")
mod_s3_behav = read_rds("S3/2-partisan_bias/out/mod/mod_behav.rds")


# Funcs ----
extract_partisanship = function(mod, study, outcome, term_pattern = "^cond") {
  beta = fixef(mod)
  vc = vcov(mod)
  
  term_name = names(beta) %>% 
    str_subset(term_pattern) %>% 
    .[1]
  
  if (is.na(term_name) || length(term_name) == 0) {
    stop(paste("No fixed-effect term matching", term_pattern, "found in", study, outcome))
  }
  
  tibble(
    study = study,
    outcome = outcome,
    term = term_name,
    b = unname(beta[term_name]),
    se = sqrt(diag(vc)[term_name]),
    ci_low = b - 1.96 * se,
    ci_high = b + 1.96 * se,
    OR = exp(b),
    OR_low = exp(ci_low),
    OR_high = exp(ci_high)
  )
}


pool_one_outcome = function(dat) {
  rma(
    yi = b,
    sei = se,
    data = dat,
    method = "REML"
  )
}

make_pooled_row = function(res, outcome_name) {
  pred_b = predict(res)
  pred_or = predict(res, transf = exp)

  tibble(
    study = "Pooled effect",
    outcome = outcome_name,
    term = "condoutgroup",
    b = pred_b$pred,
    se = pred_b$se,
    ci_low = pred_b$ci.lb,
    ci_high = pred_b$ci.ub,
    OR = pred_or$pred,
    OR_low = pred_or$ci.lb,
    OR_high = pred_or$ci.ub
  )
}

# Meta ----
df_meta = bind_rows(
  extract_partisanship(mod_s1_ch, "Study 1", "Contra-hedonic"),
  extract_partisanship(mod_s2_ch, "Study 2", "Contra-hedonic"),
  extract_partisanship(mod_s3_ch, "Study 3", "Contra-hedonic"),
  extract_partisanship(mod_s1_behav, "Study 1", "Behavioral"),
  extract_partisanship(mod_s2_behav, "Study 2", "Behavioral"),
  extract_partisanship(mod_s3_behav, "Study 3", "Behavioral")
)

df_meta

res_ch = df_meta %>%
  filter(outcome == "Contra-hedonic") %>%
  pool_one_outcome()

res_behav = df_meta %>%
  filter(outcome == "Behavioral") %>%
  pool_one_outcome()

summary(res_ch)
summary(res_behav)

# Plot ----
## Data ----
df_pooled = bind_rows(
  make_pooled_row(res_ch, "Contra-hedonic"),
  make_pooled_row(res_behav, "Behavioral")
)

df_forest = bind_rows(df_meta, df_pooled) %>%
  mutate(
    study = factor(
      study,
      levels = c("Pooled effect", "Study 3", "Study 2", "Study 1")
    ),
    outcome = factor(
      outcome,
      levels = c("Contra-hedonic", "Behavioral")
    ),
    row_type = if_else(study == "Pooled effect", "Pooled", "Study"),
    fill_group = case_when(
      row_type == "Pooled" ~ "Pooled",
      outcome == "Contra-hedonic" ~ "Contra-hedonic",
      outcome == "Behavioral" ~ "Behavioral"
    )
  ) %>% 
  mutate(
    label = str_c(study, " \nOR = ", round(OR, 2), " [", round(OR_low, 2), ", ", round(OR_high, 2), "]")
  ) %>% 
  mutate(
  label = sprintf(
    "%s \nOR = %.2f [%.2f, %.2f]",
    study, OR, OR_low, OR_high
  ))

df_forest %>% write_csv("meta_pooled_effect/fig/pooled_effect_data.csv")

df_forest_ch = df_forest %>% filter(outcome == "Contra-hedonic")
label_map_ch = setNames(df_forest_ch$label, df_forest_ch$study)
df_forest_behav = df_forest %>% filter(outcome == "Behavioral")
label_map_behav = setNames(df_forest_behav$label, df_forest_behav$study)

## Plot param ---- 
base_size = 18
plt_title_size = 20
point_size = 1.5

## Actual plotting ----
plt_ch = 
    df_forest_ch %>% 
    ggplot(aes(x = study, y = OR, ymin = OR_low, ymax = OR_high, color = row_type, shape = row_type)) +
    geom_hline(yintercept = 1, linetype = "dashed", color = "black", linewidth = 0.5) +
    geom_pointrange(linewidth = 1, fatten = 2.8, size = point_size) +
    coord_flip() +
    scale_color_manual(
        values = c(
        "Pooled" = "#E45756",
        "Study" = "#4C78A8"
        ), 
        guide = "none"
    ) +
    scale_shape_manual(values = c("Study" = 16, "Pooled" = 18), guide = "none") +
    scale_x_discrete(labels = label_map_ch) +
    scale_y_log10(n.breaks = 5) + 
    labs(
        x = NULL,
        y = "Odds ratio",
        color = NULL,
        title = "Contra-hedonic motive"
    ) +
    theme_minimal(base_size = base_size) +
    theme(
        legend.position = "top",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.title = element_text(face = "bold", size = plt_title_size, hjust = 0.5),
        axis.text.y = element_text(face = "bold", hjust = .5, size = plt_title_size - 2)
    )

plt_behav = 
    df_forest_behav %>% 
    ggplot(aes(x = study, y = OR, ymin = OR_low, ymax = OR_high, color = row_type, shape = row_type)) +
    geom_hline(yintercept = 1, linetype = "dashed", color = "black", linewidth = 0.5) +
    geom_pointrange(linewidth = 1, fatten = 2.8, size = point_size) +
    coord_flip() +
    scale_color_manual(
        values = c(
        "Pooled" = "#E45756",
        "Study" = "#4C78A8"
        ), 
        guide = "none"
    ) +
    scale_shape_manual(values = c("Study" = 16, "Pooled" = 18), guide = "none") +
    scale_x_discrete(labels = label_map_behav) +
    scale_y_log10(n.breaks = 5) + 
    labs(
        x = NULL,
        y = "Odds ratio",
        color = NULL,
        title = "Behavioral motive"
    ) +
    theme_minimal(base_size = base_size) +
    theme(
        legend.position = "top",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.title = element_text(face = "bold", size = plt_title_size, hjust = 0.5),
        axis.text.y = element_text(face = "bold", hjust = .5, size = plt_title_size - 2)
    )

plt_combine = (plt_ch / plt_behav) + 
  plot_layout(guides = "collect") &
  theme(legend.position = "top") & 
  plot_annotation(
    title = "Pooled effects of partisanship on motive inferences across three studies",
    theme = theme(
        plot.title = element_text(face = "bold", size = plt_title_size + 4, hjust = 0.6)), 
    tag_levels = "A"
    )

plt_combine %>% ggsave(filename = "meta_pooled_effect/fig/plt_forest_pooled_prop.png", width = 16, height = 12)
