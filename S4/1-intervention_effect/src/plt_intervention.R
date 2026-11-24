library(tidyverse)
library(lme4)
library(emmeans)
library(ggpubr)
 
bar_space = .8; text_location = bar_space
bar_witdh = .6


x_axis_size = 28
y_axis_size = 20
strp_x_text_size = 30
legend_text_size = 25
label_text_size = 9

x = c(.60, 1.60)
xend = c(1.40, 2.40)

round_to = 2

mod_s4_ch = read_rds("S4/1-intervention_effect/out/mod/mod_c_hedonic.rds") 
mod_s4_behav = read_rds("S4/1-intervention_effect/out/mod/mod_behav.rds")

# These are the average prevalences taken from prior studies 
df_segments = tribble(
  ~motive,          ~x,   ~xend, ~y,  ~yend,
  "Behavioral",     .60, 2.40, .74, .74,
  "Contra-hedonic", .60, 2.40, .14, .14
) %>%
  mutate(
    motive = factor(motive, levels = c("Contra-hedonic", "Behavioral")),
    x_label = (x + xend) / 2,          # midpoint x
    y_label = (y + yend) / 2,          # midpoint y (same as y here)
    label = c("74%", "14%")            # custom line labels
  )

# Average effect taking into account of random intercpets 
avg_fitted_prob_s4 = function(fit) {
  dat = model.frame(fit)

  p = predict(
    fit,
    newdata = dat,
    type = "response",
    re.form = NULL
  )

  dat$p = p

  out = dat %>%
    group_by(cond, group) %>%
    summarise(prob = mean(p), .groups = "drop") %>%
    arrange(cond, group)

  # Return a named numeric vector for bootMer()
  prob = out$prob
  names(prob) = paste(out$cond, out$group, sep = "_")

  prob
}

get_avg_prob_and_boot_CI_s4 = function(fit) {
  boot_out = bootMer(
    fit,
    FUN = avg_fitted_prob_s4,
    nsim = 1000,
    type = "parametric",
    use.u = TRUE, 
    parallel = "multicore",
    ncpus = max(1, parallel::detectCores() - 4)
  )

  point = boot_out$t0
  se = apply(boot_out$t, 2, sd, na.rm = TRUE)

  tibble(
    cond = names(point),
    estimate = as.numeric(point),
    conf.low = as.numeric(point - 1.96 * se),
    conf.high = as.numeric(point + 1.96 * se),
    boot.mean = colMeans(boot_out$t, na.rm = TRUE),
    boot.median = apply(boot_out$t, 2, median, na.rm = TRUE)
  )
}


# s4_prob_ch = get_avg_prob_and_boot_CI_s4(mod_s4_ch) %>% mutate(study = "Study 4", motive = "Contra-hedonic") # Take some time to run; comment out if you have already saved the output
# write_rds(s4_prob_ch, "S4/1-intervention_effect/out/s4_prob_ch.rds") 
s4_prob_ch = read_rds("S4/1-intervention_effect/out/s4_prob_ch.rds")
# s4_prob_behav = get_avg_prob_and_boot_CI_s4(mod_s4_behav) %>% mutate(study = "Study 4", motive = "Behavioral") # Take some time to run; comment out if you have already saved the output
# write_rds(s4_prob_behav, "S4/1-intervention_effect/out/s4_prob_behav.rds")
s4_prob_behav = read_rds("S4/1-intervention_effect/out/s4_prob_behav.rds")

df_combined_s4 = 
  bind_rows(
    s4_prob_ch, s4_prob_behav
  ) %>% 
  mutate(
    exp_group = ifelse(grepl("control", cond), "Control", "Intervention"),
    parti_group = ifelse(grepl("ingroup", cond), "In-partisan", "Out-partisan"),
    motive = factor(motive, levels = c("Contra-hedonic", "Behavioral"))
  ) 

# Fitted data point (for distribution) ---- 
get_fitted_points_s4 = function(fit, motive_label) {
  dat = model.frame(fit)

  dat$p_hat = predict(
    fit,
    newdata = dat,
    type = "response",
    re.form = NULL
  )

  dat %>%
    mutate(
      motive = motive_label,
      cond_cell = paste(cond, group, sep = "_"),
      exp_group = ifelse(grepl("control", cond_cell), "Control", "Intervention"),
      parti_group = ifelse(grepl("ingroup", cond_cell), "In-partisan", "Out-partisan"),
      motive = factor(motive, levels = c("Contra-hedonic", "Behavioral"))
    )
}

df_fitted_s4 =
  bind_rows(
    get_fitted_points_s4(mod_s4_ch, "Contra-hedonic"),
    get_fitted_points_s4(mod_s4_behav, "Behavioral")
  )

custom_colors = c("#a6a3a3", "#302525") 
plt_bar_s4_point_overlaid = 
  df_combined_s4 %>% 
  ggplot(aes(x = parti_group, y = estimate, fill = exp_group, group = exp_group)) +
  geom_bar(stat = "summary", fun = "mean",
           position = position_dodge(width = bar_space),
           alpha = .8, width = bar_witdh) + 
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                position = position_dodge(width = bar_space),
                width = 0.2, linewidth = 1.2, alpha = 1, 
                linetype = "solid") +
  geom_point(
    data = df_fitted_s4,
    aes(x = parti_group, y = p_hat, color = exp_group, group = exp_group),
    inherit.aes = FALSE,
    position = position_jitterdodge(dodge.width = bar_space, jitter.width = 0.08),
    alpha = 0.3,
    size = 1.2) +
  labs(title = " ", x = " ", y = " ") +
  geom_label(
    aes(y = estimate, label = paste0(round(estimate * 100, round_to), "%")),
    position = position_dodge(width = bar_space),
    size = label_text_size,
    fill = "#ffffff72",
    color = "black",
    label.size = 0,
    label.padding = unit(0.12, "lines"),
    vjust = 0.5) +
  facet_wrap(~ motive, ncol = 2) + 
  # dashed reference lines
  geom_segment(data = df_segments,
               aes(x = x, xend = xend, y = y, yend = yend),
               inherit.aes = FALSE,
               lty = 2, linewidth = 1.5, alpha = .4) +
  # labels in middle of lines
  geom_label(data = df_segments,
             aes(x = x_label, y = y_label, label = label),
             inherit.aes = FALSE,
             size = label_text_size,
             fill = "white", label.size = 0) + 
  theme_minimal() +
  theme(axis.text.x = element_text(size = x_axis_size), 
        axis.text.y = element_text(size = y_axis_size), 
        strip.text.x = element_text(size = strp_x_text_size), 
        legend.position = "top", 
        legend.title = element_blank(), 
        legend.text = element_text(size = legend_text_size)) +
  scale_fill_manual(values = custom_colors) + 
  scale_color_manual(values = custom_colors) +
  scale_y_continuous(n.breaks = 9, limits = c(0, 1),
                     labels = function(x) (round(x, round_to + 2) * 100) %>% str_c(., "%"))
plt_bar_s4_point_overlaid
ggsave(plt_bar_s4_point_overlaid, filename = "S4/1-intervention_effect/fig/plt_bar_percent.jpeg", width = 20, height = 10, dpi = 300)
writexl::write_xlsx(
  list(
    "model_estimates" = df_combined_s4,
    "model_predictions" = df_fitted_s4, 
    "reference_lines" = df_segments
  ), 
  path = "S4/1-intervention_effect/fig/fig_source_data.xlsx")
