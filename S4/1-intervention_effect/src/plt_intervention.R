library(tidyverse)
source("plot_param.R")
library(ggpubr)

df = read_csv("S4/1-intervention_effect/data/df_intervention.csv")

df_perc_obs = 
    df %>% 
    group_by(group, cond) %>% 
    summarize(inf_hedonic = mean(hedonic, na.rm = T),
              inf_contra_hedonic = mean(contra_hedonic, na.rm = T),
              inf_reputational = mean(reputational, na.rm = T),
              inf_behavioral = mean(behavioral, na.rm = T)) 

df_bar_plt = 
    df_perc_obs %>% 
    pivot_longer(cols = c(3:last_col()), names_to = "motive", values_to = "val") %>% 
    mutate(motive = factor(motive, 
                          levels = c("inf_hedonic", "inf_contra_hedonic", "inf_reputational", "inf_behavioral"), 
                          labels = c("Hedonic", "Contra-hedonic", "Reputational", "Behavioral")
           ), 
           cond = factor(cond, levels = c("ingroup", "outgroup"), labels = c("In-partisan", "Out-partisan")), 
           group = factor(group, levels = c("control", "treatment"), labels = c("Control", "Treatment")))


plt_bar = 
    df_bar_plt %>% 
    filter(motive %in% c("Contra-hedonic", "Behavioral")) %>%
    ggplot(aes(x = group, y = val, fill = cond, group = cond)) +
    geom_bar(stat = "summary", fun = "mean", position = position_dodge(width = bar_space), alpha = .5, width = bar_witdh) + 
    theme_minimal() +
    labs(title = " ",
         x = " ",
         y = " ") +
    geom_text(aes(label = paste0(round(val * 100, 2), "%")), vjust= -1 , position = position_dodge(width = text_location), size = label_text_size) +  
    facet_wrap(~ motive) + 
    theme(axis.text.x = element_text(size = x_axis_size), 
        axis.text.y = element_text(size = y_axis_size), 
        strip.text.x = element_text(size = strp_x_text_size), 
        legend.position = "top", 
        legend.title = element_blank(), 
        legend.text = element_text(size = legend_text_size)) +
    scale_fill_manual(values = custom_colors) + 
    scale_y_continuous(n.breaks = 9, limits = c(0, 1),
                     labels = function(x) (round(x, 4)*100) %>% str_c(., "%"))
plt_bar

ggsave(plt_bar, filename = "S4/1-intervention_effect/fig/plt_bar_percent.jpeg", 
       width = 20, height = 10, dpi = 300)
