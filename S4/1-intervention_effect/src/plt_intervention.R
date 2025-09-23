library(tidyverse)
library(ggpubr)

# plt param ----

custom_colors = c("#DDA94B", "#1E4174")
bar_space = .7
bar_witdh = .6
text_location = bar_space

x_axis_size = 26
y_axis_size = 17
strp_x_text_size = 28
legend_text_size = 25
label_text_size = 8

plt_width = 16
plt_height = 8

# Data 
df = read_csv("S4/1-intervention_effect/data/df_intervention.csv")

df_perc_obs = 
    df %>% 
    group_by(group, cond) %>% 
    summarize(inf_hedonic = mean(hedonic, na.rm = T),
              inf_contra_hedonic = mean(contra_hedonic, na.rm = T),
              inf_reputational = mean(reputational, na.rm = T),
              inf_behavioral = mean(behavioral, na.rm = T)) 

df_seg = 
    read_csv("avg_bar_plot/out/df_seg_self.csv") %>% 
    mutate(x = .6, xend = 2.4, x_label = 1.5, 
           motive = factor(motive, 
                  levels = c("Contra-hedonic", "Behavioral"))) 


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
  geom_bar(stat = "summary", fun = "mean",position = position_dodge(width = bar_space),alpha = .5, width = bar_witdh) + 
  geom_text(aes(label = paste0(round(val * 100, 2), "%")), vjust = -1, position = position_dodge(width = text_location), size = label_text_size) +  
  facet_wrap(~ motive) + 
  geom_segment(data = df_seg, aes(x = x, xend = xend, y = y, yend = yend), inherit.aes = FALSE, lty = 2, linewidth = 1.5, alpha = .4) +
  geom_label(data = df_seg, aes(x = x_label, y = y_label, label = label), inherit.aes = FALSE, size = label_text_size, fill = "white", label.size = 0) +
  theme_minimal() +
  labs(title = " ", x = " ", y = " ") +
  theme(axis.text.x = element_text(size = x_axis_size), 
        axis.text.y = element_text(size = y_axis_size), 
        strip.text.x = element_text(size = strp_x_text_size), 
        legend.position = "top", 
        legend.title = element_blank(), 
        legend.text = element_text(size = legend_text_size)) +
  scale_fill_manual(values = custom_colors) + 
  scale_y_continuous(n.breaks = 9, limits = c(0, 1),
                     labels = function(x) (round(x, 4) * 100) %>% str_c(., "%"))
plt_bar
ggsave(plt_bar, filename = "S4/1-intervention_effect/fig/plt_bar_percent.jpeg", 
       width = 20, height = 10, dpi = 300)
