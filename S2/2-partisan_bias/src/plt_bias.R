# libraries ----
library(tidyverse)
source("plot_param.R")
# Data ----- 
df = read_csv("S2/2-partisan_bias/data/df_inference.csv")

# Wrangle ----
df_percent = 
  df %>% 
  group_by(cond) %>%
  summarize(hedonic = sum(hedonic, na.rm = T), 
            c_hedonic = sum(contra_hedonic, na.rm = T),
            reputational = sum(reputational, na.rm = T), 
            behavioral = sum(behavioral, na.rm = T), 
            n_inference = n())  %>% 
  ungroup %>% 
  mutate(across(c(hedonic:behavioral), \(x) x / n_inference, .names =  "percent_{col}")) 

plt_bar_percent = 
  df_percent %>% 
  select(cond, starts_with("percent")) %>% 
  pivot_longer(cols = starts_with("percent"), names_to = "motive", values_to = "value") %>%
  mutate(
    motive = factor(motive, 
                    levels = c("percent_hedonic", "percent_c_hedonic", "percent_reputational", "percent_behavioral"), 
                    labels = c("Hedonic", "Contra-hedonic", "Reputational", "Behavioral")), 
    cond = factor(cond, levels = c("ingroup", "outgroup"), 
                labels = c("In-partisan", "Out-partisan"))) %>%
  mutate(label = ((value %>% round(4)) * 100) %>% str_c("%")) %>%
  ggplot(aes(x = motive, y = value, fill = cond, label = label)) + 
  geom_bar(stat = "summary", fun = "mean", position = position_dodge(width = bar_space), alpha = .5, width = bar_witdh) + 
  geom_text(vjust= -1 , position = position_dodge(width = text_location), size = label_text_size) +  
  xlab(" ") + ylab("") + 
  scale_y_continuous(n.breaks = 9, limits = c(0, 1),
                     labels = function(x) (round(x, 4)*100) %>% str_c(., "%")) + 
  theme_minimal() + 
  theme(axis.text.x = element_text(size = x_axis_size), 
        axis.text.y = element_text(size = y_axis_size), 
        strip.text.x = element_text(size = strp_x_text_size), 
        legend.position = "top", 
        legend.title = element_blank(), 
        legend.text = element_text(size = legend_text_size)) + 
  scale_fill_manual(values = custom_colors)
plt_bar_percent
plt_bar_percent %>% ggsave(filename = "S2/2-partisan_bias/fig/plt_bar_percent.jpeg", width = plt_width, height = plt_height)
