library(tidyverse)
library(ggpubr)

# plt param ----
custom_colors = c("#DDA94B", "#1E4174")
bar_space = .94
bar_witdh = .6
text_location = bar_space

x_axis_size = 26
y_axis_size = 17
strp_x_text_size = 28
legend_text_size = 25
label_text_size = 8

x = c(.60, 1.60)
xend = c(1.40, 2.40)

round_to = 2

# Data wrangle ----- 
## S1 ----
s1_df_inf = read_csv("S1/4-partisan_bias/data/df_inference.csv")
s1_df_self = read_csv("S1/3-self_reported_motive/data/df_self_report.csv")
s1_df = 
    bind_rows(
        s1_df_inf %>% select(contra_hedonic, behavioral, cond), 
        s1_df_self %>% select(`contra-hedonic`, behavioral) %>% rename(contra_hedonic = `contra-hedonic`) %>% mutate(cond = "self")
    ) %>% 
    mutate(study = "S1")

## S2 ----
s2_df_inf = read_csv("S2/2-partisan_bias/data/df_inference.csv")
s2_df_self = read_csv("S2/1-self_reported_motive/data/df_self_report.csv")
s2_df = 
    bind_rows(
        s2_df_inf %>% select(contra_hedonic, behavioral, cond), 
        s2_df_self %>% select(contra_hedonic, behavioral) %>% mutate(cond = "self")
    ) %>% 
    mutate(study = "S2")

## S3 ----
s3_df_inf = read_csv("S3/2-partisan_bias/data/df_inference.csv")
s3_df_self = read_csv("S3/1-self_reported_motive/data/df_author_report.csv")
s3_df = 
    bind_rows(
        s3_df_inf %>% select(contra_hedonic, behavioral, cond), 
        s3_df_self %>% select(contra_hedonic, behavioral) %>% mutate(cond = "self")
    ) %>% 
    mutate(study = "S3")

## Combine ----
df_bar_combine =  
    bind_rows(s1_df, s2_df, s3_df) %>% 
    group_by(study, cond) %>%
    summarize(contra_hedonic = mean(contra_hedonic, na.rm = T), 
              behavioral = mean(behavioral, na.rm = T)) %>% 
    ungroup() %>%
    pivot_longer(cols = c(contra_hedonic, behavioral), names_to = "motive", values_to = "value") %>% 
    mutate(motive = factor(motive, levels = c("contra_hedonic", "behavioral"),
                            labels  = c("Contra-hedonic", "Behavioral")))  

## Average across 3 studies ----
df_avg = 
  df_bar_combine %>% 
  group_by(cond, motive) %>%
  summarize(value = mean(value)) %>% 
  ungroup()

df_seg = 
  df_avg %>% 
  filter(cond == "self") %>% 
  mutate(x = x, xend = xend, y = value, yend = value) %>% 
  mutate(label = ((value %>% round(round_to)) * 100) %>% str_c("%"), 
         x_label = (x + xend) / 2, y_label = (y + yend) / 2)

df_plt = 
  df_avg %>% 
  filter(cond != "self") %>% 
  group_by(cond, motive) %>%
  summarize(value = mean(value)) %>% 
  ungroup %>% 
  mutate(label = ((value %>% round(round_to)) * 100) %>% str_c("%"), 
         cond = factor(cond, levels = c("ingroup", "outgroup"), 
                labels = c("In-partisan", "Out-partisan"))) 

plt_avg = 
  df_plt %>% 
  ggplot(aes(x = motive, y = value, fill = cond, label = label)) + 
  geom_bar(stat = "summary", fun = "mean", position = position_dodge(width = bar_space), alpha = .5, width = bar_witdh) +  
  geom_segment(data = df_seg, aes(x = x, xend = xend, y = y, yend = yend), inherit.aes = FALSE, lty = 2, linewidth = 1.5, alpha = .4) +
  geom_text(aes(label = label), vjust = -.5, position = position_dodge(width = text_location), size = label_text_size) + 
  geom_label(data = df_seg, aes(x = x_label, y = y_label, label = label), inherit.aes = FALSE, size = label_text_size, fill = "white", label.size = 0) +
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

plt_avg

plt_avg %>% ggsave(filename = "avg_bar_plot/fig/plt_bar_avg_with_ref.pdf", width = 14, height = 9)

### save this for plot in intervention 
df_seg %>% write_csv("avg_bar_plot/out/df_seg_self.csv")

# By study ----
## S1 ----

s1_df_plt_bar_gp = 
  df_bar_combine %>% 
  filter(study == "S1") 

s1_segments = 
  s1_df_plt_bar_gp %>% 
  filter(cond == "self") %>% 
  mutate(x = x, xend = xend, y = value, yend = value, 
         label = ((value %>% round(round_to)) * 100) %>% str_c("%"),
         x_label = (x + xend) / 2, y_label = (y + yend) / 2)

s1_plt_bar_percent = 
  s1_df_plt_bar_gp %>%  
  filter(cond %in% c("ingroup", "outgroup")) %>% 
  mutate(cond = factor(cond, levels = c("ingroup", "outgroup"), labels = c("In-partisan", "Out-partisan"))) %>%
  mutate(label = ((value %>% round(round_to)) * 100) %>% str_c("%")) %>%
  ggplot(aes(x = motive, y = value, fill = cond, label = label)) + 
  geom_bar(stat = "summary", fun = "mean", position = position_dodge(width = bar_space), alpha = .5, width = bar_witdh) +  
  geom_segment(data = s1_segments, aes(x = x, xend = xend, y = y, yend = yend), inherit.aes = FALSE, lty = 2, linewidth = 1.5, alpha = .4) +
  geom_text(aes(y = value / 2), vjust = 0.5, position = position_dodge(width = text_location), size = label_text_size) + 
  geom_label(data = s1_segments, aes(x = x_label, y = y_label, label = label), inherit.aes = FALSE, size = label_text_size, fill = "white", label.size = 0) +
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

s1_plt_bar_percent

## S2 ----
s2_df_plt_bar_gp = 
  df_bar_combine %>% 
  filter(study == "S2") 

s2_segment = 
  s2_df_plt_bar_gp %>% 
  filter(cond == "self") %>% 
  mutate(x = x, xend = xend, y = value, yend = value, 
         label = ((value %>% round(round_to)) * 100) %>% str_c("%"),
         x_label = (x + xend) / 2, y_label = (y + yend) / 2)

s2_plt_bar_percent =
  s2_df_plt_bar_gp %>% 
  filter(cond %in% c("ingroup", "outgroup")) %>%
  mutate(cond = factor(cond, levels = c("ingroup", "outgroup"), labels = c("In-partisan", "Out-partisan")))%>% 
  mutate(label = ((value %>% round(round_to)) * 100) %>% str_c("%")) %>%
  ggplot(aes(x = motive, y = value, fill = cond, label = label)) + 
  geom_text(aes(y = value / 2), vjust = 0.5, position = position_dodge(width = text_location), size = label_text_size) + 
  geom_bar(stat = "summary", fun = "mean", position = position_dodge(width = bar_space), alpha = .5, width = bar_witdh) + 
  geom_segment(data = s2_segment, aes(x = x, xend = xend, y = y, yend = yend), inherit.aes = FALSE, lty = 2, linewidth = 1.5, alpha = .4) +
  geom_label(data = s2_segment, aes(x = x_label, y = y_label, label = label), inherit.aes = FALSE, size = label_text_size, fill = "white", label.size = 0) +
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

s2_plt_bar_percent

## S3 ----
s3_df_plt_bar_gp = 
  df_bar_combine %>% 
  filter(study == "S3") 

s3_segment = 
  s3_df_plt_bar_gp %>% 
  filter(cond == "self") %>% 
  mutate(x = x, xend = xend, y = value, yend = value, 
         label = ((value %>% round(round_to)) * 100) %>% str_c("%"),
         x_label = (x + xend) / 2, y_label = (y + yend) / 2)

s3_plt_bar_percent = 
    s3_df_plt_bar_gp %>% 
    mutate(cond = factor(cond, levels = c("ingroup", "outgroup"), labels = c("In-partisan", "Out-partisan"))) %>% 
    mutate(label = ((value %>% round(round_to)) * 100) %>% str_c("%")) %>%
    filter(cond %in% c("In-partisan", "Out-partisan")) %>%
    ggplot(aes(x = motive, y = value, fill = cond, group = cond, label = label)) +
    geom_bar(stat = "summary", fun = "mean", position = position_dodge(width = bar_space), alpha = .5, width = bar_witdh) + 
    geom_text(aes(y = value / 2), vjust = 0.5, position = position_dodge(width = text_location), size = label_text_size) + 
    geom_segment(data = s3_segment, aes(x = x, xend = xend, y = y, yend = yend), inherit.aes = FALSE, lty = 2, linewidth = 1.5, alpha = .4) +
    geom_label(data = s3_segment, aes(x = x_label, y = y_label, label = label), inherit.aes = FALSE, size = label_text_size, fill = "white", label.size = 0) +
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
                     labels = function(x) (round(x, 4)*100) %>% str_c(., "%"))
    
s3_plt_bar_percent

plt_bar_combine = ggarrange(s1_plt_bar_percent, s2_plt_bar_percent, s3_plt_bar_percent, ncol = 1, common.legend = T)
plt_bar_combine %>% ggsave(filename = "avg_bar_plot/fig/plt_bar_combine_group_with_ref.pdf", width = 18, height = 12)
