source("code/utils.R")
ensure_directory("derived_data")
ensure_directory("out")

df_plot2_summary <- read_csv("derived_data/plot_data.csv")

p <- df_plot2_summary %>% filter(week <= 4) %>%
  filter(type %in% c("Urine Chloride")) %>% 
  ggplot(aes(x = week, y = value, color = class)) +
  facet_wrap( ~ type, ncol=2, scales = "free_y") +
  geom_errorbar(aes(ymin = value - ci, ymax = value + ci), width = 0.1, size = 1, position = position_dodge(width = 0.2)) + 
  geom_line(size = 1, position = position_dodge(width = 0.2)) + 
  geom_point(size = 1, position = position_dodge(width = 0.2)) + 
  scale_y_continuous(breaks =seq(0, 350, by =25)) + 
  theme_bw() + 
  xlab("") +
  ylab("Weekly UCl Average") +
  scale_color_discrete(name = "") + 
  scale_x_continuous(labels = c("Baseline", "Week1", "Week2", "Week3", "Week4")) + 
  theme(axis.title=element_text(size=24,face="bold"),
        legend.position = "top",
        legend.key = element_rect(colour = NA, fill = NA),
        legend.background = element_rect(fill = NA),
        legend.text = element_text(size = 18),
        axis.text.x = element_text(size = 20, angle = 45, vjust = 1, hjust=1),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size=20)
  )   

ensure_directory("out")
ggsave("out/figure3c.png", p, 
       width = 20, height = 16, dpi = 300, limitsize = FALSE, units = "in")


