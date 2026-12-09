source("code/utils.R")
ensure_directory("derived_data")
ensure_directory("out")

df <- read_csv("derived_data/mh_clean.csv")

df_plot1 <- reshape2::melt(df %>% select(sbp.baseline, sbp.w1, sbp.w2, sbp.w3, sbp.w4,
                                         dbp.baseline, dbp.w1, dbp.w2, dbp.w3, dbp.w4),
                           id.vars = NULL)
df_plot1$type <- ifelse(grepl("sbp", df_plot1$variable), "Systolic", "Diastolic")
df_plot1$type <- factor(df_plot1$type, levels = c("Systolic", "Diastolic"))
df_plot1$week <- c(rep("Baseline",nrow(df)),
                   rep("Week1",nrow(df)), 
                   rep("Week2",nrow(df)),
                   rep("Week3", nrow(df)),
                   rep("Week4", nrow(df)),
                   rep("Baseline",nrow(df)),
                   rep("Week1",nrow(df)), 
                   rep("Week2",nrow(df)),
                   rep("Week3", nrow(df)), 
                   rep("Week4", nrow(df)))
df_plot1_count <- df_plot1 %>%
  filter(!is.na(value)) %>% 
  group_by(week, type) %>% 
  summarise(n = n())
df_plot1$week1 <-  c(rep(0,nrow(df)),
                     rep(1,nrow(df)),
                     rep(2,nrow(df)),
                     rep(3, nrow(df)), 
                     rep(4, nrow(df)),
                     rep(0,nrow(df)),
                     rep(1,nrow(df)),
                     rep(2,nrow(df)), 
                     rep(3, nrow(df)),
                     rep(4, nrow(df)))
df_plot1_summary <- Rmisc::summarySE(df_plot1, 
                                     measurevar="value", 
                                     groupvars=c("type","week1"), na.rm = T)
df_plot1_summary$type <- factor(df_plot1_summary$type, levels = c("Systolic", "Diastolic"))
mycolors <- c("#282828", "gray60")
p <- df_plot1_summary %>%
  ggplot(aes(x = week1, y = value, color = type)) +
  geom_errorbar(aes(ymin = value - ci, ymax = value + ci), width = 0.1, size = 2) + 
  geom_line(size = 2) + 
  geom_point() + 
  theme_bw() + 
  xlab("") +
  ylab("Weekly BP Average") +
  scale_color_manual(name = "",
                     values = mycolors) + 
  scale_x_continuous(labels = c(paste0("Baseline\nN=",df_plot1_summary$N[1]),
                                paste0("Week1\nN=",df_plot1_summary$N[2]),
                                paste0("Week2\nN=",df_plot1_summary$N[3]),
                                paste0("Week3\nN=",df_plot1_summary$N[4]),
                                paste0("Week4\nN=",df_plot1_summary$N[5]))) + 
  scale_y_continuous(breaks = seq(100,250, by= 10), limits = c(100, 222),
                     expand = c(0,0)) +
  theme(axis.title=element_text(size=24,face="bold"),
        legend.position = "top",
        legend.key = element_rect(colour = NA, fill = NA),
        legend.background = element_rect(fill = NA),
        legend.text = element_text(size = 18),
        axis.text.x = element_text(size = 20, vjust = 1, hjust = 1, angle = 45),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size=20)
  )

ensure_directory("out")
ggsave("out/figure3a.png", p, 
       width = 20, height = 16, dpi = 300, limitsize = FALSE, units = "in")
