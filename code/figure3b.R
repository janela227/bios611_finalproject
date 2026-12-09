source("code/utils.R")
ensure_directory("derived_data")
ensure_directory("out")

df <- read_csv("derived_data/mh_clean.csv")

df_plot2_sbp <- df[,c("record_id", "class", "sbp.baseline", "sbp.w1", "sbp.w2", "sbp.w3", "sbp.w4")]
colnames(df_plot2_sbp)[3] <- "sbp.w0"
df_plot2_sbp_melt <- reshape2::melt(df_plot2_sbp) %>% filter(!is.na(value))

df_plot2_dbp <- df[,c("record_id", "class", "dbp.baseline", "dbp.w1", "dbp.w2", "dbp.w3", "dbp.w4")]
colnames(df_plot2_dbp)[3] <- "dbp.w0"
df_plot2_dbp_melt <- reshape2::melt(df_plot2_dbp) %>% filter(!is.na(value))

df_plot2_ucl <- df[,c("record_id", "class", "ucl.baseline", "ucl.w1", "ucl.w2", "ucl.w3", "ucl.w4")]
colnames(df_plot2_ucl)[3] <- "ucl.w0"
df_plot2_ucl_melt <- reshape2::melt(df_plot2_ucl) %>% filter(!is.na(value))

df_plot2 <- rbind(df_plot2_sbp_melt, 
                  df_plot2_dbp_melt,
                  df_plot2_ucl_melt)

df_plot2$type <- ifelse(grepl("sbp", df_plot2$variable), "Systolic BP", NA)
df_plot2$type <- ifelse(grepl("dbp", df_plot2$variable), "Diastolic BP", df_plot2$type)
df_plot2$type <- ifelse(grepl("ucl", df_plot2$variable), "Urine Chloride", df_plot2$type)

df_plot2$week <- as.numeric(unlist(regmatches(df_plot2$variable, gregexpr("[[:digit:]]+", df_plot2$variable))))
df_plot2_summary <- Rmisc::summarySE(df_plot2, measurevar="value", groupvars=c("type","week", "class"))
df_plot2_summary$type <- factor(df_plot2_summary$type, levels = c("Systolic BP", "Diastolic BP", "Urine Chloride"))

df_plot2_summary$ci[which(is.na(df_plot2_summary$ci))] <- 0 

p <- df_plot2_summary %>% filter(week <= 4) %>%
  filter(type %in% c("Systolic BP", "Diastolic BP")) %>% 
  ggplot(aes(x = week, y = value, color = class)) +
  facet_wrap( ~ type, ncol=2, scales = "free_y") +
  geom_errorbar(aes(ymin = value - ci, ymax = value + ci), width = 0.1, size = 1, position = position_dodge(width = 0.2)) + 
  geom_line(size = 1, position = position_dodge(width = 0.2)) + 
  geom_point(size = 1, position = position_dodge(width = 0.2)) + 
  scale_y_continuous(breaks =seq(0, 300, by =10)) + 
  theme_bw() + 
  xlab("") +
  ylab("Weekly BP Average") +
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

ensure_directory("derived_data")
write.csv(df_plot2_summary, "derived_data/plot_data.csv")

ensure_directory("out")
ggsave("out/figure3b.png", p, 
       width = 20, height = 16, dpi = 300, limitsize = FALSE, units = "in")

