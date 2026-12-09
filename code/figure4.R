source("code/utils.R")
ensure_directory("derived_data")
ensure_directory("out")

df <- read_csv("derived_data/mh_clean.csv")

df$ucl.w1.42 <- ifelse(df$ucl.w1 <= 42, 1, 0)
df$ucl.w2.42 <- ifelse(df$ucl.w2 <= 42, 1, 0)
df$ucl.w3.42 <- ifelse(df$ucl.w3 <= 42, 1, 0)
df$ucl.w4.42 <- ifelse(df$ucl.w4 <= 42, 1, 0)
df[,c("ucl.w1.42", "ucl.w2.42", "ucl.w3.42", "ucl.w4.42")][is.na(df[,c("ucl.w1.42", "ucl.w2.42", "ucl.w3.42", "ucl.w4.42")])] <- 0 

df <- df %>% rowwise() %>%
  mutate(ucl.score = sum(ucl.w1.42, ucl.w2.42, ucl.w3.42, ucl.w4.42))

df.melt <- reshape2::melt(df[,c("record_id", "ucl.score", "sbp.w1", "sbp.w2", "sbp.w3", "sbp.w4")], id.vars = c("record_id", "ucl.score"))
df.melt$time <- c(rep(1, nrow(df)), rep(2, nrow(df)), rep(3, nrow(df)), rep(4, nrow(df)))
df.melt <- merge(df.melt, df[,c("record_id", "sbp.baseline")], all.x = T)

df.melt0 <- df.melt %>% filter(ucl.score == 0)
df.melt1 <- df.melt %>% filter(ucl.score == 1)
df.melt2 <- df.melt %>% filter(ucl.score == 2)
df.melt3 <- df.melt %>% filter(ucl.score == 3)
df.melt4 <- df.melt %>% filter(ucl.score == 4)

df$ucl.score2 <- ifelse(df$ucl.score %in% c(1,2), 1, 
                        ifelse(df$ucl.score %in% c(3,4), "2", df$ucl.score))

df$sbp.baseline.perc.ch <- (df$sbp.baseline - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w1.perc.ch <- (df$sbp.w1 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w2.perc.ch <- (df$sbp.w2 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w3.perc.ch <- (df$sbp.w3 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w4.perc.ch <- (df$sbp.w4 - df$sbp.baseline)/df$sbp.baseline*100

df.melt <- reshape2::melt(df[,c("record_id", "ucl.score2", "sbp.baseline.perc.ch", "sbp.w1.perc.ch", "sbp.w2.perc.ch", "sbp.w3.perc.ch", "sbp.w4.perc.ch")],
                          id.vars = c("record_id", "ucl.score2"))

df.melt$time <- c(rep(0, nrow(df)), rep(1, nrow(df)), rep(2, nrow(df)), rep(3, nrow(df)), rep(4, nrow(df)))

df.melt0 <- df.melt %>% filter(ucl.score2 == 0)
df.melt1 <- df.melt %>% filter(ucl.score2 == 1)
df.melt2 <- df.melt %>% filter(ucl.score2 == 2)

m0 <- lmer(value ~ time + (1|record_id), df.melt0)
m1 <- lmer(value ~ time + (1|record_id), df.melt1)
m2 <- lmer(value ~ time + (1|record_id), df.melt2)

mytable <- data.frame(rbind(lm.out(m0),lm.out(m1),lm.out(m2)))
mytable$N <- table(df$ucl.score2)
mytable$`Adherence\nIndex` = c("Low", "Moderate", "High")
mytable$Variable = rownames(mytable)
mytable$p <- "<0.001"
mytable1 <- mytable[,c(4,3,5,1,2)]
mytable1$Variable <- rep(c("Time"),3)
colnames(mytable1)[4:5] <- c("Beta (95% CI)", "P")

df_plot2_summary <- Rmisc::summarySE(df.melt, measurevar="value", 
                                     groupvars=c("variable","time", "ucl.score2"),
                                     na.rm = T)

df_plot2_summary$grp <- ifelse(df_plot2_summary$time == 0, 1, 2)

p <- df_plot2_summary %>%
  ggplot(aes(x = time, y = value, color = factor(ucl.score2))) +
  geom_errorbar(aes(ymin = value - ci, ymax = value + ci), width = 0.1, size = 2, position = position_dodge2(width = c(0,0.2,0.2))) + 
  geom_line(size = 2, position = position_dodge(width = 0), alpha = 1) + 
  geom_point(position = position_dodge(width = 0), alpha = 1) + 
  theme_bw() + 
  xlab("Time") +
  ylab("Weekly SBP Percent Change") +
  scale_color_discrete(name = "", label = c("Low", "Moderate", "High")) +
  scale_x_continuous(labels = c("Baseline", "Week1", "Week2", "Week3", "Week4"),
                     expand = c(0,0.2)) + 
  scale_y_continuous(breaks = seq(-25, 0, by= 5), limits = c(-22.8, 0.5),
                     expand = c(0,0)) +
  theme(axis.text=element_text(size=24), 
        axis.title=element_text(size=24,face="bold"),
        legend.position = "top",
        legend.key = element_rect(colour = NA, fill = NA),
        legend.background = element_rect(fill = NA),
        legend.text = element_text(size = 24)
  ) +
  annotate(geom = 'table', label = list(mytable1), x = 4.2, y = 0, size = 13)



ensure_directory("out")
ggsave("out/figure4.png", p, 
       width = 20, height = 16, dpi = 300, limitsize = FALSE, units = "in")



