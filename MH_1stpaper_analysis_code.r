# Code for first MH paper: 
# Treating malignant hypertension with a low-sodium, low-protein, low-fat diet

# Load Packages
library(dplyr)
library(ggplot2)
library(ggpmisc)
library(table1)
library(lcmm)
library(stringr)
library(lmerTest)
library(survival)
library(ggsurvfit)
library(survminer)
library(readxl)
library(cutpointr)
library(readr)

# Load Dataset, 02/04/2025
mh <- readRDS("Data/mh_manuscript544_20250204.rds")

# New Variables
mh <- mh %>%
  mutate(new_chloride_urine = as.numeric(str_extract(chloride_urine, "\\d+\\.*\\d*")))

mh <- mh %>%
  mutate(week  = ceiling(day/7))

# Keep 1 record per day per patient
mh1 <- mh %>%
  group_by(record_id, blood_date) %>%
  arrange(blood_date, id_instance, redcap_repeat_instance) %>%
  mutate(n = row_number()) %>%
  filter(n == min(n))

# Remove lines missing SBP, DBP and UCl
mh2 <- mh1 %>%
  filter(!(is.na(bp_dia)&(is.na(bp_sys)&is.na(new_chloride_urine))))

################################################################################

# Create new data frame
df <- data.frame(record_id = unique(mh2$record_id))

#  Age at entry, Sex, First record date
new <- mh2 %>%
  group_by(record_id) %>%
  arrange(blood_date) %>%
  filter(!is.na(blood_date)) %>%
  filter(row_number() == min(row_number())) %>%
  select(record_id, age, sex, blood_date, day) %>%
  rename(first.record.date = blood_date, first.record.day = day)
df <- merge(df, new, by = "record_id", all.x = TRUE)

# Sex
df$sex <- ifelse(df$sex == 1, "Male", ifelse(df$sex == 2, "Female", df$sex))

# Start k reg
new <- mh2 %>% 
  group_by(record_id) %>%
  distinct(start_k_reg)
df <- merge(df, new, by = "record_id", all.x = TRUE)

# Entry before/after 1958
df$before1958 <- ifelse(df$start_k_reg < "1958-01-01", "before", "after")

# Last record day
## defined as last record day if no gap
## last record day just before 30+ day gap if gap
## gap defined as no records for 30+ days
### calculate days between records
new <- mh2 %>%
  group_by(record_id) %>%
  filter(!is.na(blood_date)) %>%
  arrange(blood_date) %>%
  filter(day >= 0) %>%
  mutate(break_count = lead(day) - day,
         gap_y = ifelse(break_count > 30, "yes", "no"),
         record.count = row_number())
### dataframe for patients with gap
yes_gap <- new %>%
  group_by(record_id) %>%
  filter(gap_y == "yes") %>%
  filter(row_number() == min(row_number())) %>%
  select(record_id, blood_date, day, gap_y) %>%
  rename(last.record.date = blood_date,
         last.record.day = day,
         last.record.day.gap = gap_y)
### dataframe for patients without gap
no_gap <- new %>%
  group_by(record_id) %>%
  filter(!record_id %in% yes_gap$record_id) %>%
  filter(row_number() == max(row_number())) %>%
  select(record_id, blood_date, day, gap_y) %>%
  rename(last.record.date = blood_date,
         last.record.day = day,
         last.record.day.gap = gap_y)
no_gap$last.record.day.gap <- "no"
### combine yes and no gap dataframes
new <- rbind(yes_gap, no_gap)
df <- merge(df, new, by = "record_id", all.x = TRUE)
rm(yes_gap, no_gap)

# Last record day 2
## defined as last available record day, regardless of gap
new <- mh1 %>%
  group_by(record_id) %>%
  filter(!is.na(blood_date)) %>%
  arrange(blood_date) %>%
  filter(row_number() == max(row_number())) %>%
  select(record_id, blood_date, day) %>%
  rename(last.record.date2 = blood_date, last.record.day2 = day)
df <- merge(df, new, by = "record_id", all.x = TRUE)

# Time in program
## first episode if gap yes
## counting day0/start-k-reg
df$time.in.program <- df$last.record.day + 1

# Time in program
## total length
df$time.in.program.total <- df$last.record.day2 + 1

# Remove records after 30+ day gap
## consider first episode only if 30+ gap
mh3 <- merge(mh2, df[,c("record_id", "last.record.day")],
  by = "record_id", all.x = TRUE)
mh3 <- mh3 %>%
  group_by(record_id) %>%
  filter(day <= last.record.day)

# DOD 
df <- merge(df,
            mh2 %>% ungroup(blood_date) %>%
              select(record_id, death_yr) %>% distinct(),
            by = "record_id", all.x = TRUE)
# Status
## death status, 1 if DOD available, 0 otherwise
df$status <- ifelse(is.na(df$death_yr), 0, 1)
# Last day
## day until death, from first start-k-reg
df$last.day <- ifelse(df$status == 1,
  difftime(df$death_yr, df$start_k_reg, "days"),
  df$last.record.day2)
table(df$last.day < 7)
## dod groups, <=90 vs 90-120 vs > 120
df$dod.status <- ifelse(df$last.day <= 90, "<=90", NA) 
df$dod.status <- ifelse(is.na(df$dod.status) & df$last.day > 120, ">120", df$dod.status)
df$dod.status <- ifelse(is.na(df$dod.status) & df$last.day > 90 & df$last.day <= 120, "(90-120]", df$dod.status)
df$dod.status <- factor(df$dod.status, levels = c("<=90", "(90-120]", ">120"))

# SBP baseline
## average from day -7 to day 1
new <- mh2 %>%
  group_by(record_id) %>%
  arrange(blood_date) %>%
  filter(!is.na(bp_sys)) %>%
  filter(day >= -7 & day <= 1) %>%
  summarise(sbp.baseline = mean(bp_sys, na.rm = TRUE))
df <- merge(df, new, by = "record_id", all.x = TRUE)

# DBP baseline
## average from day -7 to day 1
new <- mh2 %>%
  group_by(record_id) %>%
  arrange(blood_date) %>%
  filter(!is.na(bp_dia)) %>%
  filter(day >= -7 & day <= 1) %>%
  summarise(dbp.baseline = mean(bp_dia, na.rm = TRUE))
df <- merge(df, new, by = "record_id", all.x = TRUE)

# Weight at entry
## average from day -2 to day 1
new <- mh2 %>%
  filter(day >= -2 & day <= 1) %>%
  group_by(record_id) %>%
  arrange(blood_date) %>%
  filter(!is.na(weight_kg)) %>%
  summarise(weight.entry = mean(weight_kg, na.rm = TRUE))
df <- merge(df, new, by = "record_id", all.x = TRUE)

# Height 
new <- mh2 %>%
  group_by(record_id) %>%
  arrange(blood_date) %>%
  filter(!is.na(height_meters)) %>%
  distinct(record_id, height_meters)
df <- merge(df, new, by = "record_id", all.x = TRUE)

# BMI = kg/m^2
df$bmi.entry <- df$weight.entry/(df$height_meters)^2

# UCl at entry
## average from day -7 to day 1
new <- mh2 %>%
  filter(day >= -7 & day <= 1) %>%
  group_by(record_id) %>%
  arrange(blood_date) %>% 
  filter(!is.na(new_chloride_urine)) %>% 
  select(record_id, new_chloride_urine, day, blood_date) %>%
  summarise(ucl.entry = mean(new_chloride_urine, na.rm = TRUE))
df <- merge(df, new, by = "record_id", all.x = TRUE)

# NPN at entry
## average from day -7 to day 1
new <- mh2 %>%
  filter(day >= -7 & day <= 1) %>%
  group_by(record_id) %>%
  arrange(blood_date) %>%
  filter(!is.na(npn_cleaned)) %>%
  select(record_id, npn_cleaned, day, blood_date) %>%
  summarise(npn.entry = mean(npn_cleaned, na.rm = TRUE))
df <- merge(df, new, by = "record_id", all.x = TRUE)

# MH classes
## Class III: retinal hemorrhage only
## Class IV: retinal hemorrhage and papilledema
## Class V: papilledema only

# eye data only
new <- mh2 %>%
  group_by(record_id) %>%
  select(record_id, baseline_eye_date,
        baseline_eye_day, baseline_retina_eval) %>%
  filter(row_number() == min(row_number()))
df <- merge(df, 
            new %>% select(record_id, baseline_eye_date, 
                          baseline_eye_day, baseline_retina_eval),
          by = "record_id", all.x = TRUE)

# MH baseline class
df$baseline.class <-
  ifelse(df$baseline_retina_eval %in% c("H+E+P-", "H+E-P-"), "Class III",
  ifelse(df$baseline_retina_eval %in% c("H-E-P+", "H-E+P+"), "Class V",
         "Class IV"))

# HEP baseline 
df$hem <- ifelse(grepl("H+", df$baseline_retina_eval, fixed = T), "hemorrhage", "no")
df$pap <- ifelse(grepl("P+", df$baseline_retina_eval, fixed = T), "papilledema", "no")
df$exu <- ifelse(grepl("E+", df$baseline_retina_eval, fixed = T), "exudate", "no")
df$hem <- factor(df$hem, levels = c("no", "hemorrhage"))
df$pap <- factor(df$pap, levels = c("no", "papilledema"))
df$exu <- factor(df$exu, levels = c("no", "exudate"))

# Weekly Average
Calc_Weekly_Avg <- function(dat, var, nweek){
  new <- dat[-which(is.na(dat[,var])),]
  new <- new %>% group_by(record_id) %>% 
    filter(week == nweek) %>%
    summarise(var.avg = mean(get(var), na.rm = TRUE))
}

# Weekly average
# SBP
for (i in 1:4){
  new <- Calc_Weekly_Avg(mh3, "bp_sys", nweek = i)
  colnames(new) <- c("record_id", paste0("sbp.w", i))
  df <- merge(df, new, by = "record_id", all.x = TRUE)
}
# DBP
for (i in 1:4){
  new <- Calc_Weekly_Avg(mh3, "bp_dia", nweek = i)
  colnames(new) <- c("record_id", paste0("dbp.w", i))
  df <- merge(df, new, by = "record_id", all.x = TRUE)
}
# Weight
for (i in 1:4){
  new <- Calc_Weekly_Avg(mh3, "weight_kg", nweek = i)
  colnames(new) <- c("record_id", paste0("weight.w", i))
  df <- merge(df, new, by = "record_id", all.x = TRUE)
}
# UCl
for (i in 1:4){
  new <- Calc_Weekly_Avg(mh3, "new_chloride_urine", nweek = i)
  colnames(new) <- c("record_id", paste0("ucl.w", i))
  df <- merge(df, new, by = "record_id", all.x = TRUE)
}
# NPN
for (i in 1:4){
  new <- Calc_Weekly_Avg(mh3, "npn_cleaned", nweek = i)
  colnames(new) <- c("record_id", paste0("npn.w", i))
  df <- merge(df, new, by = "record_id", all.x = TRUE)
}

# Last, Change, Percent change
# SBP
df$sbp.last <- ifelse(is.na(df$sbp.w4), df$sbp.w3, df$sbp.w4)
df$sbp.delta <- df$sbp.last - df$sbp.baseline
df$sbp.baseline.perc.ch <- (df$sbp.baseline - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w1.perc.ch <- (df$sbp.w1 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w2.perc.ch <- (df$sbp.w2 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w3.perc.ch <- (df$sbp.w3 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w4.perc.ch <- (df$sbp.w4 - df$sbp.baseline)/df$sbp.baseline*100
# DBP
df$dbp.last <- ifelse(is.na(df$dbp.w4), df$dbp.w3, df$dbp.w4)
df$dbp.delta <- df$dbp.last - df$dbp.baseline
# Weight
df$weight.perc.ch <- (df$weight.w4 - df$weight.entry)/df$weight.entry*100
# UCl
df$ucl.change <- df$ucl.w4 - df$ucl.entry
df$ucl.perc.ch <- (df$ucl.w4 - df$ucl.entry)/df$ucl.entry*100

# Responder vs Non-responder
## responders defined as those who showed SBP reduction of 5% or more
df$resp <- ifelse(df$sbp.w4.perc.ch < -5, "resp",
            ifelse(df$sbp.w4.perc.ch >= -5, "nonresp", NA))
df$resp1 <- ifelse(df$resp == "resp", 1, 0)
## finding optimal cutpoint 
cp <- cutpointr(data = df[complete.cases(df[, c("ucl.change", "resp1")]),],
  x = ucl.change, class = resp1,
  method = maximize_metric, metric = youden)
summary(cp)  # -143.6 reduction
cp2 <- cutpointr(data = df[complete.cases(df[, c("ucl.perc.ch", "resp1")]),],
  x = ucl.perc.ch, class = resp1,
  method = maximize_metric, metric = youden)
summary(cp2) # 88% reduction
summary(df$ucl.entry*0.12) # using Q3 as the optimal cut-point

# UCl Compliance
## UCl record numbers in 4 weeks
new <- mh3 %>% 
  group_by(record_id) %>%
  filter(week >= 1 & week <= 4) %>%
  filter(!is.na(new_chloride_urine)) %>%
  count() %>%
  rename(ucl.count = n)
df <- merge(df, new, by = "record_id", all.x = TRUE)
df$ucl.count <- ifelse(is.na(df$ucl.count), 0, df$ucl.count)
## UCl records <= 42, the optimal cut-point
new <- mh3 %>%
group_by(record_id) %>% 
  filter(week >= 1 & week <= 4) %>% 
  filter(!is.na(new_chloride_urine)) %>%
  filter(new_chloride_urine <= 42) %>%
  count() %>% 
  rename(ucl.lt42.count = n)
df <- merge(df, new, by = "record_id", all.x = TRUE)
df$ucl.lt42.count <- ifelse(is.na(df$ucl.lt42.count), 0, df$ucl.lt42.count)
df$ucl.lt42.perc <- df$ucl.lt42.count/df$ucl.count*100

# death during 4 weeks
df$death_day <- as.numeric(difftime(df$death_yr, df$start_k_reg, unit = "days"))
df$death.4w <- factor(ifelse(df$death_day <= 28, 1, 0))

# bp medication during 4 weeks
meds_all <- read_xlsx("Data/bp_meds_all.xlsx") 
meds <- meds_all %>% filter(record_id %in% df$record_id)
meds$week <- ceiling((meds$day)/7)

df$meds.4weeks.yn <- ifelse(df$record_id %in% meds$record_id[which(meds$day >= 0 & meds$day <= 28)], "Y", "N")

#################################################################################
# Table 1. Cohort Characteristics

render.NEW <- function (x, ...){
  Q1 <- quantile(x, 0.25, na.rm = T)
  Q3 <- quantile(x, 0.75, na.rm = T)
  MIN <- min(x, na.rm = T)
  MAX <- max(x, na.rm = T)
  with(stats.apply.rounding(stats.default(x, ...), ...), 
       c("", 
         `Median [Q1, Q3]` = sprintf("%s [%s, %s]", MEDIAN, Q1, Q3) ,
         # `Min Max` = sprintf("%s %s", MIN, MAX),
         # `Mean (SD)` = sprintf("%s (%s)", MEAN, SD),
         `N` = sprintf(N)
         )
         )
}

tab1 <- table1(~ 
       age +
       sex +
       before1958 +
       time.in.program +
       time.in.program.total +
       sbp.baseline +
       dbp.baseline +
       weight.entry +
       bmi.entry +
       ucl.entry +
       npn.entry +
       meds.4weeks.yn + 
       death.4w |
       baseline.class, 
       data = df,
       render.continuous = render.NEW)

tab1

#################################################################################
# Table 2. Univariable and Mulitvariable linear regression
# SBP
univariate.lm <- function(predictor, data){
  lm.fit <- lm(sbp.delta ~ get(predictor), data)
  ci <- confint(lm.fit)
  out <- data.frame(
    Beta = round(coef(lm.fit)[2],2),
    CI = paste0("(", round(ci[2,1],2), ", ", round(ci[2,2],2), ")"),
    P = round(summary(lm.fit)$coefficient[2,4],4),
    N = length(lm.fit$residuals)
    )
  row.names(out) <- predictor
  return(out)
}

rbind(
univariate.lm("age", df),
univariate.lm("sex", df),
univariate.lm("sbp.baseline", df),
univariate.lm("npn.entry", df),
univariate.lm("ucl.entry", df),
univariate.lm("ucl.lt42.perc", df %>% filter(ucl.count >= 6)),
univariate.lm("weight.entry", df))

df$baseline.class <- relevel(factor(df$baseline.class), ref = "Class III")
summary(lm(sbp.delta ~ baseline.class, df))

multfit <- lm(sbp.delta ~ sex + baseline.class + sbp.baseline + npn.entry + ucl.lt42.perc, 
  df %>% filter(ucl.count >= 6))
summary(multfit)

##################################################################################
# DBP
univariate.lm <- function(predictor, data){
  lm.fit <- lm(dbp.delta ~ get(predictor), data)
  ci <- confint(lm.fit)
  out <- data.frame(
    Beta = round(coef(lm.fit)[2],2),
    CI = paste0("(", round(ci[2,1],2), ", ", round(ci[2,2],2), ")"),
    P = round(summary(lm.fit)$coefficient[2,4],4),
    N = length(lm.fit$residuals)
    )
  row.names(out) <- predictor
  return(out)
}
rbind(
univariate.lm("age", df),
univariate.lm("sex", df),
univariate.lm("dbp.baseline", df),
univariate.lm("npn.entry", df),
univariate.lm("ucl.entry", df),
univariate.lm("ucl.lt42.perc", df %>% filter(ucl.count >= 6)),
univariate.lm("weight.entry", df))

df$baseline.class <- relevel(factor(df$baseline.class), ref = "Class III")
summary(lm(dbp.delta ~ baseline.class, df))

fit.mult <- lm(dbp.delta ~ sex + dbp.baseline + ucl.lt42.perc, 
  df %>% filter(ucl.count >= 6))
summary(fit.mult)


##################################################################################
# sensitivity analysis
# without patients taking bp meds

# sbp 
multfit <- lm(sbp.delta ~ sex + baseline.class + sbp.baseline + npn.entry + ucl.lt42.perc, 
  df %>% filter(ucl.count >= 6) %>% filter(meds.4weeks.yn == "N"))
summary(multfit)
confint(multfit)
table(complete.cases(df[which(df$meds.4weeks.yn == "N" & df$ucl.count>= 6), 
  c("sbp.delta", "sex", "baseline.class", "sbp.baseline", "npn.entry", "ucl.lt42.perc")]))

# dbp
multfit <- lm(dbp.delta ~ sex +  dbp.baseline + ucl.lt42.perc, 
  df %>% filter(ucl.count >= 6) %>% filter(meds.4weeks.yn == "N"))
summary(multfit)
confint(multfit)
table(complete.cases(df[which(df$meds.4weeks.yn == "N" & df$ucl.count>= 6), 
  c("dbp.delta", "sex", "dbp.baseline",  "ucl.lt42.perc")]))

##################################################################################
## supplementary 
## sbp change ~  weekly ucl levels 
# # SBP Change : weekly average - baseline
sbp.ucl.w1.fit <- lm(sbp.w1 - sbp.baseline ~ ucl.w1, df)
sbp.ucl.w2.fit <- lm(sbp.w2 - sbp.baseline ~ ucl.w2, df)
sbp.ucl.w3.fit <- lm(sbp.w3 - sbp.baseline ~ ucl.w3, df)
sbp.ucl.w4.fit <- lm(sbp.w4 - sbp.baseline ~ ucl.w4, df)

summary(sbp.ucl.w1.fit)
round(confint(sbp.ucl.w1.fit),2)
table(complete.cases(df[,c("sbp.w1", "sbp.baseline", "ucl.w1")]))

summary(sbp.ucl.w2.fit)
round(confint(sbp.ucl.w2.fit),2)
table(complete.cases(df[,c("sbp.w2", "sbp.baseline", "ucl.w2")]))

summary(sbp.ucl.w3.fit)
round(confint(sbp.ucl.w3.fit),2)
table(complete.cases(df[,c("sbp.w3", "sbp.baseline", "ucl.w3")]))

summary(sbp.ucl.w4.fit)
round(confint(sbp.ucl.w4.fit),2)
table(complete.cases(df[,c("sbp.w4", "sbp.baseline", "ucl.w4")]))

#################################################################################
# Figure 3. Weely BP from baseline to Week 4
## 3a. 
df_plot1 <- reshape2::melt(df %>% select(sbp.baseline, sbp.w1, sbp.w2, sbp.w3, sbp.w4,
                                        dbp.baseline, dbp.w1, dbp.w2, dbp.w3, dbp.w4))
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
p1 <- df_plot1_summary %>%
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

## 3b.
df_plot2_sbp <- df[,c("record_id", "baseline.class", "sbp.baseline", "sbp.w1", "sbp.w2", "sbp.w3", "sbp.w4")]
colnames(df_plot2_sbp)[3] <- "sbp.w0"
df_plot2_sbp_melt <- reshape2::melt(df_plot2_sbp) %>% filter(!is.na(value))
table(df_plot2_sbp_melt$variable)

df_plot2_dbp <- df[,c("record_id", "baseline.class", "dbp.baseline", "dbp.w1", "dbp.w2", "dbp.w3", "dbp.w4")]
colnames(df_plot2_dbp)[3] <- "dbp.w0"
df_plot2_dbp_melt <- reshape2::melt(df_plot2_dbp) %>% filter(!is.na(value))
table(df_plot2_dbp_melt$variable)

df_plot2_ucl <- df[,c("record_id", "baseline.class", "ucl.entry", "ucl.w1", "ucl.w2", "ucl.w3", "ucl.w4")]
colnames(df_plot2_ucl)[3] <- "ucl.w0"
df_plot2_ucl_melt <- reshape2::melt(df_plot2_ucl) %>% filter(!is.na(value))
table(df_plot2_ucl_melt$variable)

df_plot2 <- rbind(df_plot2_sbp_melt, 
                  df_plot2_dbp_melt,
                  df_plot2_ucl_melt)
df_plot2$type <- ifelse(grepl("sbp", df_plot2$variable), "Systolic BP", NA)
df_plot2$type <- ifelse(grepl("dbp", df_plot2$variable), "Diastolic BP", df_plot2$type)
df_plot2$type <- ifelse(grepl("ucl", df_plot2$variable), "Urine Chloride", df_plot2$type)

df_plot2$week <- as.numeric(unlist(regmatches(df_plot2$variable, gregexpr("[[:digit:]]+", df_plot2$variable))))
df_plot2_summary <- Rmisc::summarySE(df_plot2, measurevar="value", groupvars=c("type","week", "baseline.class"))
df_plot2_summary$type <- factor(df_plot2_summary$type, levels = c("Systolic BP", "Diastolic BP", "Urine Chloride"))

df_plot2_summary$ci[which(is.na(df_plot2_summary$ci))] <- 0 
p2 <- df_plot2_summary %>% filter(week <= 4) %>%
  filter(type %in% c("Systolic BP", "Diastolic BP")) %>% 
  ggplot(aes(x = week, y = value, color = baseline.class)) +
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

# 3c. 
# UCL trend
p3 <- df_plot2_summary %>% filter(week <= 4) %>%
  filter(type %in% c("Urine Chloride")) %>% 
  ggplot(aes(x = week, y = value, color = baseline.class)) +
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


#################################################################################

# Figure 4. Weely BP from baseline to Week 4
df$ucl.w1.42 <- ifelse(df$ucl.w1 <= 42, 1, 0)
df$ucl.w2.42 <- ifelse(df$ucl.w2 <= 42, 1, 0)
df$ucl.w3.42 <- ifelse(df$ucl.w3 <= 42, 1, 0)
df$ucl.w4.42 <- ifelse(df$ucl.w4 <= 42, 1, 0)

df[,c("ucl.w1.42", "ucl.w2.42", "ucl.w3.42", "ucl.w4.42")][is.na(df[,c("ucl.w1.42", "ucl.w2.42", "ucl.w3.42", "ucl.w4.42")])] <- 0 

df <- df %>% rowwise() %>%
  mutate(ucl.score = sum(ucl.w1.42, ucl.w2.42, ucl.w3.42, ucl.w4.42))

table(df$ucl.score, useNA = "ifany")

df.melt <- reshape2::melt(df[,c("record_id", "ucl.score", "sbp.w1", "sbp.w2", "sbp.w3", "sbp.w4")], id.vars = c("record_id", "ucl.score"))
df.melt$time <- c(rep(1, nrow(df)), rep(2, nrow(df)), rep(3, nrow(df)), rep(4, nrow(df)))
df.melt <- merge(df.melt, df[,c("record_id", "sbp.baseline")], all.x = T)

df.melt0 <- df.melt %>% filter(ucl.score == 0)
df.melt1 <- df.melt %>% filter(ucl.score == 1)
df.melt2 <- df.melt %>% filter(ucl.score == 2)
df.melt3 <- df.melt %>% filter(ucl.score == 3)
df.melt4 <- df.melt %>% filter(ucl.score == 4)

lm.out <- function(model){
  out <- summary(model)$coefficients
  ci <- confint(model)
  l = c(round(ci[-c(1:3),1], 2))
  u = c(round(ci[-c(1:3),2], 2))
  out1 <- data.frame(
    est_ci = paste0(c(round(out[-1,1],2)), " (", l, ", ", u, ")"),
    p = c(format(out[-1,5], digits = 3))
  )
  return(out1)
}

df$ucl.score2 <- ifelse(df$ucl.score %in% c(1,2), 1, 
  ifelse(df$ucl.score %in% c(3,4), "2", df$ucl.score))

addmargins(table(df$ucl.score, df$ucl.score2))

# percent change
# (new - baseline) / baseline *100
df$sbp.baseline.perc.ch <- (df$sbp.baseline - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w1.perc.ch <- (df$sbp.w1 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w2.perc.ch <- (df$sbp.w2 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w3.perc.ch <- (df$sbp.w3 - df$sbp.baseline)/df$sbp.baseline*100
df$sbp.w4.perc.ch <- (df$sbp.w4 - df$sbp.baseline)/df$sbp.baseline*100

df.melt <- reshape2::melt(df[,c("record_id", "ucl.score2", "sbp.baseline.perc.ch", "sbp.w1.perc.ch", "sbp.w2.perc.ch", "sbp.w3.perc.ch", "sbp.w4.perc.ch")],
 id.vars = c("record_id", "ucl.score2"))

df.melt$time <- c(rep(0, nrow(df)), rep(1, nrow(df)), rep(2, nrow(df)), rep(3, nrow(df)), rep(4, nrow(df)))
table(df.melt$variable, df.melt$time)

df.melt0 <- df.melt %>% filter(ucl.score2 == 0)
df.melt1 <- df.melt %>% filter(ucl.score2 == 1)
df.melt2 <- df.melt %>% filter(ucl.score2 == 2)

m0 <- lmer(value ~ time + (1|record_id), df.melt0)
m1 <- lmer(value ~ time + (1|record_id), df.melt1)
m2 <- lmer(value ~ time + (1|record_id), df.melt2)

lm.out(m0)
lm.out(m1)
lm.out(m2)

mytable <- data.frame(rbind(lm.out(m0),lm.out(m1),lm.out(m2)))
mytable$N <- table(df$ucl.score2)
mytable$`Adherence\nIndex` = c("Low", "Moderate", "High")
mytable$Variable = rownames(mytable)
mytable$p <- "<0.001"
mytable1 <- mytable[,c(4,3,5,1,2)]
mytable1$Variable <- rep(c("Time"),3)
colnames(mytable1)[4:5] <- c("Beta (95% CI)", "P")
mytable1

df_plot2_summary <- Rmisc::summarySE(df.melt, measurevar="value", 
                                     groupvars=c("variable","time", "ucl.score2"),
                                     na.rm = T)

df_plot2_summary$grp <- ifelse(df_plot2_summary$time == 0, 1, 2)

df_plot2_summary %>%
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
  annotate(geom = 'table', label = list(mytable1), x = 4.2, y = 0, size = 4.6)

#######################################################################################################
