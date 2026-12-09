source("code/utils.R")
ensure_directory("derived_data")
ensure_directory("out")

mh0 <- mh <- read_csv("source_data/deidentified_mh.csv")
ucl0 <- ucl <- read_csv("source_data/ucl_mh.csv") 

ucl <- ucl %>% filter(!is.na(chloride_urine)) %>%
  group_by(record_id, day) %>%
  filter(chloride_urine == max(chloride_urine)) %>%
  distinct()

mh <- merge(mh, ucl, by = c("record_id", "day"), all.x = TRUE)

mh$week <- ceiling(mh$day/7)

mh$weight_kg <- ifelse(mh$weight_meas_2 == 1, mh$weight_txt, mh$weight_txt/2.205)

mh1 <- mh %>%
  filter(!(is.na(bp_dia)&(is.na(bp_sys)&is.na(chloride_urine)))) %>%
  group_by(record_id, day) %>%
  mutate(row_number = min(row_number())) 

df <- data.frame(record_id = unique(mh1$record_id))

# age group, sex, program start year
new <- mh %>%
  group_by(record_id) %>%
  arrange(day) %>%
  filter(row_number() == min(row_number())) %>%
  select(record_id, age_group, sex, program_start_year)
df <- merge(df, new, by = "record_id", all.x = TRUE)

df$sex <- ifelse(df$sex == 1, "Male", ifelse(df$sex == 2, "Female", df$sex))

# before 1958
df$before1958 <- ifelse(df$program_start_year < "1958", "before", "after")

# sbp
df <- merge(df, calc_avg("bp_sys", -7, 1, "sbp.baseline"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("bp_sys", 1, 7, "sbp.w1"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("bp_sys", 8, 14, "sbp.w2"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("bp_sys", 15, 21, "sbp.w3"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("bp_sys", 22, 28, "sbp.w4"), by = "record_id", all.x = TRUE)

# dbp
df <- merge(df, calc_avg("bp_dia", -7, 1, "dbp.baseline"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("bp_dia", 1, 7, "dbp.w1"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("bp_dia", 8, 14, "dbp.w2"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("bp_dia", 15, 21, "dbp.w3"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("bp_dia", 22, 28, "dbp.w4"), by = "record_id", all.x = TRUE)

# weight
df <- merge(df, calc_avg("weight_kg", -2, 1, "weight.baseline"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("weight_kg", 1, 7, "weight.w1"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("weight_kg", 8, 14, "weight.w2"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("weight_kg", 15, 21, "weight.w3"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("weight_kg", 22, 28, "weight.w4"), by = "record_id", all.x = TRUE)

# ucl
df <- merge(df, calc_avg("chloride_urine", -7, 1, "ucl.baseline"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("chloride_urine", 1, 7, "ucl.w1"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("chloride_urine", 8, 14, "ucl.w2"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("chloride_urine", 15, 21, "ucl.w3"), by = "record_id", all.x = TRUE)
df <- merge(df, calc_avg("chloride_urine", 22, 28, "ucl.w4"), by = "record_id", all.x = TRUE)

# NPN
df <- merge(df, calc_avg("npn_cleaned", -7, 1, "npn.baseline"), by = "record_id", all.x = TRUE)

# height
new <- mh %>% 
  filter(!is.na(height_meters)) %>%
  select(record_id, height_meters) %>%
  distinct()
df <- merge(df, new, by = "record_id", all.x = TRUE)

# bmi
df$bmi.baseline <- df$weight.baseline/(df$height_meters)^2

## MH Classes
## Class III: retinal hemorrhage only
## Class IV: retinal hemorrhage and papilledema
## Class V: papilledema only

new <- mh %>%
  group_by(record_id) %>%
  select(record_id, day, corrected_eye_h, corrected_eye_p) %>%
  filter(!(is.na(corrected_eye_h) & is.na(corrected_eye_p)))

new$corrected_eye_h[which(is.na(new$corrected_eye_h))] <- 0
new$corrected_eye_p[which(is.na(new$corrected_eye_p))] <- 0
  
new$corrected_eye_h[which(new$corrected_eye_h == 999)] <- 0
new$corrected_eye_p[which(new$corrected_eye_p == 999)] <- 0

new$hp <- paste0(new$corrected_eye_h, new$corrected_eye_p)

new <- new %>%
  arrange(day) %>%
  group_by(record_id) %>%
  distinct(record_id, hp, .keep_all = T) %>% 
  filter(hp != "00")

id <- new %>% 
  group_by(record_id) %>% 
  distinct(record_id, hp) %>% 
  tally() %>% 
  filter(n > 1)

drop <- new %>% 
  arrange(record_id, abs(day)) %>% 
  filter(record_id %in% id$record_id) %>%
  filter(row_number() == max(row_number()))

new <- setdiff(new, drop)

new <- new %>%
  mutate(class = case_when(hp == "10" ~ "ClassIII",
                           hp == "11" ~ "ClassIV",
                           hp == "01" ~ "ClassV"))
  
df <- merge(df, new %>% select(record_id, class), by = "record_id", all.x = TRUE)

df$hem <- ifelse(df$class %in% c("ClassIII", "ClassIV"), "hemorrhage", "no")
df$pap <- ifelse(df$class %in% c("ClassIV", "ClassV"), "papilledema", "no")
df$hem <- factor(df$hem, levels = c("no", "hemorrhage"))
df$pap <- factor(df$pap, levels = c("no", "papilledema"))

# Change, % Change
df$sbp.last <- ifelse(is.na(df$sbp.w4), df$sbp.w3, df$sbp.w4)
df$sbp.delta <- df$sbp.last - df$sbp.baseline
df$sbp.w4.perc.ch <- (df$sbp.w4 - df$sbp.baseline)/df$sbp.baseline*100

df$dbp.last <- ifelse(is.na(df$dbp.w4), df$dbp.w3, df$dbp.w4)
df$dbp.delta <- df$dbp.last - df$dbp.baseline

df$ucl.change <- df$ucl.w4 - df$ucl.baseline
df$ucl.perc.ch <- (df$ucl.w4 - df$ucl.baseline)/df$ucl.baseline*100

# Resp vs Non-resp: responder defined as showing more than 5% reduction in SBP
df$resp <- ifelse(df$sbp.w4.perc.ch < -5, "resp",
                  ifelse(df$sbp.w4.perc.ch >= -5, "nonresp", NA))
df$resp1 <- ifelse(df$resp == "resp", 1, 0)

## finding optimal cutpoint 
cp2 <- cutpointr(data = df[complete.cases(df[, c("ucl.perc.ch", "resp1")]),],
                 x = ucl.perc.ch, class = resp1,
                 method = maximize_metric, metric = youden)
summary(cp2) # 88% reduction
summary(df$ucl.baseline*0.12) # using Q3 (42 )as the optimal cut-point
saveRDS(cp2, file = "derived_data/optimal_cutpoint.rds")

# ucl compliance
new <- mh1 %>% 
  group_by(record_id) %>%
  filter(week >= 1 & week <= 4) %>%
  filter(!is.na(chloride_urine)) %>%
  count() %>%
  rename(ucl.count = n)
df <- merge(df, new, by = "record_id", all.x = TRUE)
df$ucl.count <- ifelse(is.na(df$ucl.count), 0, df$ucl.count)

new <- mh1 %>%
  group_by(record_id) %>% 
  filter(week >= 1 & week <= 4) %>% 
  filter(!is.na(chloride_urine)) %>%
  filter(chloride_urine <= floor(summary(df$ucl.baseline*0.12)[5])) %>%
  count() %>% 
  rename(ucl.lt42.count = n)

df <- merge(df, new, by = "record_id", all.x = TRUE)
df$ucl.lt42.count <- ifelse(is.na(df$ucl.lt42.count), 0, df$ucl.lt42.count)
df$ucl.lt42.perc <- df$ucl.lt42.count/df$ucl.count*100

# meds
new <- mh %>% 
  filter(day >= 0 & day <= 28) %>% 
  select(record_id, medications_used) %>% 
  filter(!is.na(medications_used)) %>%
  distinct()

df$meds.4weeks.yn <- ifelse(df$record_id %in% new$record_id, "Y", "N")

# save
write.csv(df, "derived_data/mh_clean.csv", row.names = FALSE)
