source("code/utils.R")
ensure_directory("derived_data")
ensure_directory("out")

df <- read_csv("derived_data/mh_clean.csv")

label(df$age_group) <- "Age group, years"
label(df$sex) <- "Sex"
label(df$before1958) <- "Program start before 1958"
label(df$sbp.baseline) <- "SBP, mmHg"
label(df$dbp.baseline) <- "DBP, mmHg"
label(df$weight.baseline) <- "Weight, kg"
label(df$bmi.baseline) <- "BMI, kg/m\u00B2"
label(df$ucl.baseline) <- "UCl, mg/dL"
label(df$npn.baseline) <- "NPN, mg/dL"
label(df$meds.4weeks.yn) <- "BP medication during first 4 weeks"

tab1 <- table1(~ age_group+
                 sex +
                 before1958 +
                 sbp.baseline +
                 dbp.baseline +
                 weight.baseline +
                 bmi.baseline +
                 ucl.baseline +
                 npn.baseline +
                 meds.4weeks.yn |
                 class, 
               data = df,
               caption = "Table 1. Baseline Characteristics",
               render.continuous = render.NEW)

ensure_directory("out")
save_table1_html(tab1, "out/table1.html")
