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
library(htmltools)
library(reshape2)

ensure_directory <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
}

# calculate avg
calc_avg <- function(var, day_start, day_end, varname, data = mh1){
  dat <- data[, c("record_id", "day", var)] %>%
    filter(day >= day_start & day <= day_end)
  out <- dat %>% group_by(record_id) %>%
    summarise(avg = mean(get(var), na.rm = TRUE))
  colnames(out)[2] <- varname
  return(out)
}

# table render format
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

save_table1_html <- function(table_object, file) {
  
  page <- tagList(
    tags$head(
      tags$style(HTML("
        table.Rtable1 {
          border-collapse: collapse;
        }
        
        table.Rtable1 caption {
          font-weight: bold;
          text-align: left;
          font-size: 16px;
          margin-bottom: 8px;
        }
        
        table.Rtable1 th,
        table.Rtable1 td {
          padding: 4px 8px;
          text-align: right;
        }
        
        table.Rtable1 td:first-child,
        table.Rtable1 th:first-child {
          text-align: left;
        }
        
        table.Rtable1 .firstrow,
        table.Rtable1 .label {
          font-weight: bold;
        }
      "))
    ),
    table_object
  )
  
  save_html(page, file = file)
}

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
