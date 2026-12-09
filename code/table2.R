source("code/utils.R")
ensure_directory("derived_data")
ensure_directory("out")

df <- read_csv("derived_data/mh_clean.csv")
df$class <- relevel(factor(df$class), ref = "ClassIII")

regression.lm <- function(formula, data) {
  
  lm.fit <- lm(formula, data = data)
  
  ci <- confint(lm.fit)
  coefs <- summary(lm.fit)$coefficients
  
  # Exclude intercept
  coefs <- coefs[
    rownames(coefs) != "(Intercept)",
    , drop = FALSE
  ]
  
  ci <- ci[rownames(coefs), , drop = FALSE]
  
  out <- data.frame(
    Beta = round(coefs[, 1], 2),
    `95% CI` = paste0(
      "(", round(ci[, 1], 2), ", ",
      round(ci[, 2], 2), ")"
    ),
    P = round(coefs[, 4], 4),
    N = nobs(lm.fit),
    check.names = FALSE
  )
  
  rownames(out) <- rownames(coefs)
  
  return(out)
}

univfit <- rbind(
  regression.lm("sbp.delta ~ age_group", df),
  regression.lm("sbp.delta ~ sex", df),
  regression.lm("sbp.delta ~ class", df),
  regression.lm("sbp.delta ~ sbp.baseline", df),
  regression.lm("sbp.delta ~ npn.baseline", df),
  regression.lm("sbp.delta ~ ucl.baseline", df),
  regression.lm("sbp.delta ~ ucl.lt42.perc", df %>% filter(ucl.count >= 6)),
  regression.lm("sbp.delta ~ weight.baseline", df)
)
fit.mult <- regression.lm("sbp.delta ~ sex + class + sbp.baseline + npn.baseline + ucl.lt42.perc", 
              df %>% filter(ucl.count >= 6))


univfit1 <- rbind(
  regression.lm("dbp.delta ~ age_group", df),
  regression.lm("dbp.delta ~ sex", df),
  regression.lm("dbp.delta ~ dbp.baseline", df),
  regression.lm("dbp.delta ~ npn.baseline", df),
  regression.lm("dbp.delta ~ ucl.baseline", df),
  regression.lm("dbp.delta ~ ucl.lt42.perc", df %>% filter(ucl.count >= 6)),
  regression.lm("dbp.delta ~weight.baseline", df)
)

fit.mult1 <- regression.lm("dbp.delta ~ sex + dbp.baseline + ucl.lt42.perc", 
               df %>% filter(ucl.count >= 6))


# Combine into one HTML document
html <- tagList(
  tags$h2("SBP: Univariable"),
  HTML(paste(knitr::kable(univfit, format = "html"), collapse = "\n")),
  
  tags$h2("DBP: Univariable"),
  HTML(paste(knitr::kable(univfit1, format = "html"), collapse = "\n")),
  
  tags$h2("SBP: Multivariable"),
  HTML(paste(knitr::kable((fit.mult), format = "html"), collapse = "\n")),
  
  tags$h2("DBP: Multivariable"),
  HTML(paste(knitr::kable((fit.mult), format = "html"), collapse = "\n"))
)

# Export as a single HTML file
save_html(html, file = "out/linear_regression.html")
