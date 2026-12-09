source("code/utils.R")
ensure_directory("derived_data")
ensure_directory("out")

df <- read_csv("derived_data/mh_clean.csv")

p <- df %>%
  mutate(
    start_year = floor((program_start_year - 1942) / 3) * 3 + 1942,
    year_group = paste0(
      "'", substr(start_year, 3, 4),
      "-'",
      substr(start_year + 2, 3, 4)
    )
  ) %>%
  ggplot(aes(x = year_group)) +
  geom_bar() +
  labs(
    x = "",
    y = "Number of Patients per 3-year Interval"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) + 
  scale_y_continuous(
    breaks = seq(0, 150, by = 10),
    limits = c(0, 153),
    expand = c(0, 0)
  ) + 
  theme(
    axis.title = element_text(size = 28),
    axis.text = element_text(size = 24),
    plot.title = element_text(size = 32),
    legend.title = element_text(size = 26),
    legend.text = element_text(size = 22)
  )

ensure_directory("out")
ggsave("out/figure2.png", p, 
       width = 20, height = 16, dpi = 300, limitsize = FALSE, units = "in")
