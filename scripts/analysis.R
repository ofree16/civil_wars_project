library(tidyverse)

successions <- read_rds("data/clean/successions.rds")

plot_data <- successions |>
  # filter(!war_before,                                   # drop wars already underway
  #        exit %in% c("Natural Death", "Retired due to Ill Health", "Assassination (unsupported)")) |>
  mutate(
    succession_type = if_else(entry == "Regular", "Institutional", "Irregular"),  # adjust to your entry coding
    war_10y = next_war >= 0
  )

plot_war <- function(data, title) {
  data |>
    group_by(succession_type) |>
    summarize(n = n(), pct_war = mean(war_10y), .groups = "drop") |>
    ggplot(aes(succession_type, pct_war)) +
    geom_col(fill = "steelblue") +
    geom_text(
      aes(label = str_c(scales::percent(pct_war, accuracy = 1), "\n(n = ", n, ")")),
      vjust = -0.3
    ) +
    scale_y_continuous(labels = scales::percent, limits = c(0, 1.1)) +
    labs(x = "Succession type", y = "Civil war within 10 years", title = title) +
    theme_minimal()
}

# 1. wars already underway before the succession
plot_data |>
  filter(war_before) |>
  plot_war("Successions during an ongoing civil war")

# 2.no ongoing wars, three exit types only
plot_data |>
  filter(!war_before,
         exit %in% c("Natural Death", "Retired due to Ill Health", "Assassination (unsupported)")) |>
  plot_war("Civil war onset after revolutionary leaders' peaceful successions")

#3. all successions
plot_war(plot_data, "All revolutionary successions")


plot_data |> count(succession_type, war_10y)
fisher.test(table(plot_data$succession_type, plot_data$war_10y))

# % of revolutionary leaders' successions that were irregular
mean(successions$entry == "Irregular", na.rm = TRUE)

# the same with counts
successions |> count(entry) |> mutate(pct = n / sum(n))

# % of ALL leaders in Archigos who entered irregularly
mean(archigos$entry == "Irregular", na.rm = TRUE)
archigos |> count(entry) |> mutate(pct = n / sum(n))