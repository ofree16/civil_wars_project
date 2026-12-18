library(tidyverse)
library(gt)

successions <- read_rds("data/clean/successions.rds")

source("scripts/helpers.R")

################################################################################
#AI DISCLOSURE STATEMENT:                                                      #
#This was all handwritten, but a previous draft heavily utilized AI writing.   #
#That draft differed drastically in both content and form, but did inform some #
#choices made in this draft despite the total rewrite.                         #
################################################################################

#### clean data & basic coding ####

rev_successions <- filter(successions, revolutionary == 1) |> ungroup()
non_rev_successions <- filter(successions, revolutionary == 0)
peaceful_successions <- filter(successions, num.civil_war != -2 & !forced_out) |> 
  mutate(peaceful = TRUE)
rev_peaceful_successions <- filter(peaceful_successions, revolutionary == 1)
non_rev_peaceful_successions <- filter(peaceful_successions, revolutionary == 0)

irr_peaceful_successions <- filter(peaceful_successions, entry == "Irregular")
irr_rev_peaceful_successions <- filter(rev_peaceful_successions, entry == "Irregular")
irr_non_rev_peaceful_successions <- filter(non_rev_peaceful_successions, entry == "Irregular")

print_clean(successions, "All Successions")

print_clean(peaceful_successions, "Successions without Prior Civil War or Forced Departure")

print_clean(rev_successions, "Revolutionary Successions")

print_clean(rev_peaceful_successions, "Revolutionary Successions without Prior Civil War or Forced Departure")

filter(rev_peaceful_successions, entry == "Irregular")

peaceful_succession_ratios <- peaceful_successions |>
  group_by(civil_war) |> 
  count(civil_war) |>
  ungroup() |> 
  mutate(pct = 100 * n / sum(n))

rev_peaceful_succession_ratios <- rev_peaceful_successions |>
  group_by(civil_war) |> 
  count(civil_war) |>
  ungroup() |> 
  mutate(pct = 100 * n / sum(n))

non_rev_peaceful_succession_ratios <- non_rev_peaceful_successions |>
  group_by(civil_war) |> 
  count(civil_war) |>
  ungroup() |> 
  mutate(pct = 100 * n / sum(n))

irr_peaceful_succession_ratios <- irr_peaceful_successions |>
  group_by(civil_war) |> 
  count(civil_war) |>
  ungroup() |> 
  mutate(pct = 100 * n / sum(n))

irr_rev_peaceful_succession_ratios <- irr_rev_peaceful_successions |>
  group_by(civil_war) |> 
  count(civil_war) |>
  ungroup() |> 
  mutate(pct = 100 * n / sum(n))

irr_non_rev_peaceful_succession_ratios <- irr_non_rev_peaceful_successions |>
  group_by(civil_war) |> 
  count(civil_war) |>
  ungroup() |> 
  mutate(pct = 100 * n / sum(n))

################################################################################
#OLD DRAFT BELOW: a lot of emergency claude code from when I was putting
#the presentation together. None of it was directly used to generate presentation
#graphics. I just did not have time that evening to manually analyze all of the
#data and this was a quick way to access specific information I wanted without 
#having to know or look up all of the relevant commands.

# plot_data <- successions |>
#   # filter(!war_before,                                   # drop wars already underway
#   #        exit %in% c("Natural Death", "Retired due to Ill Health", "Assassination (unsupported)")) |>
#   mutate(
#     succession_type = if_else(entry == "Regular", "Institutional", "Irregular"),  # adjust to your entry coding
#     war_10y = next_war >= 0
#   )
# 
# plot_war <- function(data, title) {
#   data |>
#     group_by(succession_type) |>
#     summarize(n = n(), pct_war = mean(war_10y), .groups = "drop") |>
#     ggplot(aes(succession_type, pct_war)) +
#     geom_col(fill = "steelblue") +
#     geom_text(
#       aes(label = str_c(scales::percent(pct_war, accuracy = 1), "\n(n = ", n, ")")),
#       vjust = -0.3
#     ) +
#     scale_y_continuous(labels = scales::percent, limits = c(0, 1.1)) +
#     labs(x = "Succession type", y = "Civil war within 10 years", title = title) +
#     theme_minimal()
# }
# 
# 
# ###civil wars %s
# 
# # 1. wars already underway before the succession
# plot_data |>
#   filter(war_before) |>
#   plot_war("Successions during an ongoing civil war")
# 
# # 2.no ongoing wars, three exit types only
# plot_data |>
#   filter(!war_before,
#          (num.exit %in% c(1.0, 2.1, 2.0) |
#             num.exitcode == 11)) |>
#   plot_war("Civil war onset after revolutionary leaders' peaceful successions")
# 
# #3. all successions
# plot_war(plot_data, "All revolutionary successions")
# 
# #4 political, no war
# plot_data |>
#   filter(!war_before,
#          !(num.exit %in% c(1.0, 2.1, 2.0) |
#             num.exitcode == 11)) |>
#   plot_war("Civil war onset after revolutionary leaders' political successions, no war")
# 
# #5 political
# plot_data |>
#   filter(
#          !(num.exit %in% c(1.0, 2.1, 2.0) |
#              num.exitcode == 11)) |>
#   plot_war("Civil war onset after revolutionary leaders' political successions")
# 
# #6 not peaceful
# plot_data |>
#   filter(war_before |
#     !(num.exit %in% c(1.0, 2.1, 2.0) |
#         num.exitcode == 11)) |>
#   plot_war("Civil war onset after revolutionary leaders' non peaceful successions")
# 
# ###deaths
# irregular_ongoing <- plot_data |>
#   filter(succession_type == "Irregular", war_before)
# 
# not_peaceful <- plot_data |>
#   mutate(not_peaceful = war_before | num.exit %in% c(1.0, 2.1, 2.0))
# 
# # the 87.1%
# mean(not_peaceful$not_peaceful)
# 
# # of those, the share with a civil war in the window (the 67%)
# not_peaceful |>
#   filter(not_peaceful) |>
#   summarize(pct_war = mean(war_before | next_war >= 0))
# 
# # total deaths, counting each war once
# not_peaceful |>
#   filter(not_peaceful, war_before | next_war >= 0) |>
#   select(successor_id, stabb, transfer_year) |>
#   inner_join(war_ids, by = "stabb", relationship = "many-to-many") |>
#   filter(year >= transfer_year - 1, year <= transfer_year + 10) |>
#   distinct(WarNum) |>
#   left_join(war_deaths, by = "WarNum") |>
#   summarize(
#     n_wars       = n(),
#     n_unknown    = sum(is.na(deaths)),
#     total_deaths = sum(deaths, na.rm = TRUE)
#   )
# 
# irregular_ongoing |>
#   select(successor_id, stabb, transfer_year) |>
#   inner_join(war_ids, by = "stabb", relationship = "many-to-many") |>
#   filter(year >= transfer_year - 1, year <= transfer_year + 10) |>
#   distinct(WarNum) |>
#   left_join(war_deaths, by = "WarNum") |>
#   summarize(
#     n_wars   = n(),
#     n_unknown = sum(is.na(deaths)),
#     total_deaths = sum(deaths, na.rm = TRUE)
#   )
#
# plot_data |> count(succession_type, war_10y)
# fisher.test(table(plot_data$succession_type, plot_data$war_10y))
#
#
# 
# # % of revolutionary leaders' successions that were irregular
# mean(successions$entry == "Irregular", na.rm = TRUE)
# 
# # the same with counts
# successions |> count(entry) |> mutate(pct = n / sum(n))
# 
# # % of ALL leaders in Archigos who entered irregularly
# mean(archigos$entry == "Irregular", na.rm = TRUE)
# archigos |> count(entry) |> mutate(pct = n / sum(n))