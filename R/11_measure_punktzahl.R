# Punktzahl je Arbeit und Rubrik ----------------------------------------------

source("R/00_setup.R")

comments <- readRDS(file.path(PATH$interim, "comments_long.rds"))

punktzahl <- comments |>
  select(thesis_id, category, rater, score) |>
  pivot_wider(names_from = rater, values_from = score, names_prefix = "score_") |>
  mutate(
    vorhanden_human = as.integer(!is.na(score_human)),
    vorhanden_rubiscot = as.integer(!is.na(score_rubiscot)),
    vergleichbar = vorhanden_human * vorhanden_rubiscot,
    diff_gerichtet = if_else(vergleichbar == 1L,
                             score_rubiscot - score_human, NA_real_),
    diff_absolut = abs(diff_gerichtet),
    toleranz_0 = as.integer(diff_absolut <= 1e-9),
    toleranz_5 = as.integer(diff_absolut <= 5 + 1e-9),
    toleranz_10 = as.integer(diff_absolut <= 10 + 1e-9)
  ) |>
  arrange(thesis_id, category)

assert(nrow(punktzahl) == 800L, "erwartet werden 800 Arbeit-Rubrik-Paare")
assert(!anyDuplicated(punktzahl[c("thesis_id", "category")]),
       "Arbeit und Rubrik sind nicht eindeutig")
assert(sum(punktzahl$vergleichbar) == 789L, "erwartet werden 789 Punktpaare")
assert(all(punktzahl$diff_absolut == abs(punktzahl$diff_gerichtet), na.rm = TRUE),
       "absolute Punktdifferenz ist fehlerhaft")
assert(all(punktzahl$toleranz_0 <= punktzahl$toleranz_5 &
             punktzahl$toleranz_5 <= punktzahl$toleranz_10, na.rm = TRUE),
       "Toleranzgrenzen sind nicht kumulativ")

save_data(punktzahl, "punktzahl", PATH$processed)
