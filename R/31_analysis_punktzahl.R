# Punktzahl: 789 vollständige Mensch–RubiSCoT-Paare ---------------------------

source("R/00_setup.R")

paare <- readRDS(file.path(PATH$processed, "punktzahl.rds")) |>
  add_block() |>
  filter(vergleichbar == 1L)

assert(nrow(paare) == 789L, "erwartet werden 789 vergleichbare Punktpaare")

score_stats <- function(df) {
  df |>
    select(score_human, score_rubiscot) |>
    pivot_longer(everything(), names_to = "rater", values_to = "score") |>
    mutate(rater = factor(str_remove(rater, "score_"), levels = RATERS)) |>
    group_by(rater) |>
    group_modify(\(.x, .y) numeric_stats(.x$score)) |>
    ungroup()
}

difference_stats <- function(df) {
  bind_rows(
    numeric_stats(df$diff_gerichtet) |>
      mutate(merkmal = "gerichtete Punktdifferenz (RubiSCoT − Mensch)", .before = 1),
    numeric_stats(df$diff_absolut) |>
      mutate(merkmal = "absolute Punktdifferenz", .before = 1)
  )
}

direction_frequency <- function(df) {
  df |>
    mutate(richtung = case_when(
      diff_gerichtet > 1e-9 ~ RICHTUNGEN[1],
      diff_gerichtet < -1e-9 ~ RICHTUNGEN[3],
      TRUE ~ RICHTUNGEN[2]
    ) |> factor(levels = RICHTUNGEN)) |>
    count(richtung, .drop = FALSE, name = "n") |>
    mutate(n_gesamt = nrow(df), prozent = 100 * n / n_gesamt)
}

tolerance_frequency <- function(df) {
  tibble(
    grenze = factor(TOL_LABELS, levels = TOL_LABELS),
    n = c(sum(df$toleranz_0), sum(df$toleranz_5), sum(df$toleranz_10)),
    n_gesamt = nrow(df)
  ) |>
    mutate(prozent = 100 * n / n_gesamt)
}

make_levels <- function(fun) {
  list(
    gesamt = fun(paare),
    block = group_table(paare, fun, block),
    rubrik = group_table(paare, fun, category) |> add_rubric_metadata()
  )
}

tabellen <- list(
  kennwerte = make_levels(score_stats),
  differenzen = make_levels(difference_stats),
  richtung = make_levels(direction_frequency),
  toleranz = make_levels(tolerance_frequency)
)

assert(all(diff(tabellen$toleranz$gesamt$n) >= 0),
       "kumulative Toleranzzahlen müssen ansteigen")
assert(sum(tabellen$richtung$gesamt$n) == 789L,
       "Richtungshäufigkeiten ergeben nicht 789")

for (thema in names(tabellen)) {
  for (ebene in names(tabellen[[thema]])) {
    suffix <- if (ebene == "gesamt") "" else paste0("_", ebene)
    save_data(tabellen[[thema]][[ebene]], paste0("punktzahl_", thema, suffix))
  }
}
