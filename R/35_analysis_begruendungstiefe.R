# Begründungstiefe: Verteilung und Richtung in 655 Kommentarpaaren -----------

source("R/00_setup.R")

tiefe <- readRDS(file.path(PATH$processed, "begruendungstiefe.rds"))

paare <- tiefe |>
  pivot_wider(names_from = rater, values_from = tiefe,
              names_prefix = "tiefe_") |>
  filter(!is.na(tiefe_human), !is.na(tiefe_rubiscot)) |>
  add_block()

assert(nrow(paare) == 655L, "erwartet werden 655 Tiefenpaare")

long_depth <- function(df) {
  df |>
    select(any_of(c("thesis_id", "category", "block")),
           tiefe_human, tiefe_rubiscot) |>
    pivot_longer(starts_with("tiefe_"), names_to = "rater", values_to = "tiefe") |>
    mutate(rater = factor(str_remove(rater, "tiefe_"), levels = RATERS))
}

depth_frequency <- function(df) {
  long_depth(df) |>
    mutate(stufe = factor(tiefe, levels = TIEFE_STUFEN, labels = TIEFE_LABELS)) |>
    count(rater, stufe, .drop = FALSE, name = "n") |>
    group_by(rater) |>
    mutate(n_gesamt = sum(n), prozent = 100 * n / n_gesamt) |>
    ungroup()
}

depth_stats <- function(df) {
  long_depth(df) |>
    group_by(rater) |>
    group_modify(\(.x, .y) ordinal_stats(.x$tiefe)) |>
    ungroup()
}

direction_frequency <- function(df) {
  df |>
    mutate(richtung = case_when(
      tiefe_rubiscot > tiefe_human ~ TIEFE_RICHTUNGEN[1],
      tiefe_rubiscot < tiefe_human ~ TIEFE_RICHTUNGEN[3],
      TRUE ~ TIEFE_RICHTUNGEN[2]
    ) |> factor(levels = TIEFE_RICHTUNGEN)) |>
    count(richtung, .drop = FALSE, name = "n") |>
    mutate(n_gesamt = nrow(df), prozent = 100 * n / n_gesamt)
}

verteilung <- depth_frequency(paare)
verteilung_block <- group_table(paare, depth_frequency, block)
verteilung_rubrik <- group_table(paare, depth_frequency, category) |>
  add_rubric_metadata()

kennwerte <- depth_stats(paare)
kennwerte_block <- group_table(paare, depth_stats, block)
kennwerte_rubrik <- group_table(paare, depth_stats, category) |>
  add_rubric_metadata()

richtung <- direction_frequency(paare)
richtung_block <- group_table(paare, direction_frequency, block)
richtung_rubrik <- group_table(paare, direction_frequency, category) |>
  add_rubric_metadata()

assert(sum(richtung$n) == 655L, "Tiefenrichtungen ergeben nicht 655 Paare")
assert(all(verteilung$n_gesamt == 655L),
       "Tiefenverteilung verwendet nicht für beide Seiten 655 Paare")

save_data(verteilung, "begruendungstiefe_verteilung")
save_data(verteilung_block, "begruendungstiefe_verteilung_block")
save_data(verteilung_rubrik, "begruendungstiefe_verteilung_rubrik")
save_data(kennwerte, "begruendungstiefe_kennwerte")
save_data(kennwerte_block, "begruendungstiefe_kennwerte_block")
save_data(kennwerte_rubrik, "begruendungstiefe_kennwerte_rubrik")
save_data(richtung, "begruendungstiefe_richtung")
save_data(richtung_block, "begruendungstiefe_richtung_block")
save_data(richtung_rubrik, "begruendungstiefe_richtung_rubrik")
