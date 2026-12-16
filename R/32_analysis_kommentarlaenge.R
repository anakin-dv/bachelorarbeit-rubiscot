# Kommentarlänge: Wortzahlen der 655 vollständigen Kommentarpaare ------------

source("R/00_setup.R")

kommentare <- readRDS(file.path(PATH$processed, "kommentarlaenge.rds"))

vollstaendige_schluessel <- kommentare |>
  filter(kommentar_vorhanden == 1L) |>
  count(thesis_id, category) |>
  filter(n == 2L) |>
  select(thesis_id, category)

daten <- kommentare |>
  semi_join(vollstaendige_schluessel, by = c("thesis_id", "category")) |>
  mutate(rater = factor(rater, levels = RATERS)) |>
  add_block()

assert(nrow(vollstaendige_schluessel) == 655L, "erwartet werden 655 Kommentarpaare")
assert(nrow(daten) == 1310L && all(daten$wortzahl >= 1L),
       "die gepaarte Längenbasis ist fehlerhaft")

length_stats <- function(df) {
  df |>
    group_by(rater) |>
    group_modify(\(.x, .y) numeric_stats(.x$wortzahl)) |>
    ungroup()
}

umfang <- length_stats(daten)
umfang_block <- group_table(daten, length_stats, block)
umfang_rubrik <- group_table(daten, length_stats, category) |> add_rubric_metadata()

assert(all(umfang$n == 655L), "beide Bewerter müssen je 655 Kommentare enthalten")

save_data(umfang, "kommentarlaenge_umfang")
save_data(umfang_block, "kommentarlaenge_umfang_block")
save_data(umfang_rubrik, "kommentarlaenge_umfang_rubrik")
