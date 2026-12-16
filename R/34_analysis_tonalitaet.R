# Tonalität: Stufenverteilung und Spearman-Rangkorrelation --------------------

source("R/00_setup.R")

ton <- readRDS(file.path(PATH$processed, "tonalitaet.rds"))
punkte <- readRDS(file.path(PATH$interim, "comments_long.rds")) |>
  select(thesis_id, rater, category, score)

paare <- ton |>
  pivot_wider(names_from = rater, values_from = sentiment,
              names_prefix = "ton_") |>
  left_join(
    punkte |>
      pivot_wider(names_from = rater, values_from = score,
                  names_prefix = "score_"),
    by = c("thesis_id", "category")
  ) |>
  add_block()

kommentarpaare <- paare |>
  filter(!is.na(ton_human), !is.na(ton_rubiscot))

analysepaare <- kommentarpaare |>
  filter(!is.na(score_human), !is.na(score_rubiscot))

assert(nrow(kommentarpaare) == 655L, "erwartet werden 655 Tonalitätspaare")
assert(nrow(analysepaare) == 649L,
       "erwartet werden 649 Paare mit Tonalität und Punktzahl auf beiden Seiten")

long_tone <- function(df) {
  df |>
    select(any_of(c("thesis_id", "category", "block")),
           ton_human, ton_rubiscot) |>
    pivot_longer(starts_with("ton_"), names_to = "rater", values_to = "ton") |>
    mutate(rater = factor(str_remove(rater, "ton_"), levels = RATERS))
}

tone_frequency <- function(df) {
  long_tone(df) |>
    mutate(stufe = factor(ton, levels = 1:7)) |>
    count(rater, stufe, .drop = FALSE, name = "n") |>
    group_by(rater) |>
    mutate(n_gesamt = sum(n), prozent = 100 * n / n_gesamt) |>
    ungroup()
}

tone_stats <- function(df) {
  long_tone(df) |>
    group_by(rater) |>
    group_modify(\(.x, .y) ordinal_stats(.x$ton)) |>
    ungroup()
}

spearman_table <- function(df) {
  one <- function(rater) {
    x <- df[[paste0("ton_", rater)]]
    y <- df[[paste0("score_", rater)]]
    rho <- if (n_distinct(x) > 1L && n_distinct(y) > 1L) {
      cor(x, y, method = "spearman")
    } else {
      NA_real_
    }
    tibble(rater = factor(rater, levels = RATERS), n = length(x), spearman_rho = rho)
  }
  bind_rows(lapply(RATERS, one))
}

verteilung <- tone_frequency(kommentarpaare)
verteilung_block <- group_table(kommentarpaare, tone_frequency, block)
verteilung_rubrik <- group_table(kommentarpaare, tone_frequency, category) |>
  add_rubric_metadata()

kennwerte <- tone_stats(kommentarpaare)
kennwerte_block <- group_table(kommentarpaare, tone_stats, block)
kennwerte_rubrik <- group_table(kommentarpaare, tone_stats, category) |>
  add_rubric_metadata()

spearman <- spearman_table(analysepaare)
spearman_block <- group_table(analysepaare, spearman_table, block)
spearman_rubrik <- group_table(analysepaare, spearman_table, category) |>
  add_rubric_metadata()

assert(all(verteilung$n_gesamt == 655L),
       "Tonalitätsverteilung verwendet nicht für beide Seiten 655 Paare")
assert(all(spearman$n == 649L),
       "Spearman verwendet nicht für beide Seiten dieselben 649 Paare")

save_data(verteilung, "tonalitaet_verteilung")
save_data(verteilung_block, "tonalitaet_verteilung_block")
save_data(verteilung_rubrik, "tonalitaet_verteilung_rubrik")
save_data(kennwerte, "tonalitaet_kennwerte")
save_data(kennwerte_block, "tonalitaet_kennwerte_block")
save_data(kennwerte_rubrik, "tonalitaet_kennwerte_rubrik")
save_data(spearman, "tonalitaet_spearman")
save_data(spearman_block, "tonalitaet_spearman_block")
save_data(spearman_rubrik, "tonalitaet_spearman_rubrik")
