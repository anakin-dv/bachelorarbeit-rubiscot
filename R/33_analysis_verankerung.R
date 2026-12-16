# Verankerung: Präsenz, Fundstellen und Dichte in 655 Kommentarpaaren ---------

source("R/00_setup.R")

verankerung <- readRDS(file.path(PATH$processed, "verankerung.rds"))
laenge <- readRDS(file.path(PATH$processed, "kommentarlaenge.rds"))

vollstaendige_schluessel <- laenge |>
  filter(kommentar_vorhanden == 1L) |>
  count(thesis_id, category) |>
  filter(n == 2L) |>
  select(thesis_id, category)

basis <- verankerung |>
  semi_join(vollstaendige_schluessel, by = c("thesis_id", "category")) |>
  left_join(select(laenge, thesis_id, rater, category, wortzahl),
            by = c("thesis_id", "rater", "category")) |>
  add_block()

assert(nrow(basis) == 1310L && all(basis$wortzahl >= 1L),
       "erwartet werden zwei Kommentare für 655 Paare")

flags <- basis |>
  select(thesis_id, rater, category, block, zitat, seitenref, strukturref, verankert) |>
  pivot_longer(c(zitat, seitenref, strukturref, verankert),
               names_to = "typ", values_to = "vorhanden") |>
  mutate(typ = recode(typ, verankert = "referenz"))

counts <- basis |>
  select(thesis_id, rater, category, block,
         n_zitat, n_seitenref, n_strukturref, n_referenz, wortzahl) |>
  pivot_longer(starts_with("n_"), names_to = "typ", values_to = "n_fund") |>
  mutate(typ = str_remove(typ, "^n_"), dichte = 100 * n_fund / wortzahl)

format_type <- function(df, labels = TYP_LABELS) {
  df |>
    mutate(typ = factor(typ, levels = names(labels), labels = labels)) |>
    arrange(typ, rater)
}

presence_table <- function(df) {
  df |>
    count(typ, rater, vorhanden, .drop = FALSE, name = "n") |>
    group_by(typ, rater) |>
    mutate(n_gesamt = sum(n), prozent = 100 * n / n_gesamt) |>
    ungroup() |>
    filter(vorhanden == 1L) |>
    select(typ, rater, n, n_gesamt, prozent) |>
    format_type(TYP_PRESENCE_LABELS)
}

count_table <- function(df) {
  df |>
    group_by(typ, rater) |>
    group_modify(\(.x, .y) numeric_stats(.x$n_fund)) |>
    ungroup() |>
    format_type()
}

density_table <- function(df) {
  df |>
    group_by(typ, rater) |>
    group_modify(\(.x, .y) numeric_stats(.x$dichte)) |>
    ungroup() |>
    format_type()
}

make_levels <- function(df, fun) {
  list(
    gesamt = fun(df),
    block = group_table(df, fun, block),
    rubrik = group_table(df, fun, category) |> add_rubric_metadata()
  )
}

tabellen <- list(
  anteile = make_levels(flags, presence_table),
  fundstellen = make_levels(counts, count_table),
  dichte = make_levels(counts, density_table)
)

assert(all(tabellen$anteile$gesamt$n_gesamt == 655L),
       "Präsenztabellen verwenden nicht durchgehend 655 Paare")

for (thema in names(tabellen)) {
  for (ebene in names(tabellen[[thema]])) {
    suffix <- if (ebene == "gesamt") "" else paste0("_", ebene)
    save_data(tabellen[[thema]][[ebene]], paste0("verankerung_", thema, suffix))
  }
}
