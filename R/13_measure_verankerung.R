# Formale Verankerungssignale je Kommentar -----------------------------------

source("R/00_setup.R")

comments <- readRDS(file.path(PATH$interim, "comments_long.rds"))

RE_ZITAT <- paste0(
  "„[^„“”]+[“”]",  # typografisch doppelt
  "|\"[^\"]+\"", # gerade doppelt
  "|'[^']+'"          # gerade einfach
)

RE_SEITE <- paste0(
  "\\bS\\.\\s*\\d",
  "|\\bSeiten?\\s*\\d",
  "|\\bpp?\\.\\s*\\d",
  "|\\bpages?\\s*\\d"
)

STRUKTUR_WOERTER <- c(
  "Kapitel", "Unterkapitel", "Abschnitt", "Unterabschnitt",
  "Abbildung", "Abb\\.", "Tabelle", "Tab\\.", "Grafik", "Diagramm", "Kap\\.",
  "Einleitung", "Fazit", "Anhang", "Gliederung", "Deckblatt", "Überschrift",
  "Fußnote", "Fussnote", "Formel", "Abstract", "Zusammenfassung", "Hauptteil",
  "Theorieteil", "Methodenteil", "Ergebnisteil", "Inhaltsverzeichnis",
  "Literaturverzeichnis", "Abbildungsverzeichnis", "Tabellenverzeichnis",
  "Abkürzungsverzeichnis"
)

RE_STRUKTUR <- paste0(
  "\\b(?:",
  paste(STRUKTUR_WOERTER[order(nchar(STRUKTUR_WOERTER), decreasing = TRUE)],
        collapse = "|"),
  ")"
)

count_matches <- function(x, pattern, ignore_case = FALSE) {
  x <- if_else(is.na(x), "", as.character(x))
  as.integer(str_count(x, regex(pattern, ignore_case = ignore_case)))
}

verankerung <- comments |>
  transmute(
    thesis_id, rater, category,
    n_zitat = count_matches(comment, RE_ZITAT),
    n_seitenref = count_matches(comment, RE_SEITE),
    n_strukturref = count_matches(comment, RE_STRUKTUR, ignore_case = TRUE),
    n_referenz = n_zitat + n_seitenref + n_strukturref,
    zitat = as.integer(n_zitat > 0L),
    seitenref = as.integer(n_seitenref > 0L),
    strukturref = as.integer(n_strukturref > 0L),
    verankert = as.integer(n_referenz > 0L)
  ) |>
  select(thesis_id, rater, category,
         zitat, seitenref, strukturref, verankert,
         n_zitat, n_seitenref, n_strukturref, n_referenz) |>
  arrange(thesis_id, rater, category)

assert(nrow(verankerung) == 1600L, "erwartet werden 1600 Kommentarzeilen")
assert(!anyDuplicated(verankerung[c("thesis_id", "rater", "category")]),
       "Arbeit, Bewerter und Rubrik sind nicht eindeutig")
assert(!anyNA(verankerung), "Verankerungsmessung enthält fehlende Werte")
assert(all(verankerung$n_referenz == verankerung$n_zitat +
             verankerung$n_seitenref + verankerung$n_strukturref),
       "Gesamtzahl der Signale ist fehlerhaft")
assert(all(verankerung$verankert == as.integer(verankerung$n_referenz > 0L)),
       "Gesamtindikator und Fundstellenzahl widersprechen sich")
assert(all(verankerung$n_referenz[!comments$has_comment] == 0L),
       "leerer Kommentar enthält ein Verankerungssignal")

save_data(verankerung, "verankerung", PATH$processed)
