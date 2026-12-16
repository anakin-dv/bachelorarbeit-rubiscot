# Wortzahl je Kommentar -------------------------------------------------------

source("R/00_setup.R")

comments <- readRDS(file.path(PATH$interim, "comments_long.rds"))

# Getrennt wird an Leerraum und |. Nur Tokens mit Buchstabe oder Ziffer zählen.
count_words <- function(x) {
  x <- if_else(is.na(x), "", as.character(x))
  map_int(str_split(x, "[\\s|]+"),
          \(tokens) sum(str_detect(tokens, "[\\p{L}\\p{N}]")))
}

kommentarlaenge <- comments |>
  transmute(
    thesis_id, rater, category,
    wortzahl = count_words(comment),
    kommentar_vorhanden = as.integer(wortzahl >= 1L)
  ) |>
  arrange(thesis_id, rater, category)

assert(nrow(kommentarlaenge) == 1600L, "erwartet werden 1600 Kommentarzeilen")
assert(!anyDuplicated(kommentarlaenge[c("thesis_id", "rater", "category")]),
       "Arbeit, Bewerter und Rubrik sind nicht eindeutig")
assert(identical(kommentarlaenge$kommentar_vorhanden == 1L, comments$has_comment),
       "Wortzählung und Kommentarverfügbarkeit widersprechen sich")
assert(sum(kommentarlaenge$kommentar_vorhanden[kommentarlaenge$rater == "human"]) == 655L,
       "erwartet werden 655 menschliche Kommentare")
assert(sum(kommentarlaenge$kommentar_vorhanden[kommentarlaenge$rater == "rubiscot"]) == 800L,
       "erwartet werden 800 RubiSCoT-Kommentare")

save_data(kommentarlaenge, "kommentarlaenge", PATH$processed)
