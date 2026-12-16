# Validierung von Tonalität und Begründungstiefe ------------------------------

source("R/00_setup.R")

VALIDATION_RATERS <- c("rater_a", "rater_b", "rater_c")
PAARE <- list(`A–B` = c("rater_a", "rater_b"),
              `A–C` = c("rater_a", "rater_c"),
              `B–C` = c("rater_b", "rater_c"))

read_validation <- function(file, levels) {
  x <- read_csv(file.path(PATH$raw, "validation", file), show_col_types = FALSE)
  assert(setequal(names(x), c("id", VALIDATION_RATERS)),
         paste(file, "hat unerwartete Spalten"))
  assert(nrow(x) == 50L && !anyDuplicated(x$id) && all(nzchar(x$id)),
         paste(file, "muss genau 50 eindeutige Fälle enthalten"))
  for (rater in VALIDATION_RATERS) {
    x[[rater]] <- as.integer(x[[rater]])
    assert(all(x[[rater]] %in% levels), paste(file, "enthält ungültige Stufen"))
  }
  arrange(x, id)
}

kappa_linear <- function(x, y) {
  expected_distance <- mean(abs(outer(x, y, "-")))
  if (expected_distance == 0) return(NA_real_)
  1 - mean(abs(x - y)) / expected_distance
}

evaluate <- function(data, dimension) {
  bind_rows(lapply(names(PAARE), function(name) {
    pair <- PAARE[[name]]
    distance <- abs(data[[pair[1]]] - data[[pair[2]]])
    n <- length(distance)
    tibble(
      dimension = dimension, vergleich = name, n = n,
      kappa_linear = kappa_linear(data[[pair[1]]], data[[pair[2]]]),
      n_exakt = sum(distance == 0L), prozent_exakt = 100 * n_exakt / n,
      n_max_1 = sum(distance <= 1L), prozent_max_1 = 100 * n_max_1 / n
    )
  }))
}

ton <- read_validation("sentiment_analysis.csv", 1:7)
tiefe <- read_validation("depth_of_reasoning.csv", 1:5)
assert(identical(ton$id, tiefe$id),
       "Tonalität und Begründungstiefe müssen dieselben 50 Fälle verwenden")

kennwerte <- bind_rows(
  evaluate(ton, "Tonalität"),
  evaluate(tiefe, "Begründungstiefe")
)

assert(all(kennwerte$n == 50L), "Validierungskennwerte verwenden nicht 50 Fälle")

save_data(kennwerte, "validation_kennwerte")
