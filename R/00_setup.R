# Gemeinsame Konstanten und Helfer --------------------------------------------

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(scales)
})

PATH <- list(
  raw = "data_raw",
  interim = "data/interim",
  processed = "data/processed",
  cache = "cache",
  tables = "output/tables",
  figures = "output/figures",
  prompts = "prompts"
)
for (p in PATH) dir.create(p, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(file.path(PATH$raw, "bachelor_data_human.csv"))) {
  stop("Rohdaten nicht gefunden: data_raw/bachelor_data_human.csv fehlt in ", getwd(),
       ". Die Rohdaten sind nicht öffentlich (siehe README, Abschnitt Datenverfügbarkeit).",
       call. = FALSE)
}

RATERS <- c("human", "rubiscot")
CATS <- sprintf("cat%d", 1:10)
UNIT_SEP <- "|"
RATER_LABELS <- c(human = "Mensch", rubiscot = "RubiSCoT")
BLOCK_LEVELS <- c("Kompetenz in Bezug auf das Thema", "Formvorschriften")
BLOECKE <- setNames(c(rep(BLOCK_LEVELS[1], 6), rep(BLOCK_LEVELS[2], 4)), CATS)

TOL_LABELS <- c("exakt gleich", "Abweichung ≤ 5", "Abweichung ≤ 10")
RICHTUNGEN <- c("RubiSCoT höher", "identisch", "RubiSCoT niedriger")
TIEFE_RICHTUNGEN <- c("RubiSCoT höhere Stufe", "identische Stufe",
                      "RubiSCoT niedrigere Stufe")
TYP_LABELS <- c(
  zitat = "direktes Zitat",
  seitenref = "Seitenreferenz",
  strukturref = "Strukturreferenz",
  referenz = "alle Referenzen"
)
TYP_PRESENCE_LABELS <- TYP_LABELS
TYP_PRESENCE_LABELS[["referenz"]] <- "mindestens ein Signal"
TIEFE_STUFEN <- 1:5
TIEFE_LABELS <- setNames(
  c("reine Behauptung", "austauschbarer Grund", "konkreter Fakt",
    "erklärte Folge", "fachlich eingeordnet"),
  TIEFE_STUFEN
)

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop("PRÜFUNG FEHLGESCHLAGEN: ", message, call. = FALSE)
  invisible(TRUE)
}

say <- function(...) cat(paste0("  ", ..., "\n"))

parse_score <- function(x) {
  original <- str_trim(as.character(x))
  original[original == ""] <- NA_character_
  parsed <- suppressWarnings(as.numeric(str_replace(original, ",", ".")))
  invalid <- !is.na(original) & is.na(parsed)
  assert(!any(invalid), paste("nicht lesbare Punktwerte:",
                             paste(unique(original[invalid]), collapse = ", ")))
  parsed
}

blank_to_na <- function(x) {
  x <- str_trim(as.character(x))
  if_else(x == "", NA_character_, x)
}

add_block <- function(df) {
  df |> mutate(block = factor(unname(BLOECKE[as.character(category)]),
                              levels = BLOCK_LEVELS))
}

numeric_stats <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) {
    return(tibble(n = 0L, M = NA_real_, SD = NA_real_, Median = NA_real_,
                  Q1 = NA_real_, Q3 = NA_real_, Min = NA_real_, Max = NA_real_))
  }
  q <- quantile(x, c(.25, .75), names = FALSE, type = 7)
  tibble(n = length(x), M = mean(x), SD = sd(x), Median = median(x),
         Q1 = q[1], Q3 = q[2], Min = min(x), Max = max(x))
}

# Für ordinale Variablen werden nur beobachtete Stufen als Quartile ausgegeben.
ordinal_stats <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) {
    return(tibble(n = 0L, Median = NA_integer_, Q1 = NA_integer_, Q3 = NA_integer_))
  }
  q <- quantile(x, c(.25, .5, .75), names = FALSE, type = 1)
  tibble(n = length(x), Median = as.integer(q[2]),
         Q1 = as.integer(q[1]), Q3 = as.integer(q[3]))
}

group_table <- function(df, fun, group) {
  df |> group_by({{ group }}) |> group_modify(\(.x, .y) fun(.x)) |> ungroup()
}

rubric_metadata <- function() {
  readRDS(file.path(PATH$interim, "comments_long.rds")) |>
    distinct(category, category_name) |>
    add_block()
}

add_rubric_metadata <- function(df) {
  df |>
    left_join(rubric_metadata(), by = "category") |>
    relocate(category, category_name, block) |>
    arrange(category)
}

save_data <- function(x, name, directory = PATH$tables) {
  saveRDS(x, file.path(directory, paste0(name, ".rds")))
  write_excel_csv(x, file.path(directory, paste0(name, ".csv")), na = "")
  say("gespeichert: ", name)
  invisible(x)
}

FARBEN <- list(
  rater = c(human = "#0072B2", rubiscot = "#D55E00"),
  block = setNames(c("#0072B2", "#D55E00"), BLOCK_LEVELS),
  richtung = setNames(c("#D55E00", "#8C8C8C", "#0072B2"), RICHTUNGEN),
  tiefe_richtung = setNames(c("#D55E00", "#8C8C8C", "#0072B2"),
                            TIEFE_RICHTUNGEN),
  toleranz = setNames(c("#08519C", "#4292C6", "#9ECAE1"), TOL_LABELS),
  typ = setNames(c("#009E73", "#CC79A7", "#E69F00"), TYP_LABELS[1:3]),
  tiefe = setNames(c("#DEEBF7", "#9ECAE1", "#4292C6", "#2171B5", "#08519C"),
                   TIEFE_STUFEN),
  neutral = "#4D4D4D",
  linie = "#333333"
)

theme_ba <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "#E6E6E6", linewidth = .3),
          plot.title = element_text(face = "bold", size = rel(1.05)),
          plot.caption = element_text(colour = "#767676", hjust = 0),
          legend.position = "bottom",
          legend.title = element_blank(),
          strip.text = element_text(face = "bold"))
}

save_fig <- function(plot, name, width = 16, height = 10) {
  ggsave(file.path(PATH$figures, paste0(name, ".png")), plot,
         width = width, height = height, units = "cm", dpi = 300, bg = "white")
  say("gespeichert: ", name)
  invisible(plot)
}

assert(setequal(names(BLOECKE), CATS), "Blockzuordnung ist unvollständig")
assert(setequal(names(FARBEN$rater), RATERS), "Bewerterfarben sind unvollständig")
