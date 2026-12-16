# Import in das einheitliche Long-Format -------------------------------------

source("R/00_setup.R")

read_rater <- function(file, rater_name) {
  raw <- read_csv(
    file.path(PATH$raw, file),
    col_types = cols(.default = col_character()),
    na = character(), trim_ws = TRUE, show_col_types = FALSE
  )
  expected <- c("id", as.vector(rbind(paste0(CATS, "_score"),
                                      paste0(CATS, "_comment"))))
  assert(setequal(names(raw), expected), paste(file, "hat unerwartete Spalten"))

  raw |>
    pivot_longer(-id, names_to = c("category", ".value"),
                 names_pattern = "^(cat\\d+)_(score|comment)$") |>
    transmute(
      thesis_id = id,
      rater = rater_name,
      category = factor(category, levels = CATS),
      score = parse_score(score),
      comment = blank_to_na(comment)
    )
}

categories <- read_csv(
  file.path(PATH$raw, "bachelor_data_categories.csv"),
  col_types = cols(.default = col_character()), show_col_types = FALSE
) |>
  transmute(category = factor(category, levels = CATS), category_name = name)

comments_long <- bind_rows(
  read_rater("bachelor_data_human.csv", "human"),
  read_rater("bachelor_data_rubiscot.csv", "rubiscot")
) |>
  left_join(categories, by = "category") |>
  mutate(rater = factor(rater, levels = RATERS),
         has_comment = !is.na(comment),
         has_score = !is.na(score)) |>
  select(thesis_id, rater, category, category_name, score, comment,
         has_comment, has_score) |>
  arrange(thesis_id, rater, category)

ids_human <- unique(comments_long$thesis_id[comments_long$rater == "human"])
ids_rubiscot <- unique(comments_long$thesis_id[comments_long$rater == "rubiscot"])

assert(nrow(comments_long) == 1600L, "erwartet werden 1600 Zeilen")
assert(length(ids_human) == 80L && length(ids_rubiscot) == 80L,
       "erwartet werden 80 Arbeiten je Bewerter")
assert(setequal(ids_human, ids_rubiscot), "Arbeit-IDs beider Bewerter unterscheiden sich")
assert(!anyDuplicated(comments_long[c("thesis_id", "rater", "category")]),
       "Arbeit, Bewerter und Rubrik sind nicht eindeutig")
assert(all(is.na(comments_long$score) |
             comments_long$score >= 0 & comments_long$score <= 100),
       "Punktzahl außerhalb von 0 bis 100")
assert(!anyNA(comments_long$category_name), "Rubrik ohne Bezeichnung")
assert(sum(comments_long$has_score[comments_long$rater == "human"]) == 789L,
       "erwartet werden 789 menschliche Punktwerte")
assert(sum(comments_long$has_comment[comments_long$rater == "human"]) == 655L,
       "erwartet werden 655 menschliche Kommentare")

save_data(comments_long, "comments_long", PATH$interim)
