# Abbildungen zur Punktzahlanalyse -------------------------------------------

source("R/00_setup.R")

paare <- readRDS(file.path(PATH$processed, "punktzahl.rds")) |>
  filter(vergleichbar == 1L) |>
  add_block()

scores <- paare |>
  select(thesis_id, category, block, score_human, score_rubiscot) |>
  pivot_longer(starts_with("score_"), names_to = "rater", values_to = "score") |>
  mutate(rater = factor(str_remove(rater, "score_"), levels = RATERS))

p1 <- ggplot(scores, aes(score, fill = rater)) +
  geom_histogram(binwidth = 5, boundary = 0, colour = "white") +
  facet_wrap(~rater, ncol = 1, labeller = as_labeller(RATER_LABELS)) +
  scale_fill_manual(values = FARBEN$rater, guide = "none") +
  # Abbildung 3 der Arbeit: Titel und Anmerkung stehen in der Beschriftung.
  labs(x = "Punktzahl", y = "Anzahl") +
  theme_ba()

differenzen <- bind_rows(
  transmute(paare, wert = diff_gerichtet, merkmal = "gerichtete Differenz"),
  transmute(paare, wert = diff_absolut, merkmal = "absolute Differenz")
)
p2 <- ggplot(differenzen, aes(wert)) +
  geom_histogram(binwidth = 5, boundary = 0, fill = FARBEN$rater[["rubiscot"]],
                 colour = "white") +
  facet_wrap(~merkmal, scales = "free_x", ncol = 1) +
  labs(title = "Punktdifferenzen innerhalb der Paare",
       subtitle = "Gerichtet: RubiSCoT minus Mensch", x = "Punktdifferenz", y = "Anzahl") +
  theme_ba()

richtung <- readRDS(file.path(PATH$tables, "punktzahl_richtung.rds"))
p3 <- ggplot(richtung, aes(richtung, prozent, fill = richtung)) +
  geom_col(width = .7) +
  geom_text(aes(label = percent(prozent / 100, accuracy = .1)), vjust = -.4) +
  scale_fill_manual(values = FARBEN$richtung, guide = "none") +
  scale_y_continuous(labels = \(x) paste0(x, " %"), expand = expansion(mult = c(0, .1))) +
  labs(title = "Richtung der Punktunterschiede", x = NULL, y = "Anteil der Paare") +
  theme_ba()

toleranz <- readRDS(file.path(PATH$tables, "punktzahl_toleranz.rds"))
p4 <- ggplot(toleranz, aes(grenze, prozent, fill = grenze)) +
  geom_col(width = .7) +
  geom_text(aes(label = percent(prozent / 100, accuracy = .1)), vjust = -.4) +
  scale_fill_manual(values = FARBEN$toleranz, guide = "none") +
  scale_y_continuous(labels = \(x) paste0(x, " %"), limits = c(0, 105)) +
  labs(title = "Kumulative Übereinstimmung der Punktzahlen", x = NULL,
       y = "Anteil der Paare") +
  theme_ba()

save_fig(p1, "punktzahl_01_verteilung", width = 12, height = 8.5)
save_fig(p2, "punktzahl_02_differenzen", height = 12)
save_fig(p3, "punktzahl_03_richtung")
save_fig(p4, "punktzahl_04_toleranz")
