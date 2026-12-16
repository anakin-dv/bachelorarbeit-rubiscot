# Abbildungen zur Kommentarlänge ---------------------------------------------

source("R/00_setup.R")

kommentarlaenge <- readRDS(file.path(PATH$processed, "kommentarlaenge.rds"))
keys <- kommentarlaenge |>
  filter(kommentar_vorhanden == 1L) |>
  count(thesis_id, category) |>
  filter(n == 2L) |>
  select(thesis_id, category)

data <- kommentarlaenge |>
  semi_join(keys, by = c("thesis_id", "category")) |>
  add_block()

p1 <- ggplot(data, aes(wortzahl, fill = rater)) +
  geom_histogram(binwidth = 10, boundary = 0, colour = "white") +
  facet_wrap(~rater, ncol = 1, scales = "free_y", labeller = as_labeller(RATER_LABELS)) +
  scale_fill_manual(values = FARBEN$rater, guide = "none") +
  labs(title = "Verteilung der Kommentarwortzahlen",
       subtitle = "655 vollständige Kommentarpaare", x = "Wörter je Kommentar", y = "Anzahl") +
  theme_ba()

p2 <- ggplot(data, aes(rater, wortzahl, fill = rater)) +
  geom_boxplot(outlier.alpha = .35) +
  facet_wrap(~block) +
  scale_x_discrete(labels = RATER_LABELS) +
  scale_fill_manual(values = FARBEN$rater, guide = "none") +
  labs(title = "Kommentarwortzahlen nach Rubrikblock", x = NULL, y = "Wörter je Kommentar") +
  theme_ba()

p3 <- ggplot(data, aes(category, wortzahl, fill = rater)) +
  geom_boxplot(position = position_dodge(width = .75), outlier.alpha = .25) +
  scale_fill_manual(values = FARBEN$rater, labels = RATER_LABELS) +
  labs(title = "Kommentarwortzahlen nach Rubrik", x = "Rubrik", y = "Wörter je Kommentar") +
  theme_ba()

# Fehlende menschliche Kommentare nach Rubrik. Für diese Abbildung wird die
# vollständige Datenbasis verwendet, nicht nur die 655 vollständigen Paare.
RUBRIK_KURZ <- c(
  cat1 = "Einleitung",
  cat2 = "Aufbau",
  cat3 = "Literaturauswertung",
  cat4 = "Methodik",
  cat5 = "Argumentation",
  cat6 = "Schlussfolgerungen",
  cat7 = "Sauberkeit",
  cat8 = "Rechtschreibung",
  cat9 = "Ausdruck",
  cat10 = "Quellenangaben"
)

fehlende_rubrik <- kommentarlaenge |>
  filter(rater == "human") |>
  group_by(category) |>
  summarise(
    fehlend = sum(kommentar_vorhanden == 0L),
    gesamt = n(),
    .groups = "drop"
  ) |>
  mutate(
    prozent = 100 * fehlend / gesamt,
    rubrik = factor(
      unname(RUBRIK_KURZ[as.character(category)]),
      levels = rev(unname(RUBRIK_KURZ))
    ),
    label = paste0(
      fehlend, " von ", gesamt, "  (",
      sub("\\.", ",", sprintf("%.1f %%", prozent)), ")"
    )
  )

assert(nrow(fehlende_rubrik) == 10L, "erwartet werden zehn Rubriken")
assert(sum(fehlende_rubrik$fehlend) == 145L,
       "erwartet werden 145 fehlende menschliche Kommentare")
assert(all(fehlende_rubrik$gesamt == 80L),
       "erwartet werden 80 menschliche Bewertungen je Rubrik")

p4 <- ggplot(fehlende_rubrik, aes(prozent, rubrik)) +
  geom_col(fill = FARBEN$rater[["rubiscot"]], width = .62) +
  geom_text(aes(label = label), hjust = -.08, size = 3.2) +
  scale_x_continuous(
    breaks = seq(0, 40, 10),
    labels = \(x) paste0(x, " %"),
    expand = c(0, 0)
  ) +
  coord_cartesian(xlim = c(0, 42), clip = "off") +
  # Abbildung 2 der Arbeit: Titel und Anmerkung stehen in der Beschriftung.
  labs(x = "Anteil fehlender Kommentare", y = NULL) +
  theme_ba() +
  theme(
    panel.grid.major.x = element_line(colour = "#E6E6E6", linewidth = .3),
    panel.grid.major.y = element_blank(),
    plot.margin = margin(5.5, 16, 5.5, 5.5)
  )

save_fig(p1, "kommentarlaenge_01_verteilung", height = 12)
save_fig(p2, "kommentarlaenge_02_block")
save_fig(p3, "kommentarlaenge_03_rubrik", height = 12)
save_fig(p4, "kommentarlaenge_04_fehlende_menschliche_kommentare", width = 12, height = 8.5)
