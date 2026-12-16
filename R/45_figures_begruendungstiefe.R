# Abbildungen zur Begründungstiefe -------------------------------------------

source("R/00_setup.R")

verteilung <- readRDS(file.path(PATH$tables, "begruendungstiefe_verteilung.rds"))
verteilung_block <- readRDS(file.path(PATH$tables, "begruendungstiefe_verteilung_block.rds"))
verteilung_rubrik <- readRDS(file.path(PATH$tables, "begruendungstiefe_verteilung_rubrik.rds"))
richtung <- readRDS(file.path(PATH$tables, "begruendungstiefe_richtung.rds"))
richtung_block <- readRDS(file.path(PATH$tables, "begruendungstiefe_richtung_block.rds"))
richtung_rubrik <- readRDS(file.path(PATH$tables, "begruendungstiefe_richtung_rubrik.rds"))

stage_plot <- function(data, title, facet = NULL) {
  p <- ggplot(data, aes(stufe, prozent, fill = rater)) +
    geom_col(position = position_dodge(width = .8), width = .75) +
    scale_fill_manual(values = FARBEN$rater, labels = RATER_LABELS) +
    scale_x_discrete(labels = as.character(TIEFE_STUFEN)) +
    scale_y_continuous(labels = \(x) paste0(x, " %")) +
    labs(title = title, x = "Begründungsstufe", y = "Anteil der Kommentare",
         caption = str_wrap(paste0(TIEFE_STUFEN, " = ", TIEFE_LABELS,
                                   collapse = "; "), 105)) +
    theme_ba()
  if (!is.null(facet)) p <- p + facet_wrap(as.formula(paste("~", facet)))
  p
}

direction_plot <- function(data, title, facet = NULL) {
  p <- ggplot(data, aes(richtung, prozent, fill = richtung)) +
    geom_col(width = .7) +
    scale_fill_manual(values = FARBEN$tiefe_richtung, guide = "none") +
    scale_x_discrete(labels = c("höher", "gleich", "niedriger")) +
    scale_y_continuous(labels = \(x) paste0(x, " %")) +
    labs(title = title, x = NULL, y = "Anteil der Paare") +
    theme_ba()
  if (!is.null(facet)) p <- p + facet_wrap(as.formula(paste("~", facet)))
  p
}

# Abbildung 6 der Arbeit: Titel und Stufenlegende stehen in der Beschriftung.
p1 <- stage_plot(verteilung, NULL) + labs(caption = NULL)
p2 <- stage_plot(verteilung_block, "Begründungstiefe nach Rubrikblock", "block")
p3 <- stage_plot(verteilung_rubrik, "Begründungstiefe nach Rubrik", "category")
p4 <- direction_plot(richtung, "Richtung der Unterschiede in der Begründungstiefe")
p5 <- direction_plot(richtung_block, "Richtung der Tiefenunterschiede nach Block", "block")
p6 <- ggplot(richtung_rubrik, aes(prozent, category, fill = richtung)) +
  geom_col(position = position_dodge(width = .8), width = .75) +
  scale_fill_manual(values = FARBEN$tiefe_richtung,
                    labels = c("höhere Stufe", "gleiche Stufe", "niedrigere Stufe")) +
  scale_x_continuous(labels = \(x) paste0(x, " %")) +
  labs(title = "Richtung der Tiefenunterschiede nach Rubrik",
       x = "Anteil der Paare", y = "Rubrik") +
  theme_ba()

# Probeabbildung: Boxplots der ordinalen Stufen auf derselben Paarbasis wie p1.
# Die leicht versetzten Punkte machen die Häufung auf den fünf diskreten
# Skalenstufen sichtbar; der Boxplot zeigt Median und Interquartilsabstand.
tiefe_gepaart <- readRDS(file.path(PATH$processed, "begruendungstiefe.rds")) |>
  pivot_wider(names_from = rater, values_from = tiefe,
              names_prefix = "tiefe_") |>
  filter(!is.na(tiefe_human), !is.na(tiefe_rubiscot)) |>
  pivot_longer(starts_with("tiefe_"), names_to = "rater", values_to = "tiefe") |>
  mutate(rater = factor(str_remove(rater, "tiefe_"), levels = RATERS))

assert(nrow(tiefe_gepaart) == 1310L,
       "erwartet werden 655 vollständige Paare bzw. 1310 Kommentare")

p7 <- ggplot(tiefe_gepaart, aes(rater, tiefe, fill = rater, colour = rater)) +
  geom_jitter(
    position = position_jitter(width = .13, height = .045, seed = 20260923),
    alpha = .10, size = .85, show.legend = FALSE
  ) +
  geom_boxplot(width = .42, outlier.shape = NA, alpha = .82,
               linewidth = .55, show.legend = FALSE) +
  scale_fill_manual(values = FARBEN$rater) +
  scale_colour_manual(values = FARBEN$rater) +
  scale_x_discrete(labels = c(human = "Mensch\nn = 655",
                              rubiscot = "RubiSCoT\nn = 655")) +
  scale_y_continuous(
    breaks = TIEFE_STUFEN,
    labels = c(
      "1 = Behauptung",
      "2 = allgemeiner Grund",
      "3 = konkreter Fakt",
      "4 = erklärte Folge",
      "5 = fachlich eingeordnet"
    )
  ) +
  coord_cartesian(ylim = c(.7, 5.3)) +
  labs(
    title = "Begründungstiefe der Bewertungskommentare",
    subtitle = "Fünf ordinale Stufen · 655 vollständige Kommentarpaare",
    x = NULL,
    y = NULL,
    caption = paste0(
      "Box: Interquartilsabstand; Linie: Median.\n",
      "Punkte: einzelne Kommentare mit leichter Streuung zur Sichtbarkeit gleicher Stufen."
    )
  ) +
  theme_ba() +
  theme(
    panel.grid.major.x = element_blank(),
    axis.text.x = element_text(face = "bold"),
    plot.margin = margin(8, 10, 8, 8)
  )

save_fig(p1, "begruendungstiefe_01_verteilung", width = 12, height = 7.5)
save_fig(p2, "begruendungstiefe_02_block", height = 12)
save_fig(p3, "begruendungstiefe_03_rubrik", height = 16)
save_fig(p4, "begruendungstiefe_04_richtung", height = 10)
save_fig(p5, "begruendungstiefe_05_richtung_block", height = 11)
save_fig(p6, "begruendungstiefe_06_richtung_rubrik", height = 12)
save_fig(p7, "begruendungstiefe_07_boxplot", height = 12)
