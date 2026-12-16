# Abbildungen zur formalen Verankerung ---------------------------------------

source("R/00_setup.R")

anteile <- readRDS(file.path(PATH$tables, "verankerung_anteile.rds"))
fundstellen <- readRDS(file.path(PATH$tables, "verankerung_fundstellen.rds"))
dichte <- readRDS(file.path(PATH$tables, "verankerung_dichte.rds"))

p1 <- ggplot(anteile, aes(prozent, typ, fill = rater)) +
  geom_col(position = position_dodge(width = .75), width = .7) +
  scale_fill_manual(values = FARBEN$rater, labels = RATER_LABELS) +
  scale_x_continuous(labels = \(x) paste0(x, " %"),
                     breaks = seq(0, 100, 25), limits = c(0, 100),
                     expand = expansion(mult = c(0, .02))) +
  scale_y_discrete(limits = rev) +
  # Abbildung 4 der Arbeit: Titel steht in der Beschriftung.
  labs(x = "Anteil der Kommentare", y = NULL) +
  theme_ba() +
  theme(panel.grid.major.x = element_line(colour = "#E6E6E6", linewidth = .3),
        panel.grid.major.y = element_blank(),
        plot.margin = margin(5.5, 14, 5.5, 5.5))

p2 <- ggplot(fundstellen, aes(typ, Median, colour = rater)) +
  geom_linerange(aes(ymin = Q1, ymax = Q3),
                 position = position_dodge(width = .45), linewidth = 1) +
  geom_point(position = position_dodge(width = .45), size = 2.2) +
  scale_colour_manual(values = FARBEN$rater, labels = RATER_LABELS) +
  labs(title = "Fundstellen je Kommentar", subtitle = "Median und erstes bis drittes Quartil",
       x = NULL, y = "Erkannte Fundstellen") +
  theme_ba() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

p3 <- ggplot(dichte, aes(typ, Median, colour = rater)) +
  geom_linerange(aes(ymin = Q1, ymax = Q3),
                 position = position_dodge(width = .45), linewidth = 1) +
  geom_point(position = position_dodge(width = .45), size = 2.2) +
  scale_colour_manual(values = FARBEN$rater, labels = RATER_LABELS) +
  labs(title = "Verankerungsdichte je Kommentar",
       subtitle = "Median und erstes bis drittes Quartil",
       x = NULL, y = "Fundstellen je 100 Wörter") +
  theme_ba() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

save_fig(p1, "verankerung_01_anteile", width = 12, height = 7.5)
save_fig(p2, "verankerung_02_fundstellen", height = 11)
save_fig(p3, "verankerung_03_dichte", height = 11)
