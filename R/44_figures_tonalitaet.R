# Abbildungen zur Tonalität ---------------------------------------------------

source("R/00_setup.R")

gesamt <- readRDS(file.path(PATH$tables, "tonalitaet_verteilung.rds"))
block <- readRDS(file.path(PATH$tables, "tonalitaet_verteilung_block.rds"))
rubrik <- readRDS(file.path(PATH$tables, "tonalitaet_verteilung_rubrik.rds"))

stage_plot <- function(data, title, facet = NULL) {
  p <- ggplot(data, aes(stufe, prozent, fill = rater)) +
    geom_col(position = position_dodge(width = .8), width = .75) +
    scale_fill_manual(values = FARBEN$rater, labels = RATER_LABELS) +
    scale_y_continuous(labels = \(x) paste0(x, " %")) +
    labs(title = title, x = "Tonalitätsstufe", y = "Anteil der Kommentare") +
    theme_ba()
  if (!is.null(facet)) p <- p + facet_wrap(as.formula(paste("~", facet)))
  p
}

p1 <- stage_plot(gesamt, "Verteilung der Tonalitätsstufen") +
  labs(subtitle = "655 vollständige Kommentarpaare")
p2 <- stage_plot(block, "Tonalitätsstufen nach Rubrikblock", "block")
p3 <- stage_plot(rubrik, "Tonalitätsstufen nach Rubrik", "category") +
  theme(legend.position = "bottom")

rho <- bind_rows(
  readRDS(file.path(PATH$tables, "tonalitaet_spearman.rds")) |>
    mutate(ebene = "Gesamt", gruppe = "Gesamt"),
  readRDS(file.path(PATH$tables, "tonalitaet_spearman_block.rds")) |>
    mutate(ebene = "Block", gruppe = as.character(block)),
  readRDS(file.path(PATH$tables, "tonalitaet_spearman_rubrik.rds")) |>
    mutate(ebene = "Rubrik", gruppe = as.character(category))
) |>
  mutate(
    ebene = factor(ebene, levels = c("Gesamt", "Block", "Rubrik")),
    gruppe = factor(gruppe, levels = rev(c("Gesamt", BLOCK_LEVELS, CATS)))
  )

p4 <- ggplot(rho, aes(spearman_rho, gruppe, colour = rater)) +
  geom_vline(xintercept = 0, colour = "#BFBFBF", linewidth = .4) +
  geom_point(position = position_dodge(width = .45), size = 2.3) +
  facet_wrap(~ebene, scales = "free_y", ncol = 1) +
  scale_colour_manual(values = FARBEN$rater, labels = RATER_LABELS) +
  scale_x_continuous(limits = c(-1, 1)) +
  labs(title = "Zusammenhang zwischen Tonalität und Punktzahl",
       subtitle = str_wrap("Spearman-Rangkorrelation; dieselben 649 Paare auf beiden Seiten", 55),
       x = "Spearman-Rangkorrelation", y = NULL) +
  theme_ba()

# Abbildung 5 der Arbeit -------------------------------------------------------
# Gestaltung wie die übrigen Abbildungen der Arbeit; Titel und Anmerkung stehen
# in der Beschriftung des Dokuments.
ton_arbeit <- read_csv(file.path(PATH$tables, "tonalitaet_verteilung.csv"),
                       show_col_types = FALSE) |>
  mutate(
    stufe = factor(stufe, levels = 1:7,
                   labels = c("1\nsehr kritisch", "2\nkritisch", "3\neher kritisch",
                              "4\nneutral", "5\neher positiv", "6\npositiv",
                              "7\nsehr positiv")),
    quelle = factor(RATER_LABELS[rater], levels = RATER_LABELS)
  )
stopifnot(nrow(ton_arbeit) == 14, all(ton_arbeit$n_gesamt == 655))

p5 <- ggplot(ton_arbeit, aes(stufe, prozent, fill = quelle)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.69) +
  geom_text(data = filter(ton_arbeit, prozent >= 30),
            aes(label = sub("\\.", ",", sprintf("%.1f %%", prozent))),
            position = position_dodge(width = 0.76), vjust = -0.4,
            size = 2.8, colour = "#202632") +
  scale_fill_manual(values = setNames(FARBEN$rater, RATER_LABELS)) +
  scale_y_continuous(breaks = seq(0, 40, 10), labels = \(x) paste0(x, " %"),
                     limits = c(0, 40), expand = c(0, 0)) +
  labs(x = "Tonalitätsstufe", y = "Anteil der Kommentare") +
  theme_minimal(base_size = 9) +
  theme(text = element_text(colour = "#202632"),
        axis.title = element_text(size = 8.5),
        axis.text = element_text(size = 8),
        axis.text.x = element_text(size = 7.2, lineheight = 0.95),
        legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.text = element_text(size = 8.5),
        legend.key.size = unit(0.35, "cm"),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#DFE4E8", linewidth = 0.35),
        plot.margin = margin(8, 12, 8, 8))

save_fig(p1, "tonalitaet_01_verteilung")
save_fig(p2, "tonalitaet_02_block", height = 11)
save_fig(p3, "tonalitaet_03_rubrik", height = 16)
save_fig(p4, "tonalitaet_04_spearman", height = 17)
save_fig(p5, "tonalitaet_05_verteilung_arbeit", width = 12, height = 7)
