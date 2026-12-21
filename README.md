# Rubrikbasierte Leistungsbeurteilung wissenschaftlicher Abschlussarbeiten durch große Sprachmodelle

Analyseskripte, Kodier-Prompts und Ergebnisse zur Bachelorarbeit von Anakin de Vries (IU Internationale Hochschule, B.Sc. Wirtschaftsinformatik, 2026).
Betreuer: Prof. Dr.-Ing. Tim Schlippe.

## Studie in Kürze

Deskriptiver, gepaarter Vergleich menschlicher Gutachten mit den Beurteilungen durch **RubiSCoT** (Fröhlich & Schlippe, 2026; GPT-5.5, Stufe *Summary and Reporting*, generiert im Juni 2026).
Grundlage sind **80 deutschsprachige IU-Abschlussarbeiten** (je 20 BA, BSc, MA und MSc; Note ≤ 2,0; 2018–2025), beurteilt anhand von 10 Bewertungskriterien (1–6 Kompetenz in Bezug auf das Thema, 7–10 Formvorschriften) mit je 0–100 Punkten.

| Nr. | Dimension | Methode |
|---|---|---|
| 1 | Punktzahl | Differenzen, Richtung, Toleranzbänder |
| 2 | Kommentarumfang | Wortzahl |
| 3 | Verankerung | Regex (Zitate, Seiten- und Strukturreferenzen) |
| 4 | Tonalität | 7-stufig, kodiert mit GPT-4o-mini |
| 5 | Begründungstiefe | 5-stufig (Toulmin), kodiert mit GPT-4o-mini |
| – | Faktische Korrektheit | Teilaussagen aus RubiSCoT-Kommentaren, von Professorinnen und Professoren als wahr oder falsch eingestuft |

Die LLM-Kodierung wurde an 50 Kommentaren validiert (zwei menschliche Kodierende und das LLM, linear gewichtetes Kappa).

## Datenverfügbarkeit

Die Rohdaten sind **nicht Teil dieses Repositorys**. Sie enthalten Punktzahlen und Kommentare aus Gutachten der IU Internationalen Hochschule sowie RubiSCoT-Ausgaben zu nicht veröffentlichten Abschlussarbeiten. Die Arbeiten sind pseudonymisiert, die Kommentare beziehen sich aber so konkret auf Inhalte, Kapitel und Seiten, dass einzelne Arbeiten wiedererkennbar sein können. Die Rechte an den Gutachten liegen bei der IU.

Aus diesen Gründen nicht enthalten sind:

- `data_raw/` – Rohdaten (Gutachten, RubiSCoT-Beurteilungen, Faktizitäts-Einstufungen, Validierungskodierungen)
- `data/` – daraus abgeleitete Zwischen- und Messdaten auf Kommentarebene
- `cache/` – gecachte GPT-4o-mini-Antworten (enthalten die Kommentartexte)
- `rubiscot/` – die in der Arbeit genannten RubiSCoT-Prompts, Bewertungsraster und Erwartungsdokumente (Abschnitt 3.2.3). Sie stammen von den Entwicklern des Frameworks (Fröhlich & Schlippe, 2026) und werden deshalb nicht öffentlich weitergegeben.

Diese Dateien liegen in einem nicht öffentlichen Repository und sind **auf begründete Anfrage** beim Verfasser bzw. beim Betreuer erhältlich, soweit die IU der Weitergabe zustimmt. Enthalten und frei nutzbar sind die Skripte, die Kodier-Prompts sowie alle aggregierten Ergebnistabellen und Abbildungen, auf denen die Arbeit beruht.

### Erwartetes Format der Rohdaten

Wer die Pipeline mit eigenen Daten nachvollziehen will, legt die Dateien in dieser Struktur unter `data_raw/` ab (UTF-8):

**`bachelor_data_human.csv`** und **`bachelor_data_rubiscot.csv`** (Komma-getrennt, eine Zeile je Arbeit)

| Spalte | Inhalt |
|---|---|
| `id` | pseudonymisierte Arbeits-ID, in beiden Dateien identisch |
| `cat1_score` … `cat10_score` | Punktzahl je Bewertungskriterium, 0–100 (leer = fehlt; Dezimalkomma oder -punkt) |
| `cat1_comment` … `cat10_comment` | Kommentar je Bewertungskriterium (leer = fehlt) |

**`bachelor_data_categories.csv`** (`category`, `name`): `cat1` … `cat10` mit den Namen der Bewertungskriterien (z. B. `cat4,Methodik`).

**`validation/sentiment_analysis.csv`** und **`validation/depth_of_reasoning.csv`**: 50 Zeilen mit `id` (Kommentar-ID) und den Stufen der drei Kodierenden `rater_a`, `rater_b` (menschlich) und `rater_c` (LLM); Tonalität 1–7, Begründungstiefe 1–5.

**`all_ratings.csv`** (Semikolon-getrennt; Faktizitäts-Einstufungen, nicht Teil der R-Pipeline): `assignment`, `reviewer` (pseudonymisiert), `thesis_id`, `kommentar_de`, `kommentar_en` (Teilaussage), `rating` (`true`/`false`), `sachfehler`, `quellenerfindung`, `verzerrung` (je `1` = zutreffend), `saved_at` (Zeitstempel).

`R/01_import.R` prüft die erwarteten Spalten und für den Originaldatensatz auch die Fallzahlen (80 Arbeiten, 789 menschliche Punktzahlen, 655 menschliche Kommentare). Bei eigenen Daten sind diese Prüfungen anzupassen.

## Aufbau

```
R/                Analysepipeline (in Nummernreihenfolge ausführen)
  00_setup.R        Pfade, Konstanten, Helfer
  00_llm.R          OpenAI-Aufruf mit Cache
  01_import.R       Import in das Long-Format
  1x_measure_*.R    Messung je Dimension (13_measure_verankerung.R enthält die Wort- und Musterliste)
  30_validation.R   Übereinstimmung LLM vs. menschliche Kodierung
  3x_analysis_*.R   Kennwerte und Tabellen
  4x_figures_*.R    Abbildungen
prompts/          Kodier-Prompts für Tonalität und Begründungstiefe
output/tables/    Aggregierte Ergebnistabellen (CSV/RDS)
output/figures/   Abbildungen (PNG)
```

## Reproduktion

Voraussetzung ist R ≥ 4.3 mit diesen Paketen:

```r
install.packages(c("readr", "dplyr", "tidyr", "stringr", "purrr", "tibble",
                   "ggplot2", "scales", "digest", "httr2", "jsonlite"))
```

Öffne `r_analysis.Rproj`, damit das Arbeitsverzeichnis das Repo-Wurzelverzeichnis ist, lege die Rohdaten unter `data_raw/` ab und führe die Skripte in Nummernreihenfolge aus:

```r
for (f in sort(list.files("R", pattern = "^[0-9].*\\.R$", full.names = TRUE)))
  if (!grepl("00_", f)) source(f, encoding = "UTF-8")
```

Da der Antwort-Cache nicht veröffentlicht ist, ruft die Tonalitäts- und Begründungstiefe-Kodierung die OpenAI-API auf. Dafür braucht es einen Schlüssel in `~/.Renviron`:

```
OPENAI_API_KEY=sk-...
```

Die Modelleinstellungen lauten `gpt-4o-mini-2024-07-18`, Temperatur 0 und Seed 20260907. Die Seed-Angabe sorgt nur für bestmögliche, nicht für garantierte Reproduzierbarkeit; neu erzeugte Kodierungen können daher geringfügig von den veröffentlichten Ergebnissen abweichen.

## Literatur

Fröhlich, T., & Schlippe, T. (2026). RubiSCoT: A framework for AI-supported academic assessment. In T. Schlippe, E. C. K. Cheng & T. Wang (Hrsg.), *Artificial intelligence in education technologies: New development and innovative practices* (S. 309–331). Springer Nature. https://doi.org/10.1007/978-981-95-4423-3_20
