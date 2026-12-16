# Tonalität je vorhandenem Kommentar: ordinale Skala 1 bis 7 -----------------

source("R/00_setup.R")
source("R/00_llm.R")

comments <- readRDS(file.path(PATH$interim, "comments_long.rds"))
NUR_CACHE <- identical(tolower(Sys.getenv("LLM_NUR_CACHE", "false")), "true")

tonalitaet <- classify_comments(
  comments = comments,
  prompt_name = "sentiment_prompt",
  schema_name = "sentiment",
  levels = 1:7,
  variable = "sentiment",
  description = "Tonfall des Kommentars, 1 = sehr kritisch bis 7 = sehr positiv",
  nur_cache = NUR_CACHE
)

save_data(tonalitaet, "tonalitaet", PATH$processed)
