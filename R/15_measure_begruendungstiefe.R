# Begründungstiefe je vorhandenem Kommentar: ordinale Skala 1 bis 5 ----------

source("R/00_setup.R")
source("R/00_llm.R")

comments <- readRDS(file.path(PATH$interim, "comments_long.rds"))
NUR_CACHE <- identical(tolower(Sys.getenv("LLM_NUR_CACHE", "false")), "true")

begruendungstiefe <- classify_comments(
  comments = comments,
  prompt_name = "begruendungstiefe_prompt",
  schema_name = "begruendungstiefe",
  levels = TIEFE_STUFEN,
  variable = "tiefe",
  description = paste("Begruendungstiefe des Kommentars,",
                      "1 = reine Behauptung bis 5 = fachlich eingeordnet"),
  nur_cache = NUR_CACHE
)

save_data(begruendungstiefe, "begruendungstiefe", PATH$processed)
