# Gemeinsamer LLM-Aufruf für Tonalität und Begründungstiefe. Antworten werden
# anhand von Prompt, Text, Schema und Modellparametern versioniert gecacht.

LLM <- list(
  modell      = "gpt-4o-mini-2024-07-18",
  temperatur  = 0,
  seed        = 20260907L,   # nur bestmoegliche, keine garantierte Reproduzierbarkeit
  endpunkt    = "https://api.openai.com/v1/chat/completions",
  key_var     = "OPENAI_API_KEY",  # Name des Eintrags in ~/.Renviron
  max_versuche = 5L,
  fortschritt = 25L,       # Konsolenzeile nach je so vielen Kommentaren
  pause       = 0.05,        # Sekunden zwischen zwei echten Aufrufen
  timeout     = 60
)

read_prompt <- function(name) {
  f <- file.path(PATH$prompts, paste0(name, ".txt"))
  assert(file.exists(f), paste("Promptdatei fehlt:", f))
  zeilen <- readLines(f, warn = FALSE, encoding = "UTF-8")
  zeilen <- zeilen[!(seq_along(zeilen) > length(zeilen) - 1L & str_trim(zeilen) == "")]
  letzte <- str_trim(zeilen[length(zeilen)])
  assert(str_detect(letzte, "^Kommentar:"),
         paste0("letzte Zeile von ", f, " ist nicht die Platzhalterzeile ",
                "'Kommentar: \"\"', sondern: ", letzte))
  str_trim(paste(zeilen[-length(zeilen)], collapse = "\n"))
}

llm_hash <- function(system_prompt, text, schema, modell, temperatur, seed) {
  digest::digest(
    list(system = system_prompt,
         user   = text,
         schema = jsonlite::toJSON(schema, auto_unbox = TRUE),
         modell = modell,
         temperatur = temperatur,
         seed = seed),
    algo = "sha256"
  )
}

llm_cache_pfad <- function(hash) file.path(PATH$cache, paste0(hash, ".json"))

llm_cache_lesen <- function(hash) {
  f <- llm_cache_pfad(hash)
  if (!file.exists(f)) return(NULL)
  eintrag <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE),
                      error = function(e) NULL)
  if (is.null(eintrag$inhalt)) return(NULL)  # halb geschriebene Datei ignorieren
  eintrag
}

llm_cache_schreiben <- function(hash, eintrag) {
  f <- llm_cache_pfad(hash)
  tmp <- paste0(f, ".tmp")   # erst schreiben, dann umbenennen: nie halbe Dateien
  jsonlite::write_json(eintrag, tmp, auto_unbox = TRUE, pretty = TRUE, null = "null")
  file.rename(tmp, f)
  invisible(f)
}

llm_json <- function(system_prompt, text, schema, schema_name,
                     modell = LLM$modell, temperatur = LLM$temperatur,
                     seed = LLM$seed, nur_cache = FALSE) {

  hash <- llm_hash(system_prompt, text, schema, modell, temperatur, seed)

  eintrag <- llm_cache_lesen(hash)
  if (!is.null(eintrag)) {
    return(list(inhalt = eintrag$inhalt, roh = eintrag$roh,
                aus_cache = TRUE, usage = eintrag$usage, hash = hash))
  }
  if (isTRUE(nur_cache)) {
    stop("nur_cache = TRUE, aber kein Cache-Eintrag fuer Hash ", substr(hash, 1, 12),
         call. = FALSE)
  }

  antwort <- llm_anfrage(system_prompt, text, schema, schema_name,
                         modell, temperatur, seed)

  llm_cache_schreiben(hash, list(
    hash       = hash,
    zeit       = format(Sys.time(), tz = "UTC", usetz = TRUE),
    modell     = modell,
    temperatur = temperatur,
    seed       = seed,
    schema     = schema_name,
    kommentar  = text,          # zum Nachvollziehen, welche Antwort wozu gehoert
    inhalt     = antwort$inhalt,
    roh        = antwort$roh,
    usage      = antwort$usage
  ))

  if (LLM$pause > 0) Sys.sleep(LLM$pause)
  c(antwort, list(aus_cache = FALSE, hash = hash))
}

llm_anfrage <- function(system_prompt, text, schema, schema_name,
                        modell, temperatur, seed) {

  attrappe <- getOption("llm.attrappe", NULL)
  if (is.function(attrappe)) {
    inhalt <- attrappe(system_prompt, text)
    return(list(inhalt = inhalt,
                roh = jsonlite::toJSON(inhalt, auto_unbox = TRUE),
                usage = NULL))
  }

  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("Paket httr2 fehlt. install.packages(\"httr2\")", call. = FALSE)
  }

  key <- Sys.getenv(LLM$key_var, "")
  if (!nzchar(key)) {
    stop("Kein API-Key: ", LLM$key_var, " ist leer. Eintrag in ~/.Renviron ",
         "setzen (", LLM$key_var, "=sk-...) und R neu starten.", call. = FALSE)
  }

  body <- list(
    model = modell,
    temperature = temperatur,
    seed = seed,
    messages = list(
      list(role = "system", content = system_prompt),
      list(role = "user",   content = text)
    ),
    response_format = list(
      type = "json_schema",
      json_schema = list(name = schema_name, strict = TRUE, schema = schema)
    )
  )

  resp <- httr2::request(LLM$endpunkt) |>
    httr2::req_auth_bearer_token(key) |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_timeout(LLM$timeout) |>
    httr2::req_retry(
      max_tries = LLM$max_versuche,
      backoff = function(i) min(60, 2^i),
      is_transient = function(resp) {
        httr2::resp_status(resp) %in% c(408L, 409L, 425L, 429L, 500L, 502L, 503L, 504L)
      }
    ) |>
    httr2::req_perform()

  out <- httr2::resp_body_json(resp)
  wahl <- out$choices[[1]]

  if (!is.null(wahl$message$refusal)) {
    stop("Modell hat die Antwort verweigert: ", wahl$message$refusal, call. = FALSE)
  }
  if (!identical(wahl$finish_reason, "stop")) {
    stop("Antwort unvollstaendig, finish_reason = ", wahl$finish_reason, call. = FALSE)
  }

  roh <- wahl$message$content
  list(inhalt = jsonlite::fromJSON(roh, simplifyVector = FALSE),
       roh = roh,
       usage = out$usage)
}

llm_lauf <- function(texte, system_prompt, schema, schema_name, ...) {
  n <- length(texte)
  ergebnisse <- vector("list", n)
  n_cache <- 0L
  n_fehler <- 0L
  t0 <- Sys.time()

  for (i in seq_len(n)) {
    r <- tryCatch(
      llm_json(system_prompt, texte[i], schema, schema_name, ...),
      error = function(e) list(inhalt = NULL, roh = NA_character_,
                               aus_cache = FALSE, fehler = conditionMessage(e))
    )
    ergebnisse[[i]] <- r
    if (isTRUE(r$aus_cache)) n_cache <- n_cache + 1L
    if (!is.null(r$fehler))  n_fehler <- n_fehler + 1L

    if (i %% LLM$fortschritt == 0L || i == n) {
      sek <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      rest <- if (i > 0) sek / i * (n - i) else 0
      say(sprintf("%5d / %d   Cache: %-5d Fehler: %-4d  Rest ca. %4.1f min",
                  i, n, n_cache, n_fehler, rest / 60))
      flush.console()   # sonst haengt die Ausgabe in RStudio hinterher
    }
  }

  attr(ergebnisse, "n_cache")  <- n_cache
  attr(ergebnisse, "n_fehler") <- n_fehler
  ergebnisse
}

classify_comments <- function(comments, prompt_name, schema_name, levels,
                              variable, description, nur_cache = FALSE) {
  prompt <- read_prompt(prompt_name)
  schema <- list(
    type = "object",
    properties = list(score = list(type = "integer", enum = I(levels),
                                   description = description)),
    required = I("score"),
    additionalProperties = FALSE
  )

  coded <- comments |>
    filter(has_comment) |>
    arrange(thesis_id, rater, category)

  responses <- llm_lauf(coded$comment, prompt, schema, schema_name,
                        nur_cache = nur_cache)
  failed <- vapply(responses, \(x) is.null(x$inhalt), logical(1))
  if (any(failed)) {
    messages <- unique(vapply(responses[failed], `[[`, character(1), "fehler"))
    stop("LLM-Kodierung unvollständig: ", paste(head(messages, 3), collapse = " | "),
         call. = FALSE)
  }

  coded[[variable]] <- vapply(responses, \(x) as.integer(x$inhalt$score), integer(1))
  result <- comments |>
    select(thesis_id, rater, category) |>
    left_join(select(coded, thesis_id, rater, category, all_of(variable)),
              by = c("thesis_id", "rater", "category")) |>
    arrange(thesis_id, rater, category)

  values <- result[[variable]]
  assert(nrow(result) == nrow(comments), "LLM-Ergebnis hat eine falsche Zeilenzahl")
  assert(!anyDuplicated(result[c("thesis_id", "rater", "category")]),
         "LLM-Ergebnis hat doppelte Schlüssel")
  assert(all(is.na(values) == !comments$has_comment),
         "LLM-Wert und Kommentarverfügbarkeit widersprechen sich")
  assert(all(values[!is.na(values)] %in% levels), "LLM-Wert liegt außerhalb der Skala")
  result
}

for (p in c("digest", "jsonlite")) {
  assert(requireNamespace(p, quietly = TRUE),
         paste0("Paket ", p, " fehlt. install.packages(\"", p, "\")"))
}
assert(dir.exists(PATH$cache), "cache/ fehlt -- 00_setup.R zuerst sourcen")
assert(nzchar(LLM$modell) && !grepl("^gpt-4o-mini$", LLM$modell),
       "LLM$modell muss eine feste Modellversion sein, nicht der Alias")
