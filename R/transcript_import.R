#' Build a FocusGroup object from a transcript or a session file
#'
#' [focus_group_from_transcript()] reads a transcript or session into
#' a [FocusGroup] object. Its `conversation_log` holds the turns in order.
#' Import and descriptive analysis run offline. Supply a model configuration
#' for [summarize_focus_group()] or to continue a discussion with
#' [run_focus_group_arms()].
#'
#' The function creates one lightweight agent per speaker for the roster used
#' by speaker-aware methods. An agent has a placeholder persona unless
#' `personas` or the file supplies one. A session cannot continue while a
#' participant has a placeholder persona.
#'
#' Set `moderator_id` when the transcript identifies the moderator. If it is
#' `NULL` and `data` has no `is_moderator` column, the function identifies
#' the moderator by speaker ID. The ID must be exactly "mod", "moderator",
#' "facilitator", or "interviewer", ignoring case and surrounding spaces.
#' IDs such as "Moderator 1" and "Modesto" do not match. Two matching speakers
#' are an error. If no speaker is the moderator, the function adds a
#' non-speaking "MOD" agent and reports this in a message. All speakers are
#' then analyzed as participants. Rows with a missing or blank speaker are
#' dropped with a warning. Rows with speaker "System" stay in the log but are
#' excluded from analyses, as is the simulator's own roster message.
#'
#' @param data A data frame with one row per turn, in order; the path of a
#'   session file (ending in `.jsonl`); a character vector of its lines; a
#'   `focus_group_result`; or a `FocusGroup`. A result or session object is
#'   read in the file format written by [format.focus_group_result()]. The
#'   returned object is separate and has no model configurations or runners.
#' @param speaker_col Character. Name of the column holding the speaker id.
#'   Default "speaker". For a data frame only.
#' @param text_col Character. Name of the column holding the utterance text.
#'   Default "text". Missing text becomes an empty utterance, with a warning
#'   giving the number of such turns. For a data frame only.
#' @param topic Character or `NULL`. The discussion topic, used by the
#'   model-dependent analyses and stored on the object. `NULL` keeps the
#'   topic of a session file and otherwise falls back to
#'   "Imported transcript".
#' @param moderator_id Character or `NULL`. Exact speaker id to treat as the
#'   moderator. When `NULL`, an `is_moderator` column or the exact aliases
#'   described above are used.
#' @param personas `NULL`, or a character vector of personas named by
#'   speaker id. These replace the placeholder or recorded personas of those
#'   speakers. A speaker needs a persona to speak in a continued session.
#'
#' @details
#' The reader keeps supplied message IDs, rounds and guide item numbers.
#' It also reads `is_moderator`, `phase`, `response_id`, `finish_reason`,
#' `sent_tokens`, `rec_tokens`, `total_tokens`, `duration_s`, `provider`,
#' `model`, `timestamp` and the list-column `metadata`.
#'
#' The reader gives messages IDs starting at 1 if you omit `message_id`.
#' It infers the moderator as described above. By default each moderator
#' turn starts a round. Each moderator line except an injection or a call on
#' a silent participant starts a guide item. Rounds and items start at zero
#' before the first moderator line. The default
#' phase is `"imported"`. Metadata defaults to an empty list and the other
#' fields to `NA`. Import adds no model calls.
#'
#' For data frames, speaker IDs serve as handles. The reader ignores
#' a separate `handle` column. Session files can specify handles.
#'
#' Supplied fields are checked rather than coerced. `message_id` must hold
#' distinct positive whole numbers increasing down the rows; `round`,
#' `item`, and the token counts nonnegative whole numbers; `duration_s`
#' nonnegative numbers; and `metadata` lists or `NULL`. Numbers stored as
#' text are accepted, and `NA` is allowed except in `message_id`. A value
#' that fails these checks is an error naming the column and its rows.
#'
#' An `is_moderator` column must hold `TRUE` or `FALSE` in every row, as
#' logical values or as the text "TRUE" and "FALSE". It must give each
#' speaker a single role, mark at most one speaker, and agree with
#' `moderator_id` when both are given. A column that marks no speaker means
#' the transcript has no moderator, and the aliases are not consulted.
#' "System" cannot be the moderator. If a participant is already named "MOD",
#' the placeholder moderator is named "MOD_2", or the next free suffix.
#'
#' Timestamps may be date-times, dates, numbers of seconds since 1970-01-01
#' UTC, or ISO 8601 text such as "2026-03-01", "2026-03-01 14:30:00", or
#' "2026-03-01T14:30:00.5-05:00". Text without an offset is read as UTC, and
#' all timestamps are stored in UTC. A timestamp that cannot be read becomes
#' `NA`, with one warning giving the number of such values.
#'
#' @section Session files:
#' A session file has one JSON object per line, each with a `type`; the file
#' `system.file("fg-session-spec.md", package = "FocusGroup")` describes the
#' format for a person or a language model converting a transcript.
#' [format.focus_group_result()] writes the file of a result. This function
#' reads it back with the roster, guide, turn-taking rule, and saved settings. It
#' also reads the summary and the routing, probe, injection, and call
#' records. The file does not contain the messages sent with each call.
#'
#' The session line stores the template set name, its text and the persona
#' rendering report when available. A custom flow cannot be rebuilt from its
#' name. The reader warns and uses round robin for the analysis object.
#' `records$info$flow_fallback` gives the recorded and substitute flows. The
#' record cannot be continued.
#'
#' Only `message` lines with `speaker_id` and `text` are required. The reader
#' groups errors from the same validation pass into a condition of class
#' `focusgroup_format_error`. Its `problems` field is a data frame with
#' `row` (the line), `field`, and `problem`. The format does not define
#' fields whose names start with `x_`. On a `session` or `item` line, the
#' reader keeps such fields without the prefix in the metadata or guide item,
#' as [format.focus_group_result()] writes them. The reader ignores extensions
#' outside the session and guide. Version 2 adds typed session settings and
#' response details. The reader accepts a byte-order mark and Windows line
#' endings. The function refuses paths to files that are not `.jsonl`, such
#' as CSV or RDS files. Read these files into R first.
#'
#' A file without `participant` lines takes its speakers from the messages,
#' with the moderator found as for a data frame. A message injected from an
#' outside voice (`metadata$injected`) never makes its speaker a participant.
#' For a file that records no run, such as a converted human transcript, each
#' moderator line becomes a guide item delivered as written. The item is
#' `generic_discussion` when a participant replies, `transition` when none
#' does, and `closing` when the last line has no reply. Call-ons are off,
#' handles are speaker IDs, and `max_participant_responses` is the longest run
#' of participant turns between moderator lines. The turn-taking rule is
#' round robin, continuing from the last speaker. These settings govern a
#' continuation. An imported transcript's record leaves unknown settings
#' missing, and its report describes only the discussion. A moderator line
#' that gives its `phase` gives its item that phase.
#'
#' A record saved without its session object from a run made by FocusGroup
#' 0.5.5 or earlier has no `item` lines or `flow_params`. The guide is rebuilt
#' from the moderator's recorded lines, with one item per guide line and the
#' phase recorded on that line. Every item is marked verbatim. If a line was
#' delivered verbatim, it supplies the item's text. If the moderator's model
#' generated a line, the guide text is unknown. A warning of class
#' `focusgroup_guide_rebuilt` names these items and says that a continuation
#' delivers their lines as recorded. The failure rule of `"desire_based"` is
#' read from the session line's `on_desire_failure`.
#'
#' @return A [FocusGroup] object with a populated `conversation_log`.
#' @seealso [analyze_focus_group()] to run the descriptive analyses in one
#'   call; [run_focus_group()] to simulate a discussion instead.
#' @examples
#' transcript <- data.frame(
#'   speaker = c("Chair", "Ana", "Ben", "Ana", "Chair", "Ben"),
#'   text = c(
#'     "Welcome, everyone. What do you make of the new library hours?",
#'     "They help working parents like me; evenings matter most.",
#'     "I see it differently. Mornings are now far too crowded.",
#'     "Crowded mornings still beat being locked out after work.",
#'     "Ben, say more about what changed in the mornings.",
#'     "Staff are stretched thin before noon, so lines are longer."
#'   )
#' )
#' # "Chair" is not one of the moderator aliases, so name the moderator.
#' fg <- focus_group_from_transcript(transcript, topic = "library hours",
#'                                   moderator_id = "Chair")
#' fg$analyze_participation_balance()$participation_stats
#' @export
focus_group_from_transcript <- function(data,
                                        speaker_col = "speaker",
                                        text_col = "text",
                                        topic = NULL,
                                        moderator_id = NULL,
                                        personas = NULL) {
  personas <- .fg_check_personas(personas)
  if (!is.null(topic) && (!is.character(topic) || length(topic) != 1L ||
                          is.na(topic) || !nzchar(trimws(topic)))) {
    stop("`topic` must be `NULL` or a non-empty character string.", call. = FALSE)
  }
  if (!is.null(moderator_id) &&
      (!is.character(moderator_id) || length(moderator_id) != 1L ||
       is.na(moderator_id) || !nzchar(trimws(moderator_id)))) {
    stop("`moderator_id` must be `NULL` or a non-empty character string.",
         call. = FALSE)
  }

  if (is.data.frame(data)) {
    if (!is.character(speaker_col) || length(speaker_col) != 1L ||
        is.na(speaker_col) || !nzchar(speaker_col)) {
      stop("`speaker_col` must name one column in `data`.", call. = FALSE)
    }
    if (!is.character(text_col) || length(text_col) != 1L ||
        is.na(text_col) || !nzchar(text_col)) {
      stop("`text_col` must name one column in `data`.", call. = FALSE)
    }
    if (!all(c(speaker_col, text_col) %in% names(data))) {
      stop("Columns '", speaker_col, "' and '", text_col,
           "' must both be present in `data`.", call. = FALSE)
    }
    messages <- .fg_import_rows(data, speaker_col, text_col, moderator_id)
    return(.fg_build_session(list(message = messages), topic, moderator_id, personas))
  }
  if (!identical(speaker_col, "speaker") || !identical(text_col, "text")) {
    stop("`speaker_col` and `text_col` apply to a data frame. A session file names ",
         "its fields `speaker_id` and `text`.", call. = FALSE)
  }
  lines <- if (inherits(data, "focus_group_result")) {
    format(data)
  } else if (inherits(data, "FocusGroup")) {
    format(.fg_object_result(data))
  } else if (is.character(data) && length(data)) {
    .fg_session_text(data)
  } else {
    stop("`data` must be a data frame with one row per turn, the path of a .jsonl ",
         "session file, a character vector of JSON lines, a focus_group_result, or ",
         "a FocusGroup.", call. = FALSE)
  }
  .fg_build_session(.fg_parse_session(lines), topic, moderator_id, personas)
}

.fg_import_error <- function(column, rows) {
  stop(sprintf("Column '%s' contains invalid values at source row(s) %s.",
               column, paste(utils::head(rows, 6L), collapse = ", ")), call. = FALSE)
}

.fg_import_timestamps <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(as.POSIXct(as.numeric(as.POSIXct(x)), origin = "1970-01-01", tz = "UTC"))
  }
  if (inherits(x, "Date")) return(as.POSIXct(x, tz = "UTC"))
  missing <- is.na(x)
  values <- rep(NA_real_, length(x))
  if (is.numeric(x) && !is.complex(x) && is.null(dim(x))) {
    values[is.finite(x)] <- x[is.finite(x)]
  } else if (is.character(x) || is.factor(x)) {
    x <- as.character(x)
    pattern <- paste0("^([0-9]{4}-[0-9]{2}-[0-9]{2})",
      "(?:[ T]([0-9]{2}:[0-9]{2}:[0-9]{2}(?:[.][0-9]+)?)",
      "(Z|[+-][0-9]{2}:?[0-9]{2})?)?$")
    for (i in which(!missing)) {
      hit <- regmatches(x[i], regexec(pattern, x[i], perl = TRUE))[[1]]
      if (!length(hit)) next
      clock <- if (nzchar(hit[3])) hit[3] else "00:00:00"
      parsed <- strptime(paste(hit[2], clock), "%Y-%m-%d %H:%M:%OS", tz = "UTC")
      if (is.na(parsed) || format(parsed, "%Y-%m-%d", tz = "UTC") != hit[2]) next
      offset <- 0
      if (nzchar(hit[4]) && hit[4] != "Z") {
        zone <- gsub(":", "", hit[4], fixed = TRUE)
        hours <- as.integer(substr(zone, 2, 3))
        minutes <- as.integer(substr(zone, 4, 5))
        if (hours > 23 || minutes > 59) next
        offset <- (hours * 60 + minutes) * 60 * if (substr(zone, 1, 1) == "-") -1 else 1
      }
      values[i] <- as.numeric(as.POSIXct(parsed)) - offset
    }
  }
  invalid <- !missing & is.na(values)
  if (any(invalid)) warning(sprintf(
    "%d nonmissing timestamp value(s) could not be parsed and were imported as NA.",
    sum(invalid)), call. = FALSE)
  as.POSIXct(values, origin = "1970-01-01", tz = "UTC")
}

# Decode data frame columns before the shared session reader assigns roles
# and reconstructs the guide.
.fg_import_rows <- function(data, speaker_col, text_col, moderator_id) {
  speakers <- as.character(data[[speaker_col]])
  keep <- !is.na(speakers) & nzchar(trimws(speakers))
  if (any(!keep)) warning(sprintf("Dropped %d row(s) with a missing or blank speaker.",
                                  sum(!keep)), call. = FALSE)
  source_rows <- which(keep)
  data <- data[keep, , drop = FALSE]
  speakers <- speakers[keep]
  n <- nrow(data)
  if (!n) stop("The transcript has no attributable turns.", call. = FALSE)
  invalid <- function(column, bad) .fg_import_error(column, source_rows[bad])
  number <- function(column, default, integer = TRUE, positive = FALSE) {
    if (!column %in% names(data)) return(rep(default, n))
    x <- data[[column]]
    if (is.factor(x)) x <- as.character(x)
    if (is.logical(x) && all(is.na(x))) x <- as.numeric(x)
    if ((!is.numeric(x) && !is.character(x)) || is.complex(x) || !is.null(dim(x))) {
      invalid(column, seq_len(n))
    }
    value <- suppressWarnings(as.numeric(x))
    bad <- !is.na(x) & (!is.finite(value) | value < if (positive) 1 else 0)
    bad <- bad | is.nan(value)
    if (integer) bad <- bad | (!is.na(value) & (value != floor(value) | value > .Machine$integer.max))
    if (positive) bad <- bad | is.na(value)
    if (any(bad)) invalid(column, which(bad))
    if (integer) as.integer(value) else value
  }
  character_field <- function(column, default = NA_character_) {
    if (!column %in% names(data)) return(rep(default, n))
    x <- data[[column]]
    if (!is.atomic(x) || !is.null(dim(x))) invalid(column, seq_len(n))
    as.character(x)
  }
  flags <- NULL
  if ("is_moderator" %in% names(data)) {
    x <- data$is_moderator
    if (is.factor(x)) x <- as.character(x)
    if (!is.logical(x) && !is.character(x)) invalid("is_moderator", seq_len(n))
    bad <- is.na(x) | !as.character(x) %in% c("TRUE", "FALSE")
    if (any(bad)) invalid("is_moderator", which(bad))
    flags <- as.character(x) == "TRUE"
    for (speaker in unique(speakers)) {
      if (length(unique(flags[speakers == speaker])) > 1L) {
        stop(sprintf("`is_moderator` assigns conflicting roles to speaker '%s'.", speaker), call. = FALSE)
      }
    }
    if (length(unique(speakers[flags])) > 1L) {
      stop("`is_moderator` must identify at most one moderator speaker.", call. = FALSE)
    }
  }
  if (!is.null(moderator_id)) {
    if (identical(moderator_id, "System")) stop("`moderator_id` cannot be 'System'.", call. = FALSE)
    if (!moderator_id %in% speakers) stop("`moderator_id` must identify a speaker in `data`.", call. = FALSE)
    expected <- speakers == moderator_id
    if (!is.null(flags) && any(flags != expected)) stop("`is_moderator` conflicts with `moderator_id`.", call. = FALSE)
    flags <- expected
  }
  if (!is.null(flags) && any(flags & speakers == "System")) stop("'System' cannot be the moderator.", call. = FALSE)
  text <- as.character(data[[text_col]])
  if (anyNA(text)) {
    warning(sprintf("%d utterance(s) with missing text were imported as empty text.", sum(is.na(text))), call. = FALSE)
    text[is.na(text)] <- ""
  }
  message_id <- number("message_id", NA_integer_, positive = TRUE)
  if (!"message_id" %in% names(data)) message_id <- seq_len(n)
  bad_id <- which(duplicated(message_id) | c(FALSE, diff(message_id) <= 0))
  if (length(bad_id)) invalid("message_id", bad_id)
  if ("timestamp" %in% names(data) &&
      (!is.null(dim(data$timestamp)) ||
       (is.list(data$timestamp) && !inherits(data$timestamp, "POSIXt")))) {
    invalid("timestamp", seq_len(n))
  }
  fields <- list(message_id = message_id, .row = source_rows,
    round = if ("round" %in% names(data)) number("round", NA_integer_),
    item = if ("item" %in% names(data)) number("item", NA_integer_),
    speaker_id = speakers, is_moderator = flags, text = text,
    phase = character_field("phase", "imported"),
    response_id = character_field("response_id"), finish_reason = character_field("finish_reason"),
    sent_tokens = number("sent_tokens", NA_integer_), rec_tokens = number("rec_tokens", NA_integer_),
    total_tokens = number("total_tokens", NA_integer_), duration_s = number("duration_s", NA_real_, integer = FALSE),
    provider = character_field("provider"), model = character_field("model"),
    timestamp = if ("timestamp" %in% names(data)) .fg_import_timestamps(data$timestamp) else
      as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC"))
  fields <- Filter(Negate(is.null), fields)
  metadata <- if ("metadata" %in% names(data)) data$metadata else rep(list(list()), n)
  # A nested data frame, as jsonlite::fromJSON() makes of an array of
  # objects, is a list of columns, not of rows.
  if (is.data.frame(metadata) || !is.null(dim(metadata))) {
    stop(sprintf(paste("Column 'metadata' is a table, not a list with one list (or NULL)",
                       "per row, at source row(s) %s."),
                 paste(utils::head(source_rows, 6L), collapse = ", ")), call. = FALSE)
  }
  if (!is.list(metadata)) invalid("metadata", seq_len(n))
  bad <- which(!vapply(metadata, function(x) is.null(x) || is.list(x), logical(1)))
  if (length(bad)) invalid("metadata", bad)
  lapply(seq_len(n), function(i) {
    row <- lapply(fields, function(x) x[i])
    row$metadata <- metadata[[i]] %||% list()
    row
  })
}
