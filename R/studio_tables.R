# Session and analysis tables for the studio and the offline download.
.fg_transcript_csv <- function(transcript) {
  transcript <- as.data.frame(transcript, stringsAsFactors = FALSE)
  keep <- vapply(transcript, function(column) {
    is.atomic(column) && !is.list(column)
  }, logical(1))
  transcript[, keep, drop = FALSE]
}

.fg_studio_diagnostics <- function(result) {
  if (length(result$actions)) {
    return(do.call(rbind, lapply(result$actions, function(a) {
      calls <- result$calls[a$call_ids, , drop = FALSE]
      data.frame(action = a$type, model = a$model, complete = a$complete,
                 calls = nrow(calls), .fg_studio_diagnostics(list(calls = calls)))
    })))
  }
  # A continuation inherits calls that belong to the original session.
  prefix <- result$metadata$branch$prefix_calls %||% 0L
  replies <- .fg_responses(result$calls)
  if (prefix) replies <- replies[-seq_len(prefix)]
  details <- LLMR.shiny::diagnostics_table(list(response = replies))
  known <- length(replies) && all(vapply(replies, function(r) is.data.frame(r$adjustments), TRUE))
  data.frame(served_model = details$served_model %||% NA_character_,
             not_sent = details$not_sent %||% if (known) "none" else NA_character_,
             reused_calls = details$reused_calls %||% NA_integer_)
}

# Compare the first model-written participant reply after each cut.
.fg_experiment_responses <- function(sessions) {
  rows <- lapply(sessions, function(x) {
    m <- x$metadata
    tr <- fg_turns(x)
    first <- which(tr$message_id > m$branch$prefix_last_message_id &
                   !tr$is_moderator & !tr$injected)[1]
    if (is.na(first)) return(NULL)
    data.frame(arm_label = m$branch$arm, run_id = m$group_id %||% 1L,
      speaker_id = tr$speaker_id[first], words = tr$words[first],
      response_text = x$transcript$text[match(tr$message_id[first], x$transcript$message_id)])
  })
  do.call(rbind, unname(rows))
}

.fg_experiment_summary <- function(responses) {
  words <- responses$words
  ids <- unique(responses$arm_label)
  do.call(rbind, lapply(ids, function(id) {
    keep <- responses$arm_label == id
    values <- words[keep]
    data.frame(
      arm = id,
      runs = length(values),
      mean_words = mean(values),
      sd_words = if (length(values) > 1L) stats::sd(values) else NA_real_,
      min_words = min(values),
      max_words = max(values),
      stringsAsFactors = FALSE
    )
  }))
}

.fg_timing_stats <- function(transcript) {
  df <- if (is.data.frame(transcript)) transcript else .fg_transcript_data(transcript)
  times <- .fg_import_timestamps(df$timestamp)
  times <- times[!is.na(times)]
  wall <- if (length(times) >= 2L) as.numeric(diff(range(times)), units = "secs") else NA_real_
  id <- as.character(df$speaker_id)
  duration <- as.numeric(df$duration_s)
  keep <- is.finite(duration) & !is.na(id) & nzchar(id) & id != "System"
  speakers <- unique(id[keep])
  values <- split(duration[keep], factor(id[keep], levels = speakers))
  stats <- data.frame(speaker_id = speakers, messages_timed = lengths(values),
    total_seconds = vapply(values, sum, 0), mean_seconds = vapply(values, mean, 0),
    row.names = NULL, stringsAsFactors = FALSE)
  list(wall_seconds = wall, speaker_stats = stats, has_wall_time = is.finite(wall),
       has_durations = nrow(stats) > 0L)
}

.fg_analysis_issue_table <- function(analysis) {
  issues <- as.data.frame(analysis$issues, stringsAsFactors = FALSE)
  if (!nrow(issues)) return(issues)
  skipped <- vapply(issues$component, function(component) {
    if (identical(component, "topics")) return(!length(analysis$topics))
    if (identical(component, "tfidf")) return(!nrow(analysis$tfidf))
    if (identical(component, "readability")) {
      return(!nrow(analysis$readability))
    }
    if (identical(component, "plots")) return(!length(analysis$plots))
    if (startsWith(component, "plots.")) {
      plots <- if (is.list(analysis$plots)) names(analysis$plots) else analysis$plots
      return(!sub("^plots[.]", "", component) %in% plots)
    }
    FALSE
  }, logical(1))
  data.frame(
    status = ifelse(skipped, "Skipped", "Limited"),
    component = issues$component,
    reason = issues$reason,
    stringsAsFactors = FALSE
  )
}

.fg_analysis_tables <- function(a, top_n) {
  terms <- as.data.frame(a$tfidf)
  keep <- !is.na(terms$speaker_id) & nzchar(trimws(terms$speaker_id)) &
    !is.na(terms$term) & nzchar(trimws(terms$term)) & is.finite(terms$tf_idf)
  terms <- terms[keep, , drop = FALSE]
  speaker <- match(terms$speaker_id, unique(terms$speaker_id))
  terms <- terms[order(speaker, -terms$tf_idf, terms$term), , drop = FALSE]
  terms$rank <- sequence(tabulate(speaker))
  terms <- terms[terms$rank <= top_n, c("speaker_id", "rank", "term", "tf_idf")]
  rownames(terms) <- NULL
  names(terms) <- c("Speaker", "Rank", "Term", "TF-IDF")
  list(basic_stats = as.data.frame(a$basic_stats$speaker_stats),
       topic_labels = a$topics$topic_labels, topic_terms = a$topics$top_terms,
       document_topics = a$topics$document_topics, tfidf = terms,
       readability = a$readability, issues = .fg_analysis_issue_table(a))
}
