#' Describe a focus group result
#'
#' [LLMR::report()] returns a methods paragraph. [LLMR::diagnostics()]
#' returns a tibble of counts. For sessions, diagnostics count messages
#' without the roster, calls including retries, failed calls, and calls with
#' an unknown finish reason. For arms results, they give one row per arm
#' with its prefix included. For summaries, they count claims and checks;
#' for analyses, speakers and issues. The default reports for simulations,
#' arms, and model summaries list served models and settings LLMR dropped.
#' Missing call details appear as unknown.
#'
#' @param x A session, an arms result, a summary, or an analysis.
#' @param ... Unused.
#' @return A character string for a report or a tibble for diagnostics.
#' @examples
#' group <- focus_group_from_transcript(data.frame(
#'   speaker = c("Moderator", "Ana"),
#'   text = c("When do you visit?", "After school.")))
#' LLMR::diagnostics(group)
#' cat(LLMR::report(group))
#' @importFrom LLMR report diagnostics
#' @export
diagnostics.focus_group_result <- function(x, ...) {
  records <- if ("versions" %in% names(x$metadata) || isTRUE(nrow(x$calls) > 0L)) x$calls
  dplyr::tibble(
    participants = x$metadata$n_participants %||% if (is.data.frame(x$participants)) {
      sum(!x$participants$is_moderator)
    } else NA_integer_,
    messages = sum(x$transcript$speaker_id != "System"),
    calls = if (is.data.frame(records)) nrow(records) else NA_integer_,
    failed = if (!is.null(records$error)) sum(!is.na(records$error)) else NA_integer_,
    truncated = if (!is.null(records$finish_reason)) sum(!.fg_complete(records$finish_reason)) else NA_integer_,
    unknown_finish = if (!is.null(records$finish_reason)) sum(is.na(.fg_complete(records$finish_reason))) else NA_integer_,
    not_applied = if ("checks" %in% names(x$metadata)) length(x$metadata$checks) else NA_integer_,
    usage_unknown = x$usage$unknown %||% NA_real_,
    complete = x$metadata$complete %||% NA,
    template_set = x$metadata$template_set %||% NA_character_)
}

#' @rdname diagnostics.focus_group_result
#' @export
diagnostics.FocusGroup <- function(x, ...) {
  diagnostics(.fg_object_result(x))
}

#' @rdname diagnostics.focus_group_result
#' @export
diagnostics.focus_group_arms <- function(x, ...) {
  groups <- x$groups %||% list(x)
  dplyr::bind_rows(lapply(seq_along(groups), function(i) {
    g <- groups[[i]]
    rows <- if (length(g$arms)) dplyr::bind_rows(lapply(g$arms, diagnostics), .id = "arm") else
      dplyr::mutate(diagnostics(g$prefix), arm = NA_character_)
    rows$group_id <- g$metadata$group_id %||% i
    rows
  }))
}

#' @rdname diagnostics.focus_group_result
#' @export
diagnostics.focus_group_summary <- function(x, ...) {
  dplyr::tibble(calls = nrow(x$calls), claims = nrow(x$claims), rejected = nrow(x$rejected),
                failed_checks = sum(x$checks$passed %in% FALSE),
                not_applied = sum(is.na(x$checks$passed)), complete = x$metadata$complete,
                template_set = x$metadata$template_set %||% NA_character_)
}

#' @rdname diagnostics.focus_group_result
#' @export
diagnostics.focus_group_analysis <- function(x, ...) {
  dplyr::tibble(speakers = nrow(x$basic_stats$speaker_stats), issues = nrow(x$issues),
                template_set = attr(x, "template_set") %||% NA_character_)
}

.fg_report_status <- function(meta) {
  if (isTRUE(meta$complete)) "complete" else if (isFALSE(meta$complete)) "incomplete" else "unknown"
}

# LLMR can trim a list instead of dropping it, and a request hook can put
# back a setting that LLMR dropped.
.fg_not_sent <- function(changes) {
  last <- changes[!duplicated(changes$param, fromLast = TRUE), ]
  whole <- last$action == "dropped" & is.na(last[["sent"]] %||% NA)
  setdiff(last$param[whole], names(attr(changes, "settings", exact = TRUE)))
}

.fg_report_calls <- function(replies) {
  models <- vapply(replies, function(r) r$model_version, character(1))
  known <- vapply(replies, function(r) is.data.frame(r$adjustments), TRUE)
  dropped <- unlist(lapply(replies[known], function(r) .fg_not_sent(r$adjustments)))
  if (!all(known)) dropped <- c(dropped, NA_character_)
  describe <- function(values) {
    if (!length(replies)) return("unknown")
    if (!length(values)) return("none")
    values[is.na(values) | !nzchar(values)] <- "unknown"
    paste(unique(values), collapse = ", ")
  }
  list(served_models = describe(models), not_sent = describe(dropped))
}

#' @rdname diagnostics.focus_group_result
#' @export
report.focus_group_result <- function(x, ...) {
  m <- x$metadata
  d <- diagnostics(x)
  if (!"versions" %in% names(m)) {
    templates <- get_default_prompt_templates()
    text <- replace_placeholders_known(m$prompt_templates$report_transcript %||% templates$report_transcript,
                                       list(messages = d$messages, participants = d$participants))
    if (!is.null(m$topic) && !is.na(m$topic)) {
      topic <- m$prompt_templates$report_transcript_topic %||% templates$report_transcript_topic
      text <- paste(text, replace_placeholders_known(topic, list(topic = m$topic)))
    }
    return(text)
  }
  models <- unique(x$participants$model)
  models <- models[!is.na(models)]
  replace_placeholders_known(m$prompt_templates$report_session %||% get_default_prompt_templates()$report_session,
    c(.fg_report_calls(.fg_responses(x$calls)),
      list(topic = m$topic %|NA|% "an unrecorded topic", participants = d$participants,
         models = if (length(models)) paste(models, collapse = ", ") else "not recorded",
         flow = gsub("_", " ", m$flow %|NA|% "unrecorded", fixed = TRUE), template_set = d$template_set %|NA|% "not recorded",
         messages = d$messages, calls = d$calls %|NA|% "an unknown number of",
         status = .fg_report_status(m))))
}

#' @rdname diagnostics.focus_group_result
#' @export
report.FocusGroup <- function(x, ...) {
  report(.fg_object_result(x))
}

#' @rdname diagnostics.focus_group_result
#' @export
report.focus_group_arms <- function(x, ...) {
  m <- x$metadata
  sessions <- unlist(lapply(x$groups %||% list(x), function(g) c(list(g$prefix), g$arms)),
                     recursive = FALSE)
  replies <- unlist(lapply(sessions, function(s) .fg_responses(s$calls)), recursive = FALSE)
  replace_placeholders_known(m$prompt_templates$report_arms %||% get_default_prompt_templates()$report_arms,
    c(.fg_report_calls(replies),
      list(topic = m$topic, groups = length(x$groups %||% list(x)), arms = length(m$arms),
           template_set = m$template_set %|NA|% "not recorded", status = .fg_report_status(m))))
}

#' @rdname diagnostics.focus_group_result
#' @export
report.focus_group_summary <- function(x, ...) {
  m <- x$metadata
  replace_placeholders_known(m$report_template %||% get_default_prompt_templates()$report_summary,
    c(.fg_report_calls(.fg_responses(x$calls)),
      list(model = m$model, by = m$by, claims = nrow(x$claims), rejected = nrow(x$rejected),
           template_set = m$template_set %|NA|% "not recorded", status = .fg_report_status(m))))
}

#' @rdname diagnostics.focus_group_result
#' @export
report.focus_group_analysis <- function(x, ...) {
  d <- diagnostics(x)
  replace_placeholders_known(attr(x, "report_template") %||% get_default_prompt_templates()$report_analysis,
    list(speakers = d$speakers, issues = d$issues,
         template_set = d$template_set %|NA|% "not recorded"))
}
