study_config <- LLMR::llm_config("openai", "study-model")
readers <- data.frame(age = c(28, 51))

# Each call takes the next reply, optionally with usage or a failure.
scripted <- function(...) {
  replies <- list(...)
  i <- 0L
  function(experiments, ...) {
    i <<- i + 1L
    reply <- replies[[i]]
    if (inherits(reply, "error")) stop(reply)
    if (is.character(reply)) reply <- list(response_text = reply)
    for (field in names(reply)) experiments[[field]] <- reply[[field]]
    experiments
  }
}

one_question <- function(.runner, flow = "round_robin", max_participant_responses = 2,
                         question = "Which hours work for you?", ...) {
  run_focus_group(
    "Library hours", study_config, 2, demographics = readers,
    guide = list(Engagement = question), moderator_verbatim = TRUE,
    flow = flow, max_participant_responses = max_participant_responses,
    call_on_silent = "none", final_summary = FALSE, seed = 14,
    verbose = FALSE, .runner = .runner, ...)
}

message_text <- function(messages) {
  paste(vapply(messages, `[[`, character(1), "content"), collapse = "\n")
}

discussion <- data.frame(
  speaker = c("Moderator", "Ana", "Ben"),
  text = c("When should we open?", "I need evening hours.", "I prefer early mornings.")
)

participant_reply <- function(speaker, message_id, quote) {
  claim <- list(
    id = 1, unit = speaker, kind = "position", status = "stated",
    text = paste(speaker, "expressed a preference about hours."),
    speakers = list(speaker), evidence = list(message_id), context = list(),
    quotes = list(list(message_id = message_id, speaker = speaker, text = quote)))
  body <- list(claims = list(claim), levels = list(brief = list(1)))
  list(response_text = as.character(jsonlite::toJSON(body, auto_unbox = TRUE)),
       finish_reason = "stop")
}
