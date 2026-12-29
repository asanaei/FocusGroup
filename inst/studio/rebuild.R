# Unzip the archive, open R in that folder and run source("rebuild.R").
# The tables use the saved replies. This script makes no model calls.
settings <- readRDS("settings.rds")
run <- settings$run
if (!is.null(run) && run$status != "finished") {
  cat(sprintf("Run %s. The studio made %d of %d allowed calls for %d planned %s.\n",
              run$status, run$calls, run$max_calls, run$n_groups,
              if (run$n_groups == 1L) "group" else "groups"))
  for (arm in names(run$arms)) {
    cat("Arm", arm, "\n")
    for (line in run$arms[[arm]]) {
      cat("  Before participant turn", line$at$value, "from", line$from, "-", line$text, "\n")
    }
  }
}
seed <- scan("seed.txt", integer(), quiet = TRUE)
sessions <- lapply(settings$files, FocusGroup::focus_group_from_transcript)
# A demo or a stop before the first call leaves an empty log.
log <- if (file.size("log.jsonl") > 0) LLMR::llm_log_read("log.jsonl")

# Session names follow the group and arm labels in the studio.
results <- lapply(sessions, FocusGroup:::.fg_object_result)
tables <- list()
tables$transcripts <- lapply(results, function(x) {
  tr <- x$transcript
  if (settings$mode == "demo") {
    return(LLMR.shiny::annotate_demo_result(data.frame(speaker = tr$speaker_id, text = tr$text)))
  }
  tr[c("message_id", "round", "speaker_id", "text")]
})
if (settings$mode != "demo") {
  tables$diagnostics <- lapply(results, FocusGroup:::.fg_studio_diagnostics)
  tables$timing <- lapply(results, function(x) FocusGroup:::.fg_timing_stats(x$transcript)$speaker_stats)
  tables$usage <- lapply(results, function(x) x$usage)
}
if (settings$mode == "continuation") {
  # Only the first generated participant reply after the cut enters the comparison.
  tables$responses <- FocusGroup:::.fg_experiment_responses(results)
  if (!is.null(tables$responses)) {
    tables$experiment_summary <- FocusGroup:::.fg_experiment_summary(tables$responses)
  }
}
if (settings$mode == "analysis") {
  # The archive includes the fitted tables, even if you lack the analysis packages.
  saved <- readRDS("analysis.rds")
  tables$transcripts <- lapply(results, function(x) FocusGroup:::.fg_transcript_csv(x$transcript))
  if (!is.null(saved$analysis)) {
    tables <- c(tables, FocusGroup:::.fg_analysis_tables(saved$analysis, saved$top_n))
  }
  if (!is.null(saved$calls)) tables$action <- FocusGroup:::.fg_studio_diagnostics(saved)
  tables$checks <- saved$checks
  tables$summaries <- saved$summaries
  if (saved$demo) {
    stamp <- function(x) {
      if (is.data.frame(x)) return(LLMR.shiny::annotate_demo_result(x))
      if (is.list(x)) return(lapply(x, stamp))
      x
    }
    tables <- stamp(tables)
  }
}

# Inspect tables in R or open this file with readRDS("tables.rds").
saveRDS(tables, "tables.rds")
