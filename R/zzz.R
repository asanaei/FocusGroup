#' FocusGroup: Simulated Moderated Discussions
#' @docType package
#' @name FocusGroup-package
#' @keywords internal
#'
#' @description
#' FocusGroup simulates moderated discussions with language model participants.
#' A [FocusGroup] object advances a moderator script, selects participant
#' speakers, and stores each message in a structured conversation log. It can
#' also hold an imported transcript for analysis.
#'
#' @details
#' [run_focus_group()] runs a guide with a prepared roster or with participants
#' built from respondent data. Its default roster draws from a United States
#' survey. [run_focus_group_arms()]
#' compares continuations of a shared discussion. See [run_focus_group()]
#' for the design choices and limits of a simulation.
#'
#' Use [focus_group_from_transcript()] to import a transcript and
#' [analyze_focus_group()] for offline statistics. [summarize_focus_group()]
#' asks a model for claims with citations to the discussion.
#'
#' [LLMR::llm_config()] selects a model. A prepared roster can supply
#' the configuration. Pass a function as `.runner` for scripted replies.
#'
#' @keywords package focus-group llm simulation qualitative-research
"_PACKAGE"


# Set package options on load without overriding user choices
#' @noRd
.onLoad <- function(libname, pkgname) {
  op <- options()
  op.focusgroup <- list(
    focusgroup.seed = getOption("focusgroup.seed", NA_integer_),
    focusgroup.max_participant_responses = getOption("focusgroup.max_participant_responses", 2L)
  )
  toset <- !(names(op.focusgroup) %in% names(op))
  if (any(toset)) options(op.focusgroup[toset])
  invisible()
}
