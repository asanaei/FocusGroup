# Run a focus group about public libraries and tabulate the discussion.
# Running this script sends model requests that the provider may bill.
# The guide uses three participants and one reply per question.

run_focusgroup_demo <- function(provider = Sys.getenv("LLMR_DEMO_PROVIDER", "groq"),
                                model = Sys.getenv("LLMR_DEMO_MODEL", "openai/gpt-oss-20b"),
                                n_participants = 3L) {
  stopifnot(requireNamespace("FocusGroup", quietly = TRUE))
  library(FocusGroup)

  cfg <- LLMR::llm_config(provider, model)

  res <- run_focus_group(
    topic = "public libraries",
    config = cfg,
    n_participants = n_participants,
    guide = list(
      Opening = "Welcome the participants and state the ground rules.",
      Exploration = "Which public library priority matters most, and why?",
      Closing = "Thank the participants and close the discussion."
    ),
    flow = "round_robin",
    seed = 110,
    verbose = FALSE,
    max_participant_responses = 1L
  )

  analysis <- analyze_focus_group(res, include_plots = FALSE)
  list(result = res, analysis = analysis, config = cfg)
}

if (sys.nframe() == 0L) {
  res <- run_focusgroup_demo()
  cat("\n==== FocusGroup transcript (message | speaker | text) ====\n")
  tr <- res$result$transcript
  if (nrow(tr)) {
    for (i in seq_len(nrow(tr))) {
      cat(sprintf("[%s] %s: %s\n", tr$message_id[i], tr$speaker_id[i],
                  substr(tr$text[i], 1, 160)))
    }
  }
  cat("\n==== usage ====\n")
  print(res$result$usage)
  cat("\n==== basic stats ====\n")
  print(res$analysis$basic_stats)
}
