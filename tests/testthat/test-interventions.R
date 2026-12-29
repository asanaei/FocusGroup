test_that("A private rating gets one retry and stays out of the discussion", {
  probe <- fg_probe("Rate the change", "start", scale = c(1, 7))
  expect_warning(x <- one_question(
    scripted("3 or 4", "5/7", "At least 6", "9", "Mornings.", "Evenings."),
    probes = probe))
  expect_identical(x$probes$agent_id, c("P1", "P2"))
  expect_equal(x$probes$value, c(5, NA))
  expect_equal(x$probes$attempts, c(2, 2))
  expect_identical(x$probes$answer, c("5/7", "9"))
  expect_identical(x$calls$raw_text[x$probes$call_id], x$probes$answer)
  public <- x$calls$messages[x$calls$call_type == "participant"]
  expect_length(public, 2)
  expect_false(any(grepl("Rate the change|5/7", vapply(public, message_text, ""))))
  expect_identical(x$transcript$text[-(1:2)], c("Mornings.", "Evenings."))
})

test_that("A participants-only message reaches the speakers and stays hidden from the moderator", {
  note <- "Staff overtime costs double."
  x <- run_focus_group(
    "Hours", study_config, 2, demographics = readers, flow = "round_robin",
    guide = list(Engagement = "When?", Closing = "Thank the group."),
    injections = fg_injection(note, fg_after_item(1), visibility = "participants"),
    final_summary = FALSE, verbose = FALSE,
    .runner = scripted("When?", "Morning.", "Evening.", "Thank you."))
  expect_identical(x$transcript$text[x$injections$message_id], note)
  seen <- grepl(note, vapply(x$calls$messages, message_text, ""), fixed = TRUE)
  expect_identical(seen, c(FALSE, TRUE, TRUE, FALSE))
})

test_that("Each group shares the calls up to the branch and counts them once", {
  calls <- 0L
  runner <- function(experiments, ...) {
    calls <<- calls + 1L
    experiments$response_text <- paste("Reply", calls)
    experiments$sent_tokens <- 2
    experiments$rec_tokens <- 1
    experiments
  }
  point <- fg_before_turn(2)
  x <- run_focus_group_arms(
    "Hours", study_config, agents = create_agents(2, study_config, demographics = readers),
    arms = list(control = NULL, cost = fg_injection("Overtime costs double.", point)),
    probes = fg_probe("Your view?", point, participants = "P1"),
    n_groups = 2, guide = list(Engagement = "When?"), moderator_verbatim = TRUE,
    flow = "round_robin", final_summary = FALSE, max_calls = 1, prompt_templates = "plain",
    verbose = FALSE, .runner = runner)
  expect_s3_class(x, "focus_group_arms")
  # Each group has one opening reply, one shared probe and one reply per arm.
  expect_equal(calls, 8)
  expect_equal(x$usage$total, 24)
  expect_identical(x$probes$group_id, 1:2)
  expect_true(all(is.na(x$probes$arm)))
  expect_identical(x$injections$arm, rep("cost", 2))
  expect_identical(LLMR::diagnostics(x)$group_id, c(1L, 1L, 2L, 2L))
  expect_match(LLMR::report(x), "plain")
  for (group in x$groups) {
    prefix <- group$prefix$transcript$text
    expect_identical(group$arms$control$transcript$text[1:3], prefix)
    expect_identical(group$arms$cost$transcript$text[1:3], prefix)
    expect_identical(group$arms$cost$transcript$text[4], "Overtime costs double.")
  }
})

test_that("A continuation replaces the chosen turn and preserves the recorded prefix", {
  original <- one_question(scripted("Early.", "Late."))
  saved <- focus_group_from_transcript(format(original))
  change <- fg_injection("Weekends only.", fg_before_turn(2), from = "P2")
  x <- run_focus_group_arms(
    saved, study_config, arms = list(control = NULL, changed = change),
    seed = 42, final_summary = FALSE, verbose = FALSE, .runner = scripted("At noon."))
  expect_identical(x$prefix$transcript$text, original$transcript$text[1:3])
  expect_identical(x$arms$control$transcript$text[4], "At noon.")
  expect_identical(x$arms$changed$transcript$text[4], "Weekends only.")
  expect_identical(x$arms$changed$calls$raw_text, "Early.")
  expect_identical(x$injections$replaced, "flow")
  path <- tempfile(fileext = ".rds")
  saveRDS(.fg_sanitize_session(x$arms$control), path)
  reopened <- .fg_read_upload(list(name = "arm.rds", datapath = path))
  expect_identical(format(reopened), format(x$arms$control))
  turns <- fg_turns(x)
  expect_identical(turns$segment, c("prefix", "prefix", "control", "changed"))
  expect_identical(turns$injected, c(FALSE, FALSE, FALSE, TRUE))
})

test_that("A failed arm leaves the other arm and the shared discussion available", {
  err <- expect_error(run_focus_group_arms(
    "Hours", study_config, n_participants = 2,
    arms = list(control = NULL, cost = fg_injection("Overtime costs double.", fg_before_turn(2))),
    demographics = readers, guide = list(Engagement = "When?"),
    flow = "round_robin", moderator_verbatim = TRUE, final_summary = FALSE,
    verbose = FALSE, .runner = scripted("Early.", "Late.", simpleError("Unavailable"))),
    class = "focusgroup_incomplete_arms")
  expect_identical(err$arm, "cost")
  expect_true(err$partial$arms$control$metadata$complete)
  expect_false(err$partial$arms$cost$metadata$complete)
  expect_identical(err$partial$prefix$calls$raw_text, "Early.")
})
