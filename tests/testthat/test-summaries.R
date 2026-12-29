test_that("A corrected quote keeps its speaker and the exact words from the transcript", {
  group <- focus_group_from_transcript(discussion)
  x <- summarize_focus_group(group, study_config, .runner = scripted(
    participant_reply("P1", 2, "I need weekend hours"),
    participant_reply("P1", 2, "I NEED EVENING HOURS"),
    participant_reply("P2", 3, "prefer early mornings")))
  expect_s3_class(x, "focus_group_summary")
  expect_identical(as.data.frame(x)$speaker_id, c("Ana", "Ben"))
  expect_identical(x$quotes$verbatim, c("I need evening hours", "prefer early mornings"))
  expect_identical(x$quotes$message_id, 2:3)
  expect_equal(x$calls$attempt, c(1, 2, 1))
  expect_equal(LLMR::diagnostics(x)$claims, 2)
  expect_gt(LLMR::diagnostics(x)$failed_checks, 0)
  expect_match(LLMR::report(x), "study-model")
  expect_false(grepl("Ana|Ben", message_text(x$calls$messages[[1]])))
  expect_length(group$conversation_log, 3)
})

test_that("Repeatedly citing another speaker leaves only the verified participant in the result", {
  group <- focus_group_from_transcript(discussion)
  wrong <- participant_reply("P2", 2, "I need evening hours")
  err <- expect_error(summarize_focus_group(
    group, study_config, on_fail = "drop", .runner = scripted(
      participant_reply("P1", 2, "I need evening hours"), wrong, wrong)),
    class = "focusgroup_summary_check_failure")
  expect_identical(err$unit, "P2")
  expect_identical(err$replies, rep(wrong$response_text, 2))
  expect_false(err$partial$metadata$complete)
  expect_identical(err$partial$claims$unit, "P1")
})

test_that("A silent participant has a row and consumes no summary call", {
  session <- one_question(scripted("I need evening hours."), max_participant_responses = 1)
  x <- summarize_focus_group(session, study_config, max_calls = 1,
                             .runner = scripted(participant_reply("P1", 3, "I need evening hours")))
  expect_equal(x$summaries$n_turns, c(1, 0))
  expect_true(is.na(x$summaries$text[2]))
  expect_equal(nrow(x$calls), 1)
  expect_identical(session$calls$call_type, "participant")
})

test_that("A discussion over the context limit stops before a summary call", {
  group <- focus_group_from_transcript(discussion)
  called <- FALSE
  expect_error(summarize_focus_group(
    group, study_config, context_limit = 1, .runner = function(...) called <<- TRUE),
    class = "focusgroup_summary_input_too_long")
  expect_false(called)
})
