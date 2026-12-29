test_that("Every flow sends only the model settings the caller supplies", {
  for (flow in c("round_robin", "probabilistic", "desire_based")) {
    settings <- list()
    runner <- function(experiments, ...) {
      settings[[length(settings) + 1L]] <<- experiments$config[[1]]$model_params
      experiments$response_text <- "6"
      experiments
    }
    x <- run_focus_group(
      "Hours", study_config, 2, demographics = readers, guide = c(Engagement = 1),
      flow = flow, probes = fg_probe("Your rating?", "end"), seed = 17,
      verbose = FALSE, .runner = runner)
    expect_setequal(x$calls$call_type, c("moderator", "participant", "probe", "summary",
                                        if (flow == "desire_based") "desire"))
    expect_identical(settings, rep(list(study_config$model_params), nrow(x$calls)))
  }
})

test_that("Missing token counts and finish reasons remain unknown", {
  x <- one_question(scripted(
    list(response_text = "I might...", sent_tokens = 8, rec_tokens = 0, finish_reason = "stop"),
    list(response_text = "I work early.", sent_tokens = 7)))
  expect_equal(x$transcript$total_tokens[3:4], c(8, NA))
  expect_equal(x$usage, list(sent = 15, rec = 0, total = 8, unknown = 1))
  counts <- LLMR::diagnostics(x)
  expect_equal(counts$unknown_finish, 1)
  expect_identical(counts$truncated, NA_integer_)
})

test_that("A capped turn retries once and both attempts count toward usage", {
  config <- LLMR::llm_config("openai", "study-model", max_tokens = 80, temperature = 0.2)
  expect_warning(x <- run_focus_group(
    "Hours", config, 2, demographics = readers, guide = list(Engagement = "When?"),
    flow = "round_robin", moderator_verbatim = TRUE, final_summary = FALSE,
    max_tokens_config = list(utterance = 20), verbose = FALSE,
    .runner = scripted(
      list(response_text = "I work", finish_reason = "length", sent_tokens = 6, rec_tokens = 2),
      list(response_text = "I work nights.", finish_reason = "stop", sent_tokens = 9, rec_tokens = 3),
      list(response_text = "Me too.", finish_reason = "stop", sent_tokens = 5, rec_tokens = 2))))
  limits <- vapply(x$calls$settings, `[[`, numeric(1), "max_tokens")
  expect_equal(limits[c(1, 3)], c(80, 80))
  expect_gt(limits[2], 80)
  expect_equal(x$calls$settings[[2]]$temperature, 0.2)
  expect_equal(x$calls$attempt, c(1, 2, 1))
  expect_equal(x$calls$message_id, c(3, 3, 4))
  expect_equal(x$transcript$total_tokens[3:4], c(20, 7))
  expect_equal(x$usage$total, 27)
  expect_equal(LLMR::diagnostics(x)$truncated, 1)
})

test_that("A failed call keeps the preceding turns and its reported usage", {
  failure <- list(response_text = "Unavailable", success = FALSE,
                  error_message = "Service down", sent_tokens = 4, total_tokens = 6)
  err <- expect_error(one_question(scripted("Evenings.", failure)),
                      class = "focusgroup_incomplete_session")
  expect_s3_class(err$parent, "focusgroup_model_error")
  x <- err$partial
  expect_false(x$metadata$complete)
  expect_identical(x$transcript$text[-1], c("Which hours work for you?", "Evenings."))
  expect_equal(x$usage$total, 6)
  expect_equal(LLMR::diagnostics(x)$failed, 1)
})

test_that("Malformed replies and uncapped cutoffs stop without adding a turn", {
  for (reply in list(list(response_text = list(NULL)),
                     list(response_text = "Half a sentence", finish_reason = "length"))) {
    err <- expect_error(one_question(scripted(reply, "A second reply.")),
                        class = "focusgroup_incomplete_session")
    expect_identical(err$partial$transcript$speaker_id, c("System", "MOD"))
    expect_equal(nrow(err$partial$calls), 1)
  }
})

test_that("A failed final summary leaves the completed transcript available", {
  expect_warning(x <- run_focus_group(
    "Hours", study_config, 2, demographics = readers, guide = list(Engagement = "When?"),
    flow = "round_robin", moderator_verbatim = TRUE, verbose = FALSE,
    .runner = scripted("Weekends.", "Weekdays.", simpleError("Service down"))))
  expect_true(x$metadata$complete)
  expect_identical(x$summary, NA_character_)
  expect_identical(x$transcript$text[3:4], c("Weekends.", "Weekdays."))
  expect_true(is.na(x$usage$unknown))
})
