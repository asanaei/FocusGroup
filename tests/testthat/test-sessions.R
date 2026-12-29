test_that("A verbatim question and its replies stay in speaking order", {
  replies <- c("P1: I work nights.", "P1: what about Sundays?")
  x <- one_question(scripted(replies[1], replies[2]))
  expect_s3_class(x, "focus_group_result")
  expect_true(x$metadata$complete)
  expect_identical(x$transcript$speaker_id, c("System", "MOD", "P1", "P2"))
  expect_identical(x$transcript$item, c(0L, 1L, 1L, 1L))
  expect_identical(x$transcript$text[2:4],
                   c("Which hours work for you?", "I work nights.", replies[2]))
  expect_identical(x$calls$raw_text, replies)
  expect_identical(x$calls$agent_id, c("P1", "P2"))
  expect_identical(x$calls$message_id, x$transcript$message_id[3:4])
  expect_length(x$summary, 0)
})

test_that("A session copies the roster and keeps each speaker's model", {
  roster <- create_agents_from_data(readers, 2, study_config)
  roster$P2$config <- LLMR::llm_config("openai", "second-model")
  x <- run_focus_group(
    "Hours", agents = roster, guide = list(Engagement = "When?"),
    flow = "round_robin", prompt_templates = "plain", verbose = FALSE,
    .runner = scripted("When?", "After work.", "Before work.", "Opinions differ."))
  expect_identical(x$calls$model, c("study-model", "study-model", "second-model", "study-model"))
  expect_identical(x$summary, "Opinions differ.")
  expect_length(roster$P1$history, 0)
  expect_identical(persona_rendering_report(x), persona_rendering_report(roster))
  expect_match(LLMR::report(x), "plain")
})

test_that("The call limit stops a live session before it starts and permits a supplied runner", {
  skip_if_not_installed("testthat", "3.2.0")
  calls <- 0L
  local_mocked_bindings(call_llm_robust = function(...) {
    calls <<- calls + 1L
    stop("Unexpected call")
  }, .package = "LLMR")
  expect_error(one_question(NULL, max_calls = 1), "max_calls")
  expect_equal(calls, 0)
  x <- one_question(scripted("Early.", "Late."), max_calls = 1)
  expect_gt(x$metadata$estimated_calls, 1)
  expect_true(x$metadata$complete)
})

test_that("The guide rejects phases out of order and fractional seeds", {
  runner <- function(experiments, ...) {
    experiments$response_text <- "6"
    experiments
  }
  expect_error(run_focus_group(
    "Hours", study_config, guide = c(Closing = 1, Opening = 1), .runner = runner, verbose = FALSE))
  expect_error(run_focus_group("Hours", study_config, seed = 1.5, .runner = runner, verbose = FALSE))
})

test_that("Templates insert the question once and reject unknown fields before a call", {
  templates <- get_default_prompt_templates()
  templates$participant_turn_instruction <- "Consider {{current_moderator_question}}"
  x <- one_question(scripted("Late.", "Early."), question = "What about {{topic}}?",
                    prompt_templates = templates)
  expect_match(message_text(x$calls$messages[[1]]), "Consider What about {{topic}}?", fixed = TRUE)
  expect_identical(x$metadata$template_set, "custom")

  called <- FALSE
  bad <- list(participant_turn_instruction = "{{unknown_field}}")
  expect_error(one_question(function(...) called <<- TRUE, prompt_templates = bad))
  expect_false(called)
})
