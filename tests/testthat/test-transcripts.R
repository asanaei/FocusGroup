test_that("Transcript import recognizes exact moderator names and keeps supplied message IDs", {
  data <- data.frame(who = c("MOD", "Modesto", "Ana"), words = discussion$text,
                     message_id = c(4, 6, 9), sent_tokens = c(NA, 0, 7))
  group <- focus_group_from_transcript(data, speaker_col = "who", text_col = "words")
  expect_s3_class(group, "FocusGroup")
  expect_identical(group$moderator_id, "MOD")
  turns <- fg_turns(group)
  expect_identical(turns$speaker_id, data$who)
  expect_equal(turns$message_id, data$message_id)
  expect_identical(turns$is_moderator, c(TRUE, FALSE, FALSE))
  expect_equal(vapply(group$conversation_log, `[[`, numeric(1), "sent_tokens"), data$sent_tokens)
  expect_true(is.na(LLMR::diagnostics(group)$calls))
  data$message_id[2] <- 4
  expect_error(focus_group_from_transcript(data, "who", "words"))
})

test_that("Session files preserve the roster and model records without saving connections", {
  changes <- dplyr::tibble(param = "temperature", action = "dropped", declared = "0.3",
                           sent = NA_character_, reason = "unsupported")
  runner <- function(experiments, ...) {
    experiments$response_text <- "I prefer mornings."
    experiments$response <- list(structure(list(
      model_version = "served-model",
      adjustments = changes, reused = TRUE), class = "llmr_response"))
    experiments
  }
  config <- LLMR::llm_config(
    "openai", "study-model", temperature = 0.3, api_url = "https://private.invalid",
    api_key = LLMR::llm_api_key_env("STUDY_MARKER", default = "config-marker"))
  x <- run_focus_group(
    "Hours", config, 2, demographics = readers, guide = list(Engagement = "When?"),
    flow = "round_robin", prompt_templates = "plain", max_tokens_config = list(utterance = 90),
    verbose = FALSE, .runner = runner)
  path <- tempfile(fileext = ".fg.jsonl")
  lines <- format(x)
  expect_false(any(grepl("private[.]invalid|STUDY_MARKER|config-marker", lines)))
  writeLines(lines, path)
  saved <- focus_group_from_transcript(path)
  expect_identical(format(saved), lines)
  expect_null(saved$agents$P1$config)
  expect_null(saved$agents$P1$.runner)
  expect_identical(persona_rendering_report(saved), persona_rendering_report(x))
  expect_equal(saved$max_tokens_utterance, 90)
  call <- saved$records$calls[[1]]
  expect_identical(call$model_version, "served-model")
  expect_identical(call$adjustments, changes)
  expect_true(call$reused)
  expect_match(LLMR::report(saved), "served-model")
  expect_match(LLMR::report(saved), "temperature")
})

test_that("A saved failure hides sensitive query values and retains the partial discussion", {
  failure <- simpleError("Service unavailable at /chat?key=private-marker")
  err <- expect_error(one_question(scripted("Mornings.", failure)),
                      class = "focusgroup_incomplete_session")
  lines <- format(err$partial)
  expect_false(any(grepl("private-marker", lines, fixed = TRUE)))
  group <- focus_group_from_transcript(lines)
  expect_false(LLMR::diagnostics(group)$complete)
  expect_match(group$records$calls[[2]]$error, "Service unavailable")
  expect_identical(group$conversation_log[[3]]$text, "Mornings.")
})

test_that("A malformed session reports problems by line and field together", {
  lines <- c('{"type":"message","speaker_id":"MOD","text":"When?"}',
             '{"type":"message","speaker_id":"Ana","text":"Early.","sent_tokens":-1}',
             '{"type":"message","speaker_id":"Ben"}')
  err <- expect_error(focus_group_from_transcript(lines), class = "focusgroup_format_error")
  expect_setequal(err$problems$row, 2:3)
  expect_setequal(err$problems$field, c("sent_tokens", "text"))
})

test_that("The saved library discussion opens without its session object", {
  x <- readRDS(system.file("extdata", "player-session.rds", package = "FocusGroup"))
  group <- focus_group_from_transcript(x)
  expect_identical(group$final_summary, x$summary)
  expect_identical(fg_turns(group)$speaker_id, x$transcript$speaker_id[-1])
  expect_identical(format(group), format(x))
})

test_that("Version 1 preserves a researcher's group label", {
  lines <- c('{"type":"session","version":1,"x_group_id":"North"}',
             '{"type":"message","speaker_id":"MOD","text":"When?"}',
             '{"type":"message","speaker_id":"Ana","text":"After work."}')
  saved <- focus_group_from_transcript(lines)
  expect_identical(saved$records$info$extra$group_id, "North")
  expect_match(format(saved)[1], '"x_group_id":"North"', fixed = TRUE)
})
