test_that("Participant statistics omit the moderator and flag unavailable language checks", {
  data <- discussion
  data$text <- c("\u00bfCu\u00e1ndo?", "Por la tarde.", "Por la ma\u00f1ana.")
  group <- focus_group_from_transcript(data)
  expect_warning(x <- analyze_focus_group(group, language = "es", include_plots = FALSE))
  expect_s3_class(x, "focus_group_analysis")
  stats <- x$basic_stats$speaker_stats
  expect_identical(as.character(stats$speaker_id), c("Ana", "Ben"))
  expect_equal(stats$total_words, c(3, 3))
  expect_setequal(x$issues$component, c("topics", "tfidf", "readability"))
  expect_equal(LLMR::diagnostics(x)$issues, 3)
  expect_length(x$themes, 0)
  expect_identical(fg_turns(group)$speaker_id, discussion$speaker)
})

test_that("Model analyses charge the session object and preserve the original usage", {
  session <- one_question(scripted("Trabajo de noche.", "Estudio."), question = "Horarios?",
                          prompt_templates = "plain")
  usage <- session$usage
  runner <- scripted(list(response_text = "Acceso", sent_tokens = 3, rec_tokens = 2),
                     list(response_text = "Horarios distintos.", sent_tokens = 7, rec_tokens = 1))
  expect_warning(x <- analyze_focus_group(
    session, speakers = "all", language = "es", config = study_config,
    include_plots = FALSE, .runner = runner))
  expect_setequal(as.character(x$basic_stats$speaker_stats$speaker_id), c("MOD", "P1", "P2"))
  expect_identical(x$themes, "Acceso")
  expect_identical(x$model_summary, "Horarios distintos.")
  expect_match(LLMR::report(x), "plain")
  expect_equal(session$focus_group$total_tokens, 13)
  expect_identical(session$usage, usage)
})

test_that("Participation balance includes people who never spoke", {
  x <- one_question(scripted("Evenings."), max_participant_responses = 1)
  stats <- x$focus_group$analyze_participation_balance()$participation_stats
  expect_equal(stats$messages[stats$speaker_id == "P2"], 0)
  expect_identical(stats$avg_words[stats$speaker_id == "P2"], NA_real_)
  expect_equal(sum(stats$message_percentage), 100)
})
