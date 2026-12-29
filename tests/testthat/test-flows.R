test_that("A custom flow chooses a participant by ID while the discussion uses handles", {
  LastParticipant <- R6::R6Class("LastParticipant", inherit = ConversationFlow, public = list(
    select_next_speaker = function(focus_group) self$agents[[tail(self$participant_ids, 1)]]
  ))
  agents <- list(
    Lee = FGAgent$new("Lee", list(direct_persona_description = "I study."), study_config,
                      .runner = scripted()),
    Pat = FGAgent$new("Pat", list(direct_persona_description = "I work."), study_config,
                      .runner = scripted("I need weekend hours.")),
    MOD = FGAgent$new("MOD", list(), study_config, is_moderator = TRUE, .runner = scripted()))
  group <- FocusGroup$new(
    "Hours", "Choose opening times.", agents, "MOD", LastParticipant$new(agents, "MOD"),
    question_script = list(list(phase = "engagement_question", text = "When?", verbatim = TRUE)),
    max_participant_responses = 1, call_on_silent = "none")
  group$run_simulation(final_summary = FALSE)
  turns <- fg_turns(group)
  expect_identical(turns$speaker_id, c("MOD", "Pat"))
  expect_identical(turns$handle, c("Moderator", "P2"))
  expect_identical(turns$rule[2], "custom")
  expect_false(grepl("Lee|Pat", message_text(group$records$calls[[1]]$messages)))
  expect_warning(saved <- focus_group_from_transcript(format(group)))
  expect_identical(saved$records$info$flow_fallback$used, "round_robin")
})

test_that("An addressed participant answers first and the moderator invites silent speakers", {
  x <- run_focus_group(
    "Hours", study_config, 2, demographics = readers,
    guide = list(Engagement = "P2, when do you visit?"), moderator_verbatim = TRUE,
    max_participant_responses = 1, final_summary = FALSE, verbose = FALSE,
    .runner = scripted("Weekends.", "Weekdays."))
  expect_identical(x$calls$call_type, c("participant", "participant"))
  turns <- fg_turns(x)
  expect_identical(turns$speaker_id, c("MOD", "P2", "MOD", "P1"))
  expect_identical(turns$link[c(2, 4)], c("addressed", "called_on"))
  expect_identical(turns$linked_message_id[c(2, 4)], turns$message_id[c(1, 3)])
})

test_that("The highest desire score wins and the previous speaker sits out the next draw", {
  x <- one_question(scripted("7.5", "7", "Evenings.", "4", "Mornings."),
                    flow = "desire_based")
  scores <- x$calls[x$calls$call_type == "desire", ]
  expect_identical(scores$agent_id, c("P1", "P2", "P2"))
  expect_equal(scores$score, c(7.5, 7, 4))
  expect_identical(x$routing$selected_id, c("P1", "P2"))
  expect_identical(x$routing$excluded[[2]][["P1"]], "previous_speaker")
})

test_that("A failed score is disclosed and the strict rule stops the discussion", {
  expect_warning(x <- one_question(
    scripted("", "6", "Mornings."), flow = "desire_based",
    max_participant_responses = 1, on_desire_failure = "random"))
  expect_identical(x$routing$selected_id, "P2")
  expect_identical(x$routing$excluded[[1]][["P1"]], "score_failed")
  expect_gt(length(x$transcript$metadata[[3]]$desire_scoring_failure), 0)
  err <- expect_error(one_question(
    scripted(""), flow = "desire_based", on_desire_failure = "error"),
    class = "focusgroup_incomplete_session")
  expect_s3_class(err$parent, "focusgroup_desire_failure")
  expect_identical(err$partial$transcript$speaker_id, c("System", "MOD"))
})

test_that("A seed reproduces probabilistic turns and preserves the caller's random stream", {
  run <- function() one_question(scripted("Morning.", "Afternoon."), flow = "probabilistic")
  withr::local_seed(44)
  state <- .Random.seed
  first <- run()
  expect_identical(.Random.seed, state)
  expect_identical(first$routing$selected_id, run()$routing$selected_id)
  expect_setequal(first$routing$selected_id, c("P1", "P2"))
})

test_that("A zero propensity keeps a participant out of the first draw", {
  roster <- create_agents(2, study_config, demographics = readers)
  flow <- create_conversation_flow("probabilistic", roster, "MOD",
                                  list(initial_propensities = c(P1 = 0, P2 = 1)))
  group <- FocusGroup$new("Hours", "Choose opening times.", roster, "MOD", flow,
                          question_script = list(list(phase = "closing", text = "Thanks.")))
  expect_identical(flow$select_next_speaker(group)$id, "P2")
})
