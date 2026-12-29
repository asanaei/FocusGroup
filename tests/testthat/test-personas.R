test_that("The default roster draws distinct respondents and uses only their demographics", {
  withr::local_options(list(focusgroup.seed = 18))
  roster <- create_agents(3, study_config)
  rows <- attr(roster, "source_rows")
  expect_named(roster, c("P1", "P2", "P3", "MOD"))
  expect_true(roster$MOD$is_moderator)
  expect_length(unique(rows), 3)
  expect_identical(rows, attr(create_agents(3, study_config), "source_rows"))
  report <- persona_rendering_report(roster)
  expect_identical(unique(report$kind), "demographic")
  expect_equal(report$text[report$variable == "demo_age"], anes_2024_personas$demo_age[rows])
})

test_that("Selected rows keep their order and identifiers stay out of personas", {
  data <- data.frame(respondent_id = c("case17", "case29", "case56"),
                     age = c(25, 40, 52), choice = c("Early", "Late", "Both"))
  roster <- create_agents_from_data(data, 2, study_config, rows = c(3, 1))
  expect_equal(attr(roster, "source_rows"), c(P1 = 3, P2 = 1))
  expect_identical(attr(roster, "source_ids")$respondent_id, c("case56", "case17"))
  expect_match(roster$P1$persona_description, "Both")
  expect_false(grepl("case56", roster$P1$persona_description))
  report <- persona_rendering_report(roster)
  expect_identical(report$status[report$variable == "respondent_id"], rep("dropped", 2))
  expect_error(create_agents_from_data(data, 2, study_config, rows = c(1, 1)))
})

test_that("Weights affect selection without becoming survey answers", {
  data <- data.frame(age = 30:32, weight = c(0, 5, 0))
  roster <- create_agents_from_data(data, 1, study_config, weights = "weight")
  expect_equal(attr(roster, "source_rows"), c(P1 = 2))
  expect_identical(persona_rendering_report(roster)$variable, "age")
  expect_error(create_agents_from_data(data, 2, study_config, weights = "weight"))
  expect_warning(create_agents_from_data(data, 3, study_config, weights = c(1, 2, 3)))
})

test_that("Labeled answers render the same way from a survey file and a data frame", {
  data <- data.frame(age = 31:33, hours = haven::labelled(
    c(4, 7, -9), c("1. Earlier" = 1, "7. Later" = 7, "-9. Refused" = -9)))
  path <- tempfile(fileext = ".dta")
  haven::write_dta(data, path)
  expect_message(file_roster <- create_agents_from_survey(
    3, path, study_config, demographic_vars = "age", survey_vars = "hours",
    question_wording = c(hours = "Preferred opening time")))
  expect_message(roster <- create_agents_from_data(data, 3, study_config))
  report <- persona_rendering_report(file_roster)
  expect_identical(report$text, persona_rendering_report(roster)$text)
  answers <- report[report$variable == "hours", ]
  expect_identical(answers$rendered_as, c("scale", "label", NA))
  expect_match(answers$text[1], "Earlier.*Later.*4")
  expect_identical(answers$text[2:3], c("Later", NA))
  expect_match(file_roster$P2$persona_description, "Preferred opening time")
})

test_that("A missing label inside a longer answer leaves the answer intact", {
  labels <- c("\u0646\u0645\u06cc\u200c\u062f\u0627\u0646\u0645",
              "\u0644\u0627 \u0623\u0639\u0631\u0641", "Refus\u00e9")
  answers <- paste0(labels, c("\u060c \u0634\u0627\u06cc\u062f",
                              "\u060c \u0644\u0643\u0646", " \u00e0 No\u00ebl"))
  data <- data.frame(age = "40-49", q = c(
    labels, answers, "Refused\u060c \u0628\u0644\u0647", "Refused: \u00e9"))
  expect_message(roster <- create_agents_from_data(
    data, nrow(data), study_config, na_strings = c(fg_default_na_strings(), labels)))
  report <- persona_rendering_report(roster)
  expect_identical(report$text[report$variable == "q"], c(rep(NA_character_, 3), data$q[4:8]))
})

test_that("A prepared panel supplies each persona verbatim", {
  data <- data.frame(persona_id = c("a", "b"), persona = c("I work nights.", "I study."))
  roster <- create_agents_from_data(data, 2, study_config, rows = 2:1)
  expect_identical(roster$P1$persona_description, data$persona[2])
  expect_error(persona_rendering_report(roster))
})
