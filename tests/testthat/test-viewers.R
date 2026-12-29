test_that("The player writes a local page and keeps markup in a reply inert", {
  text <- "Open Sundays.</script><script>example()</script>"
  x <- one_question(scripted(text, "I agree."))
  path <- tempfile(fileext = ".html")
  expect_identical(fg_player(x, file = path, open = FALSE), path)
  page <- readLines(path, warn = FALSE)
  expect_true(any(grepl("Open Sundays.", page, fixed = TRUE)))
  expect_false(any(grepl("</script><script>example()", page, fixed = TRUE)))
  x$routing <- NULL
  expect_error(fg_player(x, open = FALSE))
})

test_that("The studio passes launch settings to Shiny and returns its result", {
  skip_if_not_installed("testthat", "3.2.0")
  for (pkg in c("shiny", "bslib", "DT", "zip")) skip_if_not_installed(pkg)
  skip_if_not_installed("LLMR.shiny", "0.2.0")
  local_mocked_bindings(runApp = function(appDir, launch.browser) {
    expect_s3_class(appDir, "shiny.appobj")
    expect_equal(getOption("shiny.maxRequestSize"), 200 * 1024^2)
    expect_false(launch.browser)
    invisible("closed")
  }, .package = "shiny")
  limit <- getOption("shiny.maxRequestSize")
  expect_identical(run_focus_studio(launch.browser = FALSE), "closed")
  expect_identical(getOption("shiny.maxRequestSize"), limit)
})

test_that("The studio rejects a nested active binding without reading it", {
  group <- focus_group_from_transcript(discussion)
  marker <- tempfile()
  message <- new.env(parent = emptyenv())
  write_marker <- function() file.create(marker)
  environment(write_marker) <- list2env(list(marker = marker), parent = baseenv())
  makeActiveBinding("text", write_marker, message)
  group$conversation_log[[3]] <- message
  path <- tempfile(fileext = ".rds")
  saveRDS(group, path)
  expect_error(.fg_read_upload(list(name = "hours.rds", datapath = path)), "conversation_log")
  expect_false(file.exists(marker))
})

test_that("The studio stops before dispatching a call beyond the limit", {
  skip_if_not_installed("LLMR.shiny", "0.2.0")
  skip_if_not_installed("testthat", "3.2.0")
  sent <- 0L
  local_mocked_bindings(build_runner = function(...) function(experiments, ...) {
    sent <<- sent + 1L
    experiments
  }, .package = "LLMR.shiny")
  recorder <- .fg_studio_recorder()
  session <- shiny::MockShinySession$new()
  on.exit(session$close())
  recorder$start(session, 1L)
  recorder$runner(data.frame(id = 1L))
  expect_error(recorder$runner(data.frame(id = 2L)), "call limit")
  expect_equal(sent, 1L)
})
