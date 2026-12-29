#' Launch the FocusGroup studio
#'
#' Run a moderated discussion or analyze a transcript in a browser.
#' The studio uses shiny, bslib, DT, zip and LLMR.shiny. Demo mode shows a
#' bundled example without calling a model. Live actions use the model and
#' settings from the sidebar. Leave temperature or the output cap blank to
#' omit that setting. The default templates encourage dissent, while the
#' plain set omits cues about agreement and style.
#'
#' @param ... Arguments for [shiny::runApp()].
#' @details
#' The studio calls [run_focus_group()] with the guide in the editor and asks
#' you to confirm runs above 50 calls. The limit includes one possible retry
#' per capped reply. The studio checks for a stop between turns. A stop or a
#' failed turn leaves the incomplete session available alongside any finished
#' groups or arms. The usage tile counts the requests sent. When usage data
#' are missing, token totals are lower bounds. Results remain available if an
#' accounting error occurs.
#'
#' Download the run as a zip file. It includes each session, the settings
#' and seed, and an LLMR log of the calls made during the run. Keep the
#' archive private. The log holds the messages and replies unless you turned
#' them off. Unzip the files together and run `source("rebuild.R")` in that
#' folder to rebuild the tables offline.
#' The download lists the requested groups and arms and the run status.
#' Analyze keeps a single log for all model actions on the loaded source,
#' including failed calls. Its download includes the fitted tables.
#' The demo has an empty log and no seed.
#'
#' If you turned on a log with [LLMR::llm_log_enable()], the studio records
#' its calls there. With `reuse = TRUE` it reads the replies that the log
#' holds and sends the other requests. With `reuse = "only"` it sends
#' nothing.
#'
#' Save a session as a `.fg.jsonl` file. Analyze reads it with
#' [focus_group_from_transcript()] and offers a report and [fg_player()].
#' Descriptive analysis runs offline. Themes and model summaries need Live
#' mode. [run_focus_group_arms()] continues a saved discussion from a
#' participant turn. In the control, the turn is regenerated; each treatment
#' inserts a message there. Each arm continues through the remaining guide.
#'
#' The studio accepts files up to 200 MB. Both upload fields accept a
#' `.fg.jsonl` session or an RDS file holding a `FocusGroup` or
#' `focus_group_result`. Analyze also accepts transcript tables saved as CSV
#' or RDS. Open only RDS files you trust. The studio uses [readRDS()] and
#' rebuilds the session from the saved data with
#' [focus_group_from_transcript()]. The RDS download omits model
#' configurations and runners.
#'
#' @return The function starts the app and returns the value of
#'   [shiny::runApp()] invisibly.
#' @examples
#' if (interactive() &&
#'     all(vapply(c("shiny", "bslib", "DT", "zip", "LLMR.shiny"),
#'                requireNamespace, logical(1), quietly = TRUE))) {
#'   run_focus_studio()
#' }
#' @export
run_focus_studio <- function(...) {
  .fg_gui_require()
  withr::local_options(shiny.maxRequestSize = 200 * 1024^2)
  app <- shiny::shinyApp(ui = .fg_gui_ui(), server = .fg_gui_server)
  shiny::runApp(app, ...)
}

.fg_gui_require <- function() {
  need <- c("shiny", "bslib", "DT", "zip", "LLMR.shiny")
  missing <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("The FocusGroup GUI needs these packages: ",
         paste(missing, collapse = ", "),
         ". Install them, then retry.", call. = FALSE)
  }
  installed <- utils::packageVersion("LLMR.shiny")
  if (installed < "0.2.0") {
    stop("FocusGroup Studio requires LLMR.shiny >= 0.2.0. The installed version is ",
         as.character(installed), ". Run install.packages(\"LLMR.shiny\").", call. = FALSE)
  }
  invisible(TRUE)
}

# ---- shell ------------------------------------------------------------------

.fg_gui_ui <- function() {
  bslib::page_navbar(
    title = "FocusGroup",
    id = "main_nav",
    selected = "run",
    fillable = FALSE,
    theme = LLMR.shiny::llmr_theme("focus"),
    sidebar = LLMR.shiny::shell_sidebar(),
    bslib::nav_panel("Run a focus group", value = "run", .fg_run_ui("run")),
    bslib::nav_panel("Analyze transcript", value = "analyze", .fg_analyze_ui("analyze")),
    bslib::nav_panel("Continuation comparison", value = "experiment", .fg_experiment_ui("experiment"))
  )
}

.fg_gui_server <- function(input, output, session) {
  shared <- LLMR.shiny::shell_context(input, output, session)
  shared$active_tab <- shiny::reactive(input$main_nav)
  shared$running <- shiny::reactiveVal(NULL)
  shared$continuation_handoff <- shiny::reactiveVal(NULL)
  shared$finished_session <- shiny::reactiveVal(NULL)
  shared$analysis_handoff <- shiny::reactiveVal(NULL)

  shiny::observeEvent(shared$analysis_handoff(), {
    bslib::nav_select("main_nav", "analyze", session = session)
  }, ignoreInit = TRUE, priority = 1)

  shiny::observeEvent(shared$continuation_handoff(), {
    bslib::nav_select("main_nav", "experiment", session = session)
  }, ignoreInit = TRUE, priority = 1)

  .fg_run_server("run", shared)
  .fg_analyze_server("analyze", shared)
  .fg_experiment_server("experiment", shared)
}

.fg_table_columns <- function(data, text_col = NULL, id_cols = NULL) {
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  if (is.null(text_col)) {
    text_col <- intersect(
      c("text", "response_text", "utterance", "message", "content", "reason"),
      names(data)
    )
    text_col <- if (length(text_col)) text_col[[1]] else character()
  } else {
    text_col <- intersect(text_col, names(data))
  }
  if (is.null(id_cols)) {
    id_cols <- intersect(c("message_id", "response_id"), names(data))
  } else {
    id_cols <- intersect(id_cols, names(data))
  }

  preferred <- intersect(
    c("round", "speaker_id", "speaker", "role", "phase", text_col),
    names(data)
  )
  remaining <- setdiff(names(data), c(preferred, id_cols))
  order <- c(preferred, remaining, id_cols)
  list(data = data[, order, drop = FALSE], text_col = text_col,
       id_cols = id_cols)
}

.fg_datatable <- function(data, text_col = NULL, id_cols = NULL,
                          digits = 3L, page_length = 8L, dom = NULL,
                          round_cols = character(), round_digits = 2L) {
  arranged <- .fg_table_columns(data, text_col, id_cols)
  if (LLMR.shiny::is_demo_result(data)) {
    for (column in arranged$text_col) {
      arranged$data[[column]] <- paste("[DEMO]", arranged$data[[column]])
    }
  }
  shown <- LLMR.shiny::as_display_table(arranged$data, max_rows = nrow(arranged$data),
                                        digits = digits)
  round_cols <- intersect(round_cols, names(shown))
  if (length(round_cols)) {
    shown[round_cols] <- arranged$data[round_cols]
  }
  text_target <- match(arranged$text_col, names(shown)) - 1L
  id_targets <- match(arranged$id_cols, names(shown)) - 1L
  short_targets <- match(
    intersect(
      c("round", "speaker_id", "speaker", "role", "phase", "rank", "status"),
      names(shown)
    ),
    names(shown)
  ) - 1L

  column_defs <- list()
  if (length(text_target)) {
    column_defs <- c(column_defs, list(list(
      targets = unname(text_target),
      width = "65%",
      className = "fg-dt-wrap",
      render = DT::JS(paste(
        "function(data, type, row, meta) {",
        "if (type !== 'display') return data;",
        "var safe = $.fn.dataTable.render.text().display(data);",
        paste0(
          "return '<div style=\"white-space:normal;",
          "overflow-wrap:break-word;word-break:normal\">' + safe + '</div>';"
        ),
        "}"
      ))
    )))
  }
  if (length(short_targets)) {
    column_defs <- c(column_defs, list(list(
      targets = unname(short_targets),
      width = "12%"
    )))
  }
  if (length(id_targets)) {
    column_defs <- c(column_defs, list(list(
      targets = unname(id_targets),
      visible = FALSE
    )))
  }

  if (is.null(dom)) dom <- if (length(id_targets)) "Blfrtip" else "lfrtip"
  options <- list(
    pageLength = as.integer(page_length),
    scrollX = TRUE,
    autoWidth = TRUE,
    dom = dom,
    columnDefs = column_defs
  )
  extensions <- list()
  if (length(id_targets)) {
    extensions <- "Buttons"
    options$buttons <- list(list(extend = "colvis", text = "Columns"))
  }

  widget <- DT::datatable(
    shown,
    rownames = FALSE,
    escape = setdiff(names(shown), arranged$text_col),
    extensions = extensions,
    options = options
  )
  if (length(arranged$text_col)) {
    widget <- DT::formatStyle(
      widget,
      arranged$text_col,
      whiteSpace = "normal",
      wordBreak = "normal",
      overflowWrap = "break-word"
    )
  }
  if (length(round_cols)) {
    widget <- DT::formatRound(widget, round_cols, digits = round_digits)
  }
  widget
}

.fg_timing_plot <- function(speaker_stats) {
  plot_data <- rbind(
    data.frame(
      speaker_id = speaker_stats$speaker_id,
      metric = "Total seconds",
      seconds = speaker_stats$total_seconds
    ),
    data.frame(
      speaker_id = speaker_stats$speaker_id,
      metric = "Mean seconds per message",
      seconds = speaker_stats$mean_seconds
    )
  )
  plot_data$metric <- factor(
    plot_data$metric,
    levels = c("Total seconds", "Mean seconds per message")
  )
  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data$speaker_id,
      y = .data$seconds,
      fill = .data$metric
    )
  ) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(
      values = c("Total seconds" = "#2C6E8F",
                 "Mean seconds per message" = "#D36D27")
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Seconds",
      fill = NULL,
      title = "Time taken by speaker"
    ) +
    ggplot2::theme_minimal(base_size = 13)
}

# ---- ANES persona helpers (for the Run tab's participant picker) ------------

# The example personas frame shipped with the package.
.fg_personas <- function() FocusGroup::anes_2024_personas

# The compact moderator guide shown in the editor before a user changes it.
.fg_gui_guide <- function(topic, templates = "default") {
  guide <- list(
    Opening = "Welcome the participants and state the ground rules.",
    Icebreaker = paste0(
      "What first comes to mind when you think about ", topic, "?"
    ),
    Engagement = c(
      paste0("From your perspective, what matters most about ", topic,
             " in the next year?"),
      paste0("What recent experience shaped your view on ", topic, "?")
    ),
    Exploration = c(
      paste0("What are the trade-offs or tensions around ", topic, "?"),
      paste0("Where do you see common ground or division on ", topic, "?"),
      paste0("What would change your mind on any part of ", topic, "?")
    ),
    Closing = "Thank the participants and close the discussion."
  )
  if (identical(templates, "plain")) {
    # The plain guide leaves out the cues about agreement and division.
    guide$Exploration <- .fg_extend_script_bank(.fg_templates(templates),
      length(guide$Exploration), "Exploration", topic)
  }
  guide
}

.fg_guide_text <- function(questions) {
  paste(as.character(questions), collapse = "\n")
}

.fg_split_guide_text <- function(value) {
  value <- gsub("\r\n?", "\n", as.character(value %||% ""))
  lines <- trimws(strsplit(value, "\n", fixed = TRUE)[[1]])
  lines[nzchar(lines)]
}

.fg_guide_from_text <- function(values, included) {
  out <- lapply(values, .fg_split_guide_text)
  out[vapply(included[names(out)], isTRUE, logical(1)) & lengths(out) > 0L]
}

.fg_guide_editor_ui <- function(ns, topic = "public libraries") {
  defaults <- .fg_gui_guide(topic)
  shiny::tagList(
    shiny::tags$p(
      class = "text-muted small",
      paste(
        "Use one moderator question or instruction per line.",
        "Clear a field or remove its phase to skip it."
      )
    ),
    lapply(names(defaults), function(phase) {
      key <- tolower(phase)
      bslib::card(
        class = "mb-2",
        bslib::card_header(phase),
        bslib::card_body(
          shiny::checkboxInput(
            ns(paste0("guide_", key, "_included")),
            paste("Include", tolower(phase), "phase"),
            value = TRUE
          ),
          shiny::textAreaInput(
            ns(paste0("guide_", key)),
            "Questions or instructions, one per line",
            value = .fg_guide_text(defaults[[phase]]),
            rows = max(3L, length(defaults[[phase]]) + 1L),
            width = "100%",
            placeholder = paste(
              "Leave empty to skip the", tolower(phase), "phase"
            )
          )
        )
      )
    }),
    shiny::uiOutput(ns("guide_preview"))
  )
}

# ---- Generation and progress ------------------------------------------------

.fg_large_run_threshold <- 50L

.fg_live_blocker <- function(shared) {
  if (!identical(shared$mode(), "live")) return("Switch to Live mode to make model calls.")
  if (!identical(LLMR::llm_log_active()$reuse, "only") && !isTRUE(shared$can_run()))
    return("Set the selected provider's API key.")
  if (!nzchar(trimws(shared$model() %|NA|% ""))) return("Enter a model in the sidebar.")
  NULL
}

.fg_studio_config <- function(shared) {
  config <- LLMR.shiny::build_llm_config(
    shared$provider(), trimws(shared$model()), temperature = shared$temperature(),
    max_tokens = shared$max_tokens(), reasoning_effort = shared$reasoning_effort())
  cap <- config$model_params$max_tokens
  if (!is.null(cap)) .fg_positive_whole(cap, "max_tokens")
  config
}

.fg_log_notice <- function(logging) {
  if (identical(logging$reuse, "only")) "The studio reads the log and sends nothing."
  else if (isTRUE(logging$reuse)) "The studio reads matching replies and sends the rest."
  else "The studio sends model calls and writes them to the log."
}

# Analysis actions share the source's log and draw counts. Each action
# has its own call limit and usage total.
.fg_studio_recorder <- function(log = new.env(parent = emptyenv())) {
  remaining <- 0L
  usage <- LLMR.shiny::usage_empty()
  logging <- LLMR::llm_log_active()
  list(
    start = function(session, limit) {
      remaining <<- limit
      if (is.null(log$path)) {
        log$path <- tempfile(fileext = ".jsonl")
        log$runner <- LLMR.shiny::build_runner("live", in_process = TRUE, log = log$path)
        session$onSessionEnded(function() unlink(log$path))
      }
      log$path
    },
    runner = function(experiments, ...) {
      n <- nrow(experiments)
      if (n > remaining) rlang::abort("The run reached its call limit.", class = "focusgroup_call_limit")
      if (!identical(logging, LLMR::llm_log_active())) stop("Logging changed. Check the estimate.")
      remaining <<- remaining - n
      out <- tryCatch(log$runner(experiments, ...), error = function(e) {
        usage[c("unknown", "sent_unknown", "received_unknown")] <<- NA_integer_
        stop(e)
      })
      # Each row is a separate request, even when a provider omits IDs.
      tryCatch({
        rows <- out
        rows$call_id <- seq_len(n)
        usage <<- LLMR.shiny::usage_add(usage, LLMR.shiny::extract_token_counts(rows))
      }, error = function(e) warning("Incomplete usage. ", conditionMessage(e), call. = FALSE))
      out
    },
    value = function() usage,
    finish = function(shared) {
      tryCatch(shared$add_usage(usage), error = function(e)
        shiny::showNotification(paste("Could not record usage.", conditionMessage(e)), type = "warning"))
    })
}

# Only session records and plain settings travel with a run. Numbered
# files keep user-supplied arm names out of file paths.
.fg_write_bundle <- function(file, sessions, log = NULL, mode, analysis = NULL, run = NULL) {
  folder <- withr::local_tempdir()
  files <- stats::setNames(sprintf("session-%03d.fg.jsonl", seq_along(sessions)), names(sessions))
  for (i in seq_along(files)) writeLines(format(sessions[[i]]), file.path(folder, files[i]))
  settings <- lapply(sessions, function(x) {
    m <- x$metadata
    m[intersect(names(m), c("topic", "flow", "flow_params", "message_mode", "template_set",
      "seed", "group_id", "branch", "n_participants", "max_participant_responses",
      "context_limit", "call_settings", "final_summary", "complete", "versions"))]
  })
  saveRDS(list(mode = mode, files = files, sessions = settings, run = run), file.path(folder, "settings.rds"))
  writeLines(as.character(settings[[1]]$seed %||% NA_integer_), file.path(folder, "seed.txt"))
  if (!is.null(analysis)) saveRDS(analysis, file.path(folder, "analysis.rds"))
  destination <- file.path(folder, "log.jsonl")
  if (is.null(log)) {
    writeLines(character(), destination)
  } else if (!file.copy(log, destination)) {
    stop("Cannot copy the run log.", call. = FALSE)
  }
  script <- system.file("studio", "rebuild.R", package = "FocusGroup", mustWork = TRUE)
  if (!file.copy(script, folder)) stop("Cannot copy the R script.", call. = FALSE)
  zip::zipr(file, list.files(folder), root = folder)
}

.fg_settings_text <- function(provider, model, params) {
  paste(provider, model, "| Temperature", params$temperature %||% "unset",
        "| Output cap", params$max_tokens %||% params$max_completion_tokens %||%
          params$max_output_tokens %||% "none",
        "| Reasoning effort", params$reasoning_effort %||% "unset")
}

.fg_studio_notice <- function(w) {
  shiny::showNotification(conditionMessage(w), type = "warning")
  invokeRestart("muffleWarning")
}

# A preview owns the run it describes. Edits cannot change an active
# run. A confirmation applies only to the preview that requested it.
.fg_live_run <- function(input, output, session, shared, tab, prepare, err) {
  ns <- session$ns
  active <- shiny::reactiveVal(NULL)
  pending <- shiny::reactiveVal(NULL)
  sessions <- shiny::reactiveVal(list())
  log_path <- shiny::reactiveVal(NULL)
  run_record <- shiny::reactiveVal(NULL)
  progress <- shiny::reactiveVal(NULL)
  generation <- shiny::reactiveVal(0L)
  busy <- shared$running
  experiment <- tab == "experiment"
  label <- if (experiment) "Continuation comparison" else "Focus group"

  preview <- shiny::reactive({
    generation()
    warnings <- character()
    tryCatch(withCallingHandlers({
      config <- .fg_studio_config(shared)
      recorder <- .fg_studio_recorder()
      runner <- structure(recorder$runner, class = c("fg_turn_runner", "function"))
      job <- prepare(config, runner)
      attempts <- if (is.null(config$model_params$max_tokens)) 1 else 2
      calls <- .fg_validate_estimate(job$estimated_calls * attempts)
      list(job = job, calls = calls, recorder = recorder, logging = LLMR::llm_log_active(),
           settings = .fg_settings_text(config$provider, config$model, .fg_call_settings(config)),
           warnings = unique(warnings))
    }, warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) list(reason = conditionMessage(e), calls = NA_integer_))
  })

  reason <- shiny::reactive({
    if (!is.null(busy())) return("A run is in progress.")
    .fg_live_blocker(shared) %||% preview()$reason
  })
  output$cost_note <- shiny::renderUI({
    p <- active() %||% preview()
    if (!is.null(p$reason)) return(shiny::tags$p(class = "text-warning", p$reason))
    job <- p$job
    shiny::tags$div(class = "border rounded p-2 my-2",
      shiny::tags$strong(sprintf("Maximum requests: %d", p$calls)),
      shiny::tags$p(.fg_log_notice(p$logging)),
      shiny::tags$p(class = "small mb-1", if (experiment) {
        sprintf("%d groups, each with %d arms including the control.", job$n_groups, job$n_arms)
      } else {
        sprintf(paste("Groups: %d. Each guide includes %d questions for participants.",
                      "Each group can produce up to %.0f utterances, including up to %.0f",
                      "replies from participants called on by the moderator."),
                job$n_groups, job$turns$questions, job$turns$utterances, job$turns$call_ons)
      }),
      shiny::tags$p(class = "small mb-1",
        "The limit includes possible call-ons, interim summaries and retries of capped replies.",
        if (!identical(p$logging$reuse, "only"))
          sprintf("Runs above %d calls need confirmation.", .fg_large_run_threshold)),
      if (identical(shared$mode(), "live")) shiny::tags$p(p$settings),
      lapply(p$warnings, function(w) shiny::tags$p(class = "text-warning", w)))
  })
  shiny::observe({
    if (!identical(shared$active_tab(), tab) || !is.null(busy())) return()
    calls <- if (is.null(.fg_live_blocker(shared)) &&
                 !identical(preview()$logging$reuse, "only")) preview()$calls else 0L
    shiny::isolate(shared$set_plan(calls, label))
  })
  output$run_action <- shiny::renderUI({
    if (!is.null(active())) {
      return(shiny::actionButton(ns("stop"), "Stop after this turn", class = "btn-danger"))
    }
    why <- reason()
    shiny::tagList(
      shiny::actionButton(ns("run"), if (experiment) "Run continuations" else "Run focus group",
                          class = "btn-primary", disabled = !is.null(why)),
      if (!is.null(why)) shiny::tags$p(class = "text-muted small", why))
  })

  start <- function(p) {
    if (!identical(p$logging, LLMR::llm_log_active())) {
      generation(generation() + 1L)
      return(err(shiny::tags$p("Logging changed. Check the estimate and run again.")))
    }
    if (!is.null(reason()) || !identical(p, preview())) {
      err(shiny::tags$p(reason() %||% "The settings changed. Check the estimate and run again."))
      return()
    }
    sessions(list())
    shared$finished_session(NULL)
    log_path(p$recorder$start(session, p$calls))
    run_record(list(n_groups = p$job$n_groups, n_arms = p$job$n_arms,
                    arms = p$job$arms, max_calls = p$calls, status = "running"))
    progress(NULL)
    err(NULL)
    shared$set_plan(if (identical(p$logging$reuse, "only")) 0L else p$calls, label)
    busy(tab)
    active(p)
    generation(generation() + 1L)
  }

  shiny::observeEvent(input$run, {
    if (!is.null(reason())) {
      err(shiny::tags$p(class = "text-warning", reason()))
      return()
    }
    p <- preview()
    if (identical(p$logging$reuse, "only") || p$calls <= .fg_large_run_threshold) return(start(p))
    pending(p)
    shiny::showModal(shiny::modalDialog(
      title = "Confirm live run",
      shiny::tags$p(sprintf("This run can make at most %d calls.", p$calls)),
      shiny::tags$p(p$settings),
      footer = shiny::tagList(shiny::modalButton("Cancel"),
        shiny::actionButton(ns("confirm_run"), "Run", class = "btn-primary"))))
  })
  shiny::observeEvent(input$confirm_run, {
    p <- shiny::req(pending())
    pending(NULL)
    shiny::removeModal()
    start(p)
  })

  # Only the timer and a change of run can schedule a turn. In particular,
  # rendering the growing transcript cannot schedule another call.
  advance <- function(stop = FALSE) {
    p <- active()
    if (is.null(p)) return()
    if (!identical(p$logging, LLMR::llm_log_active())) {
      err(shiny::tags$p("Logging changed. Check the estimate and run again."))
      stop <- TRUE
    }
    out <- LLMR.shiny::safe_llmr_call(
      withCallingHandlers(p$job$advance(stop), warning = .fg_studio_notice),
      p$job$fg$admin_config$provider)
    r <- out$value$result
    if (!is.null(r)) {
      name <- paste("Group", r$metadata$group_id %||% 1L)
      if (experiment) name <- paste(name, r$metadata$branch$arm, sep = " / ")
      saved <- sessions()
      saved[[name]] <- r
      sessions(saved)
    }
    finished <- !out$ok || isTRUE(out$value$done)
    error <- out$value$error
    if (!out$ok) err(out$ui)
    if (!is.null(error)) {
      detail <- if (identical(LLMR.shiny::condition_category(error), "auth")) {
        LLMR.shiny::safe_llmr_call(stop(error), r$metadata$provider)$ui
      } else shiny::tags$pre(.fg_redact_secrets(conditionMessage(error)))
      err(bslib::card(class = "border-warning", bslib::card_header("Partial session"),
        bslib::card_body(paste("The session stopped during", r$metadata$failure$phase), detail)))
    }
    status <- if (stop) "Stopped" else if (!out$ok || !is.null(error)) "Failed" else
      if (finished) "Finished" else "Running"
    made <- p$recorder$value()$calls
    progress(sprintf("%s. %d %s made, limit %d.", status, made,
                     if (made == 1L) "call" else "calls", p$calls))
    if (finished) {
      run_record(utils::modifyList(run_record(), list(status = tolower(status), calls = made)))
      active(NULL)
      busy(NULL)
      p$recorder$finish(shared)
      saved <- sessions()
      if (length(saved)) shared$finished_session(saved[[length(saved)]])
    }
  }
  shiny::observeEvent(input$stop, advance(TRUE), priority = 100)
  shiny::observe({
    if (is.null(active())) return()
    shiny::isolate(advance(!identical(shared$mode(), "live")))
    if (!is.null(active())) shiny::invalidateLater(50, session)
  })
  output$progress <- shiny::renderText(progress())

  result <- shiny::reactive({
    saved <- sessions()
    if (!length(saved)) return(NULL)
    if (is.null(active()) && isTRUE(input$choose %in% names(saved))) return(saved[[input$choose]])
    saved[[length(saved)]]
  })
  output$selection <- shiny::renderUI({
    saved <- sessions()
    if (is.null(active()) && length(saved) > 1L) {
      shiny::selectInput(ns("choose"), "Session", choices = names(saved),
                         selected = utils::tail(names(saved), 1L))
    }
  })
  output$transcript <- DT::renderDT({
    tr <- shiny::req(result())$transcript
    .fg_datatable(tr[, c("message_id", "round", "speaker_id", "text")],
                  text_col = "text", id_cols = "message_id", page_length = 10L)
  })
  output$diagnostics <- DT::renderDT({
    .fg_datatable(.fg_studio_diagnostics(shiny::req(result())), dom = "t")
  })
  output$download_zip <- shiny::downloadHandler(
    filename = "focus_group.zip",
    content = function(file) {
      shiny::req(is.null(active()))
      if (length(sessions())) {
        .fg_write_bundle(file, sessions(), log_path(), if (experiment) "continuation" else "live",
                         run = run_record())
      } else {
        shiny::req(!experiment, identical(shared$mode(), "demo"))
        demo <- focus_group_from_transcript(.fg_demo_transcript(), topic = "public libraries")
        demo <- .fg_object_result(demo)
        demo$metadata$run_mode <- "demo"
        .fg_write_bundle(file, list(Demo = demo), mode = "demo")
      }
    })
  output$download_jsonl <- shiny::downloadHandler(
    filename = "focus_group.fg.jsonl",
    content = function(file) writeLines(format(shiny::req(result())), file))
  output$download_rds <- shiny::downloadHandler(
    filename = "focus_group.rds",
    content = function(file) saveRDS(.fg_sanitize_session(shiny::req(result())), file))
  output$download_csv <- shiny::downloadHandler(
    filename = "focus_group_transcript.csv",
    content = function(file) {
      utils::write.csv(.fg_transcript_csv(shiny::req(result())$transcript),
                       file, row.names = FALSE, na = "")
    })
  shiny::observeEvent(input$analyze_this, {
    r <- shiny::req(result())
    shared$analysis_handoff(list(result = r, label = r$metadata$topic))
  })
  output$session_result <- shiny::renderUI({
    r <- shiny::req(result())
    m <- r$metadata
    name <- paste("Group", m$group_id %||% 1L, m$branch$arm)
    if (!is.null(active())) {
      tr <- r$transcript
      return(shiny::tagList(
        shiny::tags$h5(name),
        shiny::tags$p("Latest messages first"),
        lapply(rev(seq_len(nrow(tr))), function(i) {
          shiny::tags$p(shiny::tags$strong(tr$speaker_id[i]), tr$text[i])
        })))
    }
    shiny::tagList(
      shiny::tags$h5(paste(name, .fg_report_status(m))),
      shiny::tags$p(LLMR::report(r)),
      shiny::tags$p(.fg_settings_text(m$provider, m$model, m$call_settings$settings[[1]])),
      shiny::tags$p("Seed", m$seed, "|", m$message_mode, "| Responses per question",
                    m$max_participant_responses),
      shiny::tags$h5(if (experiment) "Calls after the cut" else "Model calls"),
      DT::DTOutput(ns("diagnostics")),
      DT::DTOutput(ns("transcript")),
      shiny::tags$h5("Usage"),
      LLMR.shiny::text_block_output(ns("usage"), height = "9rem"),
      shiny::uiOutput(ns("timing")),
      shiny::tags$h5("Save or continue"),
      shiny::downloadButton(ns("download_zip"), "Download full run (.zip)"),
      shiny::tags$p("The zip includes all sessions and the records logged during this run. Keep it private."),
      shiny::tags$details(shiny::tags$summary("Save just this session"),
        shiny::downloadButton(ns("download_jsonl"), "Save session (.fg.jsonl)"),
        shiny::downloadButton(ns("download_csv"), "Transcript (.csv)"),
        shiny::downloadButton(ns("download_rds"), "R object (.rds)")),
      shiny::actionButton(ns("analyze_this"), "Analyze this session"))
  })
  output$usage <- shiny::renderPrint({
    r <- shiny::req(result())
    usage <- r$usage
    cat("Transcript rows:", nrow(r$transcript), "\n")
    cat("Sent tokens:", .fg_usage_text(usage$sent, usage$unknown), "\n")
    cat("Received tokens:", .fg_usage_text(usage$rec, usage$unknown), "\n")
    cat("Total tokens:", .fg_usage_text(usage$total, usage$unknown), "\n")
    cat(.fg_usage_note(usage$unknown))
  })
  timing <- shiny::reactive(.fg_timing_stats(shiny::req(result())$transcript))
  output$timing <- shiny::renderUI({
    shiny::tagList(shiny::tags$h5("Timing"),
      shiny::tags$p(if (timing()$has_wall_time) {
        sprintf("Session wall time: %.1f seconds.", timing()$wall_seconds)
      } else "Session wall time is unavailable."),
      if (!timing()$has_durations) shiny::tags$p("Per-speaker timing is unavailable.") else
        shiny::tagList(DT::DTOutput(ns("timing_table")),
          if (requireNamespace("ggplot2", quietly = TRUE)) {
            shiny::plotOutput(ns("timing_plot"), height = "320px")
          } else LLMR.shiny::install_guidance_ui("ggplot2", "Timing plot")))
  })
  output$timing_table <- DT::renderDT({
    shiny::req(timing()$has_durations)
    .fg_datatable(timing()$speaker_stats, id_cols = character(), dom = "tip",
                  round_cols = c("total_seconds", "mean_seconds"))
  })
  output$timing_plot <- shiny::renderPlot({
    shiny::req(timing()$has_durations, requireNamespace("ggplot2", quietly = TRUE))
    print(.fg_timing_plot(timing()$speaker_stats))
  })
  list(active = active, result = result, sessions = sessions, progress = progress,
       preview = preview)
}

# ---- Run module -------------------------------------------------------------

.fg_run_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("module_ui"))
}

.fg_run_server <- function(id, shared) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    err <- shiny::reactiveVal(NULL)
    # Rows follow the liberal-to-conservative order of the bundled data.
    # The picker returns the selected row indices.
    persona_rows <- LLMR.shiny::persona_selector_server(
      "personas", .fg_personas()
    )

    defaults <- shiny::reactive({
      topic <- trimws(input$topic %|NA|% "")
      if (!nzchar(topic)) topic <- "public libraries"
      .fg_gui_guide(topic, input$prompt_templates %||% "default")
    })
    guide_edited <- shiny::reactiveValues()
    guide_last_default <- shiny::reactiveValues()
    initial_guide <- .fg_gui_guide("public libraries")
    phases <- names(initial_guide)
    for (phase in phases) {
      local({
        current_phase <- phase
        key <- tolower(current_phase)
        input_id <- paste0("guide_", key)
        guide_edited[[key]] <- FALSE
        guide_last_default[[key]] <- .fg_guide_text(
          initial_guide[[current_phase]]
        )
        shiny::observeEvent(input[[input_id]], {
          value <- gsub("\r\n?", "\n", input[[input_id]] %||% "")
          expected <- gsub(
            "\r\n?", "\n", guide_last_default[[key]] %||% ""
          )
          guide_edited[[key]] <- !identical(value, expected)
        }, ignoreInit = TRUE)
      })
    }

    shiny::observeEvent(defaults(), {
      for (phase in phases) {
        key <- tolower(phase)
        if (!isTRUE(guide_edited[[key]])) {
          value <- .fg_guide_text(defaults()[[phase]])
          guide_last_default[[key]] <- value
          shiny::updateTextAreaInput(
            session,
            paste0("guide_", key),
            value = value
          )
        }
      }
    }, ignoreInit = TRUE)

    guide_for_run <- shiny::reactive({
      values <- stats::setNames(lapply(phases, function(phase) {
        input[[paste0("guide_", tolower(phase))]] %||%
          .fg_guide_text(defaults()[[phase]])
      }), phases)
      included <- stats::setNames(lapply(phases, function(phase) {
        input[[paste0("guide_", tolower(phase), "_included")]] %||% TRUE
      }), phases)
      .fg_guide_from_text(values, included)
    })

    output$module_ui <- shiny::renderUI({
      bslib::card(
        bslib::card_header("Run a focus group"),
        bslib::card_body(
          shiny::uiOutput(ns("err")),
          shiny::tags$p("Choose a guide and participants. Live runs use the settings in the sidebar."),
          bslib::accordion(
            id = ns("run_sections"),
            open = "study",
            bslib::accordion_panel(
              "1. Study",
              value = "study",
              shiny::textInput(
                ns("topic"),
                "Topic",
                value = "public libraries",
                width = "100%"
              ),
              shiny::numericInput(ns("n_groups"), "Groups", value = 1, min = 1, step = 1),
              shiny::selectInput(ns("prompt_templates"), "Template set",
                choices = c("Default" = "default", "Plain" = "plain")),
              shiny::tags$p("Default encourages dissent. Plain omits cues about agreement and style.",
                            "Switching sets updates unedited exploration questions.")
            ),
            bslib::accordion_panel(
              "2. Discussion guide",
              value = "guide",
              .fg_guide_editor_ui(ns)
            ),
            bslib::accordion_panel(
              "3. Participants",
              value = "participants",
              shiny::numericInput(
                ns("n_participants"),
                "Participants",
                value = 3,
                min = 1,
                step = 1
              ),
              shiny::radioButtons(
                ns("source"),
                shiny::tagList(
                  "Participants drawn from ",
                  LLMR.shiny::help_tip(
                    "Use demographic fields alone, or select respondent fields to include in each persona."
                  )
                ),
                choices = c(
                  "ANES demographics" = "synthetic",
                  "ANES respondent fields" = "anes"
                ),
                selected = "synthetic",
                inline = TRUE
              ),
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] == 'anes'", ns("source")),
                shiny::tags$p(
                  class = "text-muted small",
                  paste(
                    "Pick rows to use as participants. The list runs from",
                    "most liberal at the top to most conservative at the",
                    "bottom. Select none to sample from the available records",
                    "automatically."
                  )
                ),
                LLMR.shiny::persona_selector_ui(ns("personas")),
                shiny::tags$style(
                  ".fg-persona-column-picker .selectize-input {",
                  "max-height: 10rem; overflow-y: auto;",
                  "}"
                ),
                shiny::tags$div(
                  class = "fg-persona-column-picker",
                  shiny::selectizeInput(
                    ns("persona_cols"),
                    "Columns rendered into each persona",
                    choices = names(.fg_personas()),
                    selected = names(.fg_personas()),
                    multiple = TRUE,
                    options = list(
                      plugins = list("remove_button"),
                      maxOptions = ncol(.fg_personas())
                    )
                  )
                ),
                shiny::uiOutput(ns("persona_detail_ui"))
              )
            ),
            bslib::accordion_panel(
              "4. Conversation",
              value = "conversation",
              shiny::fluidRow(
                shiny::column(4, shiny::selectInput(
                  ns("flow"),
                  shiny::tagList(
                    "Turn-taking flow ",
                    LLMR.shiny::help_tip(
                      "Determines how the next participant is selected."
                    )
                  ),
                  choices = c(
                    "Round robin" = "round_robin",
                    "Desire based" = "desire_based",
                    "Probabilistic" = "probabilistic"
                  ),
                  selected = "round_robin"
                )),
                shiny::column(4, shiny::selectInput(
                  ns("message_mode"),
                  shiny::tagList(
                    "Message construction ",
                    LLMR.shiny::help_tip(
                      "Role flip separates speakers by role. Flat sends one labeled transcript."
                    )
                  ),
                  choices = c("Role flip" = "roleflip", "Flat" = "flat"),
                  selected = "roleflip"
                )),
                shiny::column(4, shiny::numericInput(
                  ns("max_resp"),
                  shiny::tagList(
                    "Max responses per question ",
                    LLMR.shiny::help_tip(
                      "Sets how many participant replies follow each moderator question."
                    )
                  ),
                  value = 1,
                  min = 1,
                  step = 1
                ))
              ),
              shiny::numericInput(
                ns("seed"),
                shiny::tagList(
                  "Seed ",
                  LLMR.shiny::help_tip(
                    "Controls participant sampling and speaker-order randomness, not model output."
                  )
                ),
                value = 110,
                step = 1
              )
            )
          ),
          shiny::uiOutput(ns("cost_note")),
          shiny::uiOutput(ns("run_action")),
          shiny::textOutput(ns("progress")),
          shiny::tags$hr(), shiny::uiOutput(ns("selection")),
          shiny::uiOutput(ns("session_result")), shiny::uiOutput(ns("results"))))
    })

    output$err <- shiny::renderUI(err())

    output$persona_detail_ui <- shiny::renderUI({
      rows <- persona_rows()
      if (!length(rows)) {
        return(shiny::tags$p(
          class = "text-muted small",
          "Select one or more persona rows to inspect the full rendered text."
        ))
      }
      selected <- as.character(utils::tail(rows, 1L))
      shiny::tagList(
        shiny::selectInput(
          ns("persona_detail_row"),
          "Inspect selected persona",
          choices = stats::setNames(as.character(rows), paste("Row", rows)),
          selected = selected
        ),
        LLMR.shiny::text_block_output(ns("persona_detail_text"), height = "14rem")
      )
    })

    output$persona_detail_text <- shiny::renderText({
      rows <- persona_rows()
      shiny::req(length(rows))
      row <- as.integer(input$persona_detail_row %||% utils::tail(rows, 1L))
      p <- run$preview()
      shiny::validate(shiny::need(!is.null(p$job), p$reason))
      agents <- p$job$fg$agents
      id <- names(attr(agents, "source_rows"))[match(row, attr(agents, "source_rows"))]
      shiny::req(!is.na(id))
      agent <- .fg_copy_agent(agents[[id]])
      agent$prompt_templates <- p$job$fg$prompt_templates
      agent$persona_description
    })

    prepare <- function(config, runner) {
      topic <- trimws(input$topic %||% "public libraries")
      guide <- guide_for_run()
      rows <- persona_rows()
      anes <- identical(input$source, "anes")
      n <- if (anes && length(rows)) length(unique(rows)) else input$n_participants %||% 3L
      fields <- input$persona_cols
      if (anes && !length(fields)) stop("Select persona columns for the participants.", call. = FALSE)
      flow <- input$flow %||% "round_robin"
      mode <- .fg_message_mode(input$message_mode %||% "roleflip")
      responses <- input$max_resp %||% 1L
      templates <- input$prompt_templates %||% "default"
      groups <- input$n_groups %||% 1L
      one_group <- function(seed) {
        agents <- NULL
        if (anes) {
          data <- .fg_personas()
          selected <- data[, fields, drop = FALSE]
          attr(selected, "dictionary") <- attr(data, "dictionary")
          agents <- withr::with_options(list(focusgroup.seed = seed),
            create_agents_from_data(selected, n, config,
              demographic_cols = attr(data, "demographic_fields"),
              rows = if (length(rows)) rows else NULL))
          agents <- .fg_roster_provenance(agents, data, attr(agents, "source_rows"))
        }
        run_focus_group(topic, config, n_participants = n, agents = agents,
          guide = guide, flow = flow, message_mode = mode, seed = seed,
          max_participant_responses = responses, prompt_templates = templates,
          verbose = FALSE, .runner = runner)
      }
      .fg_turn_groups(one_group, groups, input$seed %||% 110L)
    }
    run <- .fg_live_run(input, output, session, shared, "run", prepare, err)
    result <- run$result
    output$guide_preview <- shiny::renderUI({
      guide <- guide_for_run()
      shiny::tags$p(sprintf("The guide has %d phases and %d moderator turns.",
                            length(guide), sum(lengths(guide))))
    })
    output$results <- shiny::renderUI({
      if (!is.null(result())) return(NULL)
      if (identical(shared$mode(), "demo")) {
        shiny::tagList(LLMR.shiny::demo_banner_ui(), DT::DTOutput(ns("demo_transcript")),
                       shiny::downloadButton(ns("download_zip"), "Download demo (.zip)"))
      } else if (!is.null(.fg_live_blocker(shared)) && !isTRUE(shared$can_run())) LLMR.shiny::live_run_blocker_ui(shared$key())
    })
    output$demo_transcript <- DT::renderDT({
      .fg_datatable(LLMR.shiny::annotate_demo_result(.fg_demo_transcript()),
                    text_col = "text", id_cols = character())
    })
    run
  })
}

.fg_experiment_plot <- function(responses) {
  ggplot2::ggplot(
    responses,
    ggplot2::aes(x = .data$arm_label, y = .data$words)
  ) +
    ggplot2::geom_boxplot(outlier.shape = NA, fill = "#D9E6EC") +
    ggplot2::geom_jitter(width = 0.08, height = 0, color = "#2C3E50") +
    ggplot2::labs(
      x = NULL,
      y = "Response length in words",
      title = "Response length by arm"
    ) +
    ggplot2::theme_minimal(base_size = 13)
}

.fg_demo_transcript <- function() {
  data.frame(
    speaker = c("Moderator","P1","P2","P3","P1","Moderator","P2","P3"),
    text = c("Welcome. Today we discuss public libraries. What comes to mind?",
             "The library is one of the few quiet public places in my neighborhood.",
             "For me it is internet access. I used it when my service was interrupted.",
             "The children's programs matter, but their schedule is hard for working parents.",
             "Right, longer evening hours would make the building more useful.",
             "Access, programs, and hours have come up. What else should we consider?",
             "The collection needs more books in the languages people speak nearby.",
             "Staff help matters too. Finding public records can be difficult."),
    stringsAsFactors = FALSE)
}

# A result holds the session tables. A standalone session supplies the
# same data through its own fields and the fields of its agents.
.fg_read_upload <- function(file, transcript = FALSE) {
  name <- tolower(file$name)
  if (endsWith(name, ".jsonl")) {
    # Keep a single line from being interpreted as a local file name.
    lines <- readLines(file$datapath, warn = FALSE, encoding = "UTF-8")
    return(focus_group_from_transcript(paste0(lines, "\n")))
  }
  if (transcript && endsWith(name, ".csv")) return(.fg_read_transcript_csv(file))
  invalid <- function() {
    stop("Open a .fg.jsonl session or an RDS file containing a FocusGroup or focus_group_result.",
         if (transcript) " Analyze also opens CSV and RDS transcript tables.", call. = FALSE)
  }
  if (!endsWith(name, ".rds")) invalid()
  x <- readRDS(file$datapath)
  if (transcript && is.data.frame(x)) {
    .fg_plain_data(x)
    return(x)
  }
  standalone <- inherits(x, "FocusGroup")
  if (!standalone && !(inherits(x, "focus_group_result") && typeof(x) == "list")) invalid()
  if (!standalone) class(x) <- c("focus_group_result", "list")
  saved <- if (standalone) x else x[["focus_group"]]
  if (!is.null(saved)) {
    g <- .fg_saved_fields(saved, names(FocusGroup$public_fields))
    attr(g, "session_status") <- attr(saved, "session_status", exact = TRUE)
    if (typeof(g$agents) != "list") stop("The field agents must hold a roster.", call. = FALSE)
    agents <- unclass(g$agents)
    agents[] <- lapply(agents, .fg_saved_fields, setdiff(names(FGAgent$public_fields), ".runner"))
    g$agents <- agents
    flow <- g$turn_taking_flow
    enclosure <- .fg_saved_fields(flow, ".__enclos_env__")$.__enclos_env__
    private <- .fg_saved_fields(enclosure, "private")$private
    params <- .fg_saved_fields(private, c("base_propensities", "recovery_increment",
                                          "min_desire_threshold", "on_desire_failure"))
    g$turn_taking_flow <- structure(list(.__enclos_env__ = list(private = params)), class = class(flow))
    if (standalone) x <- g else x$focus_group <- structure(g, class = "FocusGroup")
  }
  .fg_plain_data(x)
  if (standalone) x <- .fg_object_result(x)
  if (!is.data.frame(x$transcript)) invalid()
  focus_group_from_transcript(x)
}

# Read an uploaded transcript CSV with every value kept as written. Type
# inference would turn the speaker ids 001 and 01 into the same number 1,
# round long numeric ids, and make the text "NA" missing. The columns other
# than the speaker, the text, and response ids are given their usual types
# once the user has mapped the columns; see .fg_convert_upload_columns().
.fg_read_transcript_csv <- function(file) {
  out <- LLMR.shiny::read_csv_upload(file, col_classes = "character",
                                     na_strings = character(0))
  attr(out, "focusgroup_csv_upload") <- TRUE
  out
}

# Give the columns of an uploaded transcript other than `keep` (the mapped
# speaker and text columns) and `response_id` the types utils::read.csv()
# would have inferred, with "NA" read as missing. Other data frames are
# returned unchanged.
.fg_convert_upload_columns <- function(df, keep) {
  if (!isTRUE(attr(df, "focusgroup_csv_upload"))) return(df)
  attr(df, "focusgroup_csv_upload") <- NULL
  for (j in which(!names(df) %in% c(keep, "response_id"))) {
    df[[j]] <- utils::type.convert(df[[j]], as.is = TRUE, na.strings = "NA")
  }
  df
}

.fg_prepare_analysis_source <- function(obj, speaker_col = NULL,
                                        text_col = NULL) {
  if (inherits(obj, "focus_group_result")) {
    return(list(
      focus_group = obj$focus_group,
      transcript = obj$transcript
    ))
  }
  if (inherits(obj, "FocusGroup")) {
    return(list(
      focus_group = obj,
      transcript = .fg_transcript_data(obj$conversation_log)
    ))
  }
  if (!is.data.frame(obj)) {
    stop(
      "The source must be a transcript data frame, FocusGroup, or focus_group_result.",
      call. = FALSE
    )
  }

  # Display the same imported turns the analysis reads.
  defaults <- .fg_analysis_column_defaults(obj)
  speaker_col <- speaker_col %||% defaults$speaker
  text_col <- text_col %||% defaults$text
  LLMR.shiny::validate_column_mapping(obj, text_col, speaker_col)
  if (identical(speaker_col, text_col)) {
    stop("Select different speaker and text columns.", call. = FALSE)
  }
  obj <- .fg_convert_upload_columns(obj, c(speaker_col, text_col))
  fg <- focus_group_from_transcript(obj, speaker_col, text_col)
  list(focus_group = fg, transcript = .fg_transcript_data(fg$conversation_log))
}

.fg_missing_analysis_packages <- function(include_plots = TRUE) {
  packages <- c("topicmodels", "tidytext", "quanteda", "quanteda.textstats")
  if (isTRUE(include_plots)) packages <- c(packages, "ggplot2")
  packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
}

.fg_tfidf_plot <- function(top_terms) {
  names(top_terms) <- c("speaker_id", "rank", "term", "tf_idf")
  plot_data <- top_terms[
    order(top_terms$speaker_id, top_terms$rank),
    ,
    drop = FALSE
  ]
  plot_data$term_key <- paste(
    plot_data$speaker_id,
    plot_data$rank,
    plot_data$term,
    sep = "\r"
  )
  plot_data$term_key <- factor(
    plot_data$term_key,
    levels = rev(unique(plot_data$term_key))
  )

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = .data$term_key, y = .data$tf_idf)
  ) +
    ggplot2::geom_col(fill = "#2C6E8F", width = 0.75) +
    ggplot2::coord_flip() +
    ggplot2::facet_wrap(
      ggplot2::vars(.data$speaker_id),
      scales = "free_y"
    ) +
    ggplot2::scale_x_discrete(
      labels = function(value) sub("^[^\r]+\r[^\r]+\r", "", value)
    ) +
    ggplot2::scale_y_continuous(
      labels = function(value) {
        format(signif(value, 3L), trim = TRUE, scientific = FALSE)
      }
    ) +
    ggplot2::labs(
      x = NULL,
      y = "TF-IDF",
      title = "Top terms by speaker"
    ) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(size = 11)
    )
}

# ---- analyze module ---------------------------------------------------------

.fg_analysis_column_defaults <- function(df) {
  columns <- LLMR.shiny::column_names_for_mapping(df)
  if (!length(columns)) {
    return(list(
      columns = character(),
      speaker = NULL,
      text = NULL
    ))
  }

  normalize <- function(x) {
    gsub("[^[:alnum:]]", "", tolower(trimws(x)))
  }
  speaker_variants <- c(
    "speaker_id", "speaker", "agent", "role",
    "id", "doc_id", "unit_id"
  )
  matched <- match(
    normalize(speaker_variants),
    normalize(columns),
    nomatch = 0L
  )
  matched <- matched[matched > 0L]
  speaker <- if (length(matched)) {
    columns[[matched[[1L]]]]
  } else {
    NULL
  }
  text <- LLMR.shiny::guess_column(
    columns,
    kind = "text",
    exclude = speaker %||% character()
  )
  speaker <- if (is.null(speaker)) {
    LLMR.shiny::guess_column(
      columns,
      kind = "id",
      exclude = text %||% character()
    )
  } else {
    speaker
  }

  list(columns = columns, speaker = speaker, text = text)
}

.fg_analyze_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("module_ui"))
}

.fg_analyze_server <- function(id, shared) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    raw <- shiny::reactiveVal(NULL)
    focus_group <- shiny::reactiveVal(NULL)
    transcript <- shiny::reactiveVal(NULL)
    analysis <- shiny::reactiveVal(NULL)
    analysis_settings <- shiny::reactiveVal(list(
      num_topics = 5L,
      include_plots = TRUE,
      text_col = NULL
    ))
    source_label <- shiny::reactiveVal("No transcript loaded")
    err <- shiny::reactiveVal(NULL)
    warn_card <- function(message) {
      bslib::card(class = "border-warning", bslib::card_body(message))
    }
    warn_user <- function(message, ui = warn_card(message)) {
      err(ui)
      shiny::showNotification(message, type = "warning")
      invisible(NULL)
    }
    output$module_ui <- shiny::renderUI({
      bslib::card(
        bslib::card_header("Analyze a focus-group transcript"),
        bslib::card_body(
          shiny::uiOutput(ns("err")),
          shiny::fluidRow(
            shiny::column(6, shiny::fileInput(
              ns("file"),
              "Transcript file",
              accept = c(".jsonl", ".csv", ".rds"),
              placeholder = "Choose a session or transcript"
            )),
            shiny::column(
              6,
              shiny::actionButton(ns("load_demo"), "Load demo transcript")
            )),
          shiny::tags$p(
            class = "text-muted small",
            "Upload a .fg.jsonl session or a CSV transcript. You can also open a trusted",
            "RDS file containing a session, result or transcript table."
          ),
          shiny::uiOutput(ns("source")),
          shiny::uiOutput(ns("map_ui")),
          shiny::uiOutput(ns("record")),
          shiny::tags$div(
            class = "mb-2",
            shiny::tags$strong("Analysis options "),
            LLMR.shiny::help_tip(
              "Descriptive analysis runs offline. Themes and a model summary use live calls."
            )
          ),
          shiny::fluidRow(
            shiny::column(
              4,
              shiny::numericInput(
                ns("num_topics"),
                shiny::tagList(
                  "Number of topics ",
                  LLMR.shiny::help_tip(
                    "Sets the requested topic count for the optional LDA analysis."
                  )
                ),
                value = 5,
                min = 1,
                step = 1
              )
            ),
            shiny::column(
              4,
              shiny::checkboxInput(
                ns("include_plots"),
                shiny::tagList(
                  "Descriptive plots ",
                  LLMR.shiny::help_tip(
                    "Requests the package's four ggplot2 transcript plots."
                  )
                ),
                value = TRUE
              )
            )
          ),
          shiny::uiOutput(ns("analysis_actions")),
          shiny::uiOutput(ns("analysis_download")),
          shiny::uiOutput(ns("checked")),
          shiny::tags$hr(), shiny::uiOutput(ns("results"))))
    })

    checked <- shiny::reactiveVal(NULL)
    live_settings <- shiny::reactiveVal(NULL)
    history <- shiny::reactiveVal(list())
    log <- new.env(parent = emptyenv())
    action <- shiny::reactive({
      h <- history()
      if (length(h$actions)) list(calls = .fg_calls_data(h$calls), actions = h$actions)
    })
    demo <- shiny::reactive(LLMR.shiny::is_demo_result(raw()))
    display_text <- function(x) {
      if (demo()) paste(LLMR.shiny::demo_notice(), x, sep = "\n") else x
    }
    display_table <- function(data, ...) {
      if (demo()) data <- LLMR.shiny::annotate_demo_result(data)
      .fg_datatable(data, ...)
    }
    display_plot <- function(plot) {
      if (demo()) plot <- plot + ggplot2::labs(caption = LLMR.shiny::demo_notice())
      print(plot)
    }
    record <- shiny::reactive({
      x <- raw()
      if (inherits(x, c("FocusGroup", "focus_group_result"))) x
    })
    output$record <- shiny::renderUI({
      x <- shiny::req(record())
      m <- if (inherits(x, "FocusGroup")) .fg_object_result(x)$metadata else x$metadata
      settings <- m$call_settings
      summary <- if (inherits(x, "FocusGroup")) x$final_summary else x$summary
      shiny::tagList(
        shiny::tags$h5("Session report"),
        shiny::tags$p(display_text(LLMR::report(x))),
        DT::DTOutput(ns("record_diagnostics")),
        if (length(m$failure$message)) shiny::tags$pre(.fg_redact_secrets(m$failure$message)),
        if (is.data.frame(settings) && nrow(settings) > 0L) {
          shiny::tags$details(
            shiny::tags$summary("Recorded settings"),
            shiny::tags$p("Seed", m$seed %|NA|% "unknown", "|", m$message_mode %|NA|% "unknown",
                          "| Responses per question", m$max_participant_responses %|NA|% "unknown"),
            lapply(seq_len(nrow(settings)), function(i) {
              shiny::tags$p(settings$call_type[i], settings$agent_id[i] %|NA|% "",
                .fg_settings_text(settings$provider[i], settings$model[i], settings$settings[[i]]))
            }))
        },
        if (length(summary)) shiny::tags$details(
          shiny::tags$summary("Saved summary"),
          shiny::tags$p(summary %|NA|% "The final summary call failed.")),
        DT::DTOutput(ns("saved_transcript")),
        shiny::downloadButton(ns("download_jsonl"), "Save session (.fg.jsonl)"),
        shiny::downloadButton(ns("player"), "Download replay (.html)"),
        shiny::actionButton(ns("continue_session"), "Continue this session"))
    })
    output$record_diagnostics <- DT::renderDT({
      x <- shiny::req(record())
      if (inherits(x, "FocusGroup")) x <- .fg_object_result(x)
      display_table(.fg_studio_diagnostics(x), dom = "t")
    })
    output$saved_transcript <- DT::renderDT({
      x <- shiny::req(record())
      tr <- if (inherits(x, "FocusGroup")) .fg_transcript_data(x$conversation_log) else x$transcript
      display_table(.fg_transcript_csv(tr), text_col = "text")
    })
    output$download_jsonl <- shiny::downloadHandler(
      filename = "focus_group.fg.jsonl",
      content = function(file) writeLines(format(shiny::req(record())), file))
    output$player <- shiny::downloadHandler(
      filename = "focus_group.html",
      content = function(file) {
        tryCatch(withCallingHandlers(fg_player(shiny::req(record()), file, open = FALSE),
                                      warning = .fg_studio_notice),
                 error = function(e) {
                   warn_user(conditionMessage(e))
                   stop(e)
                 })
      })
    shiny::observeEvent(input$continue_session, {
      x <- shiny::req(record())
      shared$continuation_handoff(if (inherits(x, "FocusGroup")) x else x$focus_group)
    })

    revision <- shiny::reactiveVal(0L)
    logging <- shiny::reactive({
      revision()
      LLMR::llm_log_active()
    })
    blocker <- shiny::reactive({
      logging()
      if (!is.null(shared$running())) return("A run is in progress.")
      .fg_live_blocker(shared)
    })
    analysis_limit <- shiny::reactive({
      cap <- shared$max_tokens() %|NA|% ""
      if (nzchar(trimws(cap))) 4L else 2L
    })
    output$analysis_actions <- shiny::renderUI({
      why <- blocker()
      ready <- !is.null(focus_group())
      shiny::tagList(
        shiny::actionButton(ns("analyze"), "Run descriptive analysis", class = "btn-primary",
                            disabled = is.null(raw())),
        shiny::actionButton(ns("model_analyze"), "Generate themes and model summary",
                            disabled = !ready || !is.null(why)),
        shiny::actionButton(ns("summarize"), "Summarize session with evidence checks",
                            disabled = (is.null(record()) && !ready) || !is.null(why)),
        shiny::tags$p(class = "text-muted small",
          if (!ready) "Run descriptive analysis before generating themes.",
          .fg_log_notice(logging()), why %||% sprintf(paste("Themes and a model summary use at most %d calls.",
                                "A checked summary uses at most two calls."), analysis_limit())))
    })
    output$checked <- shiny::renderUI({
      x <- shiny::req(checked())
      shiny::tagList(shiny::tags$h5("Session summary"),
        shiny::tags$p(display_text(LLMR::report(x))),
        shiny::tags$p(display_text(.fg_settings_text(x$metadata$provider,
          x$metadata$model, x$metadata$settings))),
        shiny::tags$p(display_text(x$summaries$text %|NA|% "No summary was returned.")),
        DT::DTOutput(ns("checks")))
    })
    output$checks <- DT::renderDT({
      x <- shiny::req(checked())
      display_table(x$checks, text_col = "detail")
    })
    output$live_settings <- shiny::renderText(display_text(shiny::req(live_settings())))
    output$analysis_download <- shiny::renderUI({
      shiny::req(analysis() %||% action())
      shiny::tagList(
        if (!is.null(action())) shiny::tagList(
          shiny::tags$h5("Model actions on this source"), DT::DTOutput(ns("diagnostics"))),
        shiny::downloadButton(ns("download_zip"), "Download analysis (.zip)"),
        shiny::tags$p("The zip includes the source session and every model action on it.",
                      "Keep the files private."))
    })
    output$diagnostics <- DT::renderDT({
      display_table(.fg_studio_diagnostics(shiny::req(action())), dom = "t")
    })
    output$download_zip <- shiny::downloadHandler(
      filename = "focus_group_analysis.zip",
      content = function(file) {
        x <- shiny::req(record() %||% focus_group())
        if (inherits(x, "FocusGroup")) x <- .fg_object_result(x)
        if (demo()) x$metadata$run_mode <- "demo"
        a <- analysis()
        if (!is.null(a)) {
          # Keep fitted tables and plot names. Plot objects can capture the session.
          a$topics <- Filter(is.data.frame, a$topics)
          a$plots <- names(a$plots)
        }
        data <- list(analysis = a, demo = demo(), settings = if (!is.null(a)) analysis_settings(),
          top_n = input$tfidf_top_n %||% 8L, themes = a$themes, model_summary = a$model_summary,
          checks = checked()$checks, summaries = checked()$summaries,
          calls = action()$calls, actions = history()$actions)
        .fg_write_bundle(file, list(Source = x), log$path, "analysis", data)
      })

    output$err <- shiny::renderUI(err())
    output$source <- shiny::renderUI({
      shiny::tags$div(
        class = "border rounded p-2 mb-3 bg-body-tertiary",
        shiny::tags$strong("Current source: "),
        source_label(), if (demo()) LLMR.shiny::demo_banner_ui()
      )
    })

    reset_analysis <- function() {
      history(list())
      log <<- new.env(parent = emptyenv())
      checked(NULL)
      live_settings(NULL)
      source_label("No transcript loaded")
      focus_group(NULL)
      transcript(NULL)
      analysis(NULL)
      analysis_settings(list(
        num_topics = 5L,
        include_plots = TRUE,
        text_col = NULL
      ))
    }

    shiny::observeEvent(input$file, {
      obj <- tryCatch(
        withCallingHandlers(.fg_read_upload(input$file, transcript = TRUE),
                            warning = .fg_studio_notice),
        error = function(e) {
          warn_user(conditionMessage(e))
          NULL
        })
      if (is.null(obj)) return()
      err(NULL)
      reset_analysis()
      raw(obj)
      source_label(paste0("Uploaded file: ", input$file$name))
    })
    shiny::observeEvent(input$load_demo, {
      err(NULL)
      reset_analysis()
      raw(LLMR.shiny::annotate_demo_result(.fg_demo_transcript()))
      source_label("Bundled demo transcript")
    })

    shiny::observeEvent(shared$analysis_handoff(), {
      handoff <- shared$analysis_handoff()
      shared$analysis_handoff(NULL)
      err(NULL)
      reset_analysis()
      raw(handoff$result)
      source_label(handoff$label)
    })

    output$map_ui <- shiny::renderUI({
      df <- raw()
      if (!is.data.frame(df)) return(NULL)
      defaults <- .fg_analysis_column_defaults(df)
      cols <- defaults$columns
      if (!length(cols)) return(warn_card("The transcript has no columns."))
      shiny::fluidRow(
        shiny::column(
          6,
          shiny::selectInput(
            ns("speaker_col"),
            "Speaker column",
            choices = cols,
            selected = defaults$speaker
          )
        ),
        shiny::column(
          6,
          shiny::selectInput(
            ns("text_col"),
            "Text column",
            choices = cols,
            selected = defaults$text
          )
        )
      )
    })

    shiny::observeEvent(input$analyze, {
      err(NULL)
      obj <- raw()
      if (is.null(obj)) {
        warn_user("Load a transcript or the bundled demo before analyzing.")
        return()
      }
      prepared <- tryCatch(
        withCallingHandlers(.fg_prepare_analysis_source(
          obj,
          speaker_col = input$speaker_col,
          text_col = input$text_col
        ), warning = function(w) {
          warn_user(conditionMessage(w))
          invokeRestart("muffleWarning")
        }),
        error = function(e) {
          warn_user(conditionMessage(e))
          NULL
        }
      )
      if (is.null(prepared)) return()

      analysis(NULL)
      checked(NULL)
      live_settings(NULL)
      result <- LLMR.shiny::safe_llmr_call(
        withCallingHandlers(analyze_focus_group(
          prepared$focus_group,
          num_topics = input$num_topics %||% 5L,
          include_plots = isTRUE(input$include_plots),
          config = NULL
        ), warning = .fg_studio_notice)
      )
      if (!result$ok) {
        err(result$ui)
        return()
      }
      focus_group(prepared$focus_group)
      transcript(prepared$transcript)
      analysis(result$value)
      analysis_settings(list(
        num_topics = input$num_topics %||% 5L,
        include_plots = isTRUE(input$include_plots),
        text_col = "text"
      ))
    })

    model_action <- function(summary) {
      err(NULL)
      if (!identical(logging(), LLMR::llm_log_active())) {
        revision(revision() + 1L)
        return(warn_user("Logging changed. Check the estimate and run again."))
      }
      if (!is.null(blocker())) return(warn_user(blocker()))
      x <- if (summary) record() %||% focus_group() else focus_group()
      if (is.null(x)) return(warn_user("Load a session or run descriptive analysis first."))
      provider <- shared$provider()
      recorder <- .fg_studio_recorder(log)
      limit <- if (summary) 2L else analysis_limit()
      recorder$start(session, limit)
      if (summary) checked(NULL) else {
        analysis(NULL)
        live_settings(NULL)
      }
      store <- new.env(parent = emptyenv())
      store$calls <- list()
      on.exit(recorder$finish(shared), add = TRUE)
      config <- NULL
      result <- LLMR.shiny::safe_llmr_call(withCallingHandlers(.fg_collect_calls({
        config <- .fg_studio_config(shared)
        if (summary) {
          summarize_focus_group(x, config, by = "session", .runner = recorder$runner)
        } else {
          # The sidebar supplies the effort for this action. Leave the
          # recorded session and its token counts intact.
          g <- .fg_clone_session(x)
          g$reasoning_effort <- NULL
          analyze_focus_group(g, num_topics = input$num_topics %||% 5L,
            include_plots = isTRUE(input$include_plots), config = config,
            .runner = recorder$runner)
        }
      }, store), warning = .fg_studio_notice), provider)

      # Number calls across all actions on this source, including failed attempts.
      h <- history()
      ids <- length(h$calls) + seq_along(store$calls)
      for (i in seq_along(ids)) {
        call <- store$calls[[i]]
        call$call_id <- ids[i]
        call$messages <- NULL
        call$error <- .fg_redact_secrets(call$error)
        h$calls[[ids[i]]] <- call
      }
      value <- result$value %||% result$error$partial
      h$actions[[length(h$actions) + 1L]] <- list(
        type = if (summary) "checked_summary" else "model_analysis",
        provider = provider, model = config$model %||% shared$model(),
        settings = .fg_call_settings(config), max_calls = limit, call_ids = ids,
        num_topics = if (!summary) input$num_topics %||% 5L,
        include_plots = if (!summary) isTRUE(input$include_plots),
        complete = result$ok,
        error = if (!result$ok) .fg_redact_secrets(conditionMessage(result$error)),
        themes = value$themes, model_summary = value$model_summary,
        summaries = value$summaries, checks = result$error$checks %||% value$checks)
      history(h)
      if (!result$ok) {
        err(result$ui)
        if (summary) checked(result$error$partial)
        return()
      }
      if (summary) {
        checked(result$value)
      } else {
        live_settings(.fg_settings_text(provider, config$model, .fg_call_settings(config)))
        analysis(result$value)
        analysis_settings(list(num_topics = input$num_topics %||% 5L,
          include_plots = isTRUE(input$include_plots), text_col = "text"))
      }
    }
    shiny::observeEvent(input$model_analyze, model_action(FALSE))
    shiny::observeEvent(input$summarize, model_action(TRUE))

    shiny::observe({
      if (!identical(shared$active_tab(), "analyze")) return()
      if (!is.null(shared$running())) return()
      ready <- is.null(blocker()) && (!is.null(record()) || !is.null(focus_group()))
      calls <- if (!ready || identical(logging()$reuse, "only")) 0L else if (is.null(focus_group())) 2L else analysis_limit()
      shiny::isolate(shared$set_plan(calls, "Model analysis or checked summary"))
    })

    tables <- shiny::reactive({
      a <- shiny::req(analysis())
      top_n <- .fg_positive_whole(input$tfidf_top_n %||% 8L, "Terms shown per speaker")
      .fg_analysis_tables(a, top_n)
    })

    output$results <- shiny::renderUI({
      shiny::validate(shiny::need(
        !is.null(analysis()),
        "Load a transcript or the bundled demo, then run descriptive analysis."
      ))
      result <- analysis()
      topics <- result$topics
      timing <- .fg_timing_stats(transcript())
      settings <- analysis_settings()
      issue_table <- tables()$issues
      missing_packages <- .fg_missing_analysis_packages(
        settings$include_plots
      )
      shiny::tagList(
        if (demo()) LLMR.shiny::demo_banner_ui(),
        if (is.null(record())) shiny::tagList(
          shiny::tags$h5("Transcript"), DT::DTOutput(ns("analysis_transcript"))),
        shiny::tags$h5("Basic statistics"),
        DT::DTOutput(ns("basic_stats")),
        shiny::tags$h6("Text included in the analysis"),
        LLMR.shiny::text_block_output(
          ns("full_transcript"),
          height = "20rem"
        ),
        shiny::tags$h5("Topics"),
        if (length(topics)) {
          shiny::tagList(
            shiny::tags$h6("Topic labels"),
            DT::DTOutput(ns("topic_labels")),
            shiny::tags$h6("Top terms"),
            DT::DTOutput(ns("topic_terms")),
            shiny::tags$h6("Document-topic proportions"),
            DT::DTOutput(ns("document_topics"))
          )
        } else {
          shiny::tags$p(
            class = "text-muted",
            "Topic modeling was skipped or returned no result; see Analysis issues."
          )
        },
        shiny::tags$h5("TF-IDF"),
        if (nrow(result$tfidf)) {
          available_terms <- max(
            as.integer(table(result$tfidf$speaker_id)),
            1L
          )
          shiny::tagList(
            shiny::numericInput(
              ns("tfidf_top_n"),
              "Terms shown per speaker",
              value = min(8L, available_terms),
              min = 1,
              max = available_terms,
              step = 1,
              width = "14rem"
            ),
            shiny::tags$h6("Top terms per speaker"),
            DT::DTOutput(ns("tfidf")),
            if (requireNamespace("ggplot2", quietly = TRUE)) {
              shiny::plotOutput(ns("tfidf_plot"), height = "440px")
            } else {
              LLMR.shiny::install_guidance_ui(
                "ggplot2",
                "TF-IDF plot"
              )
            }
          )
        } else {
          shiny::tags$p(
            class = "text-muted",
            "TF-IDF was skipped or returned no terms; see Analysis issues."
          )
        },
        shiny::tags$h5("Readability"),
        if (nrow(result$readability)) {
          DT::DTOutput(ns("readability"))
        } else {
          shiny::tags$p(
            class = "text-muted",
            "Readability was skipped or returned no scores; see Analysis issues."
          )
        },
        shiny::tags$h5("Model-dependent analysis"),
        shiny::textOutput(ns("live_settings")),
        shiny::tags$h6("Themes"),
        LLMR.shiny::text_block_output(ns("themes"), height = "16rem"),
        shiny::tags$h6("Model summary"),
        LLMR.shiny::text_block_output(ns("model_summary"), height = "16rem"),
        shiny::tags$h5("Package plots"),
        if (length(result$plots)) {
          bslib::layout_column_wrap(
            width = 1 / 2,
            lapply(names(result$plots), function(name) {
              bslib::card(
                bslib::card_header(gsub("_", " ", name)),
                bslib::card_body(
                  shiny::plotOutput(
                    ns(paste0("analysis_plot_", name)),
                    height = "300px"
                  )
                )
              )
            })
          )
        } else {
          shiny::tags$p(
            class = "text-muted",
            if (settings$include_plots) {
              "Package plots were skipped or returned no result; see Analysis issues."
            } else {
              "Package plots were not requested."
            }
          )
        },
        shiny::tags$h5("Timing"),
        if (timing$has_wall_time) {
          shiny::tags$p(sprintf(
            "Total session wall time: %.1f seconds.",
            timing$wall_seconds
          ))
        } else {
          shiny::tags$p(
            class = "text-muted",
            "Total session wall time is unavailable because the source lacks two valid timestamps."
          )
        },
        if (timing$has_durations) {
          shiny::tagList(
            DT::DTOutput(ns("analysis_timing_table")),
            if (requireNamespace("ggplot2", quietly = TRUE)) {
              shiny::plotOutput(ns("analysis_timing_plot"), height = "320px")
            } else {
              LLMR.shiny::install_guidance_ui("ggplot2", "Timing plot")
            }
          )
        } else {
          shiny::tags$p(
            class = "text-muted",
            "Per-speaker timing is unavailable because this source has no duration_s values."
          )
        },
        if (length(missing_packages)) {
          shiny::tagList(
            shiny::tags$h5("Optional packages"),
            lapply(missing_packages, function(package) {
              LLMR.shiny::install_guidance_ui(package)
            })
          )
        },
        shiny::tags$h5("Analysis issues"),
        if (nrow(issue_table)) {
          shiny::tagList(
            shiny::tags$p(
              "Each skipped or limited optional component and its reason appear below."
            ),
            DT::DTOutput(ns("issues"))
          )
        } else {
          shiny::tags$p(
            class = "text-muted",
            "No optional analysis issues were reported."
          )
        }
      )
    })

    output$analysis_transcript <- DT::renderDT({
      shiny::req(transcript())
      shown <- .fg_transcript_csv(transcript())
      display_table(
        shown,
        text_col = analysis_settings()$text_col,
        page_length = 8L,
        round_cols = intersect(
          c("duration_s", "elapsed_seconds"),
          names(shown)
        ),
        round_digits = 2L
      )
    })

    for (name in c("basic_stats", "topic_labels", "topic_terms", "document_topics",
                   "tfidf", "readability", "issues")) {
      local({
        key <- name
        output[[key]] <- DT::renderDT({
          shown <- tables()[[key]]
          shiny::req(nrow(shown))
          display_table(shown, text_col = if (key == "issues") "reason",
            id_cols = if (key == "document_topics") {
              c("document", "document_id", "doc_id", "message_id")
            } else character(),
            page_length = switch(key, topic_terms = 10L, document_topics = 10L,
                                 tfidf = min(12L, nrow(shown)), 8L))
        })
      })
    }

    output$full_transcript <- shiny::renderText({
      shiny::req(analysis())
      display_text(analysis()$basic_stats$full_transcript %||% "")
    })

    output$tfidf_plot <- shiny::renderPlot({
      shiny::req(requireNamespace("ggplot2", quietly = TRUE))
      shown <- tables()$tfidf
      shiny::req(nrow(shown))
      display_plot(.fg_tfidf_plot(shown))
    })

    output$themes <- shiny::renderText({
      shiny::req(analysis())
      if (length(analysis()$themes)) {
        display_text(paste(analysis()$themes, collapse = "\n"))
      } else {
        paste(
          "Not run. Model themes are generated only when the user selects",
          "the live model-analysis action."
        )
      }
    })

    output$model_summary <- shiny::renderText({
      shiny::req(analysis())
      if (length(analysis()$model_summary)) {
        display_text(paste(analysis()$model_summary, collapse = "\n"))
      } else {
        paste(
          "Not run. A model summary is generated only when the user selects",
          "the live model-analysis action."
        )
      }
    })

    output$analysis_timing_table <- DT::renderDT({
      shiny::req(transcript())
      timing <- .fg_timing_stats(transcript())
      shiny::req(timing$has_durations)
      display_table(
        timing$speaker_stats,
        id_cols = character(),
        page_length = 8L,
        dom = "tip",
        round_cols = c("total_seconds", "mean_seconds"),
        round_digits = 2L
      )
    })

    output$analysis_timing_plot <- shiny::renderPlot({
      shiny::req(transcript(), requireNamespace("ggplot2", quietly = TRUE))
      timing <- .fg_timing_stats(transcript())
      shiny::req(timing$has_durations)
      display_plot(.fg_timing_plot(timing$speaker_stats))
    })

    plot_names <- c(
      "participation_timeline",
      "word_count_distribution",
      "participation_by_agent",
      "message_length_timeline"
    )
    for (plot_name in plot_names) {
      local({
        name <- plot_name
        output[[paste0("analysis_plot_", name)]] <- shiny::renderPlot({
          shiny::req(analysis())
          plot <- analysis()$plots[[name]]
          shiny::req(!is.null(plot))
          display_plot(plot)
        })
      })
    }
  })
}

# ---- Continuation comparison ------------------------------------------------

.fg_experiment_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    bslib::card_header("Continuation comparison"),
    bslib::card_body(
      shiny::uiOutput(ns("err")),
      shiny::uiOutput(ns("last_run")),
      shiny::fileInput(ns("file"), "Saved focus group", accept = c(".jsonl", ".rds"),
                       placeholder = "Choose a .fg.jsonl session or a trusted RDS session or result"),
      shiny::uiOutput(ns("controls")),
      shiny::uiOutput(ns("cost_note")),
      shiny::uiOutput(ns("run_action")),
      shiny::textOutput(ns("progress")),
      shiny::uiOutput(ns("selection")),
      shiny::uiOutput(ns("session_result")),
      shiny::uiOutput(ns("comparison"))))
}

.fg_experiment_server <- function(id, shared) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    fg <- shiny::reactiveVal(NULL)
    err <- shiny::reactiveVal(NULL)
    output$err <- shiny::renderUI(err())

    load_record <- function(x) {
      if (!is.null(run$active())) {
        err(shiny::tags$p("Stop the comparison before loading another session."))
        return()
      }
      candidate <- tryCatch(withCallingHandlers(x, warning = .fg_studio_notice),
        error = function(e) {
          err(shiny::tags$pre(conditionMessage(e)))
          NULL
        })
      if (is.null(candidate)) return()
      err(NULL)
      run$sessions(list())
      run$progress(NULL)
      fg(candidate)
    }
    output$last_run <- shiny::renderUI({
      if (!is.null(shared$finished_session())) {
        shiny::actionButton(ns("use_last"), "Load last run")
      }
    })
    shiny::observeEvent(input$use_last, load_record(shared$finished_session()$focus_group))
    shiny::observeEvent(input$file, load_record(.fg_read_upload(input$file)))
    shiny::observeEvent(shared$continuation_handoff(), {
      load_record(shared$continuation_handoff())
      shared$continuation_handoff(NULL)
    })

    demo <- shiny::reactive(identical(fg()$records$info$extra$run_mode, "demo"))
    turns <- shiny::reactive({
      g <- shiny::req(fg())
      messages <- .fg_transcript_data(g$conversation_log)
      participants <- setdiff(names(g$agents), g$moderator_id)
      messages[messages$speaker_id %in% participants, , drop = FALSE]
    })
    output$controls <- shiny::renderUI({
      g <- shiny::req(fg())
      rows <- turns()
      if (!nrow(rows)) return(shiny::tags$p("The session contains no participant turn."))
      choices <- stats::setNames(seq_len(nrow(rows)), sprintf("%d. %s (#%d) %s",
        seq_len(nrow(rows)), rows$handle, rows$message_id, substr(rows$text, 1, 90)))
      shiny::tagList(
        if (demo()) LLMR.shiny::demo_banner_ui(),
        shiny::tags$p(LLMR::report(g)),
        shiny::tags$p("The control regenerates the selected turn. Each treatment inserts its text",
                      "at the cut. A participant's line takes a turn. The moderator can add a line",
                      "before the turn. Each arm runs through the rest of the guide."),
        shiny::selectInput(ns("cut"), "Start before participant turn", choices, width = "100%"),
        shiny::textOutput(ns("original")),
        shiny::selectInput(ns("speaker"), "Speaker for treatment messages",
          choices = c("Recorded participant" = "", setdiff(names(g$agents), g$moderator_id),
                      "Moderator" = "moderator")),
        bslib::layout_column_wrap(width = 1 / 3, lapply(seq_len(3L), function(i) {
          key <- paste0("arm_", i)
          bslib::card(bslib::card_body(
            shiny::checkboxInput(ns(paste0(key, "_enabled")), paste("Include treatment", i), i == 1L),
            shiny::textInput(ns(paste0(key, "_label")), "Arm label", paste("Treatment", i)),
            shiny::textAreaInput(ns(paste0(key, "_text")), "Message", rows = 4)))
        })),
        shiny::numericInput(ns("runs_per_arm"), "Groups per arm", value = 1, min = 1, step = 1),
        shiny::numericInput(ns("seed"), "Seed", value = 110, step = 1),
        shiny::selectInput(ns("prompt_templates"), "Template set",
          choices = c("Keep recorded wording" = "", "Default" = "default", "Plain" = "plain")),
        shiny::tags$p("The sidebar sets generation parameters for the continuation. A blank cap",
                      "leaves the continuation uncapped. The saved prefix stays unchanged."))
    })
    cut <- shiny::reactive(fg_before_turn(as.numeric(input$cut %||% 1L)))
    output$original <- shiny::renderText({
      shiny::req(nrow(turns()) >= cut()$value)
      row <- turns()[cut()$value, ]
      text <- paste(row$handle, row$text, sep = ": ")
      if (demo()) paste("[DEMO]", text) else text
    })

    prepare <- function(config, runner) {
      g <- fg()
      if (is.null(g)) stop("Load a saved focus group to compare continuations.", call. = FALSE)
      at <- cut()
      speaker <- input$speaker %||% ""
      if (!nzchar(speaker)) speaker <- turns()$speaker_id[at$value]
      arms <- list(Control = NULL)
      for (i in seq_len(3L)) {
        key <- paste0("arm_", i)
        if (!isTRUE(input[[paste0(key, "_enabled")]] %||% (i == 1L))) next
        label <- trimws(input[[paste0(key, "_label")]] %||% paste("Treatment", i))
        text <- input[[paste0(key, "_text")]] %||% ""
        arms <- c(arms, stats::setNames(list(fg_injection(text, at, from = speaker)), label))
      }
      # Preserve the recorded calls. Only the sidebar sets limits and
      # effort on the calls after the cut.
      record <- .fg_object_result(g)
      record$metadata$max_tokens <- NULL
      record$metadata$reasoning_effort <- NULL
      templates <- input$prompt_templates %||% ""
      run_focus_group_arms(record, config, arms, n_groups = input$runs_per_arm %||% 1L,
        seed = input$seed %||% 110L, prompt_templates = if (nzchar(templates)) templates,
        verbose = FALSE, .runner = runner)
    }
    run <- .fg_live_run(input, output, session, shared, "experiment", prepare, err)
    result <- run$result

    responses <- shiny::reactive({
      shiny::req(is.null(run$active()), result())
      .fg_experiment_responses(run$sessions())
    })
    output$comparison <- shiny::renderUI({
      shiny::req(length(run$sessions()) > 0L, is.null(run$active()))
      r <- responses()
      shiny::tagList(
        shiny::tags$h5("First generated participant response by arm"),
        shiny::tags$p("Sessions without a generated participant response after the cut",
                      "are absent from this comparison."),
        if (!is.null(r)) shiny::tagList(
          DT::DTOutput(ns("responses")), DT::DTOutput(ns("experiment_summary")),
          if (max(r$run_id) > 1L && requireNamespace("ggplot2", quietly = TRUE))
            shiny::plotOutput(ns("experiment_length_plot"), height = "360px")))
    })
    output$responses <- DT::renderDT(.fg_datatable(shiny::req(responses())))
    output$experiment_summary <- DT::renderDT({
      .fg_datatable(.fg_experiment_summary(shiny::req(responses())), dom = "t",
                    round_cols = c("mean_words", "sd_words"), round_digits = 1L)
    })
    output$experiment_length_plot <- shiny::renderPlot({
      shiny::req(requireNamespace("ggplot2", quietly = TRUE))
      print(.fg_experiment_plot(shiny::req(responses())))
    })
    run
  })
}
