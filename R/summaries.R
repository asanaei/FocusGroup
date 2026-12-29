.fg_summary_by <- c("participant", "item", "disagreements", "trajectory",
                    "turn", "session")
.fg_summary_levels <- c("headline", "brief", "detailed")
.fg_summary_statuses <- c("stated", "implied", "contradictory", "not_stated")
.fg_summary_kinds <- list(
  participant = c("position", "reason", "change", "reaction", "question",
                  "not_addressed", "other"),
  item = c("position", "agreement", "disagreement", "minority", "question",
           "not_addressed", "other"),
  disagreements = c("disagreement", "minority"),
  trajectory = c("stage", "change"),
  turn = "gist",
  session = c("position", "agreement", "disagreement", "minority", "change",
              "question", "silence", "other"))
.fg_summary_acts <- c("question", "answer", "agreement", "disagreement",
                      "elaboration", "experience", "concession", "procedure",
                      "other")
.fg_summary_endings <- c("concession", "moved_on", "unresolved")
# Claims that on_fail = "drop" may not drop: losing one would hide dissent or
# change.
.fg_summary_protected <- c("disagreement", "minority", "change")
.fg_summary_template_names <- c("summary_participant", "summary_item",
  "summary_disagreements", "summary_trajectory", "summary_turn",
  "summary_session", "summary_reask")
.fg_summary_budgets <- list(
  default = c(headline = "one sentence", brief = "100-120 words",
              detailed = "longer, with quotes"),
  turn = c(headline = "20 words per turn", brief = "40 words per turn",
           detailed = "a quote and an act code per turn"))

#' Summarize a Discussion by Participant, Item, Disagreement, Trajectory,
#' Turn, or Session
#'
#' Summarizes a finished or imported discussion with a model, using one of
#' six units and one or more lengths. The model is asked for claims as JSON.
#' Each claim states one point, its status, the messages that support it,
#' and any words quoted from them. The function checks every claim against
#' the transcript and writes the summary from those that pass. It adds no
#' message to the session, and no agent sees the summary.
#'
#' @section Units:
#' \describe{
#'   \item{`"participant"`}{One call per participant. It covers positions
#'     and reasons, changes of position, reactions to others, and guide
#'     items not addressed. A participant with no turns gets a row with
#'     `n_turns = 0` and no call.}
#'   \item{`"item"`}{One call per guide item with participant turns, sending
#'     only that item's messages. It covers positions and their holders,
#'     agreement and disagreement. The function counts who spoke and how
#'     often, and gives the counts to the model.}
#'   \item{`"disagreements"`}{One call per session with participant turns.
#'     Each disagreement or position held by one participant alone has an
#'     entry with its holders,
#'     its messages, and how it ended (a concession, the moderator moving on,
#'     or unresolved).}
#'   \item{`"trajectory"`}{One call per session with participant turns.
#'     The function divides the participant turns into up to three stages
#'     for `"headline"`. It uses one stage per item with participant turns
#'     for `"brief"` and `"detailed"`.}
#'   \item{`"turn"`}{One call per item with participant turns. Other
#'     messages join the next such item or the last one at the end.
#'     A segment with only moderator lines gets one call. Each message
#'     gets a gist and, at `"detailed"`, an act code.}
#'   \item{`"session"`}{One call for the whole group when the session has
#'     participant turns.}
#' }
#' For a `focus_group_arms` object, the shared prefix is summarized once and
#' each arm from the branch point on. An arm's call sees only the messages
#' after the branch. With several groups, segment names begin with the group
#' number and a period. The tables also give `group_id`.
#'
#' @section Lengths:
#' `compression` names the lengths: `"headline"` (one sentence per unit, 20
#' words per turn), `"brief"` (a paragraph of about 100 to 120 words; 40 words
#' per turn), and `"detailed"` (longer, with quotes). Each reply draws all
#' requested lengths from a shared set of claims. Word counts are targets.
#' The function records the budget beside each summary.
#'
#' @section What the model sees:
#' The model sees each message with its ID and a speaker label. The function
#' keeps any handle that differs from the speaker's ID. It also keeps a
#' participant's ID if it has the form `P` followed by digits and the
#' participant has no separate handle. It labels a moderator with no
#' separate handle `Moderator`. It assigns the remaining participants `P1`,
#' `P2`, and so on in roster order, skipping labels in use by other speakers,
#' including senders of injected messages. The function stops if two speakers
#' would keep the same label. Messages are sent as recorded.
#' Speakers wrote them under the handles they saw, and names in them
#' ("Ana, why evenings?", "Will the library stay open in May?") are left as
#' written. Personas and the System roster row are never sent. Injected
#' messages are marked as injected, and those shown to participants only are
#' marked as such. Private probe answers are sent only with
#' `include_probes = TRUE`, as a separate block with ids `Q1`, `Q2`, ...
#'
#' @section Checks:
#' The function checks each reply without using a model. The JSON must parse.
#' The function uses the first complete JSON object with a `claims` field
#' in a code block or in the text. It uses only the final answer and ignores
#' reasoning in the reply. The reply must not be cut off at the token limit.
#' A claim must cite existing messages from its unit and skip the System row.
#' A trajectory claim can cite context or the earlier part of a change from
#' outside its stage. Evidence must come from the speakers the claim names.
#' A claim other than `"not_stated"` needs evidence from each speaker it names.
#' With `include_probes = TRUE`, a private answer can supply evidence.
#' Check whether the interpretation fits the cited words.
#'
#' A quote must appear in a cited message or an included probe answer, ignoring
#' differences of case, whitespace, and quotation marks (and, for Persian,
#' the zero-width non-joiner and the Arabic forms of yeh and kaf). It must
#' have at least 3 words and start and end on word boundaries. An apostrophe
#' or hyphen between letters counts as part of a word. The parts of a quote
#' joined by `"..."` must appear in order in the same source, each with at
#' least 2 words. For English text in Latin script, the function rejects a
#' quote that leaves out a negation such as "not" or "n't". Words a claim
#' puts in double quotation marks must appear in a source it cites as evidence.
#'
#' A claim of change must cite at least two messages from one speaker in
#' chronological order.
#' Every handle of the form `P` and a number in a claim must be on the
#' roster; a participant the text names must be among the claim's speakers
#' or the speaker of a message it cites as context; any speaker the text
#' names, by the label shown to the model or, for an imported transcript, by
#' the speaker's name (matched in its case, as a whole word), must be among
#' the claim's speakers or the speakers of the messages it cites, unless the
#' name with a word beside it repeats a cited message ("open in May" from a
#' message asking about May), so that "Ben said ..." citing only Ana's
#' message fails; a claim that is not
#' `"not_stated"` may not name a participant with no message in the unit; a
#' claim that a participant said nothing fails when that participant spoke;
#' and a user ID or name the model was not shown, as a speaker's label or in
#' the text of a message, may not appear. A claim that speaks for the whole
#' group ("everyone", "all of them", "no one", "consensus", "unanimous",
#' "the whole group", and similar wording) must cite a message from every
#' participant who spoke on each item it cites. Unless
#' `include_probes = TRUE`, no claim may share a run of 6 words with a probe
#' answer that does not also occur in the transcript.
#'
#' The function counts coverage over the claims that pass, for every
#' participant, every participant who spoke on the item, every message, or
#' every stage, as the unit requires, and for every length requested. A
#' participant counts as covered only by a claim that reports what they said,
#' with a message of theirs as evidence. The prose shows the status of a
#' claim that is not `"stated"` at every length.
#'
#' A failed evidence check triggers one request for a correction. An empty
#' or cut-off reply gets a second attempt only with a cap, at twice that cap.
#' A filtered reply or an unexpected tool call ends the attempts. If the
#' checks still fail, `on_fail = "error"` raises
#' `focusgroup_summary_check_failure`. Its fields include `checks` and
#' `replies` for the attempts made, `segment`, `unit`, and `partial` (the
#' summary of the units completed before it). With `on_fail = "drop"`, the
#' function instead moves failing claims to `rejected` and writes the
#' summary from the rest. It still raises the error when a dropped claim
#' reports a disagreement, a position held by one participant alone, or a
#' change, or when the reply as a whole fails (invalid JSON, a cut-off
#' reply, missing lengths, or coverage that the claims kept do not give).
#'
#' @section Calls and structured output:
#' Calls are made one at a time, with call types `"summary_<by>"`, and are
#' recorded in the `calls` component of the result, never in the session's
#' records. The random-number state is the same after the call as before.
#' The estimate checked against `max_calls` counts up to two calls per unit
#' sent to the model. If a unit exceeds `context_limit`, the run stops before any
#' call with a `focusgroup_summary_input_too_long` error. The package checks
#' the reply against the transcript in every case. The function keeps a
#' response format or tools supplied in `config`. Otherwise it asks LLMR to
#' request structured output where available. Set
#' `options(focusgroup.summary_structured_output = FALSE)` to use the prompt
#' alone when `config` supplies neither a response format nor tools.
#' The schema and mode are in `metadata$structured_output`.
#'
#' @param context_limit Estimated tokens allowed per unit. The estimate
#'   counts four bytes per token and rounds up.
#' @param language Language of the claims. For languages other than English
#'   the checks for group wording, silence, and omitted negation are marked
#'   "not applied". The same applies to text in a non-Latin script.
#' @param x A `focus_group_result` from [run_focus_group()], a
#'   `focus_group_arms` object from [run_focus_group_arms()], a
#'   [FocusGroup], including one made by [focus_group_from_transcript()], or
#'   the list that `FocusGroup$run_arms()` returns (or its named list of
#'   arms), summarized as a `focus_group_arms` object is.
#' @param config An explicit `llm_config` object for the summarizing model.
#'   The session's own models and runner are never used.
#' @param by The unit: one of `"participant"`, `"item"`, `"disagreements"`,
#'   `"trajectory"`, `"turn"`, or `"session"`.
#' @param compression One or more of `"headline"`, `"brief"`, and
#'   `"detailed"`.
#' @param include_probes Logical. Send private probe answers to the model as
#'   a separate, labeled block.
#' @param on_fail `"error"` or `"drop"`; see Checks.
#' @param max_calls Maximum estimated model calls allowed without `confirm`.
#' @param confirm Logical. Permit a run whose estimate exceeds `max_calls`.
#' @param max_tokens Optional token limit for each reply. A limit in the
#'   configuration takes precedence. An empty or cut-off reply gets one
#'   retry at twice the limit if a limit was set. Otherwise the call fails.
#' @param reasoning_effort Optional reasoning effort for every summary call,
#'   one string, written over the configuration's setting.
#' @param templates Optional named list of templates replacing the defaults
#'   of the same name: `summary_participant`, `summary_item`,
#'   `summary_disagreements`, `summary_trajectory`, `summary_turn`,
#'   `summary_session`, and `summary_reask` (see
#'   [get_default_prompt_templates()]). A unit template must contain
#'   `\{\{transcript\}\}` and `\{\{format\}\}`, and `summary_reask` must
#'   contain `\{\{failures\}\}`; a placeholder without a value is an error.
#' @param verbose Logical. Print progress for each unit sent to the model.
#' @param .runner Optional function used instead of live model calls. It
#'   receives a data frame with `config` and `messages` list-columns and
#'   returns the rows with at least `response_text`.
#' @return A `focus_group_summary`, a list with:
#' \describe{
#'   \item{summaries}{One row per unit and length: `segment` (`"session"`,
#'     or `"prefix"` and the arm names), `by`, `unit`, `level`, `text` (rendered
#'     from the claims kept; `NA` when there is none), `n_claims`, `words`,
#'     `budget`, `n_turns`, `speaker_id` (the user ID, for participant and
#'     turn units), and `note`.}
#'   \item{claims}{The claims kept, one row each: `segment`, `unit`,
#'     `claim`, `kind`, `status`, `text`, `speakers` (handles as the model
#'     saw them), `speaker_ids`, `evidence`, `context`, `probe_evidence`,
#'     `act`, `ending`, `ending_message_id`, `levels`, and `attempt`.}
#'   \item{quotes}{The quotes of the claims kept, each cut from its source:
#'     `text` as the model gave it, `verbatim` as it appears in the message,
#'     and `start` and `end`, character positions in the message text, with
#'     `spans` giving each part of a quote joined by "...".}
#'   \item{checks}{Every check run, one row per check, claim, and attempt,
#'     with `passed` (`NA` if the check did not run) and `detail`.}
#'   \item{rejected}{Claims dropped under `on_fail = "drop"`, with the
#'     reasons.}
#'   \item{calls}{One row per model call, in the format of the `calls`
#'     component of [run_focus_group()], with `segment` and `unit`.}
#'   \item{turns}{The table from [fg_turns()], with `label`, the handle the
#'     model saw.}
#'   \item{metadata}{`by`, `compression`, `include_probes`, `on_fail`,
#'     `provider`, `model`, `settings`, `max_tokens`, `reasoning_effort`,
#'     `structured_output`, `templates`, `template_set`, `report_template`,
#'     `context_limit`, `language`, `handles` (user ID, handle, and the
#'     label sent to the model), `segments`, `units`,
#'     `estimated_calls`, `max_calls`, `budgets`, `usage`, `versions`,
#'     `created`, `complete`, and `failure`.}
#' }
#' `as.data.frame()` returns `summaries`, or another table named by its
#' `component` argument.
#' @seealso [fg_turns()]; the `summarize()` method of [FocusGroup] for the
#'   interim summary that agents read during a session.
#' @examples
#' transcript <- data.frame(
#'   speaker = c("Moderator", "Ana", "Ben"),
#'   text = c("What should change about the library hours?",
#'            "Evening hours would help working parents like me.",
#'            "I disagree, mornings are what retirees need most.")
#' )
#' fg <- focus_group_from_transcript(transcript, topic = "Library hours")
#' # A scripted model reply for each participant, as a live model would give.
#' scripted <- function(experiments, ...) {
#'   prompt <- experiments$messages[[1]][[1]]$content
#'   unit <- if (grepl("participant, P1", prompt, fixed = TRUE)) "P1" else "P2"
#'   claim <- if (unit == "P1") {
#'     list(id = 1, unit = "P1", kind = "position", status = "stated",
#'          text = "P1 wants evening hours for working parents.",
#'          speakers = list("P1"), evidence = list(2), context = list(1),
#'          quotes = list(list(message_id = 2, speaker = "P1",
#'                             text = "Evening hours would help")))
#'   } else {
#'     list(id = 1, unit = "P2", kind = "position", status = "stated",
#'          text = "P2 disagrees and puts retirees' mornings first.",
#'          speakers = list("P2"), evidence = list(3), context = list(2),
#'          quotes = list(list(message_id = 3, speaker = "P2",
#'                             text = "mornings are what retirees need")))
#'   }
#'   experiments$finish_reason <- "stop"
#'   experiments$response_text <- as.character(jsonlite::toJSON(
#'     list(claims = list(claim), levels = list(headline = list(1))),
#'     auto_unbox = TRUE))
#'   experiments
#' }
#' cfg <- LLMR::llm_config("openai", "gpt-5.4-nano")
#' out <- summarize_focus_group(fg, cfg, compression = "headline",
#'                              .runner = scripted)
#' out
#' out$quotes[, c("unit", "message_id", "verbatim")]
#' @export
summarize_focus_group <- function(x, config, by = "participant",
                                  compression = "brief",
                                  include_probes = FALSE,
                                  on_fail = c("error", "drop"),
                                  max_calls = 30L, confirm = FALSE,
                                  max_tokens = NULL, reasoning_effort = NULL,
                                  templates = NULL, verbose = FALSE,
                                  .runner = NULL, context_limit = 64000L,
                                  language = "en") {
  if (missing(config)) config <- NULL
  .fg_validate_config(config)
  if (!is.character(by) || length(by) != 1L || is.na(by) ||
      !by %in% .fg_summary_by) {
    stop("`by` must be one of ", paste0("\"", .fg_summary_by, "\"", collapse = ", "),
         ".", call. = FALSE)
  }
  if (!is.character(compression) || !length(compression) || anyNA(compression) ||
      any(!compression %in% .fg_summary_levels) || anyDuplicated(compression)) {
    stop("`compression` must name distinct lengths among \"headline\", ",
         "\"brief\", and \"detailed\".", call. = FALSE)
  }
  levels <- .fg_summary_levels[.fg_summary_levels %in% compression]
  on_fail <- match.arg(on_fail)
  for (flag in c("include_probes", "confirm", "verbose")) {
    value <- get(flag)
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
      stop("`", flag, "` must be `TRUE` or `FALSE`.", call. = FALSE)
    }
  }
  if (!is.numeric(max_calls) || length(max_calls) != 1L || is.na(max_calls) ||
      !is.finite(max_calls) || max_calls < 1 || max_calls != floor(max_calls) ||
      max_calls > .Machine$integer.max) {
    stop("`max_calls` must be one finite positive integer.", call. = FALSE)
  }
  if (!is.null(max_tokens) &&
      (!is.numeric(max_tokens) || length(max_tokens) != 1L || is.na(max_tokens) ||
       !is.finite(max_tokens) || max_tokens < 1 || max_tokens != floor(max_tokens))) {
    stop("`max_tokens` must be `NULL` or one positive whole number.", call. = FALSE)
  }
  if (!is.null(reasoning_effort) &&
      (!is.character(reasoning_effort) || length(reasoning_effort) != 1L ||
       is.na(reasoning_effort) || !nzchar(trimws(reasoning_effort)))) {
    stop("`reasoning_effort` must be `NULL` or one non-empty string.", call. = FALSE)
  }
  if (!is.null(.runner) && !is.function(.runner)) {
    stop("`.runner` must be `NULL` or a function.", call. = FALSE)
  }
  context_limit <- .fg_positive_whole(context_limit, "context_limit")
  .fg_check_string(language, "language")
  session <- if (inherits(x, "focus_group_arms")) {
    if (length(x$groups)) x$groups[[1]]$prefix else x$prefix
  } else if (inherits(x, c("FocusGroup", "focus_group_result"))) x else {
    branches <- .fg_branch_list(x)
    branches$prefix %||% branches$arms[[1]]
  }
  saved <- if (inherits(session, "FocusGroup")) session$prompt_templates else
    if (is.list(session)) session$metadata$prompt_templates
  used_templates <- .fg_summary_templates(templates, saved)
  selected <- paste0("summary_", by)
  checks <- grep("^summary_failure_", names(used_templates), value = TRUE)
  .fg_summary_templates(used_templates[c(selected, "summary_reask")])
  .fg_templates(used_templates[c(checks, "summary_invalid_json", "summary_cut_off")])
  call_config <- .fg_with_params(config, if (!is.null(reasoning_effort)) {
    list(reasoning_effort = reasoning_effort)
  }, max_tokens)

  source <- .fg_summary_source(x)
  plan <- .fg_summary_plan(source, by, levels, include_probes, used_templates,
                           max_tokens, config, language)
  called <- Filter(function(u) isTRUE(u$call), plan)

  # The prompt window and the budget are checked before any call.
  for (unit in called) {
    tokens <- max(estimate_tokens(unit$prompt), ceiling(nchar(unit$prompt, "bytes") / 4))
    if (tokens > context_limit) {
      advice <- if (by %in% c("item", "turn")) {
        "A single guide item is too long to send; shorten the transcript before summarizing it."
      } else {
        "Use `by = \"item\"` to send one guide item at a time."
      }
      rlang::abort(sprintf(paste0(
        "The prompt for %s has an estimated %s tokens, above the context limit ",
        "of %s tokens. %s"), .fg_unit_name(unit),
        format(tokens, big.mark = ","), format(context_limit, big.mark = ","),
        advice), class = "focusgroup_summary_input_too_long",
        segment = unit$segment, unit = unit$key, tokens = tokens,
        window = context_limit)
    }
  }
  estimated_calls <- 2L * length(called)
  if (is.null(.runner) && estimated_calls > max_calls && !confirm) {
    stop(
      "Estimated model calls (", estimated_calls, ": ", length(called),
      " unit(s), each with at most one re-ask) exceed `max_calls` (",
      as.integer(max_calls), "). Increase `max_calls` or set `confirm = TRUE`.",
      call. = FALSE
    )
  }

  schema <- .fg_summary_schema(by, levels, include_probes)
  structured <- .fg_summary_structured(call_config, schema)

  meta <- list(
    by = by, compression = levels, include_probes = include_probes,
    on_fail = on_fail,
    provider = config$provider %||% NA_character_,
    model = config$model %||% NA_character_,
    settings = .fg_call_settings(call_config),
    max_tokens = vapply(plan, function(u) as.numeric(u$max_tokens %||% NA_real_), numeric(1)),
    reasoning_effort = reasoning_effort,
    structured_output = list(mode = structured$mode, schema = schema),
    templates = used_templates, context_limit = context_limit, language = language,
    report_template = saved$report_summary %||% get_default_prompt_templates()$report_summary,
    template_set = if (!is.null(templates)) "custom" else
      if (inherits(session, "FocusGroup")) session$template_set %|NA|% "default" else
        session$metadata$template_set %||% "default",
    handles = source$handles,
    segments = vapply(source$segments, `[[`, character(1), "name"),
    units = length(plan),
    estimated_calls = as.integer(estimated_calls),
    max_calls = as.integer(max_calls),
    budgets = .fg_summary_budgets[[if (identical(by, "turn")) "turn" else "default"]][levels],
    versions = .fg_versions(),
    created = as.POSIXct(Sys.time(), tz = "UTC"))
  names(meta$max_tokens) <- vapply(plan, .fg_unit_name, character(1))

  store <- new.env(parent = emptyenv())
  store$calls <- list()
  outcomes <- vector("list", length(plan))
  build <- function(complete = TRUE, failure = NULL) {
    .fg_summary_result(plan, outcomes, store, source, meta, complete, failure)
  }
  n_called <- 0L
  for (i in seq_along(plan)) {
    unit <- plan[[i]]
    if (!isTRUE(unit$call)) next
    n_called <- n_called + 1L
    if (verbose) {
      cat(sprintf("Summarizing %s (%d of %d)...\n", .fg_unit_name(unit), n_called,
                  length(called)))
    }
    run <- tryCatch(
      .fg_summary_run_unit(unit, structured$config, .runner, store, used_templates),
      error = function(e) e)
    if (inherits(run, "error")) {
      rlang::abort(sprintf("The summary call for %s failed: %s", .fg_unit_name(unit),
                           conditionMessage(run)),
                   class = "focusgroup_summary_call_failure",
                   segment = unit$segment, unit = unit$key,
                   partial = build(FALSE, list(segment = unit$segment, unit = unit$key,
                                                message = conditionMessage(run))),
                   parent = run)
    }
    final <- run$attempts[[length(run$attempts)]]$verdict
    if (anyNA(final$checks$passed)) {
      warning("Some checks were not applied for ", .fg_unit_name(unit),
              ". See the checks table.", call. = FALSE)
    }
    if (!isTRUE(final$passed)) {
      dropped_kinds <- unique(unlist(lapply(final$claims, function(cl) {
        if (length(cl$failures)) cl$kind else NULL
      })))
      protected <- intersect(dropped_kinds, .fg_summary_protected)
      if (identical(on_fail, "error") || isTRUE(final$fatal) || length(protected)) {
        checks <- do.call(rbind, lapply(seq_along(run$attempts), function(k) {
          .fg_checks_frame(run$attempts[[k]]$verdict$checks, unit, k)
        }))
        reason <- if (identical(on_fail, "drop") && !isTRUE(final$fatal) && length(protected)) {
          sprintf(" A failing claim reports %s, which on_fail = \"drop\" does not drop.",
                  paste(protected, collapse = " and "))
        } else ""
        shown <- utils::head(final$failures, 3L)
        rlang::abort(
          sprintf("The summary of %s failed %d check(s): %s%s%s",
                  .fg_unit_name(unit), length(final$failures),
                  paste(shown, collapse = " "),
                  if (length(final$failures) > 3L) " ..." else "", reason),
          class = "focusgroup_summary_check_failure",
          checks = checks,
          replies = vapply(run$attempts, `[[`, character(1), "raw"),
          segment = unit$segment, unit = unit$key,
          partial = build(FALSE, list(segment = unit$segment, unit = unit$key,
                                       failures = final$failures)))
      }
    }
    outcomes[[i]] <- run
  }
  tryCatch(build(), error = function(e) {
    rlang::abort(paste("The summary could not be assembled from its replies:",
                       conditionMessage(e)),
                 class = "focusgroup_summary_build_failure",
                 calls = .fg_calls_data(store$calls), parent = e)
  })
}

#' Turn Table of a Discussion
#'
#' Returns one row per logged message, in order, with what the records say
#' about how the speaker got the floor. It makes no model calls and leaves
#' out the System roster row.
#'
#' `link` is `"addressed"` when the moderator's preceding line named the
#' participant, `"called_on"` when the moderator called on a participant who
#' had been silent, and `"sequence"` otherwise. A sequence message follows
#' the previous message; the link does not say whom it answers. For the first
#' two, `linked_message_id` is the ID of the moderator's line (the routing
#' record's `trigger_message_id`). For `"sequence"`, it is the previous
#' message's ID.
#'
#' @param x A `focus_group_result`, a `focus_group_arms` object, a
#'   [FocusGroup], or the list that `FocusGroup$run_arms()` returns, as for
#'   [summarize_focus_group()].
#' @return A data frame with `segment` (`"session"`, or `"prefix"` and the
#'   arm names; an arm's rows start after the branch point), `message_id`,
#'   `item`, `round`, `phase`, `speaker_id`, `handle`, `is_moderator`,
#'   `injected`, `visibility` (`"shared"` or `"participants"`), `verbatim`,
#'   `words`, `rule` (the routing rule that chose a participant turn),
#'   `candidates` and `excluded` (list-columns from the routing record),
#'   `trigger_message_id`, `link`, and `linked_message_id`. With several
#'   groups, the table also gives `group_id` and the segment includes the
#'   group number.
#'
#'   Results made before guide items and handles were recorded take `item`
#'   from `round` (or, for an imported transcript without rounds, start a new
#'   item at each moderator message, with item 0 before the first) and
#'   `handle` from `speaker_id`.
#' @seealso [summarize_focus_group()].
#' @examples
#' transcript <- data.frame(
#'   speaker = c("Moderator", "Ana", "Ben", "Moderator", "Ana"),
#'   text = c("What should change?", "Longer evening hours.",
#'            "More weekend staff.", "Ana, why evenings?",
#'            "I work days.")
#' )
#' fg_turns(focus_group_from_transcript(transcript))
#' @export
fg_turns <- function(x) {
  source <- .fg_summary_source(x)
  out <- do.call(rbind, lapply(source$segments, .fg_segment_turns))
  rownames(out) <- NULL
  out
}

# ---- Reading the records --------------------------------------------------------

# The sessions a summary reads: one segment for a single session, or the
# shared prefix and each arm's continuation after the branch point.
.fg_summary_source <- function(x) {
  if (inherits(x, "focus_group_arms") && length(x$groups)) {
    groups <- lapply(x$groups, .fg_summary_source)
    segments <- list()
    for (i in seq_along(groups)) {
      for (s in groups[[i]]$segments) {
        s$group_id <- i
        s$source <- groups[[i]][c("transcript_ngrams", "probe_ngrams")]
        s$name <- paste(i, s$name, sep = ".")
        segments[[length(segments) + 1L]] <- s
      }
    }
    return(list(segments = segments, handles = groups[[1]]$handles))
  }
  branches <- if (!inherits(x, c("focus_group_arms", "focus_group_result", "FocusGroup"))) {
    .fg_branch_list(x)
  }
  if (inherits(x, "focus_group_arms")) {
    m <- x$metadata$prefix_messages
    if (!is.numeric(m) || length(m) != 1L || is.na(m) || m < 0) {
      stop("`x$metadata$prefix_messages` must give the number of messages ",
           "before the branch point.", call. = FALSE)
    }
    if (!inherits(x$prefix, "focus_group_result") || !length(x$arms) ||
        !all(vapply(x$arms, inherits, logical(1), "focus_group_result"))) {
      stop("`x` must hold a `prefix` result and a named list of `arms` results.",
           call. = FALSE)
    }
    prefix <- .fg_source_session(x$prefix)
    arms <- x$arms
  } else if (!is.null(branches)) {
    m <- branches$prefix_messages
    arms <- branches$arms
    prefix <- if (is.null(branches$prefix)) {
      .fg_session_head(.fg_source_session(arms[[1]]), m)
    } else .fg_source_session(branches$prefix)
  }
  if (inherits(x, "focus_group_arms") || !is.null(branches)) {
    arm_sessions <- lapply(arms, .fg_source_session)
    cut <- if (m >= 1 && m <= nrow(prefix$transcript)) prefix$transcript$message_id[m] else
      as.integer(m)
    segments <- list(.fg_source_segment(prefix, "prefix", NA_character_,
                                        seq_len(nrow(prefix$transcript)),
                                        prefix$probes))
    for (name in names(arms)) {
      arm <- arm_sessions[[name]]
      rows <- seq_len(nrow(arm$transcript))
      probes <- arm$probes[!is.na(arm$probes$arm) & arm$probes$arm == name, , drop = FALSE]
      segments[[length(segments) + 1L]] <- .fg_source_segment(
        arm, name, name, rows[rows > m], probes,
        note = as.integer(cut))
    }
    sessions <- c(list(prefix), unname(arm_sessions))
  } else if (inherits(x, c("focus_group_result", "FocusGroup"))) {
    session <- .fg_source_session(x)
    segments <- list(.fg_source_segment(session, "session", NA_character_,
                                        seq_len(nrow(session$transcript)),
                                        session$probes))
    sessions <- list(session)
  } else {
    stop("`x` must be a focus_group_result, a focus_group_arms object, a ",
         "FocusGroup, or the list FocusGroup$run_arms() returns.", call. = FALSE)
  }
  handles <- unique(do.call(rbind, lapply(segments, function(s) s$handles)))
  rownames(handles) <- NULL
  all_messages <- do.call(rbind, lapply(sessions, function(s) {
    s$transcript[!s$transcript$system, c("message_id", "text"), drop = FALSE]
  }))
  all_probes <- unlist(lapply(sessions, function(s) s$probes$answer))
  list(segments = segments, handles = handles,
       transcript_ngrams = unique(unlist(lapply(all_messages$text, .fg_ngrams))),
       probe_ngrams = unique(unlist(lapply(all_probes[!is.na(all_probes)], .fg_ngrams))))
}

# The list FocusGroup$run_arms() returns (`prefix`, a FocusGroup stopped at
# the branch point, and `arms`, the FocusGroup of each arm, named by arm), or
# its `arms` alone, as fg_player() takes them; NULL for anything else. The
# arms must name one branch point and one prefix. Returns the prefix (NULL
# when only the arms are given), the arms, and the number of messages before
# the branch point.
.fg_branch_list <- function(x) {
  if (!is.list(x) || is.object(x) || !length(x)) return(NULL)
  is_group <- function(v) inherits(v, "FocusGroup")
  prefix <- NULL
  if (is.list(x$arms) && length(x$arms) && all(vapply(x$arms, is_group, logical(1))) &&
      (is.null(x$prefix) || is_group(x$prefix))) {
    prefix <- x$prefix
    arms <- x$arms
  } else if (all(vapply(x, is_group, logical(1)))) {
    arms <- x
  } else {
    return(NULL)
  }
  names <- names(arms)
  if (is.null(names) || anyNA(names) || any(!nzchar(names)) || anyDuplicated(names)) {
    stop("Every arm must have a distinct, non-empty name.", call. = FALSE)
  }
  sessions <- c(if (!is.null(prefix)) list(prefix), arms)
  counts <- vapply(sessions, function(fg) {
    fg$records$info$branch$prefix_messages %||% NA_real_
  }, numeric(1))
  m <- counts[[1]]
  shared <- is.finite(m) && m >= 0 && m == floor(m) && !anyNA(counts) && all(counts == m)
  if (shared) {
    beginnings <- lapply(sessions, function(fg) {
      lapply(utils::head(fg$conversation_log, m), function(msg) {
        msg[c("message_id", "speaker_id", "text")]
      })
    })
    shared <- all(lengths(beginnings) == m) && length(unique(beginnings)) == 1L
  }
  if (!shared) {
    stop("The arms do not record one shared prefix; pass the list that ",
         "FocusGroup$run_arms() returns.", call. = FALSE)
  }
  list(prefix = prefix, arms = arms, prefix_messages = m)
}

# The first `m` messages of a session read from an arm, with the probes asked
# before the branch point: the shared prefix.
.fg_session_head <- function(session, m) {
  session$transcript <- session$transcript[seq_len(min(m, nrow(session$transcript))), ,
                                           drop = FALSE]
  probes <- session$probes
  session$probes <- probes[is.na(probes$arm), , drop = FALSE]
  session
}

# Read the transcript and speaker labels for one session. Derive items and
# handles when the transcript does not supply them.
.fg_source_session <- function(x) {
  if (inherits(x, "FocusGroup")) {
    log <- x$conversation_log
    transcript <- .fg_transcript_data(log)
    if (!"item" %in% names(transcript) &&
        any(vapply(log, function(m) !is.null(m$item), logical(1)))) {
      transcript$item <- vapply(log, function(m) as.integer(m$item %||% NA_integer_)[1],
                                integer(1))
    }
    if (!"handle" %in% names(transcript) &&
        any(vapply(log, function(m) !is.null(m$handle), logical(1)))) {
      transcript$handle <- vapply(log, function(m) as.character(m$handle %||% NA_character_)[1],
                                  character(1))
    }
    records <- x$records %||% .fg_empty_records()
    routing <- .fg_routing_data(records$routing)
    if (!"trigger_message_id" %in% names(routing)) {
      routing$trigger_message_id <- .fg_record_column(records$routing,
                                                      "trigger_message_id", "integer")
    }
    probes <- .fg_probes_data(records$probes)
    ids <- names(x$agents)
    roster <- data.frame(
      id = ids,
      is_moderator = ids == (x$moderator_id %||% ""),
      handle = vapply(x$agents, function(a) {
        value <- if ("handle" %in% names(a)) a$handle else NULL
        as.character(value %||% NA_character_)[1]
      }, character(1)),
      stringsAsFactors = FALSE)
    topic <- x$topic %||% NA_character_
  } else {
    transcript <- x$transcript
    if (!is.data.frame(transcript)) {
      stop("`x$transcript` must be a data frame.", call. = FALSE)
    }
    routing <- x$routing
    if (!is.data.frame(routing)) routing <- .fg_routing_data(list())
    if (!"trigger_message_id" %in% names(routing)) {
      routing$trigger_message_id <- rep(NA_integer_, nrow(routing))
    }
    probes <- x$probes
    if (!is.data.frame(probes)) probes <- .fg_probes_data(list())
    participants <- x$participants
    if (!is.data.frame(participants) || !all(c("id", "is_moderator") %in% names(participants))) {
      stop("`x$participants` must be a data frame with `id` and `is_moderator`.",
           call. = FALSE)
    }
    handle <- if ("handle" %in% names(participants)) {
      as.character(participants$handle)
    } else {
      map <- x$metadata$handles
      if (is.data.frame(map) && all(c("agent_id", "handle") %in% names(map))) {
        as.character(map$handle[match(participants$id, map$agent_id)])
      } else rep(NA_character_, nrow(participants))
    }
    roster <- data.frame(id = as.character(participants$id),
                         is_moderator = as.logical(participants$is_moderator),
                         handle = handle, stringsAsFactors = FALSE)
    topic <- x$metadata$topic %||% NA_character_
  }
  missing <- setdiff(c("message_id", "speaker_id", "text", "is_moderator"),
                     names(transcript))
  if (length(missing)) {
    stop("The transcript lacks the column(s) ", paste(missing, collapse = ", "), ".",
         call. = FALSE)
  }
  list(transcript = .fg_source_transcript(transcript, roster), roster = roster,
       routing = routing, probes = probes, topic = as.character(topic)[1])
}

# The transcript in the columns the summaries use. `item` falls back to
# `round`; when rounds are missing, a new item starts at each moderator
# message, with item 0 before the first. `handle` falls back to the roster's
# handle and then to `speaker_id`.
.fg_source_transcript <- function(transcript, roster) {
  n <- nrow(transcript)
  speaker <- as.character(transcript$speaker_id)
  system <- speaker == "System"
  moderator <- as.logical(transcript$is_moderator) %in% TRUE
  round <- if ("round" %in% names(transcript)) as.integer(transcript$round) else
    rep(NA_integer_, n)
  item <- if ("item" %in% names(transcript)) as.integer(transcript$item) else NULL
  if (is.null(item)) {
    item <- if (!anyNA(round[!system])) round else as.integer(cumsum(moderator & !system))
  }
  item[system] <- 0L
  if (anyNA(item)) {
    # A message without an item belongs to the item before it.
    for (i in which(is.na(item))) item[i] <- if (i == 1L) 0L else item[i - 1L]
  }
  metadata <- if ("metadata" %in% names(transcript)) transcript$metadata else
    rep(list(list()), n)
  metadata <- lapply(metadata, function(m) if (is.list(m)) m else list())
  injected <- vapply(metadata, function(m) isTRUE(m$injected), logical(1))
  visibility <- vapply(metadata, function(m) {
    value <- m$injection$visibility
    if (is.character(value) && length(value) == 1L && !is.na(value)) value else "shared"
  }, character(1))
  handle <- if ("handle" %in% names(transcript)) as.character(transcript$handle) else
    rep(NA_character_, n)
  from_roster <- roster$handle[match(speaker, roster$id)]
  handle[is.na(handle)] <- from_roster[is.na(handle)]
  handle[is.na(handle)] <- speaker[is.na(handle)]
  handle[system] <- "System"
  text <- as.character(transcript$text)
  text[is.na(text)] <- ""
  data.frame(
    message_id = as.integer(transcript$message_id),
    item = item, round = round,
    phase = if ("phase" %in% names(transcript)) as.character(transcript$phase) else
      rep(NA_character_, n),
    speaker_id = speaker, handle = handle, is_moderator = moderator,
    text = text, injected = injected, visibility = visibility,
    verbatim = vapply(metadata, function(m) isTRUE(m$verbatim), logical(1)),
    system = system, stringsAsFactors = FALSE)
}

# The labels the summarizing model sees. A handle that differs from the
# speaker's user ID is what the agents saw and is kept. Where the handle is
# the user ID itself, the moderator is "Moderator" and a participant keeps an
# ID of the form P1, P2, ... and is otherwise given the next free one, in
# roster order, so that no user ID labels a speaker. `reserved` holds the
# names of other voices, such as an injection's sender, which keep their
# label and which no new label may take.
.fg_summary_labels <- function(roster, reserved = character()) {
  label <- roster$handle
  own <- is.na(label) | label == roster$id
  label[roster$is_moderator & own] <- "Moderator"
  participants <- which(!roster$is_moderator)
  neutral <- grepl("^P[0-9]+$", roster$id)
  keep <- participants[own[participants] & neutral[participants]]
  label[keep] <- roster$id[keep]
  taken <- c(label[!is.na(label) & !(own & !roster$is_moderator & !neutral)], reserved)
  k <- 0L
  for (i in participants[own[participants] & !neutral[participants]]) {
    repeat {
      k <- k + 1L
      candidate <- paste0("P", k)
      if (!candidate %in% taken) break
    }
    label[i] <- candidate
    taken <- c(taken, candidate)
  }
  clash <- c(label[duplicated(label)], intersect(label, reserved))
  if (length(clash)) {
    stop("Two speakers would share the label ", clash[1],
         "; give them distinct handles.", call. = FALSE)
  }
  label
}

# The names that label no speaker in the summary: user IDs and handles that
# differ from the label the speaker is shown under, each mapped to that
# label. Message text is never rewritten; a claim that uses one of these
# names is checked against the text the model saw.
.fg_other_names <- function(handles) {
  names <- c(handles$speaker_id, handles$handle)
  labels <- c(handles$label, handles$label)
  keep <- !is.na(names) & names != labels & names != "System" & nzchar(names)
  map <- labels[keep]
  names(map) <- names[keep]
  map[!duplicated(names(map))]
}

# The names by which a claim can name a speaker, each mapped to the label the
# speaker is shown under: every label shown to the model, and each handle
# that is the speaker's own ID, as the names of an imported transcript are,
# where the speaker is shown under another label.
.fg_speaker_names <- function(handles, labels) {
  labels <- setdiff(labels[!is.na(labels) & nzchar(labels)], "System")
  own <- !is.na(handles$handle) & handles$handle == handles$speaker_id &
    handles$handle != handles$label & nzchar(handles$handle) & handles$handle != "System"
  map <- c(stats::setNames(labels, labels),
           stats::setNames(handles$label[own], handles$handle[own]))
  map[!duplicated(names(map))]
}

# Whether every occurrence of `name` in `text` repeats the words of one of
# `texts`: the name with the word before or after it occurs in that text, as
# "open in May" repeats a message that asks about May.
.fg_name_repeated <- function(name, text, texts) {
  texts <- texts[!is.na(texts) & nzchar(texts)]
  if (!length(texts)) return(FALSE)
  words <- .fg_words(gsub("'s\\b", "", text, perl = TRUE))
  target <- .fg_words(name)
  n <- length(target)
  if (!n || length(words) < n) return(FALSE)
  at <- which(vapply(seq_len(length(words) - n + 1L), function(i) {
    identical(words[i:(i + n - 1L)], target)
  }, logical(1)))
  if (!length(at)) return(FALSE)
  said <- vapply(texts, function(t) paste0(" ", paste(.fg_words(t), collapse = " "), " "),
                 character(1))
  all(vapply(at, function(i) {
    pairs <- c(if (i > 1L) paste(c(words[i - 1L], target), collapse = " "),
               if (i + n <= length(words)) paste(c(target, words[i + n]), collapse = " "))
    any(vapply(pairs, function(p) any(grepl(paste0(" ", p, " "), said, fixed = TRUE)),
               logical(1)))
  }, logical(1)))
}

# Whether `name` occurs as a whole word, in any case, in one of `texts`.
.fg_name_in_texts <- function(name, texts) {
  texts <- texts[!is.na(texts) & nzchar(texts)]
  if (!length(texts)) return(FALSE)
  pattern <- paste0("(?i)", .fg_label_pattern(name))
  any(grepl(pattern, texts, perl = TRUE))
}

# One segment: the rows of a session in it, with the labels, roster, routing,
# and probes for those rows, and the names that label no speaker.
.fg_source_segment <- function(session, name, arm, rows, probes, note = NULL) {
  roster <- session$roster
  transcript <- session$transcript
  others_all <- setdiff(unique(transcript$speaker_id[!transcript$system]), roster$id)
  roster$label <- .fg_summary_labels(roster, reserved = others_all)
  label <- roster$label[match(transcript$speaker_id, roster$id)]
  label[is.na(label)] <- transcript$handle[is.na(label)]
  label[transcript$system] <- "System"
  transcript$label <- label
  transcript$role <- ifelse(transcript$system, "system",
    ifelse(transcript$speaker_id %in% roster$id[!roster$is_moderator] &
             !transcript$is_moderator, "participant",
           ifelse(transcript$is_moderator, "moderator", "other")))
  kept_rows <- rows
  others <- unique(transcript$speaker_id[kept_rows][transcript$role[kept_rows] == "other"])
  handles <- data.frame(
    speaker_id = c(roster$id, others),
    handle = c(ifelse(is.na(roster$handle), roster$id, roster$handle),
               transcript$handle[match(others, transcript$speaker_id)]),
    label = c(roster$label, transcript$label[match(others, transcript$speaker_id)]),
    role = c(ifelse(roster$is_moderator, "moderator", "participant"),
             rep("other", length(others))),
    stringsAsFactors = FALSE)
  kept <- transcript[rows, , drop = FALSE]
  routing <- session$routing
  routing <- routing[!is.na(routing$message_id) &
                       routing$message_id %in% kept$message_id, , drop = FALSE]
  probes <- probes[!is.na(probes$answer), , drop = FALSE]
  probes$label <- roster$label[match(probes$agent_id, roster$id)]
  probes$label[is.na(probes$label)] <- probes$agent_id[is.na(probes$label)]
  probes$key <- if (nrow(probes)) paste0("Q", seq_len(nrow(probes))) else character()
  list(name = name, arm = arm, all = transcript, transcript = kept,
       roster = roster, routing = routing, probes = probes,
       topic = session$topic, note = note, handles = handles,
       other_names = .fg_other_names(handles))
}

# The turn table of one segment.
.fg_segment_turns <- function(segment) {
  tr <- segment$transcript[!segment$transcript$system, , drop = FALSE]
  routing <- segment$routing
  at <- match(tr$message_id, routing$message_id)
  pick <- function(column, empty) {
    values <- routing[[column]]
    if (is.null(values)) return(rep(list(empty), length(at)))
    lapply(at, function(i) if (is.na(i)) empty else values[[i]] %||% empty)
  }
  rule <- if (nrow(routing)) as.character(routing$rule[at]) else rep(NA_character_, nrow(tr))
  trigger <- if (nrow(routing)) as.integer(routing$trigger_message_id[at]) else
    rep(NA_integer_, nrow(tr))
  link <- ifelse(!is.na(rule) & rule %in% c("addressed", "called_on"), rule, "sequence")
  previous <- c(NA_integer_, utils::head(tr$message_id, -1L))
  out <- data.frame(
    segment = rep(segment$name, nrow(tr)),
    message_id = tr$message_id, item = tr$item, round = tr$round, phase = tr$phase,
    speaker_id = tr$speaker_id, handle = tr$handle, is_moderator = tr$is_moderator,
    injected = tr$injected, visibility = tr$visibility, verbatim = tr$verbatim,
    words = .fg_word_count(tr$text), rule = rule, stringsAsFactors = FALSE)
  out$candidates <- I(pick("candidates", character()))
  out$excluded <- I(pick("excluded", character()))
  out$trigger_message_id <- trigger
  out$link <- link
  out$linked_message_id <- ifelse(link == "sequence", previous, trigger)
  if (!is.null(segment$group_id)) out$group_id <- rep(segment$group_id, nrow(out))
  out
}

# ---- The units and their prompts ------------------------------------------------

# What the checks of a segment need: the messages with their labels, the ids
# that exist, the probe answers, and the names a claim may not use: those
# that label no speaker and occur in no message (nor, with `include_probes`,
# in a probe answer) of the session.
.fg_summary_context <- function(segment, source, include_probes) {
  all <- segment$all
  msgs <- segment$transcript[!segment$transcript$system, , drop = FALSE]
  ids <- as.character(all$message_id)
  probes <- segment$probes
  other <- segment$other_names
  read <- c(all$text[!all$system], if (isTRUE(include_probes)) as.character(probes$answer))
  labels <- unique(c(segment$roster$label, all$label[!all$system]))
  hidden <- other[!names(other) %in% labels &
                    !vapply(names(other), .fg_name_in_texts, logical(1), texts = read)]
  list(
    msgs = msgs,
    all_ids = all$message_id,
    system_ids = all$message_id[all$system],
    label_of = stats::setNames(all$label, ids),
    text_of = stats::setNames(all$text, ids),
    item_of = stats::setNames(all$item, ids),
    role_of = stats::setNames(all$role, ids),
    participant_labels = segment$roster$label[!segment$roster$is_moderator],
    speaker_labels = unique(c(segment$roster$label, msgs$label)),
    label_to_id = stats::setNames(segment$handles$speaker_id, segment$handles$label),
    hidden_names = hidden,
    speaker_names = .fg_speaker_names(segment$handles, unique(c(segment$roster$label, msgs$label))),
    probes = probes,
    include_probes = include_probes,
    transcript_ngrams = unique(c(source$transcript_ngrams,
                                 unlist(lapply(all$text[!all$system], .fg_ngrams)))),
    probe_ngrams = unique(c(source$probe_ngrams,
                            unlist(lapply(as.character(probes$answer), .fg_ngrams)))))
}

# Every unit of the summary, with its prompt; units that need no call (a
# participant with no turns, an item without participant turns) are kept so
# that the summary reports them.
.fg_summary_plan <- function(source, by, levels, include_probes, templates,
                             max_tokens, config, language = "en") {
  plan <- list()
  for (segment in source$segments) {
    ctx <- .fg_summary_context(segment, segment$source %||% source, include_probes)
    ctx$english <- identical(tolower(language), "en")
    ctx$templates <- templates
    msgs <- ctx$msgs
    is_turn <- msgs$role == "participant"
    base <- list(by = by, levels = levels, segment = segment$name, arm = segment$arm,
                 ctx = ctx, include_probes = include_probes)
    units <- switch(by,
      participant = lapply(which(!segment$roster$is_moderator), function(i) {
        id <- segment$roster$id[i]
        label <- segment$roster$label[i]
        n <- sum(is_turn & msgs$speaker_id == id)
        list(key = label, speaker_id = id, n_turns = n, call = n > 0L,
             scope = msgs$message_id, input = msgs$message_id, rows = label)
      }),
      item = lapply(unique(msgs$item), function(k) {
        in_item <- msgs$item == k
        spoke <- unique(msgs$label[in_item & is_turn])
        list(key = as.character(k), item = k, n_turns = sum(in_item & is_turn),
             call = any(in_item & is_turn), scope = msgs$message_id[in_item],
             input = msgs$message_id[in_item], item_speakers = spoke,
             rows = as.character(k))
      }),
      turn = lapply(.fg_item_groups(msgs), function(ids) {
        list(key = sprintf("%d-%d", min(ids), max(ids)),
             n_turns = sum(is_turn & msgs$message_id %in% ids), call = TRUE,
             scope = ids, input = ids, chunk = ids, rows = as.character(ids))
      }),
      trajectory = {
        stages <- .fg_trajectory_stages(msgs)
        list(list(key = "trajectory", n_turns = sum(is_turn), call = any(is_turn),
                  scope = msgs$message_id, input = msgs$message_id, stages = stages,
                  rows = NULL))
      },
      list(list(key = by, n_turns = sum(is_turn), call = any(is_turn),
                scope = msgs$message_id, input = msgs$message_id,
                rows = if (identical(by, "session")) "session" else NULL)))
    for (unit in units) {
      unit <- c(base, unit)
      if (isTRUE(unit$call) && !length(unit$input)) unit$call <- FALSE
      if (isTRUE(unit$call)) {
        unit$max_tokens <- .fg_cap(.fg_with_params(config, max_tokens = max_tokens))
        unit$prompt <- .fg_summary_prompt(unit, segment, templates)
      }
      plan[[length(plan) + 1L]] <- unit
    }
  }
  plan
}

# A name for a unit in messages to the user.
.fg_unit_name <- function(unit) {
  what <- switch(unit$by,
    participant = unit$key,
    item = paste("guide item", unit$key),
    turn = paste("messages", unit$key),
    paste("the", unit$by))
  if (identical(unit$segment, "session")) what else
    sprintf("%s (%s)", what, if (identical(unit$segment, "prefix")) "shared prefix" else
      paste0("arm '", unit$segment, "'"))
}

# Groups of messages, one per guide item with participant turns; the messages
# of an item without participant turns join the next group, or the last one
# when no later item has turns.
.fg_item_groups <- function(msgs) {
  if (!nrow(msgs)) return(list())
  items <- unique(msgs$item)
  has_turn <- vapply(items, function(k) any(msgs$role[msgs$item == k] == "participant"),
                     logical(1))
  if (!any(has_turn)) return(list(msgs$message_id))
  groups <- list()
  pending <- integer()
  for (j in seq_along(items)) {
    ids <- msgs$message_id[msgs$item == items[j]]
    if (has_turn[j]) {
      groups[[length(groups) + 1L]] <- c(pending, ids)
      names(groups)[length(groups)] <- as.character(items[j])
      pending <- integer()
    } else {
      pending <- c(pending, ids)
    }
  }
  if (length(pending)) {
    last <- length(groups)
    groups[[last]] <- c(groups[[last]], pending)
  }
  groups
}

# The stages of a trajectory use thirds of the participant turns
# for "headline" (fewer stages when there are fewer than 3 turns), and one
# stage per guide item with participant turns for "brief" and "detailed".
# A message between participant turns belongs to the stage of the next turn,
# and messages after the last turn to the last stage.
.fg_trajectory_stages <- function(msgs) {
  turns <- which(msgs$role == "participant")
  n <- length(turns)
  if (!n) return(list(thirds = list(), items = list()))
  k <- min(3L, n)
  stage_of_turn <- ceiling(seq_len(n) * k / n)
  next_turn <- vapply(seq_len(nrow(msgs)), function(i) {
    later <- turns[turns >= i]
    if (length(later)) later[1] else turns[n]
  }, integer(1))
  third <- stage_of_turn[match(next_turn, turns)]
  thirds <- lapply(seq_len(k), function(s) msgs$message_id[third == s])
  names(thirds) <- paste0("third_", seq_len(k))
  items <- .fg_item_groups(msgs)
  names(items) <- paste0("item_", names(items))
  list(thirds = thirds, items = items)
}

# The stages a level uses.
.fg_level_stages <- function(stages, level) {
  if (identical(level, "headline")) stages$thirds else stages$items
}

# The transcript block of a prompt: one line per message with its id and
# label, under a header for each guide item.
.fg_summary_transcript <- function(ctx, ids, note, templates) {
  msgs <- ctx$msgs[ctx$msgs$message_id %in% ids, , drop = FALSE]
  lines <- character()
  if (!is.null(note)) {
    lines <- c(replace_placeholders(templates$summary_continuation, list(cut = note)), "")
  }
  current <- NULL
  for (i in seq_len(nrow(msgs))) {
    m <- msgs[i, ]
    if (!identical(current, m$item)) {
      phase <- m$phase
      phase <- if (is.na(phase) || phase %in% c("imported", "unknown", "")) "" else
        paste0(": ", gsub("_", " ", phase, fixed = TRUE))
      lines <- c(lines, replace_placeholders(templates$summary_item_heading,
                                             list(item = m$item, phase = phase)))
      current <- m$item
    }
    marks <- character()
    if (isTRUE(m$injected)) {
      marks <- c(marks, if (identical(m$visibility, "participants"))
        templates$summary_private else templates$summary_injected)
    }
    label <- if (length(marks)) sprintf("%s (%s)", m$label, paste(marks, collapse = "; ")) else
      m$label
    lines <- c(lines, sprintf("[#%d] %s: %s", m$message_id, label, m$text))
  }
  paste(lines, collapse = "\n")
}

# Who took part, counted in code, for the prompt.
.fg_summary_roster <- function(unit, segment, templates) {
  ctx <- unit$ctx
  msgs <- ctx$msgs[ctx$msgs$message_id %in% unit$input, , drop = FALSE]
  participants <- segment$roster$label[!segment$roster$is_moderator]
  count <- function(label) sum(msgs$label == label & msgs$role == "participant")
  describe <- function(labels) {
    vapply(labels, function(l) {
      n <- count(l)
      sprintf("%s (%s)", l, if (n == 0L) templates$summary_no_messages else
        if (n == 1L) templates$summary_one_message else
          replace_placeholders(templates$summary_messages, list(n = n)))
    }, character(1))
  }
  moderator <- segment$roster$label[segment$roster$is_moderator]
  others <- unique(msgs$label[msgs$role == "other"])
  line <- function(template, labels) {
    replace_placeholders(template, list(speakers = paste(labels, collapse = ", ")))
  }
  tail <- c(if (length(moderator)) line(templates$summary_moderator, moderator[1]),
            if (length(others)) line(templates$summary_other_voices, others))
  if (identical(unit$by, "item")) {
    spoke <- participants[vapply(participants, count, integer(1)) > 0L]
    silent <- setdiff(participants, spoke)
    paste(c(line(templates$summary_spoke, describe(spoke)),
            if (length(silent)) line(templates$summary_silent, silent), tail), collapse = " ")
  } else {
    paste(c(line(templates$summary_participants, describe(participants)), tail), collapse = " ")
  }
}

.fg_summary_probes_block <- function(unit, templates) {
  probes <- unit$ctx$probes
  if (!isTRUE(unit$include_probes) || !nrow(probes)) return("")
  lines <- vapply(seq_len(nrow(probes)), function(i) {
    after <- probes$after_message_id[i]
    when <- if (is.na(after)) templates$summary_before else
      replace_placeholders(templates$summary_after, list(id = after))
    replace_placeholders(templates$summary_probe_line, list(
      key = probes$key[i], label = probes$label[i], when = when,
      question = probes$question[i], answer = probes$answer[i]))
  }, character(1))
  replace_placeholders(templates$summary_probe_block, list(answers = paste(lines, collapse = "\n")))
}

.fg_summary_stages_text <- function(unit, templates) {
  if (!identical(unit$by, "trajectory")) return("")
  describe <- function(stages) {
    vapply(names(stages), function(key) {
      ids <- stages[[key]]
      span <- replace_placeholders(templates$summary_span, list(first = min(ids), last = max(ids)))
      sprintf("%s (%s)", key, span)
    }, character(1))
  }
  parts <- character()
  if ("headline" %in% unit$levels) {
    parts <- replace_placeholders(templates$summary_thirds,
      list(stages = paste(describe(unit$stages$thirds), collapse = ", ")))
  }
  if (any(c("brief", "detailed") %in% unit$levels)) {
    parts <- c(parts, replace_placeholders(templates$summary_items,
      list(stages = paste(describe(unit$stages$items), collapse = ", "))))
  }
  paste(parts, collapse = "\n")
}

.fg_summary_prompt <- function(unit, segment, templates) {
  label <- switch(unit$by,
    participant = unit$key,
    item = unit$key,
    turn = replace_placeholders(templates$summary_span,
      list(first = min(unit$chunk), last = max(unit$chunk))),
    if (is.na(unit$arm)) templates$summary_discussion else
      replace_placeholders(templates$summary_arm, list(arm = unit$arm)))
  values <- list(
    topic = segment$topic %|NA|% templates$summary_missing_topic,
    unit = label,
    roster = .fg_summary_roster(unit, segment, templates),
    transcript = .fg_summary_transcript(unit$ctx, unit$input, segment$note, templates),
    probes = .fg_summary_probes_block(unit, templates),
    stages = .fg_summary_stages_text(unit, templates),
    format = .fg_summary_format(unit, templates))
  name <- paste0("summary_", unit$by)
  replace_placeholders(templates[[name]], values, name)
}

# ---- Templates ------------------------------------------------------------------

# The summary templates in use: the defaults, with any the caller replaced.
.fg_summary_templates <- function(templates, saved = NULL) {
  defaults <- get_default_prompt_templates()
  defaults <- defaults[startsWith(names(defaults), "summary_")]
  existing <- intersect(names(saved), names(defaults))
  defaults[existing] <- saved[existing]
  if (is.null(templates)) return(defaults)
  if (is.character(templates)) templates <- as.list(templates)
  if (!is.list(templates) || !length(templates) || is.null(names(templates)) ||
      anyNA(names(templates)) || any(!nzchar(names(templates))) ||
      anyDuplicated(names(templates))) {
    stop("`templates` must be `NULL` or a list of strings named by template.",
         call. = FALSE)
  }
  unknown <- setdiff(names(templates), names(defaults))
  if (length(unknown)) {
    stop("Unknown summary template(s): ", paste(unknown, collapse = ", "),
         ". The summary templates are ", paste(names(defaults), collapse = ", "),
         ".", call. = FALSE)
  }
  for (name in names(templates)) {
    value <- templates[[name]]
    if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(trimws(value))) {
      stop("Template `", name, "` must be one non-empty string.", call. = FALSE)
    }
    if (!name %in% .fg_summary_template_names) {
      .fg_templates(templates[name])
      next
    }
    keys <- if (name == "summary_reask") "failures" else
      c("topic", "unit", "roster", "transcript", "probes", "stages", "format")
    replace_placeholders(value, stats::setNames(as.list(keys), keys), name)
    required <- if (identical(name, "summary_reask")) "failures" else c("transcript", "format")
    absent <- required[!vapply(required, function(k) grepl(paste0("{{", k, "}}"), value,
                                                           fixed = TRUE), logical(1))]
    if (length(absent)) {
      stop("Template `", name, "` must contain ", paste0("{{", absent, "}}", collapse = " and "),
           ".", call. = FALSE)
    }
  }
  utils::modifyList(defaults, templates)
}

# ---- The reply format -----------------------------------------------------------

# The JSON instructions of a unit's prompt.
.fg_summary_format <- function(unit, templates) {
  by <- unit$by
  levels <- unit$levels
  probes <- isTRUE(unit$include_probes)
  example_unit <- switch(by,
    participant = unit$key, item = unit$key,
    turn = as.character(unit$chunk[1]),
    trajectory = names(.fg_level_stages(unit$stages, levels[1]))[1],
    disagreements = "D1", session = "session")
  kind <- switch(by, trajectory = "stage", turn = "gist", disagreements = "disagreement",
                 "position")
  # The example speaker is the unit's own participant in participant mode.
  who <- if (identical(by, "participant")) unit$key else "P2"
  quote <- sprintf(if (probes) {
    "{\"message_id\": 14, \"probe\": null, \"speaker\": \"%s\", \"text\": \"words copied from message 14\"}"
  } else {
    "{\"message_id\": 14, \"speaker\": \"%s\", \"text\": \"words copied from message 14\"}"
  }, who)
  extra <- c(
    if (probes) "\"probe_evidence\": []",
    if (identical(by, "turn")) paste0("\"act\": ", if ("detailed" %in% levels) "\"answer\"" else "null"),
    if (identical(by, "disagreements")) "\"ending\": {\"how\": \"unresolved\", \"message_id\": null}")
  level_example <- paste0("{", paste(sprintf("\"%s\": [1]", levels), collapse = ", "), "}")
  speakers <- if (identical(by, "disagreements")) "[\"P2\", \"P3\"]" else
    sprintf("[\"%s\"]", who)
  shape <- paste0(
    "{\n  \"claims\": [\n    {\"id\": 1, \"unit\": \"", example_unit, "\", \"kind\": \"", kind,
    "\", \"text\": \"One sentence.\", \"status\": \"stated\", \"speakers\": ", speakers,
    ", \"evidence\": [14], \"context\": [12], \"quotes\": [", quote, "]",
    if (length(extra)) paste0(", ", paste(extra, collapse = ", ")), "}\n  ],\n",
    "  \"levels\": ", level_example, "\n}")
  unit_rule <- switch(by,
    turn = templates$summary_turn_unit,
    trajectory = templates$summary_trajectory_unit,
    disagreements = templates$summary_entry_unit,
    replace_placeholders(templates$summary_fixed_unit, list(key = unit$key)))
  kinds <- .fg_summary_kinds[[by]]
  quoted <- function(x) paste0("\"", x, "\"", collapse = ", ")
  extra <- c(
    if (probes) templates$summary_probe_evidence,
    if (by == "turn") {
      if ("detailed" %in% levels) {
        replace_placeholders(templates$summary_act, list(acts = quoted(.fg_summary_acts)))
      } else templates$summary_no_act
    },
    if (by == "disagreements") templates$summary_ending)
  group <- if (by %in% c("turn", "trajectory", "disagreements")) by else "default"
  rules <- vapply(levels, function(level) {
    sprintf("- \"%s\": %s", level, templates[[paste("summary", group, level, sep = "_")]])
  }, character(1))
  replace_placeholders(templates$summary_format, list(
    shape = shape, unit_rule = unit_rule, kinds = quoted(kinds),
    kind_rule = switch(by, disagreements = templates$summary_sides,
                       item = , session = templates$summary_minority, ""),
    speakers = if (by == "turn") templates$summary_turn_speaker else templates$summary_speakers,
    change = if ("change" %in% kinds) templates$summary_change else "",
    extra = if (length(extra)) paste0("\n", paste(extra, collapse = "\n")) else "",
    levels = paste(rules, collapse = "\n")))
}

# The JSON schema of a reply, written so that strict providers accept it:
# every property required, no others allowed, and absent values as null.
.fg_summary_schema <- function(by, levels, include_probes) {
  ids <- list(type = "array", items = list(type = "integer"))
  strings <- list(type = "array", items = list(type = "string"))
  object <- function(properties) {
    list(type = "object", properties = properties,
         required = as.list(names(properties)), additionalProperties = FALSE)
  }
  quote <- c(
    list(message_id = list(type = list("integer", "null"))),
    if (include_probes) list(probe = list(type = list("string", "null"))),
    list(speaker = list(type = "string"), text = list(type = "string")))
  claim <- list(
    id = list(type = "integer"),
    unit = list(type = "string"),
    kind = list(type = "string", enum = as.list(.fg_summary_kinds[[by]])),
    text = list(type = "string"),
    status = list(type = "string", enum = as.list(.fg_summary_statuses)),
    speakers = strings,
    evidence = ids,
    context = ids,
    quotes = list(type = "array", items = object(quote)))
  if (include_probes) claim$probe_evidence <- strings
  if (identical(by, "turn")) {
    claim$act <- list(anyOf = list(list(type = "string", enum = as.list(.fg_summary_acts)),
                                   list(type = "null")))
  }
  if (identical(by, "disagreements")) {
    claim$ending <- object(list(how = list(type = "string", enum = as.list(.fg_summary_endings)),
                                message_id = list(type = list("integer", "null"))))
  }
  level_props <- stats::setNames(rep(list(ids), length(levels)), levels)
  object(list(claims = list(type = "array", items = object(claim)),
              levels = object(level_props)))
}

# The configuration a summary call uses for structured output, and the mode:
# "schema" when LLMR::enable_structured_output() added the schema, "config"
# when the configuration already set a response format and is left as it is,
# and "prompt" when the format is stated in the prompt alone.
.fg_summary_structured <- function(config, schema) {
  plain <- LLMR::disable_structured_output(config)
  if (!is.null(config$model_params$tools) || !identical(config$model_params, plain$model_params)) {
    return(list(config = config, mode = "config"))
  }
  if (!isTRUE(getOption("focusgroup.summary_structured_output", TRUE))) {
    return(list(config = config, mode = "prompt"))
  }
  list(config = LLMR::enable_structured_output(config, schema = schema, name = "focusgroup_summary"),
       mode = "schema")
}

# ---- Calls ----------------------------------------------------------------------

# Evaluate `expr`, keeping the records of the model calls made inside it in
# `store$calls` (an environment's list) rather than in a session's records.
# `fields` are added to each record. The notes .fg_note_call() signals, such
# as the cleaned text, are added to the record they refer to.
.fg_collect_calls <- function(expr, store, fields = list()) {
  withCallingHandlers(expr,
    focusgroup_call = function(cnd) {
      id <- length(store$calls) + 1L
      store$calls[[id]] <- c(list(call_id = id), cnd$record, fields)
      cnd$handle$index <- id
    },
    focusgroup_call_note = function(cnd) {
      id <- cnd$handle$index
      if (is.null(id) || id > length(store$calls)) return(invisible(NULL))
      for (field in names(cnd$fields)) store$calls[[id]][[field]] <- cnd$fields[[field]]
    })
}

# Summarize one unit: a call, the checks, and at most one re-ask stating each
# failure, with the token limit doubled after a reply cut off at the limit.
.fg_summary_run_unit <- function(unit, config, .runner, store, templates) {
  messages <- list(list(role = "user", content = unit$prompt))
  attempts <- list()
  fields <- list(round = NA_integer_, phase = NA_character_, message_id = NA_integer_,
                 arm = unit$arm, segment = unit$segment, unit = unit$key)
  for (attempt in 1:2) {
    reply <- .fg_collect_calls({
      # A supplied runner can make random draws of its own.
      response <- withr::with_preserve_seed(.fg_call_llm(
        config = config, messages = messages, .runner = .runner,
        tries = 5, wait_seconds = 2, backoff_factor = 3,
        .call = list(type = paste0("summary_", unit$by), agent_id = NA_character_,
                     attempt = attempt)))
      text <- .fg_response_text(response)
      finish <- .fg_response_finish(response)
      if (!nzchar(trimws(text)) || isFALSE(.fg_complete(finish))) {
        .fg_note_call(response, error = "The summary reply was empty or cut off.")
      }
      .fg_note_call(response, cleaned_text = text)
      list(text = text, raw = .fg_raw_text(response), finish = finish)
    }, store, fields)
    # LLMR returns the requested schema tool's arguments as the answer.
    # Keep the tool finish in the record and check the extracted JSON.
    finish <- reply$finish
    if (identical(finish, "tool")) {
      plain <- LLMR::disable_structured_output(config)
      if (length(config$model_params$tools) > length(plain$model_params$tools)) finish <- "stop"
    }
    verdict <- .fg_verify_unit(reply$text, finish, unit)
    attempts[[attempt]] <- c(reply, list(verdict = verdict, max_tokens = .fg_cap(config)))
    if (isTRUE(verdict$passed) || attempt == 2L || finish %in% c("filter", "tool")) break
    if (isTRUE(verdict$truncated) || !nzchar(trimws(reply$text))) {
      config <- .fg_retry_config(config)
      if (is.null(config)) break
      warning("Retrying an incomplete summary with a larger token limit.", call. = FALSE)
    }
    failures <- paste0("- ", verdict$failures, collapse = "\n")
    reask <- replace_placeholders(templates$summary_reask, list(failures = failures), "summary_reask")
    messages <- c(messages, list(
      list(role = "assistant", content = if (nzchar(reply$text)) reply$text else templates$summary_empty),
      list(role = "user", content = reask)))
  }
  list(attempts = attempts)
}

# ---- The checks -----------------------------------------------------------------

# The check table and the request for a correction use the same detail.
.fg_failure <- function(templates, key, ...) {
  name <- paste0("summary_failure_", key)
  replace_placeholders(templates[[name]], list(...), name)
}


# The complete JSON objects in a text, outermost first, found by matching
# braces outside strings. Text around them, and an object cut off before its
# closing brace, are left out.
.fg_json_objects <- function(text) {
  chars <- strsplit(text, "")[[1]]
  n <- length(chars)
  out <- character()
  i <- 1L
  while (i <= n) {
    if (chars[i] != "{") {
      i <- i + 1L
      next
    }
    depth <- 0L
    in_string <- FALSE
    escaped <- FALSE
    j <- i
    while (j <= n) {
      ch <- chars[j]
      if (in_string) {
        if (escaped) escaped <- FALSE
        else if (ch == "\\") escaped <- TRUE
        else if (ch == "\"") in_string <- FALSE
      } else if (ch == "\"") {
        in_string <- TRUE
      } else if (ch == "{") {
        depth <- depth + 1L
      } else if (ch == "}") {
        depth <- depth - 1L
        if (depth == 0L) break
      }
      j <- j + 1L
    }
    if (j > n) break
    out <- c(out, paste(chars[i:j], collapse = ""))
    i <- j + 1L
  }
  out
}

# Parse a reply's final answer as one JSON object. Fenced code blocks are
# read first, then the whole text; within each, every complete object in
# turn, and the first with a "claims" field is the reply.
.fg_summary_parse <- function(text, tpl = get_default_prompt_templates()) {
  value <- trimws(text %||% "")
  fences <- regmatches(value, gregexpr("(?s)```[A-Za-z]*\\s*(.*?)```", value, perl = TRUE))[[1]]
  fences <- sub("(?s)^```[A-Za-z]*\\s*(.*?)```$", "\\1", fences, perl = TRUE)
  first_error <- NULL
  fallback <- NULL
  for (candidate in c(fences, value)) {
    for (object in .fg_json_objects(candidate)) {
      parsed <- tryCatch(jsonlite::fromJSON(object, simplifyVector = FALSE),
                         error = function(e) e)
      if (inherits(parsed, "error")) {
        first_error <- first_error %||% trimws(gsub("\\s+", " ", conditionMessage(parsed)))
        next
      }
      if (!is.list(parsed) || is.null(names(parsed))) next
      if ("claims" %in% names(parsed)) return(list(ok = TRUE, value = parsed))
      fallback <- fallback %||% parsed
    }
  }
  if (!is.null(fallback)) return(list(ok = TRUE, value = fallback))
  list(ok = FALSE, error = first_error %||% tpl$summary_failure_no_json)
}

# A list of message ids, as whole numbers or strings such as "14" or "#14".
.fg_summary_ids <- function(value, field, tpl) {
  if (is.null(value)) return(list(ids = integer(), errors = character()))
  if (!is.list(value)) value <- as.list(value)
  ids <- integer()
  errors <- character()
  for (v in value) {
    if (is.numeric(v) && length(v) == 1L && !is.na(v) && v == floor(v) &&
        abs(v) <= .Machine$integer.max) {
      ids <- c(ids, as.integer(v))
    } else if (is.character(v) && length(v) == 1L && grepl("^\\s*#?\\s*[0-9]{1,9}\\s*$", v)) {
      ids <- c(ids, as.integer(gsub("[^0-9]", "", v)))
    } else {
      errors <- c(errors, .fg_failure(tpl, "ids", field = field))
    }
  }
  list(ids = ids, errors = unique(errors))
}

.fg_summary_string <- function(value) {
  if (is.character(value) && length(value) == 1L && !is.na(value)) trimws(value) else
    if (is.numeric(value) && length(value) == 1L && !is.na(value)) format(value) else NA_character_
}

.fg_summary_strings <- function(value) {
  if (is.null(value)) return(character())
  if (!is.list(value)) value <- as.list(value)
  out <- vapply(value, function(v) .fg_summary_string(v), character(1))
  out[!is.na(out)]
}

# One claim of a reply, in a fixed shape, with the problems of its fields.
.fg_summary_claim <- function(raw, index, tpl) {
  errors <- character()
  if (!is.list(raw) || is.null(names(raw))) {
    return(list(index = index, id = NA_integer_, label = .fg_failure(tpl, "claim", id = index),
                kind = NA_character_, unit = NA_character_, text = NA_character_,
                status = NA_character_, speakers = character(), evidence = integer(),
                context = integer(), probe_evidence = character(), quotes = list(),
                act = NA_character_, ending = NULL,
                errors = tpl$summary_failure_bad_claim))
  }
  id <- raw$id
  id <- if (is.numeric(id) && length(id) == 1L && !is.na(id) && id == floor(id)) as.integer(id) else
    if (is.character(id) && length(id) == 1L && grepl("^\\s*[0-9]{1,9}\\s*$", id)) as.integer(id) else NA_integer_
  if (is.na(id)) errors <- c(errors, tpl$summary_failure_claim_id)
  text <- .fg_summary_string(raw$text)
  if (is.na(text) || !nzchar(text)) errors <- c(errors, tpl$summary_failure_claim_text)
  kind <- .fg_summary_string(raw$kind)
  if (is.na(kind)) errors <- c(errors, tpl$summary_failure_claim_kind)
  status <- .fg_summary_string(raw$status)
  if (is.na(status) || !status %in% .fg_summary_statuses) {
    errors <- c(errors, tpl$summary_failure_status)
  }
  unit <- .fg_summary_string(raw$unit)
  if (is.na(unit)) errors <- c(errors, tpl$summary_failure_claim_unit)
  if (!is.null(raw$speakers) && !is.list(raw$speakers) && !is.character(raw$speakers)) {
    errors <- c(errors, tpl$summary_failure_speaker_list)
  }
  evidence <- .fg_summary_ids(raw$evidence, "evidence", tpl)
  context <- .fg_summary_ids(raw$context, "context", tpl)
  errors <- c(errors, evidence$errors, context$errors)
  quotes <- raw$quotes %||% list()
  if (!is.list(quotes) || (length(quotes) && !is.null(names(quotes)))) {
    errors <- c(errors, tpl$summary_failure_quote_list)
    quotes <- list()
  }
  quotes <- lapply(quotes, function(q) {
    if (!is.list(q)) return(list(message_id = NA_integer_, probe = NA_character_,
                                 speaker = NA_character_, text = NA_character_, bad = TRUE))
    mid <- .fg_summary_ids(if (is.null(q$message_id)) NULL else list(q$message_id), "message_id", tpl)
    list(message_id = if (length(mid$ids)) mid$ids[1] else NA_integer_,
         probe = .fg_summary_string(q$probe),
         speaker = .fg_summary_string(q$speaker),
         text = .fg_summary_string(q$text),
         bad = length(mid$errors) > 0L)
  })
  ending <- NULL
  if (!is.null(raw$ending)) {
    if (is.list(raw$ending)) {
      mid <- .fg_summary_ids(if (is.null(raw$ending$message_id)) NULL else
        list(raw$ending$message_id), "ending", tpl)
      ending <- list(how = tolower(.fg_summary_string(raw$ending$how)),
                     message_id = if (length(mid$ids)) mid$ids[1] else NA_integer_)
    } else {
      errors <- c(errors, tpl$summary_failure_ending_object)
    }
  }
  list(index = index, id = id,
       label = .fg_failure(tpl, "claim", id = if (is.na(id)) index else id),
       kind = kind, unit = unit, text = text, status = status,
       speakers = unique(.fg_summary_strings(raw$speakers)),
       evidence = unique(evidence$ids), evidence_order = evidence$ids,
       context = unique(context$ids),
       probe_evidence = unique(.fg_summary_strings(raw$probe_evidence)),
       quotes = quotes, act = .fg_summary_string(raw$act), ending = ending,
       errors = errors)
}

# Check one reply of a unit. Returns whether it passed, whether a failure
# concerns the reply as a whole (and so cannot be dropped), the claims with
# their failures, the verified quotes, every check run, and the failures
# stated for a re-ask.
.fg_verify_unit <- function(text, finish_reason = NA_character_, unit) {
  ctx <- unit$ctx
  rows <- list()
  failures <- character()
  add <- function(claim, check, passed, detail = NA_character_) {
    rows[[length(rows) + 1L]] <<- list(claim = as.integer(claim), check = check,
                                       passed = passed,
                                       detail = if (isTRUE(passed)) NA_character_ else detail)
    if (isFALSE(passed)) failures <<- c(failures, detail)
    invisible(passed)
  }
  done <- function(fatal, claims = list(), levels = list(), quotes = NULL) {
    checks <- if (length(rows)) {
      data.frame(claim = vapply(rows, `[[`, integer(1), "claim"),
                 check = vapply(rows, `[[`, character(1), "check"),
                 passed = vapply(rows, `[[`, logical(1), "passed"),
                 detail = vapply(rows, `[[`, character(1), "detail"),
                 stringsAsFactors = FALSE)
    } else data.frame(claim = integer(), check = character(), passed = logical(),
                      detail = character(), stringsAsFactors = FALSE)
    list(passed = !length(failures), fatal = fatal, truncated = truncated,
         claims = claims, levels = levels, quotes = quotes, checks = checks,
         failures = unique(failures))
  }

  tpl <- ctx$templates
  # A reply cut off at the token limit is incomplete as a whole.
  truncated <- !.fg_complete(finish_reason)
  if (finish_reason %in% c("filter", "tool")) {
    add(NA, "complete", FALSE, "The response did not finish with a text answer.")
    return(done(TRUE))
  }
  add(NA, "complete", !truncated, if (is.na(truncated)) {
    "Completion check not applied. The finish reason is unknown."
  } else tpl$summary_cut_off)
  parsed <- .fg_summary_parse(text, tpl)
  add(NA, "json", parsed$ok, replace_placeholders(tpl$summary_invalid_json, list(error = parsed$error %||% "")))
  if (!parsed$ok) return(done(TRUE))
  value <- parsed$value
  raw_claims <- value$claims
  if (is.null(raw_claims)) raw_claims <- list()
  shape_ok <- is.list(raw_claims) && (!length(raw_claims) || is.null(names(raw_claims)))
  add(NA, "claims", shape_ok, tpl$summary_failure_claims)
  if (!shape_ok) return(done(TRUE))
  claims <- lapply(seq_along(raw_claims), function(i) .fg_summary_claim(raw_claims[[i]], i, tpl))
  # How a disagreement ended belongs to the disagreements register alone.
  if (!identical(unit$by, "disagreements")) {
    claims <- lapply(claims, function(cl) {
      cl$ending <- NULL
      cl
    })
  }
  claim_ids <- vapply(claims, `[[`, integer(1), "id")
  dup <- unique(claim_ids[!is.na(claim_ids) & duplicated(claim_ids)])
  add(NA, "claim_ids", !length(dup), .fg_failure(tpl, "duplicate_ids", ids = paste(dup, collapse = ", ")))
  fatal <- isTRUE(truncated) || length(dup) > 0L

  quotes <- list()
  for (i in seq_along(claims)) {
    result <- .fg_check_claim(claims[[i]], unit, ctx)
    for (r in result$rows) add(claims[[i]]$id %|NA|% NA_integer_, r$check, r$passed, r$detail)
    claims[[i]]$failures <- result$failures
    quotes[[i]] <- result$quotes
  }

  # Lengths: every length asked for, listing claims of the reply.
  levels <- value$levels
  levels_ok <- is.list(levels) && !is.null(names(levels))
  add(NA, "levels", levels_ok, .fg_failure(tpl, "levels",
    levels = paste0("\"", unit$levels, "\"", collapse = ", ")))
  parsed_levels <- list()
  if (levels_ok) {
    for (level in unit$levels) {
      ids <- .fg_summary_ids(levels[[level]], paste0("levels$", level), tpl)
      present <- !is.null(levels[[level]]) && !length(ids$errors)
      add(NA, "levels", present, .fg_failure(tpl, "missing_level", level = level))
      unknown <- setdiff(ids$ids, claim_ids)
      add(NA, "levels", !length(unknown), .fg_failure(tpl, "missing_claim", level = level,
        ids = paste(unknown, collapse = ", ")))
      parsed_levels[[level]] <- intersect(ids$ids, claim_ids)
      if (!present || length(unknown)) fatal <- TRUE
    }
  } else {
    fatal <- TRUE
  }
  # Coverage counts only the claims that pass, so a gap left by a failing
  # claim is a failure of the reply as a whole.
  if (!fatal) {
    passing <- Filter(function(cl) !length(cl$failures), claims)
    passing_ids <- vapply(passing, `[[`, integer(1), "id")
    passing_levels <- lapply(parsed_levels, function(ids) ids[ids %in% passing_ids])
    covered <- .fg_check_coverage(passing, passing_levels, unit)
    for (r in covered) add(NA, r$check, r$passed, r$detail)
    if (!all(vapply(covered, function(r) isTRUE(r$passed), logical(1)))) fatal <- TRUE
  }
  done(fatal, claims, parsed_levels, quotes)
}

# A pattern matching `label` as a whole word.
.fg_label_pattern <- function(label) {
  paste0("(?<![\\p{L}\\p{N}_])\\Q", label, "\\E(?![\\p{L}\\p{N}_])")
}

# The checks of one claim. Returns the check rows, the failures, and the
# verified quotes with their positions in the source message.
.fg_check_claim <- function(claim, unit, ctx) {
  tpl <- ctx$templates
  rows <- list()
  failures <- character()
  quotes <- list()
  check <- function(name, passed, detail) {
    rows[[length(rows) + 1L]] <<- list(check = name, passed = passed,
                                       detail = if (isTRUE(passed)) NA_character_ else detail)
    if (isFALSE(passed)) failures <<- c(failures, detail)
    isTRUE(passed)
  }
  out <- function() list(rows = rows, failures = failures, quotes = quotes)
  label <- claim$label
  if (!check("schema", !length(claim$errors),
             .fg_failure(tpl, "schema", claim = label,
               errors = paste(claim$errors, collapse = "; ")))) {
    return(out())
  }
  by <- unit$by
  kinds <- .fg_summary_kinds[[by]]
  check("kind", claim$kind %in% kinds, .fg_failure(tpl, "kind",
    claim = label,
    kind = claim$kind,
    kinds = paste0("\"", kinds, "\"", collapse = ", ")))

  # The unit the claim belongs to.
  unit_ok <- switch(by,
    participant = identical(claim$unit, unit$key),
    item = identical(gsub("[^0-9]", "", claim$unit), unit$key) && nzchar(unit$key),
    turn = gsub("[^0-9]", "", claim$unit) %in% as.character(unit$chunk),
    trajectory = tolower(claim$unit) %in% c(names(unit$stages$thirds), names(unit$stages$items)),
    disagreements = nzchar(claim$unit),
    session = TRUE)
  unit_hint <- switch(by,
    participant = sprintf("\"%s\"", unit$key),
    item = sprintf("\"%s\"", unit$key),
    turn = tpl$summary_failure_turn_id,
    trajectory = .fg_failure(tpl, "stage_choices", stages = paste0("\"", c(names(unit$stages$thirds),
                                                    names(unit$stages$items)), "\"",
                                          collapse = ", ")),
    tpl$summary_failure_unit_key)
  check("unit", unit_ok, .fg_failure(tpl, "unit",
    claim = label,
    unit = claim$unit,
    expected = unit_hint))
  if (identical(by, "turn")) claim$unit <- gsub("[^0-9]", "", claim$unit)
  if (identical(by, "item")) claim$unit <- unit$key
  if (identical(by, "trajectory")) claim$unit <- tolower(claim$unit)

  # The messages cited: they exist, are not the System row, and lie in the
  # unit (for a trajectory, in the claim's stage).
  quote_ids <- vapply(claim$quotes, function(q) q$message_id, integer(1))
  ending_id <- if (is.null(claim$ending)) NA_integer_ else claim$ending$message_id
  cited <- unique(c(claim$evidence, claim$context, quote_ids[!is.na(quote_ids)],
                    ending_id[!is.na(ending_id)]))
  unknown <- setdiff(cited, ctx$all_ids)
  check("ids_exist", !length(unknown), .fg_failure(tpl, "unknown_message", claim = label,
    ids = paste(unknown, collapse = ", ")))
  system <- intersect(cited, ctx$system_ids)
  check("not_system", !length(system), .fg_failure(tpl, "roster_message", claim = label,
    ids = paste(system, collapse = ", ")))
  scope <- unit$scope
  if (identical(by, "trajectory") && unit_ok) {
    scope <- c(unit$stages$thirds, unit$stages$items)[[claim$unit]]
  }
  outside <- setdiff(cited, c(scope, unknown, system))
  if (identical(by, "trajectory") && length(outside)) {
    # Context may reach back across stages, and so may the earlier message of
    # a change.
    allowed <- intersect(claim$context, unit$scope)
    if (identical(claim$kind, "change") && length(claim$evidence_order)) {
      allowed <- c(allowed, utils::head(claim$evidence_order, -1L))
    }
    outside <- setdiff(outside, allowed)
  }
  check("in_scope", !length(outside), .fg_failure(tpl, "scope",
    claim = label,
    ids = paste(outside, collapse = ", "),
    scope = if (identical(by, "trajectory")) .fg_failure(tpl, "stage", stage = claim$unit) else tpl$summary_failure_unit_scope,
    first = min(scope),
    last = max(scope)))
  valid <- function(ids) ids[ids %in% ctx$all_ids & !ids %in% ctx$system_ids]
  in_unit <- function(ids) ids[ids %in% unit$scope]
  # Participants with a message in the unit.
  spoke_here <- unique(ctx$msgs$label[ctx$msgs$role == "participant" &
                                        ctx$msgs$message_id %in% unit$scope])

  # Speakers: known labels, matched by the evidence.
  unknown_speakers <- setdiff(claim$speakers, ctx$speaker_labels)
  check("speakers", !length(unknown_speakers), .fg_failure(tpl, "speakers",
    claim = label,
    names = paste(unknown_speakers, collapse = ", "),
    roster = paste(ctx$speaker_labels, collapse = ", ")))
  has_probe <- isTRUE(ctx$include_probes) && length(claim$probe_evidence) > 0L
  stated <- !identical(claim$status, "not_stated")
  if (stated) {
    check("evidence", length(claim$evidence) > 0L || has_probe, .fg_failure(tpl, "evidence", claim = label, status = claim$status))
  }
  evidence <- valid(claim$evidence)
  by_whom <- unname(ctx$label_of[as.character(evidence)])
  wrong <- evidence[!by_whom %in% claim$speakers]
  check("speaker_match", !length(wrong), paste(vapply(wrong, function(id) .fg_failure(tpl, "speaker_match",
    claim = label,
    id = id,
    names = if (length(claim$speakers)) paste(claim$speakers, collapse = tpl$summary_failure_and) else tpl$summary_failure_no_speaker,
    speaker = ctx$label_of[[as.character(id)]]), character(1)), collapse = " "))
  probe_by <- character()
  if (isTRUE(ctx$include_probes) && length(claim$probe_evidence)) {
    unknown_probes <- setdiff(claim$probe_evidence, ctx$probes$key)
    check("probe_ids", !length(unknown_probes), .fg_failure(tpl, "unknown_probe", claim = label,
      ids = paste(unknown_probes, collapse = ", ")))
    probe_by <- ctx$probes$label[match(intersect(claim$probe_evidence, ctx$probes$key),
                                       ctx$probes$key)]
    wrong_probes <- setdiff(probe_by, claim$speakers)
    check("speaker_match", !length(wrong_probes), .fg_failure(tpl, "probe_speaker", claim = label,
      names = paste(wrong_probes, collapse = ", ")))
  }
  if (stated && length(claim$speakers)) {
    lacking <- setdiff(intersect(claim$speakers, ctx$speaker_labels), c(by_whom, probe_by))
    check("speaker_evidence", !length(lacking), paste(vapply(lacking, function(s) {
      if (s %in% spoke_here) .fg_failure(tpl, "speaker_evidence",
        claim = label,
        speaker = s)
      else .fg_failure(tpl, "no_messages",
        claim = label,
        speaker = s)
    }, character(1)), collapse = " "))
  }

  # A turn's claim is about that message and its speaker.
  if (identical(by, "turn") && unit_ok) {
    id <- as.integer(claim$unit)
    speaker <- ctx$label_of[[as.character(id)]]
    check("turn", id %in% claim$evidence && identical(claim$speakers, speaker), .fg_failure(tpl, "turn",
      claim = label,
      id = id,
      speaker = speaker))
    if ("detailed" %in% unit$levels) {
      check("act", claim$act %in% .fg_summary_acts, .fg_failure(tpl, "act", claim = label,
        acts = paste0("\"", .fg_summary_acts, "\"", collapse = ", ")))
    }
  }

  # Quotes: from a cited message, by its speaker, verbatim.
  allowed_sources <- c(claim$evidence, claim$context)
  for (k in seq_along(claim$quotes)) {
    q <- claim$quotes[[k]]
    what <- .fg_failure(tpl, "quote", number = k, claim = sub("^Claim", "claim", label))
    if (isTRUE(q$bad) || is.na(q$text) || is.na(q$speaker) ||
        (is.na(q$message_id) && (is.na(q$probe) || !isTRUE(ctx$include_probes)))) {
      check("quote_schema", FALSE, .fg_failure(tpl, "quote_schema", quote = what))
      next
    }
    if (!is.na(q$message_id)) {
      id <- q$message_id
      if (!id %in% valid(id)) next
      key <- as.character(id)
      source_text <- ctx$text_of[[key]]
      source_label <- ctx$label_of[[key]]
      check("quote_source", id %in% allowed_sources, .fg_failure(tpl, "quote_source", quote = what, id = id))
      where <- .fg_failure(tpl, "message", id = id)
    } else {
      p <- match(q$probe, ctx$probes$key)
      if (!check("quote_source", !is.na(p) && q$probe %in% claim$probe_evidence, .fg_failure(tpl, "probe_source", quote = what, id = q$probe))) next
      source_text <- as.character(ctx$probes$answer[[p]])
      source_label <- ctx$probes$label[[p]]
      where <- .fg_failure(tpl, "probe", id = q$probe)
    }
    check("quote_speaker", identical(q$speaker, source_label), .fg_failure(tpl, "quote_speaker",
      quote = what,
      speaker = q$speaker,
      source = where,
      author = source_label))
    match <- .fg_match_quote(q$text, source_text, ctx$english, tpl)
    check("quote_length", match$words >= 3L, .fg_failure(tpl, "quote_length", quote = what, words = match$words))
    found <- check("quote_text", match$found, .fg_failure(tpl, "quote_text",
      quote = what,
      source = where,
      source_title = paste0(toupper(substr(where, 1, 1)), substring(where, 2)),
      text = source_text))
    if (found && nrow(match$spans) > 1L && (isFALSE(ctx$english) || .fg_non_latin(source_text))) {
      check("negation", NA, "English check for omitted negation not applied.")
    }
    whole <- !found || check("quote_omission", is.na(match$problem), .fg_failure(tpl, "quote_omission", quote = what, problem = match$problem))
    if (found && whole && match$words >= 3L) {
      quotes[[length(quotes) + 1L]] <- list(
        quote = k, message_id = q$message_id, probe = q$probe, speaker = q$speaker,
        text = q$text, verbatim = match$verbatim, start = match$start, end = match$end,
        spans = match$spans)
    }
  }

  # Words in quotation marks inside the text must come from a message the
  # claim cites as evidence, by one of its speakers.
  normalized <- .fg_normalize_span(claim$text)$text
  marked <- regmatches(normalized, gregexpr("\"[^\"]+\"", normalized))[[1]]
  marked <- gsub("^\"|\"$", "", marked)
  marked <- marked[grepl("[\\p{L}\\p{N}]", marked, perl = TRUE)]
  sources <- unname(ctx$text_of[as.character(evidence)])
  if (isTRUE(ctx$include_probes)) {
    for (key in intersect(claim$probe_evidence, ctx$probes$key)) {
      sources <- c(sources, as.character(ctx$probes$answer[[match(key, ctx$probes$key)]]))
    }
  }
  for (words in marked) {
    found <- any(vapply(sources, function(src) {
      m <- .fg_match_quote(words, src, ctx$english, tpl)
      isTRUE(m$found) && is.na(m$problem)
    }, logical(1)))
    check("text_quote", found, .fg_failure(tpl, "text_quote",
      claim = label,
      text = words,
      speakers = if (length(claim$speakers)) paste(claim$speakers, collapse = tpl$summary_failure_or) else tpl$summary_failure_its_speakers))
  }

  # A change cites two messages of one speaker, earlier first.
  if (identical(claim$kind, "change")) {
    order <- valid(claim$evidence_order)
    speakers <- unique(unname(ctx$label_of[as.character(order)]))
    check("change", length(order) >= 2L && length(speakers) == 1L &&
            identical(claim$speakers, speakers) && !is.unsorted(order, strictly = TRUE),
          .fg_failure(tpl, "change", claim = label))
  }
  if (identical(claim$kind, "disagreement")) {
    check("holders", length(claim$speakers) >= 2L, .fg_failure(tpl, "disagreement", claim = label))
  }
  if (identical(claim$kind, "minority")) {
    check("holders", length(claim$speakers) == 1L, .fg_failure(tpl, "minority", claim = label))
  }
  if (identical(by, "disagreements") && claim$kind %in% kinds) {
    .fg_check_ending(claim, ctx, scope, check)
  }

  # Handles in the text: every P-number on the roster; every participant
  # named among the claim's speakers or the speakers of the messages it cites
  # as context; a view given only to a participant who spoke; no user ID or
  # name the model was not shown as a label or in a message.
  named <- unique(regmatches(claim$text, gregexpr("\\bP[0-9]+\\b", claim$text, perl = TRUE))[[1]])
  off <- setdiff(named, ctx$participant_labels)
  check("roster", !length(off), .fg_failure(tpl, "roster",
    claim = label,
    names = paste(off, collapse = ", "),
    participants = paste(ctx$participant_labels, collapse = ", ")))
  mentioned <- ctx$participant_labels[vapply(ctx$participant_labels, function(l) {
    grepl(.fg_label_pattern(l), claim$text, perl = TRUE)
  }, logical(1))]
  context_by <- unname(ctx$label_of[as.character(valid(claim$context))])
  loose <- setdiff(mentioned, c(claim$speakers, context_by))
  check("text_speakers", !length(loose), .fg_failure(tpl, "text_speakers",
    claim = label,
    names = paste(loose, collapse = tpl$summary_failure_and),
    reference = if (length(loose) > 1L) tpl$summary_failure_plural else tpl$summary_failure_singular))
  if (stated) {
    silent <- setdiff(mentioned, spoke_here)
    check("silent", !length(silent), .fg_failure(tpl, "silent", claim = label,
      names = paste(silent, collapse = tpl$summary_failure_and)))
  } else {
    # A claim of silence about a participant who spoke is false.
    silence <- paste0("\\b(silent|silence|did not speak|didn't speak|never spoke|",
                      "said nothing|did not say anything|didn't say anything|stayed quiet|",
                      "remained quiet|did not take part|didn't take part|no messages?)\\b",
                      "(?!\\s+(about|on|regarding|concerning|of|to)\\b)")
    if (!isFALSE(ctx$english) && !.fg_non_latin(claim$text) &&
        grepl(silence, tolower(normalized), perl = TRUE)) {
      spoke <- intersect(unique(c(mentioned, claim$speakers)), spoke_here)
      check("silence", !length(spoke), paste(vapply(spoke, function(s) .fg_failure(tpl, "silence",
        claim = label,
        speaker = s,
        ids = paste0("#", ctx$msgs$message_id[ctx$msgs$label == s &
                                          ctx$msgs$message_id %in% unit$scope],
               collapse = ", ")), character(1)), collapse = " "))
    }
  }
  if (length(ctx$hidden_names)) {
    hidden <- names(ctx$hidden_names)[vapply(names(ctx$hidden_names), function(n) {
      grepl(.fg_label_pattern(n), claim$text, perl = TRUE)
    }, logical(1))]
    check("labels", !length(hidden), .fg_failure(tpl, "labels",
      claim = label,
      names = paste(hidden, collapse = ", "),
      labels = paste(unname(ctx$hidden_names[hidden]), collapse = ", ")))
  }

  # A speaker named in the text, by label or by an imported name (matched in
  # its case, as a whole word), is among the claim's speakers or the speakers
  # of the messages it cites, so that no statement is credited to the wrong
  # person by name. A name that repeats the words of a cited message ("open
  # in May") is not a reference to its speaker.
  names_map <- ctx$speaker_names
  names_map <- names_map[!names(names_map) %in% names(ctx$hidden_names) &
                           !names_map %in% loose]
  if (length(names_map)) {
    cited <- valid(c(claim$evidence, claim$context))
    cited_by <- unique(c(claim$speakers, unname(ctx$label_of[as.character(cited)]), probe_by))
    cited_text <- c(unname(ctx$text_of[as.character(cited)]),
                    if (length(probe_by)) as.character(ctx$probes$answer[
                      ctx$probes$key %in% claim$probe_evidence]))
    named_here <- names(names_map)[vapply(names(names_map), function(n) {
      grepl(.fg_label_pattern(n), claim$text, perl = TRUE)
    }, logical(1))]
    uncited <- named_here[!names_map[named_here] %in% cited_by]
    uncited <- uncited[!vapply(uncited, .fg_name_repeated, logical(1),
                               text = claim$text, texts = cited_text)]
    check("named_speakers", !length(uncited), paste(vapply(uncited, function(n) {
      shown <- names_map[[n]]
      .fg_failure(tpl, "named_speakers",
        claim = label,
        name = if (identical(n, shown)) n else .fg_failure(tpl, "shown", name = n, label = shown),
        speaker = shown,
        original = n)
    }, character(1)), collapse = " "))
  }

  # A claim for the whole group cites every participant who spoke on each
  # item it cites. When the claim is about the moderator or another voice
  # alone, an invitation such as "asked everyone" does not count.
  others_only <- length(claim$speakers) > 0L &&
    !any(claim$speakers %in% ctx$participant_labels)
  if (isFALSE(ctx$english) || .fg_non_latin(claim$text)) {
    check("universal", NA, "English group wording check not applied.")
    if (!stated) check("silence", NA, "English silence check not applied.")
  } else if (.fg_universal_claim(claim$text, invitations = others_only)) {
    cited_ok <- valid(c(claim$evidence, claim$context))
    items <- unique(unname(ctx$item_of[as.character(cited_ok)]))
    msgs <- ctx$msgs[ctx$msgs$message_id %in% unit$scope, , drop = FALSE]
    missing <- character()
    for (k in items) {
      spoke <- unique(msgs$label[msgs$item == k & msgs$role == "participant"])
      cited_by <- unique(unname(ctx$label_of[as.character(
        evidence[ctx$item_of[as.character(evidence)] == k])]))
      lacking <- setdiff(spoke, cited_by)
      if (length(lacking)) {
        missing <- c(missing, .fg_failure(tpl, "item", speakers = paste(lacking, collapse = ", "), item = k))
      }
    }
    check("universal", length(items) > 0L && !length(missing), if (!length(items)) {
      .fg_failure(tpl, "universal_evidence", claim = label)
    } else {
      .fg_failure(tpl, "universal", claim = label,
        missing = paste(missing, collapse = "; "))
    })
  }

  # Without include_probes, no wording from a private answer.
  if (!isTRUE(ctx$include_probes) && length(ctx$probe_ngrams)) {
    runs <- .fg_ngrams(claim$text)
    leaked <- runs[runs %in% ctx$probe_ngrams & !runs %in% ctx$transcript_ngrams]
    check("probe_leak", !length(leaked), .fg_failure(tpl, "probe_leak", claim = label, text = leaked[1]))
  }
  out()
}

.fg_check_ending <- function(claim, ctx, scope, check) {
  tpl <- ctx$templates
  ending <- claim$ending
  label <- claim$label
  if (!check("ending", !is.null(ending) && ending$how %in% .fg_summary_endings, .fg_failure(tpl, "ending", claim = label))) return(invisible())
  if (identical(ending$how, "unresolved")) return(invisible())
  id <- ending$message_id
  if (!check("ending", !is.na(id) && id %in% scope, .fg_failure(tpl, "ending_message", claim = label, how = ending$how))) return(invisible())
  first <- suppressWarnings(min(claim$evidence))
  after <- !is.finite(first) || id > first
  who <- ctx$label_of[[as.character(id)]]
  if (identical(ending$how, "concession")) {
    check("ending", who %in% claim$speakers && after, .fg_failure(tpl, "concession",
      claim = label,
      id = id,
      author = who,
      speakers = paste(claim$speakers, collapse = ", ")))
  } else {
    check("ending", identical(ctx$role_of[[as.character(id)]], "moderator") && after, .fg_failure(tpl, "moved_on", claim = label, id = id))
  }
  invisible()
}

# Coverage of a reply, counted over the claims that pass: every participant,
# item speaker, message, or stage the unit requires, in every length asked
# for. A participant counts as covered only by a claim that reports what
# they said, with a message of theirs as evidence.
.fg_check_coverage <- function(claims, levels, unit) {
  tpl <- unit$ctx$templates
  rows <- list()
  add <- function(check, passed, detail) {
    rows[[length(rows) + 1L]] <<- list(check = check, passed = passed,
                                       detail = if (isTRUE(passed)) NA_character_ else detail)
  }
  ctx <- unit$ctx
  ids <- vapply(claims, `[[`, integer(1), "id")
  unit_of <- vapply(claims, function(cl) {
    u <- cl$unit %|NA|% NA_character_
    if (unit$by %in% c("turn", "item")) gsub("[^0-9]", "", u) else
      if (identical(unit$by, "trajectory")) tolower(u) else u
  }, character(1))
  in_level <- function(level) unit_of[match(levels[[level]], ids)]
  reports <- function(cl, s) {
    own <- intersect(cl$evidence, unit$scope)
    !identical(cl$status, "not_stated") && s %in% cl$speakers &&
      any(unname(ctx$label_of[as.character(own)]) == s)
  }
  by <- unit$by
  if (identical(by, "participant")) {
    ok <- any(vapply(claims, function(cl) identical(cl$unit, unit$key) && reports(cl, unit$key),
                     logical(1)))
    add("coverage", ok, .fg_failure(tpl, "participant_coverage",
      speaker = unit$key))
  }
  if (identical(by, "item")) {
    for (s in unit$item_speakers) {
      own <- ctx$msgs$message_id[ctx$msgs$label == s & ctx$msgs$message_id %in% unit$scope]
      add("coverage", any(vapply(claims, reports, logical(1), s = s)), .fg_failure(tpl, "item_coverage",
        speaker = s,
        ids = paste0("#", own, collapse = ", ")))
    }
  }
  if (identical(by, "turn")) {
    lacking <- setdiff(as.character(unit$chunk), unit_of)
    add("coverage", !length(lacking), .fg_failure(tpl, "turn_coverage", ids = paste(lacking, collapse = ", ")))
    for (level in unit$levels) {
      lacking <- setdiff(as.character(unit$chunk), in_level(level))
      add("coverage", !length(lacking), .fg_failure(tpl, "level_coverage", level = level,
        ids = paste(lacking, collapse = ", ")))
    }
  }
  if (identical(by, "trajectory")) {
    for (level in unit$levels) {
      stages <- names(.fg_level_stages(unit$stages, level))
      listed <- in_level(level)
      lacking <- setdiff(stages, listed)
      foreign <- setdiff(listed, stages)
      add("coverage", !length(lacking), .fg_failure(tpl, "stage_coverage", level = level,
        stages = paste(lacking, collapse = ", ")))
      add("coverage", !length(foreign), .fg_failure(tpl, "stage_level",
        level = level,
        foreign = paste(foreign, collapse = ", "),
        stages = paste(stages, collapse = ", ")))
    }
  }
  if (!identical(by, "disagreements")) {
    for (level in unit$levels) {
      add("coverage", length(levels[[level]]) > 0L,
          .fg_failure(tpl, "empty_level", level = level))
    }
  }
  rows
}

# ---- Quotes and words -----------------------------------------------------------

.fg_quote_singles <- c("\u2018", "\u2019", "\u201a", "\u201b", "\u2032", "\u02bc")
.fg_quote_doubles <- c("\u201c", "\u201d", "\u201e", "\u201f", "\u2033", "\u00ab", "\u00bb")
.fg_space_marks <- c("\u00a0", "\u1680", "\u2000", "\u2001", "\u2002", "\u2003", "\u2004",
                     "\u2005", "\u2006", "\u2007", "\u2008", "\u2009", "\u200a", "\u2028",
                     "\u2029", "\u202f", "\u205f", "\u3000", "\u200c")
# Arabic letter forms written for their Persian counterparts: yeh, alef
# maksura, and kaf.
.fg_letter_forms <- c("\u064a" = "\u06cc", "\u0649" = "\u06cc", "\u0643" = "\u06a9")

# Text with case, whitespace, and quotation marks normalized, and nothing
# else beyond the Arabic and Persian forms of yeh and kaf (the zero-width
# non-joiner counts as a space); `pos` gives the position in the original
# text of each character.
.fg_normalize_span <- function(text) {
  chars <- strsplit(enc2utf8(as.character(text %|NA|% "")), "")[[1]]
  if (!length(chars)) return(list(text = "", pos = integer()))
  chars[chars %in% .fg_quote_singles] <- "'"
  chars[chars %in% .fg_quote_doubles] <- "\""
  forms <- chars %in% names(.fg_letter_forms)
  chars[forms] <- .fg_letter_forms[chars[forms]]
  space <- chars %in% .fg_space_marks | grepl("^\\s$", chars, perl = TRUE)
  chars[space] <- " "
  chars <- tolower(chars)
  pos <- seq_along(chars)
  keep <- !(space & c(FALSE, utils::head(space, -1L)))
  chars <- chars[keep]
  pos <- pos[keep]
  filled <- which(chars != " ")
  if (!length(filled)) return(list(text = "", pos = integer()))
  span <- filled[1]:filled[length(filled)]
  list(text = paste(chars[span], collapse = ""), pos = pos[span])
}

.fg_words <- function(text) {
  normalized <- .fg_normalize_span(text)$text
  regmatches(normalized, gregexpr("[\\p{L}\\p{N}]+(?:'[\\p{L}\\p{N}]+)*", normalized,
                                  perl = TRUE))[[1]]
}

# The runs of `n` consecutive words in a text.
.fg_ngrams <- function(text, n = 6L) {
  words <- .fg_words(text)
  if (length(words) < n) return(character())
  vapply(seq_len(length(words) - n + 1L), function(i) {
    paste(words[i:(i + n - 1L)], collapse = " ")
  }, character(1))
}

.fg_group_verbs <- paste0(
  "(agreed|agree|agrees|said|say|says|felt|feel|feels|thought|think|thinks|",
  "favored|favor|favors|favoured|favour|supported|support|supports|opposed|oppose|",
  "opposes|wanted|want|wants|shared|share|shares|accepted|accept|accepts|endorsed|",
  "liked|like|disliked|preferred|prefer|prefers|rejected|reject|backed|objected|",
  "object|disagreed|disagree|in favou?r|in agreement)")

# Whether a claim speaks for the whole group: "everyone", "all of them",
# "consensus", "unanimous", "no one", "the whole group", and the like. Words
# inside double quotation marks are the speaker's, and are checked as quotes.
# With `invitations = TRUE`, a phrase such as "asked everyone" or "thanked
# all" is not read as a claim about the group.
.fg_universal_claim <- function(text, invitations = FALSE) {
  value <- .fg_normalize_span(text)$text
  value <- gsub("\"[^\"]*\"", " ", value)
  if (invitations) {
    value <- gsub(paste0(
      "\\b(asks?|asked|asking|invites?|invited|inviting|welcomes?|welcomed|welcoming|",
      "thanks?|thanked|thanking|greets?|greeted|greeting|tells?|told|telling|reminds?|",
      "reminded|encourages?|encouraged|addresses|addressed|calls? on|called on)\\b",
      "(\\s+[\\p{L}']+){0,3}?\\s+(everyone|everybody|all)\\b"), " ", value, perl = TRUE)
  }
  people <- paste0("(participants|members|speakers|respondents|people|group|others|",
                   "them|us|[0-9]+|two|three|four|five|six|seven|eight|nine|ten|",
                   "eleven|twelve)")
  patterns <- c(
    "\\b(everyone|everybody|consensus|unanimous|unanimously|nobody)\\b",
    "\\bno one\\b",
    "\\bnone of (them|us|the)\\b",
    "\\b(every|each) (participant|member|speaker|respondent|person)s?\\b",
    "\\b(each|every one|any) of (them|us|the participants|the group)\\b",
    "\\b(whole|entire) group\\b",
    paste0("\\b(the group|the participants|participants|the others|both)( all| both)? ",
           .fg_group_verbs, "\\b"),
    "\\bboth (of them|of us|participants|speakers)\\b",
    "\\b(broad|general|wide|widespread|shared|common) (agreement|support|consensus|opposition)\\b",
    "\\b(they|we|you) (all|both)\\b",
    "\\ball (but|except)\\b",
    paste0("\\ball (of )?(the )?", people, "\\b"),
    paste0("\\ball ", .fg_group_verbs, "\\b"))
  any(vapply(patterns, grepl, logical(1), x = value, perl = TRUE))
}

# The position at or after `from` where `needle` occurs in `haystack` on word
# boundaries, or NA. An apostrophe or hyphen between letters is part of a
# word, so a match cannot start or end inside "don't" or "well-known".
.fg_find_span <- function(haystack, needle, from = 1L) {
  n <- nchar(needle)
  size <- nchar(haystack)
  word <- function(ch) grepl("[\\p{L}\\p{N}]", ch, perl = TRUE)
  joins <- c("'", "-")
  inside_left <- function(p) {
    if (p == 1L) return(FALSE)
    before <- substr(haystack, p - 1L, p - 1L)
    word(before) || (before %in% joins && p >= 3L && word(substr(haystack, p - 2L, p - 2L)))
  }
  inside_right <- function(e) {
    if (e >= size) return(FALSE)
    after <- substr(haystack, e + 1L, e + 1L)
    word(after) || (after %in% joins && e + 2L <= size && word(substr(haystack, e + 2L, e + 2L)))
  }
  first_word <- word(substr(needle, 1L, 1L))
  last_word <- word(substr(needle, n, n))
  start <- from
  while (n > 0L && start <= size - n + 1L) {
    hit <- regexpr(needle, substring(haystack, start), fixed = TRUE)
    if (hit < 0L) return(NA_integer_)
    p <- start + as.integer(hit) - 1L
    e <- p + n - 1L
    if ((!first_word || !inside_left(p)) && (!last_word || !inside_right(e))) return(p)
    start <- p + 1L
  }
  NA_integer_
}

.fg_count_words <- function(text) {
  length(regmatches(text, gregexpr("[\\p{L}\\p{N}]+(?:['-][\\p{L}\\p{N}]+)*", text,
                                   perl = TRUE))[[1]])
}

# Match a quote against its source: the parts of the quote joined by "..."
# must occur in order, each on word boundaries, after normalizing case,
# whitespace, and quotation marks. A quote of several parts is not whole when
# a part has fewer than 2 words or when the words it leaves out include a
# negation. `source` is the message or probe answer as recorded. Returns
# whether it was found, the problem if it is not whole, its word count, and
# the span cut from the source, with its character positions.
.fg_match_quote <- function(quote, source, english = TRUE, tpl = get_default_prompt_templates()) {
  q <- .fg_normalize_span(quote)$text
  q <- gsub("^[\"']+|[\"']+$", "", q)
  parts <- strsplit(q, "\\s*[\\[(]?\\s*(\\.\\s?\\.\\s?\\.|\u2026)\\s*[\\])]?\\s*", perl = TRUE)[[1]]
  parts <- trimws(parts)
  parts <- parts[nzchar(parts)]
  counts <- vapply(parts, .fg_count_words, integer(1), USE.NAMES = FALSE)
  none <- list(found = FALSE, problem = NA_character_, words = as.integer(sum(counts)),
               verbatim = NA_character_, start = NA_integer_, end = NA_integer_, spans = NULL)
  if (!length(parts)) return(none)
  source <- enc2utf8(as.character(source))
  src <- .fg_normalize_span(source)
  from <- 1L
  first <- integer()
  last <- integer()
  gaps <- character()
  for (part in parts) {
    p <- .fg_find_span(src$text, part, from)
    if (is.na(p)) return(none)
    e <- p + nchar(part) - 1L
    if (length(last)) gaps <- c(gaps, substr(src$text, from, p - 1L))
    first <- c(first, p)
    last <- c(last, e)
    from <- e + 1L
  }
  problem <- NA_character_
  negation <- "(?<![\\p{L}])(not|no|never|nor|neither|none|without|cannot)(?![\\p{L}])|n't\\b"
  dropped <- if (length(gaps) && isTRUE(english) && !.fg_non_latin(source)) {
    gaps[grepl(negation, gaps, perl = TRUE)]
  }
  if (length(parts) > 1L && any(counts < 2L)) {
    problem <- tpl$summary_failure_short_part
  } else if (length(dropped)) {
    problem <- .fg_failure(tpl, "omitted_negation", text = trimws(dropped[1]))
  }
  starts <- src$pos[first]
  ends <- src$pos[last]
  list(found = TRUE, problem = problem, words = as.integer(sum(counts)),
       verbatim = paste(substring(source, starts, ends), collapse = " ... "),
       start = starts[1], end = ends[length(ends)],
       spans = data.frame(start = starts, end = ends))
}

# ---- The result -----------------------------------------------------------------

.fg_checks_frame <- function(checks, unit, attempt) {
  if (!nrow(checks)) return(NULL)
  cbind(data.frame(segment = unit$segment, unit = unit$key, attempt = as.integer(attempt),
                   stringsAsFactors = FALSE), checks)
}

.fg_summary_result <- function(plan, outcomes, store, source, meta, complete, failure) {
  summaries <- list()
  claims <- list()
  quotes <- list()
  checks <- list()
  rejected <- list()
  budgets <- meta$budgets
  for (i in seq_along(plan)) {
    unit <- plan[[i]]
    run <- outcomes[[i]]
    final <- if (is.null(run)) NULL else run$attempts[[length(run$attempts)]]
    if (!is.null(run)) {
      for (k in seq_along(run$attempts)) {
        checks[[length(checks) + 1L]] <- .fg_checks_frame(run$attempts[[k]]$verdict$checks, unit, k)
      }
    }
    kept <- list()
    if (!is.null(final)) {
      verdict <- final$verdict
      for (j in seq_along(verdict$claims)) {
        cl <- verdict$claims[[j]]
        if (length(cl$failures)) {
          rejected[[length(rejected) + 1L]] <- .fg_claim_row(cl, unit, verdict, length(run$attempts),
                                                             reasons = paste(cl$failures, collapse = " "))
        } else {
          kept[[length(kept) + 1L]] <- cl
          claims[[length(claims) + 1L]] <- .fg_claim_row(cl, unit, verdict, length(run$attempts))
          for (q in verdict$quotes[[j]]) {
            quotes[[length(quotes) + 1L]] <- .fg_quote_row(q, cl, unit)
          }
        }
      }
    }
    summaries[[length(summaries) + 1L]] <- .fg_summary_rows(unit, kept, final, budgets)
  }
  bind <- function(rows, empty) {
    rows <- Filter(Negate(is.null), rows)
    if (!length(rows)) return(empty)
    out <- do.call(rbind, rows)
    rownames(out) <- NULL
    out
  }
  claim_template <- .fg_claim_row(NULL)
  calls <- .fg_calls_data(store$calls)
  calls$segment <- .fg_record_column(store$calls, "segment", "character")
  calls$unit <- .fg_record_column(store$calls, "unit", "character")
  turns <- do.call(rbind, lapply(source$segments, function(s) {
    t <- .fg_segment_turns(s)
    t$label <- s$transcript$label[match(t$message_id, s$transcript$message_id)]
    t
  }))
  rownames(turns) <- NULL
  meta$usage <- list(
    sent = sum(as.numeric(calls$sent_tokens), na.rm = TRUE),
    rec = sum(as.numeric(calls$rec_tokens), na.rm = TRUE),
    total = sum(as.numeric(calls$total_tokens), na.rm = TRUE),
    unknown = as.numeric(sum(is.na(calls$total_tokens))))
  meta$complete <- complete
  meta$failure <- failure
  tables <- list(
    summaries = bind(summaries, .fg_summary_rows(NULL)),
    claims = bind(claims, claim_template),
    quotes = bind(quotes, .fg_quote_row(NULL)),
    checks = bind(checks, data.frame(segment = character(), unit = character(),
                                     attempt = integer(), claim = integer(),
                                     check = character(), passed = logical(),
                                     detail = character(), stringsAsFactors = FALSE)),
    rejected = bind(rejected, cbind(claim_template, reasons = character())),
    calls = calls,
    turns = turns)
  if (length(source$segments) && !is.null(source$segments[[1]]$group_id)) {
    ids <- vapply(source$segments, `[[`, integer(1), "group_id")
    names(ids) <- meta$segments
    for (key in names(tables)) {
      tables[[key]]$group_id <- unname(ids[tables[[key]]$segment])
    }
  }
  tables$metadata <- meta
  structure(tables, class = c("focus_group_summary", "list"))
}

.fg_claim_row <- function(cl, unit = NULL, verdict = NULL, attempt = NA_integer_,
                          reasons = NULL) {
  if (is.null(cl)) {
    out <- data.frame(segment = character(), unit = character(), claim = integer(),
                      kind = character(), status = character(), text = character(),
                      stringsAsFactors = FALSE)
    out$speakers <- I(list())
    out$speaker_ids <- I(list())
    out$evidence <- I(list())
    out$context <- I(list())
    out$probe_evidence <- I(list())
    out$act <- character()
    out$ending <- character()
    out$ending_message_id <- integer()
    out$levels <- I(list())
    out$attempt <- integer()
    return(out)
  }
  key <- cl$unit %|NA|% NA_character_
  if (unit$by %in% c("turn", "item")) key <- gsub("[^0-9]", "", key)
  if (identical(unit$by, "trajectory")) key <- tolower(key)
  ids <- unit$ctx$label_to_id
  in_levels <- names(Filter(function(v) cl$id %in% v, verdict$levels))
  out <- data.frame(segment = unit$segment, unit = key, claim = cl$id %|NA|% NA_integer_,
                    kind = cl$kind %|NA|% NA_character_,
                    status = cl$status %|NA|% NA_character_,
                    text = cl$text %|NA|% NA_character_, stringsAsFactors = FALSE)
  out$speakers <- I(list(cl$speakers))
  out$speaker_ids <- I(list(vapply(cl$speakers, function(s) {
    if (s %in% names(ids)) ids[[s]] else NA_character_
  }, character(1), USE.NAMES = FALSE)))
  out$evidence <- I(list(cl$evidence))
  out$context <- I(list(cl$context))
  out$probe_evidence <- I(list(cl$probe_evidence))
  out$act <- cl$act %|NA|% NA_character_
  out$ending <- if (is.null(cl$ending)) NA_character_ else cl$ending$how %|NA|% NA_character_
  out$ending_message_id <- if (is.null(cl$ending)) NA_integer_ else
    as.integer(cl$ending$message_id %|NA|% NA_integer_)
  out$levels <- I(list(in_levels))
  out$attempt <- as.integer(attempt)
  if (!is.null(reasons)) out$reasons <- reasons
  out
}

.fg_quote_row <- function(q, cl = NULL, unit = NULL) {
  if (is.null(q)) {
    out <- data.frame(segment = character(), unit = character(), claim = integer(),
                      quote = integer(), message_id = integer(), probe = character(),
                      speaker = character(), speaker_id = character(), text = character(),
                      verbatim = character(), start = integer(), end = integer(),
                      stringsAsFactors = FALSE)
    out$spans <- I(list())
    return(out)
  }
  key <- cl$unit %|NA|% NA_character_
  if (unit$by %in% c("turn", "item")) key <- gsub("[^0-9]", "", key)
  if (identical(unit$by, "trajectory")) key <- tolower(key)
  ids <- unit$ctx$label_to_id
  out <- data.frame(segment = unit$segment, unit = key, claim = cl$id,
                    quote = as.integer(q$quote), message_id = as.integer(q$message_id),
                    probe = as.character(q$probe %|NA|% NA_character_), speaker = q$speaker,
                    speaker_id = if (q$speaker %in% names(ids)) ids[[q$speaker]] else NA_character_,
                    text = q$text, verbatim = q$verbatim, start = as.integer(q$start),
                    end = as.integer(q$end), stringsAsFactors = FALSE)
  out$spans <- I(list(q$spans))
  out
}

# The prose of a unit, one row per summary unit and length, rendered from the
# claims kept.
.fg_summary_rows <- function(unit, kept = list(), final = NULL, budgets = NULL) {
  empty <- data.frame(segment = character(), by = character(), unit = character(),
                      level = character(), text = character(), n_claims = integer(),
                      words = integer(), budget = character(), n_turns = integer(),
                      speaker_id = character(), note = character(),
                      stringsAsFactors = FALSE)
  if (is.null(unit)) return(empty)
  ctx <- unit$ctx
  key_of <- function(cl) {
    u <- cl$unit %|NA|% NA_character_
    if (unit$by %in% c("turn", "item")) gsub("[^0-9]", "", u) else
      if (identical(unit$by, "trajectory")) tolower(u) else u
  }
  rows <- list()
  for (level in unit$levels) {
    targets <- switch(unit$by,
      trajectory = names(.fg_level_stages(unit$stages, level)),
      disagreements = unique(vapply(kept, key_of, character(1))),
      unit$rows)
    if (!length(targets)) targets <- NA_character_
    listed <- if (is.null(final)) integer() else final$verdict$levels[[level]]
    for (target in targets) {
      chosen <- Filter(function(cl) {
        identical(unit$by, "session") || identical(key_of(cl), target)
      }, kept)
      chosen <- chosen[order(match(vapply(chosen, `[[`, integer(1), "id"), listed))]
      chosen <- Filter(function(cl) cl$id %in% listed, chosen)
      text <- if (length(chosen)) {
        paste(vapply(chosen, .fg_render_claim, character(1), level = level, by = unit$by),
              collapse = " ")
      } else NA_character_
      id <- NA_character_
      n_turns <- unit$n_turns
      if (identical(unit$by, "participant")) id <- unit$speaker_id
      if (identical(unit$by, "turn")) {
        row <- ctx$msgs[ctx$msgs$message_id == as.integer(target), ]
        id <- row$speaker_id[1]
        n_turns <- as.integer(identical(row$role[1], "participant"))
      }
      if (identical(unit$by, "trajectory")) {
        ids <- .fg_level_stages(unit$stages, level)[[target]]
        n_turns <- sum(ctx$msgs$role == "participant" & ctx$msgs$message_id %in% ids)
      }
      note <- if (!isTRUE(unit$call)) {
        if (identical(unit$by, "participant")) "no turns in this segment; no call" else
          "no participant turns; no call"
      } else if (is.null(final)) "not summarized" else if (!length(chosen)) {
        if (identical(unit$by, "disagreements")) "no entries reported" else "no claim kept"
      } else NA_character_
      rows[[length(rows) + 1L]] <- data.frame(
        segment = unit$segment, by = unit$by,
        unit = if (is.na(target)) NA_character_ else target, level = level, text = text,
        n_claims = length(chosen), words = if (is.na(text)) 0L else .fg_word_count(text),
        budget = unname(budgets[[level]] %||% NA_character_), n_turns = as.integer(n_turns),
        speaker_id = id, note = note, stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

# One claim as prose at a length: its text, with its status when it is not
# "stated" at every length; at "brief" and "detailed" the ending of a
# disagreement; at "detailed" its quotes and a turn's act code.
.fg_render_claim <- function(cl, level, by) {
  text <- cl$text
  if (identical(level, "detailed") && identical(by, "turn") && !is.na(cl$act)) {
    text <- sprintf("[%s] %s", cl$act, text)
  }
  if (level %in% c("brief", "detailed") && !is.null(cl$ending) && !is.na(cl$ending$how)) {
    ending <- switch(cl$ending$how,
      concession = sprintf("ended with a concession at #%d", cl$ending$message_id),
      moved_on = sprintf("ended when the moderator moved on at #%d", cl$ending$message_id),
      unresolved = "unresolved",
      NULL)
    if (!is.null(ending)) {
      text <- sprintf("%s (%s)", sub("[.]$", "", text), ending)
      if (!grepl("[.!?]$", text)) text <- paste0(text, ".")
    }
  }
  if (!identical(cl$status, "stated")) {
    text <- sprintf("%s [%s]", text, gsub("_", " ", cl$status, fixed = TRUE))
  }
  if (identical(level, "detailed")) {
    for (q in cl$quotes) {
      if (is.na(q$text)) next
      where <- if (!is.na(q$message_id)) sprintf("#%d", q$message_id) else q$probe
      text <- sprintf("%s \"%s\" (%s, %s).", text, q$text, q$speaker, where)
    }
  }
  text
}

#' Print a Focus Group Summary
#'
#' Prints summaries at the shortest requested length, along with the unit,
#' lengths, model, and numbers of calls, claims, and quotes.
#' @param x A `focus_group_summary`.
#' @param n Maximum number of summaries to print.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @keywords internal
#' @export
print.focus_group_summary <- function(x, n = 12L, ...) {
  m <- x$metadata
  cat("<focus_group_summary>\n")
  cat("By: ", m$by, " | Lengths: ", paste(m$compression, collapse = ", "), "\n", sep = "")
  cat("Model: ", m$provider, "/", m$model, " | Calls: ", nrow(x$calls),
      " | Structured output: ", m$structured_output$mode, "\n", sep = "")
  cat("Claims kept: ", nrow(x$claims),
      if (nrow(x$rejected)) paste0(" | Dropped: ", nrow(x$rejected)),
      " | Quotes: ", nrow(x$quotes), "\n", sep = "")
  if (!isTRUE(m$complete)) {
    cat("Incomplete: stopped at ", m$failure$unit %||% "a unit", "\n", sep = "")
  }
  level <- m$compression[1]
  rows <- x$summaries[x$summaries$level == level, , drop = FALSE]
  width <- max(40L, getOption("width", 80L) - 4L)
  for (i in seq_len(min(nrow(rows), n))) {
    r <- rows[i, ]
    where <- if (identical(r$segment, "session")) "" else paste0("[", r$segment, "] ")
    what <- if (is.na(r$unit)) r$by else r$unit
    body <- if (is.na(r$text)) paste0("(", r$note %|NA|% "no text", ")") else r$text
    cat(paste(strwrap(paste0(where, what, ": ", body), width = width, exdent = 4L),
              collapse = "\n"), "\n", sep = "")
  }
  if (nrow(rows) > n) {
    cat("... and ", nrow(rows) - n, " more; see `$summaries`.\n", sep = "")
  }
  invisible(x)
}

#' Tables of a Focus Group Summary
#'
#' @param x A `focus_group_summary`.
#' @param row.names,optional Unused; for compatibility with the generic.
#' @param ... Unused.
#' @param component The table to return: `"summaries"` (the default),
#'   `"claims"`, `"quotes"`, `"checks"`, `"rejected"`, `"calls"`, or
#'   `"turns"`.
#' @return A data frame.
#' @keywords internal
#' @export
as.data.frame.focus_group_summary <- function(x, row.names = NULL, optional = FALSE, ...,
                                              component = c("summaries", "claims", "quotes",
                                                            "checks", "rejected", "calls",
                                                            "turns")) {
  component <- match.arg(component)
  x[[component]]
}
