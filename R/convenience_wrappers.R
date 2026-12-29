#' 
NULL

# Fill the bank for a numeric phase. The last closing line ends the session.
.fg_extend_script_bank <- function(templates, n, phase, topic) {
  if (!n) return(character())
  prefix <- paste0("phase_", tolower(phase), "_")
  bank <- templates[startsWith(names(templates), prefix)]
  last <- NULL
  extra <- templates$extra_question
  if (phase == "Closing") {
    last <- bank[[length(bank)]]
    bank <- bank[-length(bank)]
    n <- n - 1L
    extra <- templates$extra_closing
  } else if (phase == "Opening") {
    extra <- templates$extra_opening
  }
  lines <- c(utils::head(bank, n), rep(list(extra), max(n - length(bank), 0L)), last)
  vapply(seq_along(lines), function(i) {
    replace_placeholders(lines[[i]], list(topic = topic, phase = tolower(phase), index = i))
  }, character(1))
}

# Validate a guide's phase names, order, and values, and return the number of
# moderator turns each phase asks for. The counts let run_focus_group() check
# the model-output estimate before a large numeric count is expanded into a
# script.
.fg_guide_counts <- function(guide) {
  if (!(is.atomic(guide) || is.list(guide)) ||
      is.data.frame(guide)) {
    stop("`guide` must be a named numeric vector or named list.",
         call. = FALSE)
  }
  phase_names <- names(guide)
  if (is.null(phase_names) || anyNA(phase_names) || any(!nzchar(phase_names))) {
    stop("`guide` must have non-empty phase names.", call. = FALSE)
  }

  supported <- c("Opening", "Icebreaker", "Engagement", "Exploration", "Closing")
  matched <- match(tolower(phase_names), tolower(supported))
  if (anyNA(matched)) {
    stop("Unknown phase name(s): ", paste(phase_names[is.na(matched)], collapse = ", "),
         ". Supported phases are ", paste(supported, collapse = ", "), ".",
         call. = FALSE)
  }
  canonical <- supported[matched]
  if (anyDuplicated(canonical)) {
    stop("Each phase may appear only once in `guide`.", call. = FALSE)
  }
  if (is.unsorted(matched)) {
    stop("Phases in `guide` must follow the order Opening, Icebreaker, Engagement, Exploration, Closing.",
         call. = FALSE)
  }

  counts <- vapply(seq_along(guide), function(i) {
    value <- guide[[i]]
    phase <- canonical[[i]]
    if (is.character(value)) {
      if (anyNA(value) || any(!nzchar(trimws(value)))) {
        stop("Character scripts for phase '", phase,
             "' must be non-missing and non-empty.", call. = FALSE)
      }
      return(as.double(length(value)))
    }
    if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
        !is.finite(value) || value < 0 || value != floor(value)) {
      shown <- if (is.atomic(value) && length(value) == 1L) {
        format(value)
      } else {
        paste0("a ", class(value)[1], " of length ", length(value))
      }
      stop("The numeric count for phase '", phase,
           "' must be one non-negative whole number, not ", shown, ".",
           call. = FALSE)
    }
    as.double(value)
  }, numeric(1))
  stats::setNames(counts, canonical)
}

# Convert numeric phase counts or user-supplied phase scripts to the structure
# consumed by FocusGroup. Numeric values select distinct defaults; character
# vectors supply the exact ordered moderator questions or instructions.
.fg_build_question_script <- function(guide, topic, templates = get_default_prompt_templates()) {
  if (is.null(guide)) return(list())
  counts <- .fg_guide_counts(guide)
  canonical <- names(counts)
  if (any(counts > .Machine$integer.max)) {
    phase <- canonical[which(counts > .Machine$integer.max)[1]]
    stop("The numeric count for phase '", phase,
         "' exceeds the largest supported count (", .Machine$integer.max, ").",
         call. = FALSE)
  }

  phase_codes <- c(
    Opening = "opening",
    Icebreaker = "icebreaker_question",
    Engagement = "engagement_question",
    Exploration = "exploration_question",
    Closing = "closing"
  )
  out <- list()

  for (i in seq_along(guide)) {
    value <- guide[[i]]
    phase <- canonical[[i]]
    scripts <- if (is.character(value)) {
      unname(value)
    } else {
      .fg_extend_script_bank(templates, as.integer(value), phase, topic)
    }
    if (length(scripts)) {
      out <- c(out, lapply(scripts, function(script) {
        list(phase = unname(phase_codes[[phase]]), text = script)
      }))
    }
  }

  if (!length(out)) {
    stop("`guide` must specify at least one moderator turn.",
         call. = FALSE)
  }
  out
}

#' Run a Focus Group Simulation
#'
#' Use a simulated group to pilot a guide or compare how a model responds
#' to different wording. The replies cannot tell you what the survey
#' respondents would say or how common a view is in a population. Compare
#' conditions across groups. Each participant can respond to earlier messages
#' from the same group.
#'
#' Choose [run_focus_group_arms()] to compare continuations of the same
#' discussion. Use `LLMRagent::focus_group()` for a discussion among
#' existing LLMRagent agents. Use this function for a phased guide and
#' a record of how each speaker was chosen.
#'
#' @param topic Character. Focus group topic.
#' @param config An `LLMR::llm_config` for group tasks and agents without
#'   their own configuration. A prepared roster supplies the moderator's
#'   configuration if you omit this argument.
#' @param agents A named roster from [create_agents()], [create_agents_from_data()]
#'   or [create_agents_from_survey()], with one moderator. The session uses
#'   copies and keeps each model. A supplied `.runner` applies to all copies.
#'   Omit `demographics` and `survey_responses` with a roster.
#' @param prompt_templates The default assumes that participants tend to
#'   agree too readily. It encourages dissent and asks speakers who agree
#'   to add a point. This can increase disagreement. Use `"plain"` to let
#'   the persona and question guide the reply without cues about style
#'   or agreement. Both sets ask for two to five sentences. Supply a named
#'   list to replace entries in [get_default_prompt_templates()].
#' @param context_limit The estimated number of tokens of conversation history
#'   to keep. The estimate counts four characters per token and runs low for
#'   non-Latin scripts. The latest message always stays in the history.
#' @param n_participants Number of participants, excluding the moderator.
#'   A prepared roster determines this count.
#' @param guide Supply phase counts in a named numeric vector or use a
#'   named list to mix counts with lines of text. Use each phase at most
#'   once, in the order `Opening`, `Icebreaker`, `Engagement`,
#'   `Exploration`, `Closing`. Only the middle three phases invite
#'   participant replies. A count selects lines for that phase from the
#'   `phase_` entries in [get_default_prompt_templates()]. The `extra_`
#'   entries supply any additional lines. A character vector gives one line
#'   per moderator turn. The default counts are
#'   1, 1, 2, 3 and 1. Use `NULL` for an opening, a discussion of
#'   `topic` and a closing.
#' @param demographics Optional participant demographics, one row per
#'   participant. If you omit `agents`, `demographics` and `survey_responses`,
#'   the participants come from the 2024 American National Election Studies,
#'   a United States survey. The bundled 100 respondents were selected for
#'   diversity. Their demographics alone enter the default personas.
#'   This selection does not represent population proportions.
#' @param survey_responses Optional participant survey answers, one row per
#'   participant.
#' @param flow The default `"desire_based"` asks eligible participants
#'   to score their wish to speak. The highest score is selected, with random
#'   tie breaks. Use `"round_robin"` for a fixed rotation or
#'   `"probabilistic"` for a weighted draw. Neither needs scoring calls.
#' @param seed Optional whole number (a fraction such as 1.7 is an error)
#'   controlling sampling within the package, including the respondents drawn
#'   from the bundled records and turn-taking choices such as speaker draws in
#'   `"probabilistic"` and tie-breaks in `"desire_based"`. The random waits
#'   of a provider's retries do not draw from this stream. The caller's
#'   random-number state is restored when the function returns. The option
#'   `focusgroup.seed`, when set, takes precedence over `seed` for the
#'   draw from the bundled survey records. `seed` still governs speaker
#'   draws and tie breaks.
#' @param message_mode In `"roleflip"` mode participants see their own
#'   turns as assistant messages. In `"flat"` mode they see a labeled
#'   transcript in one user message.
#' @param verbose Logical. Print session progress.
#' @param max_participant_responses Optional integer maximum number of
#'   participant replies per discussion item. Replies to call-ons are extra.
#'   `NULL`, the default, uses the option `focusgroup.max_participant_responses`,
#'   which is 2 unless you set it.
#' @param max_calls Integer. Maximum estimated live model outputs allowed
#'   without confirmation; a finite whole number.
#' @param confirm Logical. Permit a live run whose estimate exceeds `max_calls`.
#' @param max_tokens_config Optional named list of token limits by call type,
#'   as for `FocusGroup$new()`: `utterance`, `moderator`, `desire`,
#'   `desire_retry`, `summary`, `interim_summary`, and `probe`. The model
#'   configuration takes precedence. FocusGroup adds no limit by default.
#'   An empty or cut-off reply gets one retry with a larger limit only
#'   when a limit was set. The retry leaves the configuration unchanged.
#' @param reasoning_effort Optional reasoning-effort setting passed to the
#'   provider: one string, such as `"low"`, for every call, or a named vector
#'   by call type (`"moderator"`, `"participant"`, `"desire"`, `"summary"`,
#'   `"probe"`). It overrides the `reasoning_effort` of `config` for those
#'   calls; `NULL` leaves `config` as it is. LLMR adapts the setting to the
#'   model. Check `attr(result$calls, "response")` for adjustments.
#' @param on_desire_failure Character. Under `"desire_based"`, what happens
#'   when a participant's desire score cannot be obtained.
#'   `"error"` stops the run. The error carries a partial result and
#'   a `focusgroup_desire_failure` parent. The default,
#'   `"random"`, applies the usual rule to participants with valid scores.
#'   If every score fails, it draws a speaker uniformly from the eligible
#'   participants. The session warns once and records failures in the
#'   selected message's `metadata$desire_scoring_failure`.
#' @param injections Optional [fg_injection()] or list of injections, each
#'   placed in the session at its point. To compare sessions that share
#'   everything before an injection, use [run_focus_group_arms()].
#' @param probes Optional [fg_probe()] or list of probes, private questions
#'   asked of each participant at stated points. The answers are returned in
#'   `probes` and never enter the discussion.
#' @param moderator_verbatim `FALSE` (the default) has the moderator's model
#'   render each guide item as a line of its own. `TRUE` delivers every guide
#'   item exactly as written, with no model call. A vector of item numbers
#'   delivers those items exactly as written. A verbatim message carries
#'   `metadata$verbatim = TRUE`. A count in `Opening` or `Closing` selects
#'   instructions for the moderator from [get_default_prompt_templates()].
#'   Supply the moderator's exact words as guide text for verbatim delivery.
#' @param call_on_silent Where the moderator calls on participants who
#'   have not spoken since the previous call-on point, as described in Details.
#'   Choose any of `"opening"`, `"midpoint"`, and `"end"` (the default is all
#'   three), guide item numbers, or `"none"` (or `FALSE`) for no call-ons.
#' @param call_on_text The call-on line. It must contain `{participant}`,
#'   which is replaced by the participant's handle; `NULL` uses
#'   "\{participant\}, I'd like to hear from you as well. What are your
#'   thoughts?".
#' @param handles The labels under which the agents see each other: `NULL`
#'   (the default) for `"P1"`, `"P2"`, ... and `"Moderator"`, `"ids"` for the
#'   agent IDs, or a character vector of handles named by agent ID, as for
#'   `FocusGroup$new()`.
#' @param final_summary Logical. `TRUE` (the default) ends the session with a
#'   model-written summary; `FALSE` skips the final call and leaves
#'   `summary` empty. Long discussions can still need interim summaries.
#' @param .runner Optional function used instead of live model calls. It
#'   receives a data frame with `config` and `messages` list-columns and returns
#'   those rows with at least `response_text`. Token columns such as
#'   `sent_tokens`, `rec_tokens`, and `total_tokens` are optional; when they are
#'   absent, usage is unknown.
#'
#' @details
#' At the end of each call-on item's discussion, the moderator calls on every
#' participant who has not spoken since the previous call-on point, or since
#' the start for the first, in roster order. `"opening"` is the first guide
#' item participants answer, `"midpoint"` the middle one, and `"end"` the
#' last. Points that fall on the same item count once. Item numbers count
#' every guide item, as [fg_after_item()] does. Each call-on line is delivered
#' as written, with no model call, and carries `metadata$call_on`. The
#' participant then answers with a cue in the turn instruction and no desire
#' score, and the reply carries `metadata$called_on = TRUE`. With the default
#' guide the points are items 2, 4, and 7, so every participant speaks during
#' the icebreaker. Krueger (2002) describes the opening question of a focus
#' group as a round robin.
#'
#' The agents see each other's handles. The transcript keeps both IDs
#' and handles. With the default roster the participants keep their IDs
#' and the moderator appears as `"Moderator"`. If the moderator's last
#' question opens or closes with one participant's handle ("P3, do you
#' agree?", "P3: what do you think?", "Could you say more, P3?"), or is a
#' short follow-up naming one ("And P3?", "What about P3?"), and is not also
#' put to the group, that participant takes the next turn without a desire
#' score. The turn instruction says the question was put to that participant,
#' and the reply carries `metadata$addressed = TRUE`.
#'
#' The function removes a label a speaker writes for itself at the start of
#' its reply (`**MOD:**`, `P3:`), and the message carries
#' `metadata$self_label_removed = TRUE`. It also removes a short opening
#' self-introduction ("As a teacher, ", "As a retired nurse, "), and the
#' message carries `metadata$preamble_removed = TRUE`. It keeps a longer
#' opening clause or one that belongs to the statement
#' ("As a teacher I grade papers at night, ...", "As a result, ...",
#' "As an alternative, ..."). In both cases the reply as returned stays in
#' `calls`.
#'
#' The estimate counts one output for each model-written moderator turn, each
#' participant response a question round allows, each participant at each
#' call-on point, and each probe answer (two when the probe has a `scale`, for
#' a possible re-ask). It also counts the final summary when enabled. Under
#' `"desire_based"` it adds one desire score per participant before each
#' response the flow chooses. With the default guide, six participants, and
#' the default flow, two responses per question give an estimate of 112
#' outputs (94 without call-ons) and three give 154. A session can make
#' fewer calls, since the desire-based flow does not score the previous
#' speaker, an addressed turn needs no scores, and a call-on point calls on
#' only the participants who have been silent. The estimate reserves an
#' interim summary whenever the ten-round interval allows one. A short
#' history may need none. The estimate excludes retries for empty or
#' cut-off replies. Each such reply can add one call if you set a cap.
#' `max_calls` applies to the estimate for live runs only. With `.runner`,
#' the session runs regardless of the estimate.
#'
#' If a model call fails partway through the session (a provider error that
#' persists after retries, an error from `.runner`, an incomplete reply
#' after any permitted retry, or a failed interim summary), the function
#' raises an error of class `focusgroup_incomplete_session`. Its `partial`
#' field holds the `focus_group_result` built from the completed turns, with
#' `metadata$complete` set to `FALSE`. The error's `phase` field names the
#' script phase that was running, such as `"engagement_question"`, or
#' `"interim_summary"`, and its `parent` field holds the original error.
#' Errors raised before the session starts, such as an invalid argument or
#' the `max_calls` check, carry no partial result. If the final summary fails,
#' the function warns and returns the complete transcript with an `NA` summary.
#'
#' Unreported provider token usage is unknown. A call's total is its reported
#' total, or the sum of its sent and received counts when both are known.
#' The `usage` component adds the reported counts of every call FocusGroup
#' makes, including retries of incomplete replies, desire scores, and interim
#' summaries. Its `unknown` element counts the calls whose usage was
#' incomplete. When `unknown` is positive, the subtotals are lower bounds.
#' When it is `NA`, as after a call that raised an error, the number of such
#' calls cannot be determined. Retries made inside `LLMR::call_llm_robust()`
#' are not visible here and are not counted. A reported count that is not a
#' nonnegative whole number is treated as unknown, with a warning.
#'
#' In the transcript, a message's token count is `NA` unless every call behind
#' the message reported it. The message's `metadata` element `usage_unknown`
#' gives the number of those calls whose usage was incomplete.
#'
#' To keep every model call with its full reply, call
#' `LLMR::llm_log_enable("session.jsonl")` before the session.
#' [LLMR::llm_log_read()] opens the file as a data frame. With
#' `reuse = TRUE`, a session run again with the same arguments and seed
#' takes the replies it finds in the file and sends only the rest.
#'
#' @return A `focus_group_result`, a list with these components:
#' \describe{
#'   \item{focus_group}{The `FocusGroup` object that ran the session. It keeps
#'     the model configuration, so model analyses can be run on it later.}
#'   \item{transcript}{A data frame with one row per logged message, starting
#'     with the `"System"` message that lists the roster. Its columns are
#'     `message_id`, `round`, `item` (the guide item the message belongs
#'     to, 0 for the roster row), `speaker_id` (the agent ID), `handle` (the
#'     label the agents saw), `is_moderator`, `text`, `phase`,
#'     `response_id`, `finish_reason`, `sent_tokens`, `rec_tokens`,
#'     `total_tokens`, `duration_s`, `provider`, `model`, `timestamp` (in UTC),
#'     and the list-column `metadata`. The metadata includes markers for
#'     delivered lines (`verbatim`), injected messages (`injected`, `injection`),
#'     call-on lines (`call_on`, a list of `point`, `participant`, and
#'     `handle`), the replies to them (`called_on`), replies to a moderator
#'     line that addressed the speaker (`addressed`), replies whose
#'     self-label was removed (`self_label_removed`), replies whose
#'     opening self-introduction was removed (`preamble_removed`), and
#'     injected participant turns (`as_turn`; see [fg_injection()]).}
#'   \item{summary}{The final summary. It is `NA` when the final summary call
#'     failed, and `character(0)` in a partial result that stopped before it
#'     or in a session run with `final_summary = FALSE`.}
#'   \item{participants}{A data frame with one row per agent: `id`, `handle`,
#'     `role`, `is_moderator`, `persona`, `communication_style` (the agent's
#'     style instruction), `demographics`, `survey_responses`,
#'     `provider`, and `model`. When the participants were drawn from the
#'     bundled ANES records, the rows drawn are recorded in
#'     `attr(result$focus_group$agents, "source_rows")`.}
#'   \item{usage}{A list of the token subtotals `sent`, `rec`, and `total`,
#'     and the count `unknown` described in Details. It records the session as
#'     run; model analyses run later add to the counters of `focus_group` but
#'     not to this list.}
#'   \item{metadata}{A list with `topic`, `purpose`, `flow`, `message_mode`,
#'     `n_participants`, `estimated_calls`, `provider`, `model`, `complete`
#'     (`TRUE` for a finished session, `FALSE` for a partial one), and
#'     `failure` (`NULL`, or a list with the `phase` and `message` of the
#'     error that stopped the session); then the conditions of the run:
#'     `max_participant_responses`, `seed` (`NA` when none was given),
#'     `on_desire_failure`, `reasoning_effort`, `max_tokens` (the limit
#'     supplied in `max_tokens_config` for each type, otherwise `NA`),
#'     `call_settings` (a data frame giving, for each call type and agent, the
#'     provider, model, and model parameters the calls start from),
#'     `prompt_templates`, `standing_rules` (the system-message rules for
#'     participants and the moderator), `disclosure`, `versions` (of
#'     FocusGroup, LLMR, and R), `started`, and `branch` (`NULL`, or for a
#'     session run by [run_focus_group_arms()] its arm and branch point),
#'     `handles` (a data frame of `agent_id` and `handle`), `call_on_silent`
#'     (a list of the `points` and the guide `items` they fall on, both empty
#'     when call-ons are off), `call_on_text`, `final_summary`, `guide` (the
#'     guide items as the session ran them, each a list with `phase` and, when
#'     set, `text` and `verbatim`), and `flow_params` (the parameters of the
#'     turn-taking rule: `initial_propensities` and `recovery_increment` for
#'     `"probabilistic"`, `min_desire_threshold` and `on_desire_failure`
#'     for `"desire_based"`, none otherwise). `template_set` names the set
#'     ("custom" for a list), `rendering_report` records the persona fields
#'     when available, `persona_sources` distinguishes supplied descriptions
#'     from rendered persona fields, `context_limit` gives the history limit,
#'     and `checks` lists language checks that did not apply. It holds no
#'     configuration object.}
#'   \item{calls}{A data frame with one row per model call the session
#'     made, in order, including retries and failed calls: `call_id`,
#'     `call_type` (`"moderator"`, `"participant"`, `"desire"`, `"summary"`,
#'     `"interim_summary"`, or `"probe"`), `agent_id`, `attempt` (2 for a
#'     retry), `round`, `phase`, `message_id` (the message the call produced,
#'     if any), `provider`, `model`, the list-columns `settings` (the model
#'     parameters declared) and `messages` (the messages sent), `raw_text` (the
#'     reply before any cleaning), `thinking` (reasoning the provider returned
#'     separately), `cleaned_text`, `score` (for desire calls), `finish_reason`,
#'     `response_id`, `sent_tokens`, `rec_tokens`, `total_tokens`,
#'     `reasoning_tokens`, `duration_s`, `error` (the error a failed call
#'     raised), `timestamp`, and `arm` (the arm of a session continued by
#'     [run_focus_group_arms()], otherwise `NA`). Only scalar sampling and
#'     length parameters enter `settings`. The `response` attribute of
#'     `calls` holds a list named by call ID. Each entry gives
#'     the served model (`model_version`),
#'     the table of `adjustments` and whether LLMR read the reply from a
#'     log (`reused`). Missing details are `NA`. A table with zero rows
#'     means LLMR sent the request as declared.}
#'   \item{routing}{A data frame with one row per speaker selection: `pick`,
#'     the selection number, then `round`, `phase`, and `turn` (the
#'     participant turn it chose for),
#'     `flow`, `rule` (such as `"rotation"`, `"propensity_draw"`,
#'     `"highest_score"`, `"threshold_lowered"`, `"highest_below_threshold"`,
#'     `"uniform_after_failure"`, or, for turns the flow did not choose,
#'     `"called_on"`, `"addressed"`, and `"injected"`), `selected_id`,
#'     `message_id`,
#'     `trigger_message_id` (for `"called_on"` and `"addressed"`, the
#'     moderator line that gave the turn; otherwise `NA`),
#'     `threshold`, `tie_break` (`"none"`, `"random"`, or `"draw"`),
#'     `scoring_mode`, and the list-columns `candidates`, `excluded` (named
#'     by participant, giving the reason, such as `"previous_speaker"` or
#'     `"score_failed"`), `scores` (the participants' ratings of how much
#'     they want to speak, or selection probabilities for `"probabilistic"`),
#'     and `tied`, followed by `arm`.}
#'   \item{probes}{A data frame with one row per probe answer: `probe` (its
#'     label), `point`, `agent_id`, `question`, `answer` (the final answer,
#'     or `NA` when none came), `value` (the number read from the answer for
#'     a probe with a `scale`, otherwise `NA`; see [fg_probe()]), `raw_text`,
#'     `finish_reason`, `attempts` (the calls made for the answer, retries
#'     and the re-ask included), `call_id` (the row in `calls` of the call
#'     that gave the answer), `round`, `phase`, `turn` (the next participant
#'     turn), `after_message_id` (the last message before it), and `arm`.}
#'   \item{injections}{A data frame with one row per injection: `label`,
#'     `arm`, `point`, `delivered` (`FALSE` for one whose point the session
#'     never reached, which is also reported with a warning), `message_id`,
#'     `speaker_id`, `from`, `visibility`, `text`, `cut_after_message_id`
#'     (the message it follows), `round`, `phase`, `turn`, `as_turn`
#'     (`TRUE` for a participant's injected turn), and `replaced` (for such
#'     a turn, the turn it replaced: `"flow"`, `"addressed"`, or
#'     `"called_on"`; `"none"` for a line from someone other than the
#'     participant called on, who still answers next).}
#' }
#' Results saved by FocusGroup 0.5.2 and earlier lack `usage$unknown`,
#' `metadata$complete`, and `metadata$failure`; results saved by 0.5.3 and
#' earlier lack `calls`, `routing`, `probes`, `injections`, and the metadata
#' that follows `failure`; results saved by 0.5.4 and earlier lack the
#' `item` and `handle` columns, `trigger_message_id`, and the metadata that
#' follows `branch`; results saved by 0.5.5 and earlier lack the `value`
#' and `attempts` columns of `probes`, `communication_style` in
#' `participants`, `as_turn` and `replaced` in `injections`, and
#' `metadata$guide` and `metadata$flow_params`.
#'
#' [saveRDS()] saves the whole result. Its `focus_group` holds the model
#' configuration, which may contain a literal API key or a private endpoint.
#' It also holds the runner. [format.focus_group_result()] omits the model
#' configurations and runners from the JSON lines that
#' [focus_group_from_transcript()] reads back.
#'
#' @references Krueger, R. A. (2002). *Designing and Conducting Focus Group
#'   Interviews*. University of Minnesota.
#'
#' @examples
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b",
#'                         api_key = LLMR::llm_api_key_env("GROQ_API_KEY"))
#' guide <- list(
#'   Exploration = "Which funding priority deserves attention first?"
#' )
#' agents <- create_agents(2, cfg)
#' scripted <- function(experiments, ...) {
#'   experiments$response_text <- "Evening opening hours matter most to me."
#'   experiments$finish_reason <- "stop"
#'   experiments
#' }
#' result <- run_focus_group(
#'   topic = "Library funding priorities",
#'   agents = agents, guide = guide, moderator_verbatim = TRUE,
#'   prompt_templates = "plain", final_summary = FALSE,
#'   flow = "round_robin",
#'   verbose = FALSE,
#'   .runner = scripted
#' )
#' result$transcript[, c("speaker_id", "phase", "text")]
#'
#' # The scripted runner reports no token counts, so usage is unknown.
#' result$usage
#'
#' # Catch the partial result if a turn fails.
#' failing <- local({
#'   calls <- 0
#'   function(experiments, ...) {
#'     calls <<- calls + 1
#'     if (calls == 3) stop("The provider is unavailable.")
#'     scripted(experiments)
#'   }
#' })
#' partial <- tryCatch(
#'   run_focus_group("Library funding priorities", cfg, n_participants = 2,
#'                   guide = guide, flow = "round_robin", verbose = FALSE,
#'                   final_summary = FALSE,
#'                   .runner = failing),
#'   focusgroup_incomplete_session = function(e) e$partial
#' )
#' partial$metadata[c("complete", "failure")]
#' @export
run_focus_group <- function(topic, config, n_participants = 6,
                            guide = c(Opening = 1, Icebreaker = 1,
                                      Engagement = 2, Exploration = 3,
                                      Closing = 1),
                            demographics = NULL, survey_responses = NULL,
                            flow = "desire_based", seed = NULL,
                            message_mode = c("roleflip", "flat"), verbose = TRUE,
                            max_participant_responses = NULL, max_calls = 120L,
                            confirm = FALSE, max_tokens_config = NULL,
                            reasoning_effort = NULL,
                            on_desire_failure = c("random", "error"),
                            injections = NULL, probes = NULL,
                            moderator_verbatim = FALSE,
                            call_on_silent = c("opening", "midpoint", "end"),
                            call_on_text = NULL, handles = NULL,
                            final_summary = TRUE, .runner = NULL,
                            agents = NULL, prompt_templates = "default",
                            context_limit = 64000L) {
  message_mode <- match.arg(message_mode)
  on_desire_failure <- match.arg(on_desire_failure)
  injections <- .fg_injection_list(injections)
  setup <- .fg_session_setup(
    topic = topic, config = config, n_participants = n_participants,
    guide = guide, demographics = demographics,
    survey_responses = survey_responses, flow = flow, seed = seed,
    message_mode = message_mode, verbose = verbose,
    max_participant_responses = max_participant_responses,
    max_calls = max_calls, confirm = confirm,
    max_tokens_config = max_tokens_config, reasoning_effort = reasoning_effort,
    on_desire_failure = on_desire_failure, probes = probes,
    moderator_verbatim = moderator_verbatim, call_on_silent = call_on_silent,
    call_on_text = call_on_text, handles = handles,
    final_summary = final_summary, n_arms = 1L, .runner = .runner,
    seed_env = environment(), agents = agents, prompt_templates = prompt_templates,
    context_limit = context_limit, injected = length(injections) > 0L)

  if (inherits(.runner, "fg_turn_runner")) {
    setup$final_summary <- final_summary
    return(.fg_turn_run(setup))
  }
  result <- .fg_execute_session(setup$fg, flow, message_mode,
                                setup$n_participants, setup$estimated_calls,
                                verbose, run_meta = setup$run_meta,
                                injections = injections, probes = setup$probes,
                                final_summary = final_summary)

  if (verbose) cat("Simulation complete.\n")
  result
}

# Validate the arguments of a run, build its agents, flow, and FocusGroup,
# and check the estimate. The seed, when given, is set in `seed_env`, the
# calling function's frame, so that it governs the whole run and the
# caller's random-number state is restored when that function returns.
.fg_session_setup <- function(topic, config, n_participants, guide,
                              demographics, survey_responses, flow, seed,
                              message_mode, verbose, max_participant_responses,
                              max_calls, confirm, max_tokens_config,
                              reasoning_effort, on_desire_failure, probes,
                              moderator_verbatim, call_on_silent,
                              call_on_text, handles, final_summary, n_arms,
                              .runner, seed_env, agents, prompt_templates,
                              context_limit, n_groups = 1L, branch = NULL, injected = FALSE) {
  templates <- .fg_templates(prompt_templates)
  if (!is.null(agents)) {
    if (!is.null(demographics) || !is.null(survey_responses)) {
      stop("Supply `agents` or participant data separately.", call. = FALSE)
    }
    if (!is.list(agents) || length(agents) < 2L || is.null(names(agents)) ||
        anyDuplicated(names(agents)) || !all(vapply(agents, inherits, logical(1), "FGAgent")) ||
        !identical(names(agents), vapply(agents, function(a) a$id, "", USE.NAMES = FALSE))) {
      stop("`agents` must be a roster of FGAgent objects named by distinct IDs.", call. = FALSE)
    }
    mods <- which(vapply(agents, function(a) isTRUE(a$is_moderator), logical(1)))
    if (length(mods) != 1L) stop("`agents` must have exactly one moderator.", call. = FALSE)
    n_participants <- length(agents) - 1L
    if (missing(config) || is.null(config)) config <- agents[[mods]]$config
    for (agent in agents) .fg_validate_config(agent$config %||% config)
  }
  .fg_validate_config(config)
  .fg_check_seed(seed)
  reasoning_effort <- .fg_validate_reasoning_effort(reasoning_effort)
  probes <- .fg_probe_list(probes)
  .fg_check_flag(final_summary, "final_summary")
  call_on_text <- .fg_check_call_on_text(call_on_text %||% templates$call_on_text)
  if (!is.null(max_tokens_config) && !is.list(max_tokens_config)) {
    stop("`max_tokens_config` must be `NULL` or a named list.", call. = FALSE)
  }

  if (!is.character(topic) || length(topic) != 1L || is.na(topic) ||
      !nzchar(trimws(topic))) {
    stop("`topic` must be a non-empty character string.", call. = FALSE)
  }
  if (!is.numeric(n_participants) || length(n_participants) != 1L ||
      is.na(n_participants) || !is.finite(n_participants) ||
      n_participants > .Machine$integer.max || n_participants < 1 ||
      n_participants != floor(n_participants)) {
    stop("`n_participants` must be one positive integer.", call. = FALSE)
  }
  n_participants <- as.integer(n_participants)
  flow_types <- c("round_robin", "probabilistic", "desire_based")
  if (!is.character(flow) || length(flow) != 1L || !flow %in% flow_types) {
    stop("`flow` must be one of: ", paste(flow_types, collapse = ", "), ".",
         call. = FALSE)
  }
  if (!is.numeric(max_calls) || length(max_calls) != 1L || is.na(max_calls) ||
      !is.finite(max_calls) || max_calls > .Machine$integer.max ||
      max_calls < 1 || max_calls != floor(max_calls)) {
    stop("`max_calls` must be one finite positive integer.", call. = FALSE)
  }
  if (!is.logical(confirm) || length(confirm) != 1L || is.na(confirm)) {
    stop("`confirm` must be `TRUE` or `FALSE`.", call. = FALSE)
  }
  if (!is.null(.runner) && !is.function(.runner)) {
    stop("`.runner` must be `NULL` or a function.", call. = FALSE)
  }

  response_limit <- max_participant_responses %||%
    getOption("focusgroup.max_participant_responses", 2L)
  if (!is.numeric(response_limit) || length(response_limit) != 1L ||
      is.na(response_limit) || !is.finite(response_limit) ||
      response_limit > .Machine$integer.max || response_limit < 1 ||
      response_limit != floor(response_limit)) {
    stop("`max_participant_responses` must be `NULL` or one positive integer.",
         call. = FALSE)
  }
  response_limit <- as.integer(response_limit)

  # Check the estimate from the phase counts first, so that an enormous
  # numeric count is refused before it is expanded into a script. Each
  # call-on point adds at most one reply per participant.
  if (!is.null(guide)) {
    counts <- .fg_guide_counts(guide)
    questions <- sum(counts[names(counts) %in% c("Icebreaker", "Engagement", "Exploration")])
    points_bound <- if (is.numeric(call_on_silent)) length(call_on_silent) else
      if (isFALSE(call_on_silent) || identical(call_on_silent, "none") ||
          is.null(call_on_silent)) 0 else length(.fg_call_on_names)
    .fg_validate_estimate(sum(counts) + questions * as.double(response_limit) *
      (if (identical(flow, "desire_based")) (1 + as.double(n_participants)) else 1) +
      points_bound * as.double(n_participants) + 1)
  }
  question_script <- .fg_build_question_script(guide, topic, templates)
  estimate_script <- question_script
  if (!length(estimate_script)) {
    estimate_script <- list(
      list(phase = "opening"),
      list(phase = "generic_discussion", text = topic),
      list(phase = "closing")
    )
  }
  verbatim <- .fg_verbatim_items(moderator_verbatim, length(estimate_script))
  if (length(verbatim)) {
    if (!length(question_script)) question_script <- estimate_script
    for (i in verbatim) question_script[[i]]$verbatim <- TRUE
  }
  phases <- vapply(estimate_script, `[[`, character(1), "phase")
  question_rounds <- sum(phases %in% .fg_response_phases)
  moderator_outputs <- length(estimate_script) - length(verbatim)
  participant_outputs <- as.double(question_rounds) * response_limit
  desire_outputs <- if (identical(flow, "desire_based")) {
    participant_outputs * n_participants
  } else {
    0L
  }
  # A probe with a scale may re-ask each answer once.
  probe_outputs <- sum(vapply(probes, function(p) {
    length(p$at) * as.double(length(p$participants %||% seq_len(n_participants))) *
      (if (is.null(p$scale)) 1 else 2)
  }, numeric(1)))
  # The moderator's call-on lines are delivered as written; the replies to
  # them need no desire score.
  call_on <- .fg_call_on_points(call_on_silent, phases)
  call_on_outputs <- length(call_on$items) * as.double(n_participants)
  summary_outputs <- if (isTRUE(final_summary)) 1 else 0
  per_session <- moderator_outputs + participant_outputs + desire_outputs +
    call_on_outputs + probe_outputs + summary_outputs
  shared <- 0
  done <- 0L
  if (!is.null(branch)) {
    # Count the shared moderator lines and completed discussions once.
    # Earlier call-ons can shift a turn cut to an earlier item.
    discussion <- which(phases %in% .fg_response_phases)
    items <- seq_along(phases)
    closing <- which(phases == "closing" & items > max(c(0, discussion)))
    k <- switch(branch$type,
      after_item = branch$value,
      before_closing = if (length(closing)) closing[1] - 1L else length(items),
      before_turn = {
        capacity <- cumsum((items %in% discussion) * as.double(response_limit) +
                           (items %in% call_on$items) * as.double(n_participants))
        sum(capacity < branch$value) + 1L
      })
    done <- if (branch$type == "before_closing") k else k - 1L
    turns <- sum(discussion <= done) * as.double(response_limit)
    shared <- sum(items <= k & !items %in% verbatim) +
      turns * (if (flow == "desire_based") 1 + n_participants else 1) +
      sum(call_on$items <= done) * as.double(n_participants)
    if (branch$type == "before_turn") {
      # The first turns of this item were also shared. A call-on has
      # no score, and all earlier call-on slots are already reserved.
      remaining <- max(0, branch$value - 1 - turns -
                          sum(call_on$items <= done) * as.double(n_participants))
      shared <- shared + remaining
      if (flow == "desire_based") shared <- shared + min(remaining, response_limit) * n_participants
    }
    for (probe in probes) {
      before <- vapply(probe$at, function(p) switch(p$type,
        start = TRUE, end = FALSE, before_closing = branch$type == "before_closing",
        after_item = p$value <= k,
        before_turn = p$value <= if (branch$type == "before_turn") branch$value else turns),
        logical(1))
      shared <- shared + sum(before) * as.double(length(probe$participants %||% seq_len(n_participants))) *
        (if (is.null(probe$scale)) 1 else 2)
    }
  }
  # The latest message always fits. Without an injection or participant
  # turn, the first guide line has no earlier discussion to summarize.
  first_injection <- !is.null(branch) && (
    (branch$type == "after_item" && branch$value == 1L) ||
    (branch$type == "before_closing" && phases[1] == "closing"))
  first <- if (injected || first_injection || phases[1] %in% .fg_response_phases) 1L else 2L
  if (identical(branch$type, "before_closing") && !length(closing)) done <- length(phases) + 1L
  interim <- .fg_interim_reserve(phases, first, done, n_arms)
  estimated_calls <- .fg_validate_estimate(
    (per_session * as.double(n_arms) - shared * (n_arms - 1) + interim) * n_groups)
  live <- is.null(.runner) && (is.null(agents) ||
    any(vapply(agents, function(a) is.null(a$.runner), logical(1))))
  if (live && estimated_calls > max_calls && !confirm) {
    stop(
      "Estimated model outputs (", estimated_calls, ") exceed `max_calls` (",
      as.integer(max_calls), "). Increase `max_calls` or set `confirm = TRUE` ",
      "after reviewing the guide and flow.", call. = FALSE
    )
  }

  if (!is.null(seed)) {
    # local_seed() alone does not put the caller's state back.
    withr::local_preserve_seed(.local_envir = seed_env)
    withr::local_seed(as.integer(seed), .local_envir = seed_env)
  }
  if (verbose) {
    cat("Setting up focus group simulation...\n")
    cat("Topic:", topic, "\n")
    cat("Participants:", n_participants, "\n")
    cat("Conversation flow:", flow, "\n")
    cat("Estimated model outputs:", estimated_calls, "\n")
  }

  if (is.null(agents)) {
    agents <- create_agents(n_participants, config, demographics, survey_responses,
                            .runner = .runner)
  }
  moderator_id <- names(agents)[vapply(
    agents, function(agent) isTRUE(agent$is_moderator), logical(1)
  )][1]
  if (is.na(moderator_id) || !nzchar(moderator_id)) {
    stop("No moderator found in the agent roster.", call. = FALSE)
  }

  purpose <- replace_placeholders(templates$purpose, list(topic = topic))
  fg <- FocusGroup$new(
    topic = topic,
    purpose = purpose,
    agents = agents,
    moderator_id = moderator_id,
    turn_taking_flow = create_conversation_flow(
      flow, agents, moderator_id,
      flow_params = list(on_desire_failure = on_desire_failure)),
    question_script = question_script, prompt_templates = prompt_templates,
    context_limit = context_limit, admin_config = config,
    max_tokens_config = max_tokens_config %||% list(),
    max_participant_responses = response_limit,
    reasoning_effort = reasoning_effort,
    handles = handles,
    call_on_silent = call_on_silent,
    call_on_text = call_on_text
  )

  for (agent in fg$agents) {
    agent$config <- agent$config %||% config
    if (!is.null(.runner)) agent$.runner <- .runner
    agent$history <- list()
    agent$tokens_sent_agent <- agent$tokens_received_agent <- 0
    agent$tokens_total_agent <- agent$usage_unknown_agent <- 0
  }
  list(fg = fg, flow = flow, message_mode = message_mode,
       n_participants = n_participants, estimated_calls = estimated_calls,
       turns = list(questions = question_rounds, call_ons = call_on_outputs,
                    utterances = length(estimate_script) + participant_outputs + 2 * call_on_outputs),
       probes = probes,
       run_meta = list(seed = seed, on_desire_failure = on_desire_failure))
}

# The guide items to deliver verbatim: none for FALSE, all for TRUE, or the
# item numbers given.
.fg_verbatim_items <- function(moderator_verbatim, n_items) {
  if (isFALSE(moderator_verbatim)) return(integer())
  if (isTRUE(moderator_verbatim)) return(seq_len(n_items))
  v <- moderator_verbatim
  if (!is.numeric(v) || !length(v) || anyNA(v) || any(!is.finite(v)) ||
      any(v != floor(v)) || any(v < 1) || any(v > n_items) || anyDuplicated(v)) {
    stop("`moderator_verbatim` must be TRUE, FALSE, or distinct guide item ",
         "numbers from 1 to ", n_items, ".", call. = FALSE)
  }
  sort(as.integer(v))
}

# The model-output estimate must be a whole number that fits in an integer.
.fg_validate_estimate <- function(value) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
      value < 0 || value != floor(value)) {
    stop("The model-output estimate is unavailable: ", format(value), ".",
         call. = FALSE)
  }
  if (value > .Machine$integer.max) {
    stop("The model-output estimate (", format(value, big.mark = ",", scientific = FALSE),
         ") exceeds the integer range; reduce the guide counts, ",
         "`n_participants`, or `max_participant_responses`.", call. = FALSE)
  }
  as.integer(value)
}

.fg_execute_session <- function(fg, flow, message_mode, n_participants,
                                estimated_calls, verbose = FALSE,
                                run_meta = list(), injections = NULL,
                                probes = NULL, final_summary = TRUE) {
  result <- function() .fg_focus_group_result(
    fg, flow, message_mode, n_participants, estimated_calls, run_meta)
  tryCatch(
    withr::with_options(list(focusgroup.message_mode = message_mode),
                       fg$run_simulation(verbose = verbose,
                                         injections = injections,
                                         probes = probes,
                                         final_summary = final_summary)),
    error = function(e) {
      # An error raised before the session began, such as an injection
      # point outside the guide, carries no partial result.
      if (!length(fg$conversation_log)) stop(e)
      phase <- attr(fg, "execution_phase") %||% "setup"
      attr(fg, "session_status") <- list(complete = FALSE,
        failure = list(phase = phase, message = conditionMessage(e)))
      rlang::abort(sprintf("The focus group stopped during phase '%s'.", phase),
                   class = "focusgroup_incomplete_session", partial = result(),
                   phase = phase, parent = e)
    })
  attr(fg, "session_status") <- list(complete = TRUE, failure = NULL)
  result()
}

.fg_validate_config <- function(config) {
  if (missing(config) || is.null(config) || !inherits(config, "llm_config")) {
    stop("`config` must be an explicit `llm_config` object.", call. = FALSE)
  }
  invisible(config)
}

.fg_transcript_data <- function(log) {
  out <- data.frame(
    message_id = integer(), round = integer(), item = integer(),
    speaker_id = character(), handle = character(),
    is_moderator = logical(), text = character(), phase = character(),
    response_id = character(), finish_reason = character(),
    sent_tokens = integer(), rec_tokens = integer(), total_tokens = integer(),
    duration_s = double(), provider = character(), model = character(),
    timestamp = as.POSIXct(character()), stringsAsFactors = FALSE
  )
  out$metadata <- I(list())
  if (!length(log)) return(out)

  scalar <- function(x, default) {
    value <- x %||% default
    if (!length(value) || is.na(value[[1]])) default else value[[1]]
  }
  token_column <- function(name) {
    values <- vapply(log, function(x) as.double(scalar(x[[name]], NA_real_)), numeric(1))
    if (all(is.na(values) | values <= .Machine$integer.max)) as.integer(values) else values
  }
  out <- data.frame(
    message_id = vapply(log, function(x) as.integer(scalar(x$message_id, NA_integer_)), integer(1)),
    round = vapply(log, function(x) as.integer(scalar(x$round, NA_integer_)), integer(1)),
    item = vapply(log, function(x) {
      as.integer(scalar(x$item, scalar(x$round, NA_integer_)))
    }, integer(1)),
    speaker_id = vapply(log, function(x) as.character(scalar(x$speaker_id, "")), character(1)),
    handle = vapply(log, function(x) {
      as.character(scalar(x$handle, scalar(x$speaker_id, "")))
    }, character(1)),
    is_moderator = vapply(log, function(x) isTRUE(x$is_moderator), logical(1)),
    text = vapply(log, function(x) as.character(scalar(x$text, "")), character(1)),
    phase = vapply(log, function(x) as.character(x$phase %||% "unknown"), character(1)),
    response_id = vapply(log, function(x) as.character(scalar(x$response_id, NA_character_)), character(1)),
    finish_reason = vapply(log, function(x) as.character(scalar(x$finish_reason, NA_character_)), character(1)),
    sent_tokens = token_column("sent_tokens"),
    rec_tokens = token_column("rec_tokens"),
    total_tokens = token_column("total_tokens"),
    duration_s = vapply(log, function(x) as.numeric(scalar(x$duration_s, NA_real_)), numeric(1)),
    provider = vapply(log, function(x) as.character(scalar(x$provider, NA_character_)), character(1)),
    model = vapply(log, function(x) as.character(scalar(x$model, NA_character_)), character(1)),
    timestamp = as.POSIXct(vapply(
      log, function(x) as.numeric(scalar(x$timestamp, as.POSIXct(NA))), numeric(1)
    ), origin = "1970-01-01", tz = "UTC"),
    stringsAsFactors = FALSE
  )
  out$metadata <- I(lapply(log, function(x) x$metadata %||% list()))
  out
}

.fg_participant_data <- function(agents) {
  out <- data.frame(
    id = vapply(agents, function(agent) agent$id, character(1)),
    handle = vapply(agents, .fg_agent_label, character(1)),
    role = vapply(agents, function(agent) agent$role %||%
                    if (isTRUE(agent$is_moderator)) "moderator" else "participant",
                  character(1)),
    is_moderator = vapply(agents, function(agent) isTRUE(agent$is_moderator), logical(1)),
    persona = vapply(agents, function(agent) agent$persona_description, character(1)),
    communication_style = vapply(agents, function(agent) {
      as.character(agent$communication_style_instruction %||% NA_character_)[1]
    }, character(1)),
    stringsAsFactors = FALSE
  )
  out$demographics <- I(lapply(agents, function(agent) agent$demographics %||% list()))
  out$survey_responses <- I(lapply(agents, function(agent) agent$survey_responses %||% list()))
  out$provider <- vapply(agents, function(agent)
    agent$config$provider %||% NA_character_, character(1))
  out$model <- vapply(agents, function(agent)
    agent$config$model %||% NA_character_, character(1))
  out[c("id", "handle", "role", "is_moderator", "persona", "communication_style",
        "demographics", "survey_responses", "provider", "model")]
}

.fg_focus_group_result <- function(focus_group, flow, message_mode,
                                   n_participants, estimated_calls,
                                   run_meta = list()) {
  transcript <- .fg_transcript_data(focus_group$conversation_log)
  participant_data <- .fg_participant_data(focus_group$agents)
  records <- focus_group$records %||% .fg_empty_records()
  sent <- focus_group$total_tokens_sent %||% NA_real_
  rec <- focus_group$total_tokens_received %||% NA_real_
  status <- attr(focus_group, "session_status")
  moderator_config <- focus_group$agents[[focus_group$moderator_id]]$config
  structure(
    list(
      focus_group = focus_group,
      transcript = transcript,
      summary = focus_group$final_summary %||% character(),
      participants = participant_data,
      usage = list(sent = sent, rec = rec,
                   total = focus_group$total_tokens %||% NA_real_,
                   unknown = focus_group$calls_usage_unknown %||% NA_real_),
      metadata = list(
        topic = focus_group$topic,
        purpose = focus_group$purpose,
        flow = flow,
        message_mode = message_mode,
        n_participants = as.integer(n_participants),
        estimated_calls = as.integer(estimated_calls),
        provider = moderator_config$provider %||% NA_character_,
        model = moderator_config$model %||% NA_character_,
        complete = status$complete %||% NA,
        failure = status$failure,
        max_participant_responses = as.integer(
          focus_group$max_participant_responses %||% NA_integer_),
        seed = if (is.null(run_meta$seed)) NA_integer_ else as.integer(run_meta$seed),
        on_desire_failure = run_meta$on_desire_failure %||% NA_character_,
        reasoning_effort = focus_group$reasoning_effort,
        max_tokens = .fg_token_limits(focus_group),
        call_settings = .fg_settings_data(focus_group),
        prompt_templates = focus_group$prompt_templates,
        standing_rules = records$info$standing_rules,
        disclosure = records$info$disclosure %||% NA_character_,
        versions = records$info$versions %||% .fg_versions(),
        started = records$info$started %||% as.POSIXct(NA),
        branch = run_meta$branch,
        handles = .fg_handles_data(focus_group),
        call_on_silent = list(
          points = as.character(focus_group$call_on_silent$points %||% character()),
          items = as.integer(focus_group$call_on_silent$items %||% integer())),
        call_on_text = focus_group$call_on_text %||% NA_character_,
        final_summary = !isFALSE(records$info$final_summary),
        guide = focus_group$question_script %||% list(),
        template_set = focus_group$template_set %||% NA_character_,
        rendering_report = attr(focus_group$agents, "rendering_report", exact = TRUE),
        persona_sources = lapply(focus_group$agents, function(a) a$persona_source),
        context_limit = focus_group$context_limit %||% NA_integer_,
        checks = records$info$checks,
        flow_params = .fg_flow_params(focus_group$turn_taking_flow)
      ),
      calls = .fg_calls_data(records$calls),
      routing = .fg_routing_data(records$routing),
      probes = .fg_probes_data(records$probes),
      injections = .fg_injections_data(records$injections)
    ),
    session_version = records$info[["session_version"]] %||% 2L,
    class = c("focus_group_result", "list")
  )
}

# The handle of every agent in roster order: the label the agents saw.
.fg_handles_data <- function(focus_group) {
  agents <- focus_group$agents
  data.frame(
    agent_id = vapply(agents, function(a) as.character(a$id), character(1), USE.NAMES = FALSE),
    handle = vapply(agents, .fg_agent_label, character(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE)
}

# Keep per-task limits separate from the limits of individual models.
.fg_token_limits <- function(focus_group) {
  stats::setNames(lapply(.fg_limit_names, function(key) {
    as.double(focus_group[[paste0("max_tokens_", key)]] %||% NA_real_)
  }), .fg_limit_names)
}

.fg_settings_data <- function(focus_group) {
  rows <- list()
  limits <- .fg_token_limits(focus_group)
  add <- function(type, id, config) {
    if (is.null(config)) return(invisible())
    key <- if (type == "participant") "utterance" else type
    config <- .fg_with_params(config, .fg_call_params(focus_group, type), limits[[key]])
    rows[[length(rows) + 1L]] <<- list(call_type = type, agent_id = id,
      provider = config$provider %||% NA_character_,
      model = config$model %||% NA_character_, settings = .fg_call_settings(config))
  }
  for (id in names(focus_group$agents)) {
    config <- focus_group$agents[[id]]$config
    if (identical(id, focus_group$moderator_id)) {
      add("moderator", id, config)
    } else {
      add("participant", id, config)
      add("desire", id, config)
      add("probe", id, config)
    }
  }
  add("summary", NA_character_, focus_group$admin_config)
  add("interim_summary", NA_character_, focus_group$admin_config)
  out <- data.frame(
    call_type = vapply(rows, `[[`, character(1), "call_type"),
    agent_id = vapply(rows, function(r) as.character(r$agent_id), character(1)),
    provider = vapply(rows, function(r) as.character(r$provider), character(1)),
    model = vapply(rows, function(r) as.character(r$model), character(1)),
    stringsAsFactors = FALSE)
  out$settings <- I(lapply(rows, `[[`, "settings"))
  out
}

# One column of a list of records: a scalar per record, with NA where a
# record lacks the field.
.fg_record_column <- function(records, name, type) {
  convert <- switch(type, character = as.character, integer = as.integer,
                    double = as.double, logical = as.logical)
  na <- convert(NA)
  vapply(records, function(x) {
    value <- x[[name]]
    if (is.null(value) || !length(value) || (is.atomic(value) && is.na(value[[1]]))) na
    else convert(value[[1]])
  }, na)
}

# The `calls` component of a result: one row per model call.
.fg_calls_data <- function(calls) {
  col <- function(name, type) .fg_record_column(calls, name, type)
  count <- function(name) {
    values <- col(name, "double")
    if (all(is.na(values) | values <= .Machine$integer.max)) as.integer(values) else values
  }
  out <- data.frame(
    call_id = col("call_id", "integer"), call_type = col("call_type", "character"),
    agent_id = col("agent_id", "character"), attempt = col("attempt", "integer"),
    round = col("round", "integer"), phase = col("phase", "character"),
    message_id = col("message_id", "integer"),
    provider = col("provider", "character"), model = col("model", "character"),
    stringsAsFactors = FALSE)
  out$settings <- I(lapply(calls, function(x) x$settings %||% list()))
  out$messages <- I(lapply(calls, function(x) x$messages %||% list()))
  out$raw_text <- col("raw_text", "character")
  out$thinking <- col("thinking", "character")
  out$cleaned_text <- col("cleaned_text", "character")
  out$score <- col("score", "double")
  out$finish_reason <- col("finish_reason", "character")
  out$response_id <- col("response_id", "character")
  out$sent_tokens <- count("sent_tokens")
  out$rec_tokens <- count("rec_tokens")
  out$total_tokens <- count("total_tokens")
  out$reasoning_tokens <- count("reasoning_tokens")
  out$duration_s <- col("duration_s", "double")
  out$error <- col("error", "character")
  out$timestamp <- as.POSIXct(col("timestamp", "double"), origin = "1970-01-01", tz = "UTC")
  out$arm <- col("arm", "character")
  replies <- lapply(calls, function(call) {
    details <- .fg_unknown_response
    keep <- intersect(names(details), names(call))
    details[keep] <- call[keep]
    details
  })
  attr(out, "response") <- stats::setNames(replies, out$call_id)
  out
}

.fg_unknown_response <- list(model_version = NA_character_,
                             adjustments = NA, reused = NA)

# Rows can change order without changing the call IDs.
.fg_responses <- function(calls) {
  replies <- attr(calls, "response", exact = TRUE)
  lapply(as.character(calls$call_id), function(id) replies[[id]] %||% .fg_unknown_response)
}

# The `probes` component of a result: one row per probe answer.
.fg_probes_data <- function(probes) {
  col <- function(name, type) .fg_record_column(probes, name, type)
  data.frame(
    probe = col("probe", "character"), point = col("point", "character"),
    agent_id = col("agent_id", "character"), question = col("question", "character"),
    answer = col("answer", "character"), value = col("value", "double"),
    raw_text = col("raw_text", "character"),
    finish_reason = col("finish_reason", "character"),
    attempts = col("attempts", "integer"),
    call_id = col("call_id", "integer"), round = col("round", "integer"),
    phase = col("phase", "character"), turn = col("turn", "integer"),
    after_message_id = col("after_message_id", "integer"),
    arm = col("arm", "character"), stringsAsFactors = FALSE)
}

# The `injections` component of a result: one row per planned injection.
.fg_injections_data <- function(injections) {
  col <- function(name, type) .fg_record_column(injections, name, type)
  data.frame(
    label = col("label", "character"), arm = col("arm", "character"),
    point = col("point", "character"), delivered = col("delivered", "logical"),
    message_id = col("message_id", "integer"),
    speaker_id = col("speaker_id", "character"), from = col("from", "character"),
    visibility = col("visibility", "character"), text = col("text", "character"),
    cut_after_message_id = col("cut_after_message_id", "integer"),
    round = col("round", "integer"), phase = col("phase", "character"),
    turn = col("turn", "integer"), as_turn = col("as_turn", "logical"),
    replaced = col("replaced", "character"), stringsAsFactors = FALSE)
}

# The parameters of a session's turn-taking flow, read from its fields: the
# base propensities and recovery increment of "probabilistic", the threshold
# and failure rule of "desire_based", none for "round_robin" or a custom flow.
.fg_flow_params <- function(flow) {
  private <- if (inherits(flow, "ConversationFlow")) flow$.__enclos_env__$private
  if (inherits(flow, "ProbabilisticFlow")) {
    return(list(initial_propensities = private$base_propensities,
                recovery_increment = private$recovery_increment))
  }
  if (inherits(flow, "DesireBasedFlow")) {
    return(list(min_desire_threshold = private$min_desire_threshold,
                on_desire_failure = private$on_desire_failure))
  }
  list()
}

# The `routing` component of a result: one row per speaker selection.
.fg_routing_data <- function(routing) {
  col <- function(name, type) .fg_record_column(routing, name, type)
  out <- data.frame(
    pick = col("pick", "integer"), round = col("round", "integer"),
    phase = col("phase", "character"), turn = col("turn", "integer"),
    flow = col("flow", "character"), rule = col("rule", "character"),
    selected_id = col("selected_id", "character"),
    message_id = col("message_id", "integer"),
    trigger_message_id = col("trigger_message_id", "integer"),
    threshold = col("threshold", "double"),
    tie_break = col("tie_break", "character"),
    scoring_mode = col("scoring_mode", "character"),
    stringsAsFactors = FALSE)
  out$candidates <- I(lapply(routing, function(x) x$candidates %||% character()))
  out$excluded <- I(lapply(routing, function(x) x$excluded %||% character()))
  out$scores <- I(lapply(routing, function(x) x$scores))
  out$tied <- I(lapply(routing, function(x) x$tied %||% character()))
  out$arm <- col("arm", "character")
  out
}

#' Print a focus group result
#'
#' Prints the topic, participant and message counts, and total token count.
#' If any calls did not report usage, the count is shown as a lower bound
#' ("at least ..."), or as "unknown" if none reported usage. In either case,
#' another line gives the number of calls with incomplete usage when known.
#' @param x A `focus_group_result`.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @keywords internal
#' @export
print.focus_group_result <- function(x, ...) {
  cat("<focus_group_result>\n")
  cat("Topic: ", x$metadata$topic, "\n", sep = "")
  cat("Participants: ", x$metadata$n_participants,
      " | Messages: ", nrow(x$transcript),
      " | Tokens: ", .fg_usage_text(x$usage$total, x$usage$unknown), "\n", sep = "")
  cat(.fg_usage_note(x$usage$unknown))
  invisible(x)
}

#' Create Focus Group Agents
#'
#' Creates participant agents from supplied records, direct personas, or
#' the bundled ANES 2024 records, and adds a moderator.
#'
#' @param n_participants Integer number of participants to create.
#' @param config An explicit `LLMR::llm_config` for all agents.
#' @param demographics Optional data frame with one row per participant or
#'   list with one named record per participant. If
#'   `demographics`, `survey_responses`, and `direct_persona_descriptions`
#'   are all NULL, participants come from the 2024 American National Election
#'   Studies, a United States survey. The 100 bundled respondents were selected
#'   for diversity and do not represent population proportions. Only their
#'   demographics enter the default personas. Columns with value labels
#'   (class `haven_labelled`) cause an error unless personas are supplied.
#'   Use [create_agents_from_data()] to show the labels in the personas.
#' @param survey_responses Optional survey answers in a data frame or list of
#'   records, as for `demographics`.
#' @param direct_persona_descriptions Optional character vector of participant
#'   persona descriptions. The descriptions are used directly and recycled in
#'   order if needed. Demographics and survey responses remain attached as raw
#'   reporting fields.
#' @param na_strings Character vector of regular expressions, matched ignoring
#'   case. Text or factor values in data frame columns are
#'   left out of the persona if they match and start with a negative code or a
#'   code of 90 or above ("-9. Refused", "\[-8\] Don't know", "97. Refused"),
#'   or contain only the matched wording, as in "Refused to answer" or
#'   "Don't know (VOL)". Answers that use such words ("I keep missing the bus",
#'   "2. Refused to take sides") are kept. Numeric values are not screened
#'   this way. Each value left out is recorded in the rendering report, with a
#'   message naming the fields. See Rendering answers in
#'   [create_agents_from_survey()]. The default is [fg_default_na_strings()];
#'   `character()` turns screening off.
#' @param .runner Optional function used instead of live model calls and stored
#'   on every agent.
#'
#' @return A named list of FGAgent objects (participants + 1 moderator), keyed
#'   by agent ID. When the participants are drawn from the bundled ANES
#'   records, the list carries the `source_rows` attribute described in
#'   [create_agents_from_survey()], giving the rows of
#'   [anes_2024_personas] that were drawn. Unless the personas are
#'   given in `direct_persona_descriptions`, the list also carries a
#'   `rendering_report` attribute recording each field supplied for each
#'   participant and whether the persona shows it; see
#'   [persona_rendering_report()].
#'
#' @examples
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b",
#'                         api_key = LLMR::llm_api_key_env("GROQ_API_KEY"))
#' agents <- create_agents(6, config = cfg)
#' names(agents)
#' agents$P1$persona_description
#'
#' demo_data <- data.frame(
#'   age = c(22, 35, 28, 41, 19, 33),
#'   gender = c("Female", "Male", "Male", "Female", "Male", "Female"),
#'   education = c("Bachelor's", "Master's", "High School", "PhD",
#'                 "Some College", "Bachelor's")
#' )
#' agents <- create_agents(6, config = cfg, demographics = demo_data)
#' agents$P2$persona_description
#'
#' @export
create_agents <- function(n_participants, config, demographics = NULL,
                          survey_responses = NULL,
                          direct_persona_descriptions = NULL,
                          na_strings = fg_default_na_strings(), .runner = NULL) {

  .fg_validate_config(config)
  na_strings <- .fg_check_na_strings(na_strings)

  if (!is.numeric(n_participants) || length(n_participants) != 1L ||
      is.na(n_participants) || !is.finite(n_participants) ||
      n_participants > .Machine$integer.max || n_participants < 1 ||
      n_participants != floor(n_participants)) {
    stop("`n_participants` must be a single positive integer.", call. = FALSE)
  }
  n_participants <- as.integer(n_participants)

  # The default draw uses only the demographic fields of the bundled ANES
  # records. The roster keeps the row positions in the bundled data.
  if (is.null(demographics) && is.null(survey_responses) &&
      is.null(direct_persona_descriptions)) {
    personas <- FocusGroup::anes_2024_personas
    if (n_participants > nrow(personas)) {
      stop(sprintf(paste(
        "%d participants requested but the bundled ANES example holds %d",
        "respondents. Supply your own `demographics`, a survey file",
        "(create_agents_from_survey()), or a larger frame",
        "(create_agents_from_data())."),
        n_participants, nrow(personas)), call. = FALSE)
    }
    fields <- intersect(LLMR::llm_persona_demographic_fields(personas),
                        names(personas))
    lean <- personas[, fields, drop = FALSE]
    attr(lean, "dictionary") <- attr(personas, "dictionary")
    attr(lean, "demographic_fields") <- fields
    agents <- create_agents_from_data(
      lean, n_participants = n_participants, config = config, .runner = .runner)
    return(.fg_roster_provenance(agents, personas, attr(agents, "source_rows")))
  }

  # Columns with value labels are rendered by create_agents_from_data();
  # here they would show as bare codes, missing-data codes included.
  if (is.null(direct_persona_descriptions)) {
    for (arg in c("demographics", "survey_responses")) {
      frame <- get(arg)
      if (isTRUE(attr(frame, "focusgroup_screened"))) next
      labelled <- .fg_labelled_fields(frame)
      if (length(labelled)) {
        stop(sprintf(paste0(
          "`%s` has column(s) with value labels (%s), which create_agents() would ",
          "show as bare codes, missing-data codes included (\"%s: -9\"). Use ",
          "create_agents_from_data(), which renders value labels and leaves out ",
          "missing values, or decode the columns with haven::as_factor() first."),
          arg, paste(labelled, collapse = ", "), labelled[[1]]), call. = FALSE)
      }
    }
  }

  if (!is.null(direct_persona_descriptions)) {
    if (!is.character(direct_persona_descriptions) ||
        !length(direct_persona_descriptions) ||
        anyNA(direct_persona_descriptions) ||
        any(!nzchar(trimws(direct_persona_descriptions)))) {
      stop("`direct_persona_descriptions` must contain non-empty character strings.",
           call. = FALSE)
    }
  }

  # Each participant needs a distinct row unless the caller explicitly
  # supplies repeated records.
  if (is.data.frame(demographics) && nrow(demographics) > 0 &&
      nrow(demographics) < n_participants) {
    stop(sprintf(paste(
      "`demographics` has %d rows for %d participants. Recycling rows would",
      "duplicate research units; supply at least `n_participants` rows or",
      "sample them yourself."),
      nrow(demographics), n_participants), call. = FALSE)
  }
  if (is.data.frame(survey_responses) && nrow(survey_responses) > 0 &&
      nrow(survey_responses) < n_participants) {
    stop(sprintf(paste(
      "`survey_responses` has %d rows for %d participants. Recycling rows",
      "would duplicate research units; supply at least `n_participants` rows",
      "or sample them yourself."),
      nrow(survey_responses), n_participants), call. = FALSE)
  }

  agents <- list()
  report <- list()
  # Frames passed on by the other constructors were screened for identifiers
  # under their own column names.
  screened_demographics <- isTRUE(attr(demographics, "focusgroup_screened"))
  screened_survey <- isTRUE(attr(survey_responses, "focusgroup_screened"))


  for (i in seq_len(n_participants)) {
    agent_demographics <- if (!is.null(demographics) && is.data.frame(demographics) && nrow(demographics) > 0) {
      .fg_row_fields(demographics, ((i - 1L) %% nrow(demographics)) + 1L)
    } else if (!is.null(demographics) && !is.data.frame(demographics) && is.list(demographics) && length(demographics) >= i) {
      demographics[[i]]
    } else {
      # A direct description or a short list can leave demographics absent.
      list()
    }

    agent_survey <- if (!is.null(survey_responses) && is.data.frame(survey_responses) && nrow(survey_responses) > 0) {
      .fg_row_fields(survey_responses, ((i - 1L) %% nrow(survey_responses)) + 1L)
    } else if (!is.null(survey_responses) && !is.data.frame(survey_responses) && is.list(survey_responses) && length(survey_responses) >= i) {
      survey_responses[[i]]
    } else {
      NULL
    }

    # Identifier columns stay with the raw record but never enter the
    # persona, which the agents read, and neither do the missing-data labels
    # of a frame's text and factor columns.
    shown_demographics <- if (screened_demographics) agent_demographics else
      .fg_without_missing(.fg_without_identifiers(agent_demographics),
                          demographics, na_strings)
    shown_survey <- if (!is.null(agent_survey) && !screened_survey) {
      .fg_without_missing(.fg_without_identifiers(agent_survey), survey_responses,
                          na_strings)
    } else agent_survey
    persona <- if (!is.null(direct_persona_descriptions)) {
      direct_persona_descriptions[
        ((i - 1L) %% length(direct_persona_descriptions)) + 1L
      ]
    } else {
      generate_persona(shown_demographics, shown_survey)
    }
    if (is.null(direct_persona_descriptions)) {
      report[[i]] <- rbind(
        .fg_supplied_rows(paste0("P", i), "demographic",
                          .fg_supplied_record(demographics, i), shown_demographics),
        .fg_supplied_rows(paste0("P", i), "item",
                          .fg_supplied_record(survey_responses, i), shown_survey))
    }

    agents[[paste0("P", i)]] <- FGAgent$new(
      id = paste0("P", i),
      agent_details = list(
        direct_persona_description = persona,
        persona_fields = if (is.null(direct_persona_descriptions)) list(
          demographics = shown_demographics, survey_responses = shown_survey,
          style = getOption("focusgroup.persona_style", "labeled")),
        demographics = agent_demographics,
        survey_responses = agent_survey
      ),
      config = config,
      is_moderator = FALSE,
      .runner = .runner
    )
  }

  agents[["MOD"]] <- FGAgent$new(
    id = "MOD",
    agent_details = list(
      moderator_persona = TRUE,
      demographics = list(role = "professional_moderator")
    ),
    config = config,
    is_moderator = TRUE,
    .runner = .runner
  )

  if (is.null(direct_persona_descriptions)) {
    report <- .fg_bind_report(report)
    if ((!is.null(demographics) && !screened_demographics) ||
        (!is.null(survey_responses) && !screened_survey)) {
      report <- .fg_mark_identifiers(report)
    }
    report <- .fg_mark_missing(report, list(
      demographic = if (!screened_demographics) demographics,
      item = if (!screened_survey) survey_responses), na_strings)
    .fg_check_report(report, agents)
    # A value left out as a missing-data label is announced; an NA is not.
    announced <- report
    announced$issue[!grepl("^missing value: ", announced$reason)] <- NA_character_
    .fg_rendering_conditions(announced, source = "data")
    agents <- .fg_attach_report(agents, report)
  }
  return(agents)
}

# The names of the fields of `x`, a data frame or a list of records, that
# hold values with value labels (class haven_labelled).
.fg_labelled_fields <- function(x) {
  if (is.data.frame(x)) {
    return(names(x)[vapply(x, function(col) inherits(col, "haven_labelled"), logical(1))])
  }
  if (!is.list(x)) return(character())
  unique(unlist(lapply(x, function(record) {
    if (!is.list(record)) return(character())
    names(record)[vapply(record, function(v) inherits(v, "haven_labelled"), logical(1))]
  })))
}

# The fields of a record without the values that are missing-data labels:
# text and factor values of a supplied frame that `.fg_missing_text()`
# reads as missing under `na_strings`. Numbers, and records that are not
# rows of a frame, are kept as they are.
.fg_without_missing <- function(fields, frame, na_strings) {
  if (!is.data.frame(frame) || !length(fields) || !length(na_strings)) return(fields)
  text <- names(frame)[vapply(frame, function(col) is.character(col) || is.factor(col),
                              logical(1))]
  check <- intersect(names(fields), text)
  if (!length(check)) return(fields)
  values <- vapply(fields[check], function(v) as.character(v)[1], character(1))
  drop <- check[.fg_missing_text(values, na_strings)]
  fields[setdiff(names(fields), drop)]
}

# Record, in the report of supplied records, the fields left out as
# missing-data labels, with their reason, as create_agents_from_data() does.
.fg_mark_missing <- function(report, frames, na_strings) {
  if (!nrow(report) || !length(na_strings)) return(report)
  for (kind in names(frames)) {
    frame <- frames[[kind]]
    if (!is.data.frame(frame)) next
    text <- names(frame)[vapply(frame, function(col) is.character(col) || is.factor(col),
                                logical(1))]
    rows <- which(report$kind == kind & report$status == "dropped" &
                    report$variable %in% text & !is.na(report$code) &
                    report$reason %in% "no value")
    if (!length(rows)) next
    missing <- rows[.fg_missing_text(report$code[rows], na_strings)]
    report$reason[missing] <- paste("missing value:", report$code[missing])
    report$issue[missing] <- "missing"
  }
  report
}

#' Analyze Focus Group Results
#'
#' Runs descriptive analyses offline. Thematic analysis and a model-generated
#' summary run only when `config` is supplied.
#'
#' @param focus_group_result A `FocusGroup` object or `focus_group_result`.
#'   Results with a `NULL` `focus_group`, such as those saved without the
#'   session object, are read with [focus_group_from_transcript()].
#' @param num_topics Integer number of topics for topic modeling.
#' @param speakers Speakers whose turns the text statistics describe.
#'   `"participants"` (default) excludes the moderator when there are other
#'   speakers and includes outside voices. `"all"` includes the moderator.
#'   The original transcript keeps every turn.
#' @param language Language of the transcript (default `"en"`). The topic and
#'   TF-IDF stop-word lists and the readability formula use English. These
#'   components are skipped for any other value or for non-Latin text, with a
#'   note in `issues`.
#' @param include_plots Logical. Attempt the four descriptive plots.
#' @param config Optional explicit `LLMR::llm_config`. When supplied, thematic
#'   analysis and a model summary are generated.
#' @param .runner Optional function used instead of live model calls for the two
#'   model analyses.
#'
#' @details
#' The two model analyses add their token usage to the `FocusGroup` object,
#' including usage from calls made before an analysis fails. The `usage`
#' component of a supplied `focus_group_result` is unchanged and records the
#' session as run. An error from a model analysis is not caught.
#'
#' @return A `focus_group_analysis` with components `basic_stats`, `topics`,
#'   `tfidf`, `readability`, `themes`, `model_summary`, and `plots`. Its
#'   `issues` table has columns `component` and `reason` for components that
#'   were skipped or failed.
#'
#' @examples
#' transcript <- data.frame(
#'   speaker = c("Moderator", "P1", "P2"),
#'   text = c("What matters most?", "Cost matters.", "Access matters.")
#' )
#' fg <- focus_group_from_transcript(transcript)
#' analysis <- analyze_focus_group(fg, include_plots = FALSE)
#' analysis$basic_stats$speaker_stats
#' @export
analyze_focus_group <- function(focus_group_result,
                                num_topics = 5,
                                include_plots = TRUE,
                                speakers = c("participants", "all"),
                                language = "en",
                                config = NULL,
                                .runner = NULL) {
  speakers <- match.arg(speakers)
  stopifnot(is.character(language), length(language) == 1L)
  if (inherits(focus_group_result, "FocusGroup")) {
    fg <- focus_group_result
  } else if (inherits(focus_group_result, "focus_group_result")) {
    fg <- focus_group_result$focus_group
    # A result saved without its session object is rebuilt from its tables.
    if (is.null(fg)) fg <- .fg_rebuilt_for_analysis(focus_group_result)
  } else {
    stop("`focus_group_result` must be a FocusGroup or focus_group_result.",
         call. = FALSE)
  }
  if (!inherits(fg, "FocusGroup")) {
    stop("`focus_group_result$focus_group` must be a FocusGroup object.",
         call. = FALSE)
  }
  if (!length(fg$conversation_log)) {
    stop("No conversation data found.", call. = FALSE)
  }
  # Text statistics describe the discussion, so the moderator's scripted
  # turns are excluded unless asked for; the transcript itself keeps them.
  excluded_speakers <- character()
  if (identical(speakers, "participants")) {
    mod_ids <- names(fg$agents)[vapply(
      fg$agents, function(a) isTRUE(a$is_moderator), logical(1))]
    # "System" is the simulator's bookkeeping label, not a discussant.
    excluded_speakers <- unique(c(mod_ids, "System"))
    kept <- Filter(function(m) !(m$speaker_id %in% excluded_speakers),
                   fg$conversation_log)
    if (length(kept) && length(kept) < length(fg$conversation_log)) {
      if (is.environment(fg)) {
        original_log <- fg$conversation_log
        fg$conversation_log <- kept
        on.exit(fg$conversation_log <- original_log, add = TRUE)
      } else {
        fg$conversation_log <- kept
      }
    }
  }
  if (!is.numeric(num_topics) || length(num_topics) != 1L ||
      is.na(num_topics) || num_topics < 1 || num_topics != floor(num_topics)) {
    stop("`num_topics` must be one positive integer.", call. = FALSE)
  }
  if (!is.logical(include_plots) || length(include_plots) != 1L ||
      is.na(include_plots)) {
    stop("`include_plots` must be `TRUE` or `FALSE`.", call. = FALSE)
  }
  if (!is.null(config)) .fg_validate_config(config)
  if (!is.null(.runner) && !is.function(.runner)) {
    stop("`.runner` must be `NULL` or a function.", call. = FALSE)
  }

  issues <- dplyr::tibble(component = character(), reason = character())
  add_issue <- function(component, reason) {
    issues <<- dplyr::bind_rows(
      issues,
      dplyr::tibble(component = as.character(component),
                    reason = as.character(reason))
    )
  }
  capture_component <- function(component, code, empty) {
    warnings <- character()
    failure <- NULL
    value <- tryCatch(
      withCallingHandlers(
        code(),
        warning = function(w) {
          warnings <<- c(warnings, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) {
        failure <<- conditionMessage(e)
        NULL
      }
    )
    if (length(warnings)) {
      for (reason in unique(warnings)) add_issue(component, reason)
    }
    if (!is.null(failure)) {
      add_issue(component, failure)
      return(empty)
    }
    if (is.null(value)) {
      if (!length(warnings)) add_issue(component, "Analysis returned no result.")
      return(empty)
    }
    value
  }

  empty_basic <- list(
    speaker_stats = dplyr::tibble(
      speaker_id = character(), utterance_count = integer(),
      total_words = integer(), avg_words_per_utterance = double()
    ),
    full_transcript = character()
  )
  basic_stats <- capture_component("basic_stats", function() fg$analyze(),
                                   empty_basic)
  # fg$analyze() completes its table from the agent roster, so a moderator who
  # said nothing in the filtered log would still appear as a zero row.
  if (length(excluded_speakers) && is.data.frame(basic_stats$speaker_stats)) {
    keep_rows <- !(basic_stats$speaker_stats$speaker_id %in% excluded_speakers)
    basic_stats$speaker_stats <- basic_stats$speaker_stats[keep_rows, ,
                                                           drop = FALSE]
  }
  empty_tfidf <- dplyr::tibble(
    speaker_id = character(), term = character(), tf_idf = double()
  )
  english_only <- identical(tolower(language), "en") &&
    !.fg_non_latin(basic_stats$full_transcript)
  if (!english_only) {
    warning("English word lists and readability checks not applied. See `issues`.", call. = FALSE)
  }
  topics <- if (english_only) {
    capture_component("topics", function() fg$analyze_topics(num_topics = as.integer(num_topics)),
                      list())
  } else {
    add_issue("topics", "English stop-word list not applied.")
    list()
  }
  tfidf <- if (english_only) {
    capture_component("tfidf", function() fg$analyze_tfidf(), empty_tfidf)
  } else {
    add_issue("tfidf",
              "English stop-word list not applied.")
    empty_tfidf
  }
  if (!is.data.frame(tfidf) || !nrow(tfidf)) tfidf <- empty_tfidf

  empty_readability <- dplyr::tibble(speaker_id = character())
  readability <- if (english_only) {
    capture_component("readability", function() fg$analyze_readability(),
                      empty_readability)
  } else {
    add_issue("readability",
              "English readability formula not applied.")
    empty_readability
  }
  if (!is.data.frame(readability) || !nrow(readability)) {
    readability <- empty_readability
  }

  themes <- character()
  model_summary <- character()
  if (!is.null(config)) {
    # Apply the analysis settings to a copy because stored methods can set
    # their own limits. Add the call usage to the caller's session.
    if (inherits(fg, "R6") && "records" %in% names(fg) && !"template_set" %in% names(fg)) {
      current <- .fg_rebuilt_for_analysis(fg)
      themes <- .fg_with_group_usage(fg, current$analyze_themes(config = config, .runner = .runner))
      model_summary <- .fg_with_group_usage(fg, current$summarize(config = config, .runner = .runner))
    } else {
      themes <- .fg_legacy_usage(fg, fg$analyze_themes(config = config, .runner = .runner))
      model_summary <- .fg_legacy_usage(fg, fg$summarize(config = config, .runner = .runner))
    }
  }

  plots <- list()
  if (include_plots) {
    if (requireNamespace("ggplot2", quietly = TRUE)) {
      plot_calls <- list(
        participation_timeline = function() fg$plot_participation_timeline(),
        word_count_distribution = function() fg$plot_word_count_distribution(),
        participation_by_agent = function() fg$plot_participation_by_agent(),
        message_length_timeline = function() fg$plot_message_length_timeline()
      )
      for (component in names(plot_calls)) {
        value <- capture_component(
          paste0("plots.", component), plot_calls[[component]], NULL
        )
        if (!is.null(value)) plots[[component]] <- value
      }
    } else {
      add_issue("plots", "Package 'ggplot2' is not installed.")
    }
  }

  structure(
    list(
      basic_stats = basic_stats,
      topics = topics,
      tfidf = tfidf,
      readability = readability,
      themes = themes,
      model_summary = model_summary,
      plots = plots,
      issues = issues
    ),
    template_set = fg$template_set %||% NA_character_,
    report_template = if (identical(fg$records$info$source, "transcript")) {
      fg$prompt_templates$report_transcript_analysis
    } else fg$prompt_templates$report_analysis,
    class = c("focus_group_analysis", "list")
  )
}

#' @export
print.focus_group_analysis <- function(x, ...) {
  cat("<focus_group_analysis>\n")
  n_topics <- if (!is.null(x$topics$num_topics)) x$topics$num_topics
              else if (!is.null(x$topics$topic_terms)) length(x$topics$topic_terms)
              else 0L
  cat("Speakers: ", nrow(x$basic_stats$speaker_stats),
      " | Topics: ", n_topics,
      " | Issues: ", nrow(x$issues), "\n", sep = "")
  cat("Model analysis: ",
      if (length(x$themes) || length(x$model_summary)) "included" else "not requested",
      "\n", sep = "")
  invisible(x)
}

#' Generate a participant persona from demographics and survey responses
#'
#' Generates persona text for a simulated participant from supplied
#' demographics and survey responses. It states the supplied facts and leaves
#' their interpretation to the model. The package does not assign a fixed
#' disposition to a demographic label.
#'
#' The function uses the first value of each field and skips fields whose
#' first element is missing, blank, or lacks a single value. Name survey
#' responses with their question wording. For survey files, see
#' [create_agents_from_survey()].
#'
#' @param demographics A named list (or single-row data frame coerced to one) of
#'   demographic fields, e.g. `list(age = 63, education = "High school",
#'   region = "South")`. Field names are shown to the model as written.
#' @param survey_responses Optional named list of survey responses, keyed by the
#'   question text, e.g. `list("Party identification" = "Strong Democrat")`.
#' @param style One of `"labeled"` (default) or `"paragraph"`. `"labeled"` lists
#'   the demographics followed by a Question/Answer block; `"paragraph"` combines
#'   them in a single paragraph. Defaults to
#'   `getOption("focusgroup.persona_style", "labeled")`.
#' @param templates A list of prompt text from [get_default_prompt_templates()].
#' @return Character string with the persona description.
#'
#' @keywords internal
generate_persona <- function(demographics, survey_responses = NULL,
                             style = getOption("focusgroup.persona_style", "labeled"),
                             templates = get_default_prompt_templates()) {
  style <- match.arg(style, c("labeled", "paragraph"))

  # Missing and empty fields are absent rather than rendered as "NA", and the
  # code prefixes that some labeled surveys carry on a value label ("1. Male")
  # are stripped.
  demos <- lapply(.fg_persona_fields(demographics), .fg_tidy_value)
  resp  <- lapply(.fg_persona_fields(survey_responses), .fg_tidy_value)

  demo_text <- if (length(demos)) {
    paste(sprintf("%s: %s", names(demos), unlist(demos, use.names = FALSE)),
          collapse = "; ")
  } else NULL

  paragraph <- identical(style, "paragraph")
  background <- if (paragraph) templates$persona_paragraph else templates$persona_background
  bits <- c(
    templates$persona_intro,
    if (!is.null(demo_text)) replace_placeholders(background, list(background = demo_text)),
    if (length(resp)) {
      if (paragraph) {
        answers <- paste(sprintf("%s -- %s", names(resp), unlist(resp, use.names = FALSE)),
                         collapse = "; ")
        replace_placeholders(templates$persona_answers, list(answers = answers))
      } else format_survey_responses(resp, templates)
    },
    templates$persona_closing)
  paste(bits[nzchar(bits)], collapse = if (paragraph) " " else "\n")
}

# Default missing-value vocabulary for labeled surveys, as regular
# expressions matched against value labels ignoring case. Configurable per
# call. Beyond the common terms, it covers the labels the ANES and WVS
# releases give their negative missing-data codes: "-3. RESTRICTED",
# "-6. No post interview", "-7. Insufficient partial, interview deleted",
# "-5. Sufficient partial, breakoff", "-4. Error", "-2. DK/RF in V241288 or
# V241289", "-2. Open-end responses available in separate file", "-2. Data
# will be released separately when available", and WVS's "No answer", "Not
# applicable", and "Not available". "Error" and "RESTRICTED" count only as a
# whole label, and "break off" and "insufficient" only in a label with a
# negative code, so that answers such as "There is an error" or "Break off
# relations" are kept.
.fg_default_na_strings <- c("inapplicable", "missing", "refused",
                            "don't know", "don.t know", "not asked",
                            "legitimate skip", "no answer", "not applicable",
                            "not available", "\\bdk/rf\\b",
                            "^\\s*(-?[0-9]+\\.)?\\s*restricted\\b",
                            "^\\s*(-?[0-9]+\\.)?\\s*error\\s*$", "technical error",
                            "no post[- ](election )?interview", "interview deleted",
                            "^\\s*-[0-9]+\\..*\\bbreak ?off\\b",
                            "^\\s*-[0-9]+\\..*\\binsuffici?ent\\b", "separate file",
                            "released separately", "will be (released|available)",
                            "not reported")

#' Missing-value patterns used by default for survey files
#'
#' Returns the regular expressions that [create_agents_from_survey()] uses by
#' default to identify value labels for missing answers. Examples include
#' "Refused", "Don't know", "Inapplicable", and labels for negative missing-data
#' codes in the ANES and WVS ("-3. RESTRICTED", "-6. No post interview").
#' Patterns are matched ignoring case. Extend the vector to match labels in
#' another file.
#'
#' @return A character vector of regular expressions.
#' @seealso [create_agents_from_survey()]
#' @examples
#' na <- c(fg_default_na_strings(), "prefer not to say")
#' head(na)
#' @export
fg_default_na_strings <- function() .fg_default_na_strings

# Choose the column key shown to the model: the human variable label (question
# wording) when present, else the column name. `named` overrides take priority.
.fg_col_key <- function(raw_lab, code, override = NULL) {
  if (!is.null(override) && nzchar(override)) return(override)
  lab <- tryCatch(attr(raw_lab[[code]], "label"), error = function(...) NULL)
  if (!is.null(lab) && nzchar(lab)) lab else code
}

# The text shown for each requested variable of one kind and where it comes
# from. A survey item is shown under its supplied question wording, else its
# label in the file (codebook shorthand, so this warns), else the name given
# to it, else the variable name. A demographic field is shown under the name
# given to it ("age"), else its label, else the variable name.
.fg_field_keys <- function(data, vars, kind, wording = NULL) {
  variables <- unname(as.character(vars))
  given <- names(vars) %||% rep("", length(vars))
  given[is.na(given)] <- ""
  label <- vapply(variables, function(v) {
    lab <- if (v %in% names(data)) attr(data[[v]], "label", exact = TRUE)
    if (is.character(lab) && length(lab) == 1L && !is.na(lab) && nzchar(lab)) lab else ""
  }, character(1), USE.NAMES = FALSE)
  worded <- if (is.null(wording)) rep(NA_character_, length(variables)) else
    unname(wording[variables])
  source <- if (kind == "item") {
    ifelse(!is.na(worded), "wording",
           ifelse(nzchar(label), "label",
                  ifelse(nzchar(given), "name", "variable")))
  } else {
    ifelse(nzchar(given), "name", ifelse(nzchar(label), "label", "variable"))
  }
  question <- ifelse(source == "wording", worded,
                     ifelse(source == "name", given,
                            ifelse(source == "label", label, variables)))
  question <- .fg_distinct_keys(question, variables,
                                if (kind == "item") "survey items" else "demographic fields")
  data.frame(kind = rep(kind, length(variables)), variable = variables,
             question = as.character(question), question_source = source,
             stringsAsFactors = FALSE)
}

# Shared core: given a decoded demographics frame and survey-responses frame
# (already row-aligned, same nrow), select rows and build agents.
.fg_agents_from_frames <- function(demo_df, survey_df, n_participants,
                                   config, rows = NULL, weights = NULL,
                                   direct_persona_descriptions = NULL,
                                   .runner = NULL) {
  N <- nrow(demo_df)
  if (!is.null(direct_persona_descriptions) &&
      length(direct_persona_descriptions) != N) {
    stop("Direct persona descriptions must align with the respondent rows.",
         call. = FALSE)
  }
  if (!is.numeric(n_participants) || length(n_participants) != 1L ||
      !is.finite(n_participants) || n_participants < 1 ||
      n_participants != floor(n_participants) || n_participants > .Machine$integer.max) {
    stop("`n_participants` must be one positive integer.", call. = FALSE)
  }
  idx <- .fg_row_indices(rows, demo_df, N)
  if (n_participants > length(idx)) {
    stop(sprintf("%d participants were requested, but only %d distinct respondents are eligible.",
                 n_participants, length(idx)), call. = FALSE)
  }
  seed_val <- getOption("focusgroup.seed", NA_integer_)
  prob <- NULL
  if (!is.null(weights)) {
    w <- weights[idx]
    label <- attr(weights, "weight_label") %||% "`weights`"
    if (!any(w > 0)) {
      stop(label, " has no positive weight among the eligible respondents.", call. = FALSE)
    }
    if (length(idx) > n_participants && sum(w > 0) < n_participants) {
      stop(sprintf("A draw of %d respondents requires at least %d eligible respondents with positive weight; found %d.",
                   n_participants, n_participants, sum(w > 0)), call. = FALSE)
    }
    if (length(idx) == n_participants) {
      warning("The draw takes the whole eligible pool. Sampling weights have no effect.",
              call. = FALSE)
    }
    total <- sum(w)
    prob <- if (is.finite(total)) w / total else (w / max(w)) / sum(w / max(w))
  }

  take <- if (length(idx) > n_participants) {
    draw <- function() sample(idx, n_participants, prob = prob)
    # with_seed keeps the seeding contained: the respondent draw is
    # deterministic but the caller's RNG stream is restored afterwards.
    if (!is.null(seed_val) && !is.na(seed_val)) {
      withr::with_seed(as.integer(seed_val), draw())
    } else draw()
  } else idx

  # The frames hold the fields the caller chose for the personas, under the
  # labels the personas show, with identifier columns already left out; a
  # label such as "Case ID" is not a column name to screen again.
  demo_sample <- demo_df[take, , drop = FALSE]
  attr(demo_sample, "focusgroup_screened") <- TRUE
  survey_sample <- if (!is.null(survey_df)) survey_df[take, , drop = FALSE] else NULL
  if (!is.null(survey_sample)) attr(survey_sample, "focusgroup_screened") <- TRUE
  persona_sample <- if (!is.null(direct_persona_descriptions)) {
    direct_persona_descriptions[take]
  } else {
    NULL
  }

  agents <- create_agents(
    n_participants = n_participants,
    config = config,
    demographics = demo_sample,
    survey_responses = survey_sample,
    direct_persona_descriptions = persona_sample,
    .runner = .runner
  )
  attr(agents, "source_rows") <- stats::setNames(as.integer(take), paste0("P", seq_along(take)))
  agents
}

#' Create agents from a labeled survey file
#'
#' Reads a labeled survey file (Stata `.dta`, SPSS `.sav`, or SAS
#' `.sas7bdat`) and creates an `FGAgent` for each selected respondent. Each
#' persona states the respondent's demographics and survey answers. Answers
#' use the file's own value labels, so the same call works with ANES, GSS,
#' WVS, or any other labeled file without dataset-specific code.
#'
#' Each survey answer appears under its question wording from
#' `question_wording`, its variable label in the file, or its name in
#' `survey_vars`, in that order. Variable labels are codebook shorthand rather
#' than the questions asked, so items shown without question wording draw a
#' warning. Demographic fields use the names in `demographic_vars` ("age: 25"),
#' or their labels otherwise. The persona states the answers without drawing
#' inferences and leaves their interpretation to the model.
#'
#' @param n_participants Integer number of participants (excludes the moderator).
#' @param survey_path Path to the survey file (`.dta`, `.sav`, or `.sas7bdat`).
#' @param config An explicit `LLMR::llm_config` for all agents.
#' @param demographic_vars Variable names (codes) to show as demographics.
#'   May be a named vector; its names are used as field labels. If `NULL`,
#'   common demographic variables are detected from their labels.
#' @param survey_vars Variable names (codes) to show as survey responses.
#'   If named, a name is used as the question only when the item has neither
#'   a `question_wording` entry nor a label in the file. If `NULL`, the
#'   function uses labeled variables that are not demographics. It leaves
#'   out a case ID with a message. A case ID has no value labels; its values
#'   are whole numbers or codes without spaces and differ in every row. The
#'   file has at least 30 rows, or the variable's name or label reads as an
#'   identifier ("id", "case", "respondent", "serial"). A variable whose
#'   name identifies respondents (`id`, `caseid`, `respondent_id`, `respid`,
#'   `persona_id`, `uid`, `record_id`, `row_id`, `ResponseId`,
#'   `participant_id`, `subject_id`, `user_id`, `PROLIFIC_PID`, `workerId`,
#'   `caseno`, or `QKEY`, in any case and with or without spaces or
#'   punctuation, as in `ID`, `CaseID`, or `resp_id`) is never shown.
#' @param rows Optional row selector applied before sampling. Supply integer
#'   positions of rows in the file, a logical vector with one value per file
#'   row, or a predicate `function(df) -> logical` applied to the demographics
#'   frame. Each column of that frame holds the text shown for a field. The
#'   selector refers to the file's rows and is applied before respondents
#'   without any demographic value are left out. A message reports how many
#'   selected respondents were left out for that reason. Positions must be
#'   whole numbers within the file. In a logical selector or a predicate's
#'   result, `NA` counts as not selected, as in [subset()]. For example,
#'   `function(df) df$age != "18-24"` leaves out respondents whose age is
#'   missing. A repeated position selects its respondent once.
#' @param weights Optional sampling weights, given as a column name in the
#'   file or a numeric vector aligned with the file's rows. Weights affect
#'   which respondents are drawn. The weight column is not shown in personas,
#'   even when `demographic_vars` or `survey_vars` name it. Weights must be
#'   nonnegative and finite, with at least one positive; numeric values
#'   carrying haven value labels are accepted.
#' @param na_strings Character vector of value-label substrings that mark an
#'   answer as missing. They are matched as regular expressions, ignoring
#'   case, under the rule in Rendering answers. The default covers common
#'   terms ("inapplicable", "missing", "refused", "don't know", "not asked",
#'   "legitimate skip", "no answer", "not applicable", "not available") and
#'   the labels the ANES 2024 release gives its negative missing-data codes,
#'   such as "-3. RESTRICTED", "-6. No post interview", "-5. Sufficient
#'   partial, breakoff", "-4. Error", "-2. DK/RF in V241288 or V241289",
#'   and "-2. Open-end responses available in separate file". Supply your own
#'   patterns or extend [fg_default_na_strings()] to match another file's
#'   missing-data terms.
#' @param question_wording Optional named character vector giving the question
#'   as asked for survey items, keyed by variable name, as in
#'   `c(V241248 = "Where would you place yourself on abortion?")`. It takes
#'   precedence over variable labels and the names of `survey_vars`; entries
#'   for variables not in `survey_vars` are ignored. An item without question
#'   wording is shown under its variable label or, if it has none, its name.
#'   A warning lists these items because variable labels are often codebook
#'   shorthand ("PRE: 7pt scale abortion: self-placement") rather than the
#'   question.
#' @param value_labels Optional labels that replace or extend the file's value
#'   labels: a data frame with columns `variable`, `code`, and `label`, or a
#'   named list of named vectors in the form of haven value labels, as in
#'   `list(V241386 = c("Make all unauthorized immigrants felons and send them
#'   back to their home country" = 1))`. A supplied label replaces the file's
#'   label for its code, or labels a code the file leaves unlabeled. It can
#'   restore labels the file cut short or label stray codes. Supplied labels
#'   are matched against `na_strings` like the file's own. Entries for
#'   variables that are not requested are ignored, with a warning.
#' @param scale_template A sentence template for an answer on a scale that
#'   labels only its endpoints. The placeholders
#'   `{lo}` and `{hi}` are the endpoint codes, `{lo_label}` and `{hi_label}`
#'   their labels, and `{value}` the answer, which every template must
#'   contain. Any other placeholder is an error. The default, "On a scale
#'   of \{lo\} to \{hi\}, where \{lo\} is \{lo_label\} and \{hi\} is
#'   \{hi_label\}, you place yourself at \{value\}.", fits self-placement
#'   items. One template may be used for every item, or templates may be named
#'   by variable, with at most one unnamed template as the default for the
#'   rest. Items that place someone else or rate a group need their own
#'   wording, as in
#'   `c(V241240 = "On a scale of {lo} to {hi}, where {lo} is {lo_label} and
#'   {hi} is {hi_label}, your placement of the Democratic candidate is
#'   {value}.")`. The rendering report records the template used.
#' @param .runner Optional function used instead of live model calls and stored
#'   on every agent.
#'
#' @details
#' Respondents are drawn without replacement. When more than `n_participants`
#' respondents are eligible after selection, each draw uses the relative
#' weights of those remaining. The draw needs at least `n_participants`
#' respondents with a positive weight. When exactly `n_participants` are
#' eligible, all are used and the function warns if weights were supplied.
#' The call stops if fewer respondents are eligible. The option
#' `focusgroup.seed` makes the draw reproducible without changing the caller's
#' random-number state.
#'
#' The call stops if the named weight column is absent, the weights are not
#' numeric (a factor, text, or logical values), their length differs from the
#' number of rows, any weight is missing, negative, or not finite, no eligible
#' respondent has a positive weight, or a draw has fewer respondents with a
#' positive weight than participants to fill. The error names the column or
#' offending rows.
#'
#' @section Rendering answers:
#' The first applicable rule below determines how an answer in a variable
#' with value labels is shown. The rendering report described under Value
#' records the rule used.
#'
#' * A code with a value label is shown as its label, without a leading code
#'   of zero or above such as "1. ". A missing-data label, as described below,
#'   marks a missing value, and the answer is left out. The function warns
#'   and names the variable and code for two kinds of label from the file.
#'   A label exactly 80 characters long is flagged because some releases,
#'   including the ANES 2024 Stata file, cut longer labels at that length.
#'   A label for a negative code that does not match `na_strings` is shown
#'   as text. The function flags it unless it comes from `value_labels`.
#'   The ANES and WVS releases use negative codes for missing data. Extend
#'   `na_strings` to leave out their missing-data labels.
#' * A number without a label between the two labeled endpoints of a scale
#'   is shown on that scale, using `scale_template`: "On a scale of 1 to 7,
#'   where 1 is Government should provide many fewer services and 7 is
#'   Government should provide many more services, you place yourself at 5."
#'   The endpoints are the nearest labeled codes on either side of the
#'   answer. They must be the only labels of the scale. Labels below a nonnegative
#'   lower endpoint are allowed only for negative codes. Labels below a negative
#'   lower endpoint rule out the scale. Labels above the upper endpoint must
#'   lie more than the scale's width beyond it. An off-scale code such as
#'   "99. Haven't thought much about this" after a 1 to 7 scale is therefore
#'   not an endpoint. A labeled midpoint, as in a 0 to 10 scale labeled at
#'   0, 5, and 10, rules out the scale form. Negative codes below a scale
#'   that starts at zero or above are treated as missing-data codes.
#'   Missing-data labels are never endpoints. A scale with a negative
#'   endpoint must be centered on zero. Top or bottom codes such as "89 or
#'   older" do not make a scale.
#' * A negative number without a label that is not a point on a scale is
#'   treated as a missing-data code and left out, with a warning. The ANES
#'   and WVS releases use negative codes for missing data. If it is an answer,
#'   its label can be supplied in `value_labels`.
#' * A number without a label in a variable that holds numbers is shown as
#'   the number, as in "age: 25". A variable holds numbers when the file
#'   labels at most one of its substantive codes of zero or above, such as
#'   the top code "80. Eighty years old or older", or labels only top and
#'   bottom codes.
#' * Any other code without a label is shown as the code, with a warning
#'   naming the variable and code. Its label can be supplied in `value_labels`.
#'
#' A variable without value labels is shown as stored, with numbers written
#' out in full ("100000"). Empty values and missing-data labels are left out.
#'
#' A value label, or a text value of a variable without value labels, is a
#' missing-data label if it matches `na_strings` and either carries a
#' missing-data code or says nothing beyond the matched wording. A
#' missing-data code is a negative code or one of 90 and above. It is the
#' labeled code of a value label or a code at the start of the text, as in
#' "-9. Refused", "-9 Refused", "\[-8\] Don't know", "(-8) Don't know",
#' "97: Refused", and "98 - Don't know". A text says nothing beyond the
#' matched wording if no word remains after removing its leading code,
#' interviewer markers ("\{VOL\}", "(VOL)"), parenthetical and bracketed
#' asides, the matched wording, and filler words such as "I", "to",
#' "answer", and "in survey". For example, "Refused to answer", "I don't
#' know", "Don't know/Refused (VOL.)", "Not asked in survey", and "9.
#' Missing" are missing-data labels. Answers that use such words are kept
#' when they include other wording and have a substantive code or no code.
#' Examples include "2. Refused to take sides" and "Missing the old system".
#'
#' A message announces answers left out as missing values. Requested
#' variables absent from the file are left out of every persona, and a
#' variable requested more than once is shown once, each with a warning.
#' When two variables would be shown under the same text, each is shown with
#' its variable name appended, with a warning. A warning also names a variable
#' label exactly 80 characters long shown as a question or field name.
#'
#' @return A named list of `FGAgent` objects (participants + moderator), keyed
#'   by agent ID. Two attributes record the respondents drawn. `source_rows`
#'   is an integer vector of their row positions in the file, named by
#'   participant ID. When the file has columns whose names identify
#'   respondents (as described for `survey_vars`), `source_ids` is a data frame
#'   of those columns for the drawn respondents, with participant IDs as row
#'   names. Neither includes the moderator. A third attribute,
#'   `rendering_report`, records the text shown or the reason it was left out
#'   for each participant and each requested field and item; see
#'   [persona_rendering_report()]. Subsetting the list drops the attributes,
#'   so read them from the returned list.
#' @seealso [create_agents_from_data()] for an in-memory data frame,
#'   [persona_rendering_report()] for the record of each persona, and
#'   [anes_2024_personas] for a ready-made example.
#' @examples
#' # A small labeled file stands in for a survey release; the call is the same
#' # against a full ANES, GSS, or WVS file.
#' toy <- data.frame(
#'   age = haven::labelled(c(1L, 2L, 3L, 2L),
#'                         c("18-24" = 1L, "25-34" = 2L, "35-44" = 3L)),
#'   pid = haven::labelled(c(1L, 2L, 2L, 1L),
#'                         c("Democrat" = 1L, "Republican" = 2L))
#' )
#' path <- file.path(tempdir(), "toy_survey.dta")
#' haven::write_dta(toy, path)
#'
#' agents <- create_agents_from_survey(
#'   n_participants = 2,
#'   survey_path = path,
#'   config = LLMR::llm_config("groq", "openai/gpt-oss-20b",
#'                             api_key = LLMR::llm_api_key_env("GROQ_API_KEY")),
#'   demographic_vars = c(age = "age"),
#'   survey_vars = "pid",
#'   question_wording = c(pid = "Which party do you identify with?"),
#'   rows = function(df) df$age != "18-24"
#' )
#' agents$P1$persona_description
#' @export
create_agents_from_survey <- function(n_participants,
                                      survey_path,
                                      config,
                                      demographic_vars = NULL,
                                      survey_vars = NULL,
                                      rows = NULL,
                                      weights = NULL,
                                      na_strings = fg_default_na_strings(),
                                      question_wording = NULL,
                                      value_labels = NULL,
                                      scale_template = .fg_default_scale_template,
                                      .runner = NULL) {
  .fg_validate_config(config)
  question_wording <- .fg_check_wording(question_wording)
  value_labels <- .fg_check_value_labels(value_labels)
  scale_template <- .fg_check_template(scale_template)
  if (!file.exists(survey_path)) stop("Survey file not found at: ", survey_path)

  ext <- tolower(tools::file_ext(survey_path))
  raw_lab <- switch(ext,
    "dta" = haven::read_dta(survey_path),
    "sav" = haven::read_sav(survey_path),
    "sas7bdat" = haven::read_sas(survey_path),
    stop("Unsupported survey file type: .", ext)
  )

  weight_col <- if (is.character(weights) && length(weights) == 1L) weights else character()
  weights_vec <- .fg_resolve_weights(weights, raw_lab)

  label_of <- function(v) tryCatch(attr(raw_lab[[v]], "label") %||% "", error = function(...) "")
  detect_by_label <- function(patterns) {
    labs <- vapply(names(raw_lab), label_of, "")
    names(raw_lab)[which(Reduce(`|`, lapply(patterns, function(p)
      grepl(p, labs, ignore.case = TRUE))))]
  }

  # Demographics: explicit, else auto-detect common fields by label.
  if (is.null(demographic_vars)) {
    pick1 <- function(p) { hit <- detect_by_label(p); if (length(hit)) hit[[1]] else NA_character_ }
    demographic_vars <- c(age = pick1("\\bage\\b"), gender = pick1(c("sex", "gender")),
                          education = pick1("educ"), race = pick1("race"),
                          income = pick1("income"))
    demographic_vars <- demographic_vars[!is.na(demographic_vars)]
  }
  # Survey vars: explicit, else any labeled var that is neither a demographic
  # nor the sampling-weight column, which is not something a respondent said.
  auto_survey <- is.null(survey_vars)
  if (auto_survey) {
    has_label <- vapply(names(raw_lab), function(v) nzchar(label_of(v)), logical(1))
    survey_vars <- setdiff(names(raw_lab)[has_label],
                           c(unname(demographic_vars), weight_col))
  }

  had_demographics <- length(demographic_vars) > 0L
  demographic_vars <- demographic_vars[!unname(demographic_vars) %in% weight_col]
  survey_vars <- survey_vars[!unname(survey_vars) %in% weight_col]
  if (had_demographics && !length(demographic_vars)) {
    stop("No usable `demographic_vars` remain after excluding the sampling-weight column.", call. = FALSE)
  }
  repeated <- c(unique(unname(demographic_vars)[duplicated(unname(demographic_vars))]),
                unique(unname(survey_vars)[duplicated(unname(survey_vars))]))
  if (length(repeated)) {
    warning("These variables are requested more than once and are rendered once, ",
            "under their first entry: ", paste(unique(repeated), collapse = ", "), ".",
            call. = FALSE)
  }
  demographic_vars <- demographic_vars[!duplicated(unname(demographic_vars))]
  survey_vars <- survey_vars[!duplicated(unname(survey_vars))]
  if (!any(unname(demographic_vars) %in% names(raw_lab))) {
    stop("None of `demographic_vars` are in the file.")
  }
  absent <- setdiff(c(unname(demographic_vars), unname(survey_vars)), names(raw_lab))
  if (length(absent)) {
    warning("These variables are not in the file and are left out of every persona: ",
            paste(absent, collapse = ", "), ".", call. = FALSE)
  }
  requested <- c(unname(demographic_vars), unname(survey_vars))
  # Identifiers never enter a persona: the columns named as identifiers and,
  # among automatically chosen items, variables that look like a case ID.
  identifier_vars <- unique(requested[.fg_is_identifier(requested)])
  if (auto_survey) {
    distinct <- Filter(function(v) {
      v %in% names(raw_lab) && .fg_distinct_in_every_row(raw_lab[[v]], v)
    }, setdiff(unname(survey_vars), identifier_vars))
    if (length(distinct)) {
      message("Left out of the personas as respondent identifiers, since their ",
              "values differ in every row of the file: ",
              paste(unlist(distinct), collapse = ", "),
              ". Name them in `survey_vars` to render them.")
      identifier_vars <- c(identifier_vars, unlist(distinct))
    }
  }
  unused <- list(`value_labels` = setdiff(unique(value_labels$variable), requested),
                 `scale_template` = setdiff(names(scale_template)[nzchar(names(scale_template))],
                                            requested))
  for (argument in names(unused)) {
    if (length(unused[[argument]])) {
      warning(sprintf("`%s` names variables that are not requested, so its entries for them are not used: %s.",
                      argument, paste(unused[[argument]], collapse = ", ")), call. = FALSE)
    }
  }

  # Each requested field and item: the text shown for it and where that text
  # comes from, then the rendering of every respondent's answer.
  fields <- rbind(
    .fg_field_keys(raw_lab, demographic_vars, "demographic"),
    .fg_field_keys(raw_lab, survey_vars, "item", question_wording))
  rendered <- lapply(seq_len(nrow(fields)), function(j) {
    v <- fields$variable[j]
    if (!v %in% names(raw_lab)) {
      return(.fg_dropped_rows(nrow(raw_lab), "the variable is not in the file", NA_character_))
    }
    if (v %in% identifier_vars) {
      out <- .fg_dropped_rows(nrow(raw_lab), "identifier column", NA_character_)
      out$code <- .fg_value_text(unclass(raw_lab[[v]]))
      return(out)
    }
    supplied <- if (!is.null(value_labels)) {
      value_labels[value_labels$variable == v, , drop = FALSE]
    }
    .fg_render_column(raw_lab[[v]], v, na_strings, supplied,
                      .fg_template_for(scale_template, v))
  })
  present <- fields[fields$variable %in% names(raw_lab) &
                      !fields$variable %in% identifier_vars, , drop = FALSE]
  .fg_question_conditions(present)
  cut <- present[present$question_source == "label" & nchar(present$question) == 80L, ,
                 drop = FALSE]
  if (nrow(cut)) {
    warning("Variable labels exactly 80 characters long, shown as the text for these ",
            "variables, may have been cut short: ", .fg_list_items(cut$variable),
            ". Supply `question_wording` for items and names for demographic fields.",
            call. = FALSE)
  }

  frame_of <- function(kind) {
    j <- which(fields$kind == kind & fields$variable %in% names(raw_lab))
    if (!length(j)) return(NULL)
    out <- as.data.frame(lapply(rendered[j], `[[`, "text"), stringsAsFactors = FALSE)
    names(out) <- fields$question[j]
    out
  }
  demo_df <- frame_of("demographic")
  survey_df <- frame_of("item")

  # `rows` selects among the file's own rows, so it is resolved before
  # respondents without any demographic value are left out; demographics and
  # survey answers are filtered by the same mask and never misalign.
  has_demo <- rowSums(!is.na(demo_df)) > 0
  selected <- .fg_resolve_rows(rows, demo_df, nrow(demo_df))
  n_left_out <- sum(selected & !has_demo)
  if (n_left_out > 0L) {
    message(sprintf(
      "%d %srespondent(s) have no demographic values and were left out.",
      n_left_out, if (is.null(rows)) "" else "selected "))
  }
  keep <- selected & has_demo
  if (!any(keep)) {
    stop(if (is.null(rows)) {
      "No respondent in the file has a value for any of `demographic_vars`."
    } else {
      "`rows` selected no respondents with demographic values."
    }, call. = FALSE)
  }
  demo_df <- demo_df[keep, , drop = FALSE]
  if (!is.null(survey_df)) survey_df <- survey_df[keep, , drop = FALSE]
  if (!is.null(weights_vec)) {
    weight_label <- attr(weights_vec, "weight_label")
    weights_vec <- weights_vec[keep]
    attr(weights_vec, "weight_label") <- weight_label
  }

  agents <- .fg_agents_from_frames(
    demo_df, survey_df, n_participants, config,
    rows = NULL, weights = weights_vec, .runner = .runner
  )
  source_rows <- which(keep)[attr(agents, "source_rows")]
  agents <- .fg_roster_provenance(agents, raw_lab, source_rows)
  report <- .fg_rendering_report(names(attr(agents, "source_rows")), source_rows,
                                 fields, rendered)
  .fg_rendering_conditions(.fg_check_report(report, agents))
  .fg_attach_report(agents, report)
}

# Resolve a `rows` selector to row positions in `df`, which has `n` rows. A
# predicate is evaluated once; its result, like a logical selector, must give
# one value per row, and NA counts as not selected, as in subset(), so that a
# predicate over a variable with missing values selects the rows where it is
# TRUE. Integer positions must be whole numbers between 1 and `n`; their order
# is kept and a repeated position counts once, so a selector cannot draw the
# same respondent twice.
.fg_row_indices <- function(rows, df, n) {
  if (is.null(rows)) return(seq_len(n))
  predicate <- is.function(rows)
  if (predicate) rows <- rows(df)
  if (predicate || is.logical(rows)) {
    label <- if (predicate) "A `rows` predicate" else "A logical `rows` selector"
    if (!is.logical(rows) || !is.null(dim(rows)) || length(rows) != n) {
      bad <- if (!is.logical(rows) || !is.null(dim(rows))) seq_len(max(n, length(rows))) else
        seq.int(min(n, length(rows)) + 1L, max(n, length(rows)))
      stop(label, if (predicate) " must return" else " must have",
           " one logical value per respondent; invalid positions: ",
           paste(utils::head(bad, 6L), collapse = ", "),
           ".", call. = FALSE)
    }
    return(which(rows))
  }
  valid_type <- is.numeric(rows) && !is.complex(rows) && !is.factor(rows) && is.null(dim(rows))
  bad <- if (valid_type) which(!is.finite(rows) | rows != floor(rows) | rows < 1 | rows > n) else seq_along(rows)
  if (!valid_type || length(bad)) {
    stop("`rows` must be whole numbers between 1 and the number of respondents; invalid values at position(s) ",
         paste(utils::head(bad, 6L), collapse = ", "), ".", call. = FALSE)
  }
  unique(as.integer(rows))
}

# The same selector as a logical mask over the `n` rows, in file order.
.fg_resolve_rows <- function(rows, df, n) {
  seq_len(n) %in% .fg_row_indices(rows, df, n)
}

# Validate sampling weights against every row of `data`, before any selection,
# and return them as doubles. `weights` is a column name or a vector aligned to
# the rows. Anything that is not a usable weight is refused with an error that
# names the column or rows, never coerced: a factor would sample by its codes,
# and a missing or negative weight would silently exclude a respondent. The
# returned vector carries a label for later messages.
.fg_resolve_weights <- function(weights, data) {
  if (is.null(weights)) return(NULL)
  label <- "`weights`"
  if (is.character(weights) && length(weights) == 1L &&
      !is.na(weights) && nzchar(weights)) {
    if (!weights %in% names(data)) {
      stop(sprintf("Weight column '%s' is not present in the input data.", weights), call. = FALSE)
    }
    label <- sprintf("Weight column '%s'", weights)
    weights <- data[[weights]]
  }
  if (!(typeof(weights) %in% c("integer", "double")) || is.factor(weights) ||
      !is.null(dim(weights))) {
    stop(label, " must be an integer or double vector; factors, text, logical values, and arrays are not sampling weights.",
         call. = FALSE)
  }
  if (length(weights) != nrow(data)) {
    stop(sprintf("%s has length %d; expected one weight for each of the %d respondents.",
                 label, length(weights), nrow(data)), call. = FALSE)
  }
  bad <- which(!is.finite(weights) | weights < 0)
  if (length(bad)) {
    stop(sprintf("%s contains missing, negative, or nonfinite weights at source row(s) %s.",
                 label, paste(utils::head(bad, 6L), collapse = ", ")), call. = FALSE)
  }
  if (!any(weights > 0)) stop(label, " must contain at least one positive weight.", call. = FALSE)
  out <- as.double(weights)
  attr(out, "weight_label") <- label
  out
}

# Columns that identify a respondent. They are recorded in a roster's
# `source_ids` and never rendered into a persona. A name is compared in lower
# case and without spaces or punctuation, so that "ID", "CaseID", "case_id",
# "Resp.ID", Qualtrics' "ResponseId", Prolific's "PROLIFIC_PID", MTurk's
# "workerId", and Pew's "QKEY" are identifiers. "pid" is not one: in survey
# data it usually holds party identification, an answer.
.fg_identifier_keys <- c("id", "caseid", "respondentid", "respid", "personaid", "uid",
                         "recordid", "rowid", "responseid", "participantid",
                         "subjectid", "userid", "prolificpid", "workerid", "caseno",
                         "qkey")

.fg_is_identifier <- function(names) {
  if (!length(names)) return(logical())
  names <- as.character(names)
  !is.na(names) & tolower(gsub("[[:space:][:punct:]]+", "", names)) %in% .fg_identifier_keys
}

# A record without its identifier fields; a record without names is kept.
.fg_without_identifiers <- function(record) {
  if (is.null(names(record))) return(record)
  record[!.fg_is_identifier(names(record))]
}

# Whether a survey variable looks like a case identifier: no value labels, no
# missing value, a different value in every row, and values that are codes
# (whole numbers, or text without spaces, which leaves out open-ended
# answers). In a small file, where ages or amounts can differ in every row by
# chance, the variable's name or label must also read as an identifier.
.fg_distinct_in_every_row <- function(x, name = "") {
  labels <- attr(x, "labels", exact = TRUE)
  if (length(labels)) return(FALSE)
  v <- as.vector(unclass(x))
  if (length(v) < 2L || anyNA(v) || anyDuplicated(v)) return(FALSE)
  codes <- if (is.numeric(v)) all(is.finite(v) & v == floor(v)) else
    is.character(v) && !any(grepl("\\s", v))
  if (!codes) return(FALSE)
  label <- attr(x, "label", exact = TRUE)
  words <- tolower(paste(c(name, if (is.character(label)) label), collapse = " "))
  id_like <- grepl("(^|[^a-z])(id|ids|caseid|case|respondent|serial|uuid)([^a-z]|$)", words)
  length(v) >= 30L || id_like
}

# Report rows for identifier columns left out of the personas.
.fg_mark_identifiers <- function(report) {
  hit <- .fg_is_identifier(report$variable) & report$status == "dropped"
  report$reason[hit] <- "identifier column"
  report$issue[hit] <- NA_character_
  report
}

# Record on a roster which rows of `data` its participants were drawn from
# (`source_rows`, named by agent ID) and, when `data` has identifier columns,
# their identifiers (`source_ids`). The moderator is not a respondent and is
# left out of both.
.fg_roster_provenance <- function(agents, data, rows) {
  ids <- names(agents)[!vapply(agents, function(a) isTRUE(a$is_moderator), logical(1))]
  attr(agents, "source_rows") <- stats::setNames(as.integer(rows), ids)
  columns <- names(data)[.fg_is_identifier(names(data))]
  if (length(columns)) {
    source_ids <- as.data.frame(data[rows, columns, drop = FALSE])
    rownames(source_ids) <- ids
    attr(agents, "source_ids") <- source_ids
  }
  agents
}

# A frame taken from anes_2024_personas by base subsetting (`[`, subset())
# loses the attributes that give its question wording and demographic
# fields. When a frame has no dictionary and every column is a column of the
# bundled data, the dictionary rows and demographic fields of its columns
# are restored from the package's copy, with a message.
.fg_restore_anes_attributes <- function(data) {
  if (!is.null(attr(data, "dictionary")) || !ncol(data)) return(data)
  ref <- FocusGroup::anes_2024_personas
  if (!all(names(data) %in% names(ref))) return(data)
  dict <- attr(ref, "dictionary")
  attr(data, "dictionary") <- dict[dict$handle %in% names(data), , drop = FALSE]
  if (is.null(attr(data, "demographic_fields"))) {
    attr(data, "demographic_fields") <- intersect(attr(ref, "demographic_fields"),
                                                  names(data))
  }
  message(paste(
    "The frame has columns of anes_2024_personas but not its dictionary, which",
    "base subsetting drops; the question wording and demographic fields of its",
    "columns were taken from the package's copy of anes_2024_personas."))
  data
}

#' Create agents from an in-memory data frame of respondents
#'
#' Creates agents like [create_agents_from_survey()], using a data frame in
#' memory (for example, [anes_2024_personas]). Demographic columns are shown
#' as background; the remaining columns are shown as survey responses. If the
#' frame has a `dictionary` attribute (see [LLMR::llm_persona_split()]),
#' the function uses its question text wherever the dictionary lists a column.
#' It uses column names for other fields. For a subset of [anes_2024_personas]
#' without its dictionary, the function can restore the dictionary and
#' demographic fields from the package's copy.
#'
#' Columns whose names identify respondents (`id`, `caseid`, `respondent_id`,
#' `respid`, `persona_id`, `uid`, `record_id`, `row_id`, `ResponseId`,
#' `participant_id`, `subject_id`, `user_id`, `PROLIFIC_PID`, `workerId`,
#' `caseno`, or `QKEY`, in any case and with or without spaces or
#' punctuation, as in `ID`, `CaseID`, or `resp_id`) are not shown in personas.
#' They are kept in the `source_ids` attribute and listed as dropped in the
#' rendering report for respondent data. [create_agents()] keeps supplied
#' identifiers in the agent's data fields. A column named in `weights` stays
#' out of the persona. The function also skips `ideology_score` when selecting
#' survey items.
#'
#' Values are shown according to their column:
#' * A column with value labels (class `haven_labelled`, as returned by
#'   [haven::read_dta()] and [haven::read_sav()]) follows the rules under
#'   Rendering answers in [create_agents_from_survey()]. A code is shown as
#'   its label; a number between labeled endpoints of a scale uses the
#'   sentence in `scale_template`; missing-data labels and negative codes
#'   without labels are left out; and fields that hold numbers are shown as
#'   numbers. The same warnings are given, and the answers read as they do
#'   when the same data are read from a file by [create_agents_from_survey()].
#'   SPSS user-defined missing values, which [haven::read_sav()] keeps with
#'   `user_na = TRUE`, are left out.
#' * Text and factor values are shown as given, except missing-data labels.
#'   These follow the same rule as value labels (see Rendering answers in
#'   [create_agents_from_survey()]). A value is a missing-data label if it
#'   matches `na_strings` and starts with a negative code or one of 90 and
#'   above ("-9. Refused", "\[-9\] Refused" as [haven::as_factor()] writes
#'   it with `levels = "both"`, "97. Refused"), or if it says nothing beyond
#'   the matched wording ("Refused to answer", "I don't know", "Don't know
#'   (VOL)"). Answers that use such words ("I keep missing the bus", "My
#'   landlord refused to fix the heat", "2. Refused to take sides") are kept.
#' * Numbers are shown in full ("100000"); `na_strings` does not apply to them.
#'
#' The rendering report records every value left out and its reason. A message
#' names the columns with missing-data labels or codes left out. An `NA` is
#' left out without a message.
#'
#' A frame of class `silicon_panel`, or one with both `persona` and
#' `persona_id` columns, is treated as a pre-rendered persona panel. Its
#' `persona` text becomes each participant's direct persona description;
#' `persona` and `persona_id` are not shown as survey answers. LLMRpanel is
#' not required.
#'
#' @param data A data frame, one respondent per row.
#' @param n_participants Integer number of participants (excludes the moderator).
#' @param config An explicit `LLMR::llm_config` for all agents.
#' @param demographic_cols Character vector of columns to render as demographics.
#'   Defaults to the `data`'s `"demographic_fields"` attribute when present,
#'   or a small set of common demographic column names found in `data`.
#' @param rows,weights See [create_agents_from_survey()]. Here `rows` refers to
#'   the rows of `data`, and a predicate receives a demographics frame. Its
#'   columns are named as they appear in the personas and contain the text
#'   shown for each field. Integer positions are kept in the order given.
#' @param na_strings Character vector of regular expressions, matched ignoring
#'   case, that mark a text or factor value, or a value label, as missing, as
#'   in [create_agents_from_survey()]. The default is
#'   [fg_default_na_strings()]; `character()` disables pattern matching.
#'   The other missing-value rules still apply.
#' @param scale_template The sentence that states an answer on a scale whose
#'   endpoints alone are labeled, for columns with value labels; see
#'   [create_agents_from_survey()]. Templates are named by column.
#' @param .runner Optional function used instead of live model calls and stored
#'   on every agent.
#' @details
#' The draw samples without replacement. At each draw a respondent's
#' chance of selection is proportional to their weight among the remaining
#' respondents. A respondent's chance of appearing in the sample can be lower
#' than their share of the eligible weight multiplied by `n_participants`.
#' Weights have no effect when the sample includes all eligible respondents.
#' The function warns if you supply weights for that sample.
#' [create_agents_from_survey()] describes how the function checks weights.
#'
#' @return A named list of `FGAgent` objects (participants + moderator), keyed
#'   by agent ID, with the `source_rows` and `source_ids` attributes described
#'   in [create_agents_from_survey()]; here the positions refer to the rows of
#'   `data`. Unless the frame is a pre-rendered persona panel, the list also
#'   carries a `rendering_report` attribute recording, for each participant
#'   and rendered field, the value shown or the reason it was left out; see
#'   [persona_rendering_report()].
#' @examples
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b",
#'                         api_key = LLMR::llm_api_key_env("GROQ_API_KEY"))
#' agents <- create_agents_from_data(
#'   anes_2024_personas, n_participants = 6, config = cfg
#' )
#' agents$P1$persona_description
#' @export
create_agents_from_data <- function(data, n_participants, config,
                                    demographic_cols = NULL,
                                    rows = NULL, weights = NULL,
                                    na_strings = fg_default_na_strings(),
                                    scale_template = .fg_default_scale_template,
                                    .runner = NULL) {
  stopifnot(is.data.frame(data))
  .fg_validate_config(config)
  na_strings <- .fg_check_na_strings(na_strings)
  scale_template <- .fg_check_template(scale_template)
  data <- .fg_restore_anes_attributes(data)

  wv <- .fg_resolve_weights(weights, data)

  is_silicon_panel <- inherits(data, "silicon_panel") ||
    all(c("persona", "persona_id") %in% names(data))
  if (is_silicon_panel && !"persona" %in% names(data)) {
    stop("A `silicon_panel` frame must contain a `persona` column.", call. = FALSE)
  }
  direct_personas <- if (is_silicon_panel) as.character(data$persona) else NULL
  if (!is.null(direct_personas) &&
      (anyNA(direct_personas) || any(!nzchar(trimws(direct_personas))))) {
    stop("The `persona` column must contain non-empty text for every row.",
         call. = FALSE)
  }
  reserved_panel_cols <- if (is_silicon_panel) c("persona", "persona_id") else character()

  if (is.null(demographic_cols)) {
    demographic_cols <- attr(data, "demographic_fields")
  }
  if (is.null(demographic_cols)) {
    common <- c("age", "sex", "gender", "education", "race/ethnicity", "race",
                "marital status", "household income", "income", "religion",
                "census region", "region", "community type", "employment status",
                "home ownership", "children in household", "union household",
                "military service", "attention to politics")
    demographic_cols <- intersect(common, names(data))
  }
  # a sampling-weight column and a score/sort column are not persona facts,
  # and an identifier column would show the respondent's ID to the agents
  weight_col <- if (is.character(weights) && length(weights) == 1L) weights else character(0)
  id_cols <- setdiff(names(data)[.fg_is_identifier(names(data))],
                     c(reserved_panel_cols, weight_col))
  id_kinds <- ifelse(id_cols %in% demographic_cols, "demographic", "item")
  demographic_cols <- setdiff(intersect(demographic_cols, names(data)),
                              c(reserved_panel_cols, weight_col, id_cols))
  drop_cols <- intersect(c("ideology_score", weight_col), names(data))
  survey_cols <- setdiff(names(data), c(demographic_cols, drop_cols,
                                        reserved_panel_cols, id_cols))

  unused <- setdiff(names(scale_template)[nzchar(names(scale_template))], names(data))
  if (length(unused)) {
    warning("`scale_template` names columns that are not in `data`, so its entries ",
            "for them are not used: ", paste(unused, collapse = ", "), ".", call. = FALSE)
  }

  # A dictionary maps column names to the questions shown in the persona.
  dict <- attr(data, "dictionary")
  relabel <- function(cols) {
    if (is.null(dict) || !all(c("handle", "question") %in% names(dict))) return(cols)
    q <- dict$question[match(cols, dict$handle)]
    ifelse(is.na(q), cols, q)
  }

  field_keys <- function(cols, kind) {
    question <- relabel(cols)
    data.frame(kind = rep(kind, length(cols)), variable = cols,
               question = .fg_distinct_keys(question, cols, if (kind == "item")
                 "survey items" else "demographic fields"),
               question_source = ifelse(question == cols, "variable", "dictionary"),
               stringsAsFactors = FALSE)
  }
  fields <- rbind(field_keys(demographic_cols, "demographic"),
                  field_keys(survey_cols, "item"))

  # The answer text of every field, by the rules of the survey renderer for
  # labelled columns and as given otherwise. A pre-rendered panel brings its
  # own persona text; its columns are kept as given, as reporting fields.
  rendered <- lapply(fields$variable, function(variable) {
    col <- data[[variable]]
    if (is_silicon_panel) {
      text <- .fg_value_text(col)
      text[!nzchar(text)] <- NA
      return(list(text = text))
    }
    out <- if (inherits(col, "haven_labelled")) {
      .fg_user_missing(.fg_render_column(col, variable, na_strings, NULL,
                                         .fg_template_for(scale_template, variable)), col)
    } else if (is.character(col) || is.factor(col)) {
      .fg_render_plain(as.character(col), na_strings)
    } else {
      .fg_render_plain(col, character())
    }
    # An NA is the frame's own record of a missing value; it is reported as
    # dropped but not announced.
    out$issue[out$reason %in% "no value"] <- NA_character_
    out
  })
  frame_of <- function(kind) {
    j <- which(fields$kind == kind)
    if (!length(j)) return(data.frame(row.names = seq_len(nrow(data))))
    out <- as.data.frame(lapply(rendered[j], `[[`, "text"), stringsAsFactors = FALSE)
    names(out) <- fields$question[j]
    out
  }
  demo_df <- frame_of("demographic")
  survey_df <- if (length(survey_cols)) frame_of("item") else NULL

  agents <- .fg_agents_from_frames(
    demo_df, survey_df, n_participants, config,
    rows = rows, weights = wv,
    direct_persona_descriptions = direct_personas,
    .runner = .runner
  )
  agents <- .fg_roster_provenance(agents, data, attr(agents, "source_rows"))
  if (is_silicon_panel) return(agents)

  # The report records each value as shown or, with the reason, as dropped.
  # Identifier columns are recorded as dropped.
  if (length(id_cols)) {
    fields <- rbind(fields, data.frame(
      kind = id_kinds, variable = id_cols, question = id_cols,
      question_source = "variable", stringsAsFactors = FALSE))
    rendered <- c(rendered, lapply(id_cols, function(col) {
      out <- .fg_dropped_rows(nrow(data), "identifier column", NA_character_)
      out$code <- .fg_value_text(data[[col]])
      out
    }))
  }
  source_rows <- attr(agents, "source_rows")
  report <- .fg_rendering_report(names(source_rows), source_rows, fields, rendered)
  .fg_rendering_conditions(.fg_check_report(report, agents), source = "data")
  .fg_attach_report(agents, report)
}

 
