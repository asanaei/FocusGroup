#' @import R6
#' @importFrom LLMR call_llm_robust llm_config
NULL

#' FGAgent Class
#'
#' Represents an agent (participant or moderator) in a focus group simulation.
#' Each agent has a unique ID, a persona, an LLM configuration, and methods to
#' generate utterances and express a desire to speak.
#'
#' @field id Character. Unique identifier for the agent.
#' @field persona_description Character. Description of the agent's persona,
#'   derived from demographics, survey responses, or direct input.
#' @field communication_style_instruction Character. An instruction about the
#'   agent's communication style, to be included in prompts.
#' @field config An `llm_config` object (from the `LLMR` package) specifying the
#'   LLM provider, model, API key, and other parameters for this agent.
#' @field .runner `NULL` or a function used instead of live model calls. It
#'   receives a data frame with `config` and `messages` list-columns and returns
#'   those rows with at least `response_text`.
#' @field is_moderator Logical. `TRUE` if the agent is the moderator, `FALSE`
#'   otherwise.
#' @field history List. The agent's utterances during the simulation.
#' @field tokens_sent_agent Numeric. Tokens sent by this agent's calls, as
#'   reported; calls that reported no count add nothing.
#' @field tokens_received_agent Numeric. Tokens received by this agent's calls,
#'   as reported.
#' @field tokens_total_agent Numeric. Total tokens across this agent's calls,
#'   using each call's reported total or, if absent, its sent and received
#'   counts.
#' @field usage_unknown_agent Numeric. Number of this agent's calls with
#'   incomplete usage. When positive, the three token fields are lower bounds.
#'   `NA` when the number cannot be determined.
#'
#' @section Customizing Agents:
#' \itemize{
#'   \item **Per-Agent LLM Configuration**: Each agent is initialized with its
#'     own `llm_config` in the `config` field. Agents can use different LLMs,
#'     temperatures, or providers.
#'   \item **Persona Definition**: The `agent_details` contain `demographics`,
#'     `survey_responses`, `direct_persona_description`, and/or
#'     `communication_style`. The agent uses these fields to write its
#'     persona and communication instructions.
#'   \item **Subclassing**: Inherit from `FGAgent` to override methods or add
#'     fields.
#' }
#'
#' @return An R6 generator. `FGAgent$new(id, agent_details, config,
#'   is_moderator = FALSE, .runner = NULL)` returns an `FGAgent`;
#'   [create_agents()] and related functions construct complete rosters.
#' @examples
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b",
#'                         api_key = LLMR::llm_api_key_env("GROQ_API_KEY"))
#' a <- FGAgent$new(
#'   id = "P1",
#'   agent_details = list(direct_persona_description = "A retired teacher."),
#'   config = cfg)
#' a$persona_description
#' @export
FGAgent <- R6::R6Class("FGAgent",
  public = list(
    id = NULL,
    persona_description = NULL,
    communication_style_instruction = NULL,
    config = NULL,
    .runner = NULL,
    #' @field role Character. "moderator" or "participant" for convenience in reports.
    role = NULL,
    #' @field demographics Named list of demographic fields for the persona.
    demographics = NULL,
    #' @field survey_responses Named list of survey answers for the persona.
    survey_responses = NULL,
    #' @field handle Character or `NULL`. The label under which this agent
    #'   appears in the discussion and by which it recognizes its own turns,
    #'   set by [FocusGroup] from its `handles`; `NULL` outside a session,
    #'   when `id` is used.
    handle = NULL,
    is_moderator = FALSE,
    history = list(),
    tokens_sent_agent = 0,
    tokens_received_agent = 0,
    tokens_total_agent = 0,
    usage_unknown_agent = 0,

    #' @description Create a participant or moderator.
    #' @param id Character. A unique identifier for the agent.
    #' @param agent_details List. Contains information to build the agent's persona.
    #'   Can include:
    #'   \itemize{
    #'     \item `demographics`: A named list of demographic attributes (e.g., `list(age = 30, occupation = "teacher")`).
    #'     \item `survey_responses`: A named list of survey questions and answers.
    #'     \item `direct_persona_description`: A character string to be used directly as the persona. Overrides demographics/survey if provided.
    #'     \item `communication_style`: A character string describing the agent's communication style (e.g., "analytical and direct", "empathetic and story-driven").
    #'   }
    #'   If `is_moderator` is `TRUE` and no specific details are provided, a default moderator persona is used.
    #' @param config An `llm_config` object from `LLMR::llm_config()`. It may be
    #'   `NULL` only for an analysis-only agent that will not generate output.
    #' @param is_moderator Logical. `TRUE` if this agent is the moderator, `FALSE` otherwise.
    #' @param .runner `NULL` uses live LLMR calls; a function is used instead of
    #'   live model calls.
    initialize = function(id, agent_details, config, is_moderator = FALSE,
                          .runner = NULL) {
      if (!is.character(id) || length(id) != 1 || nchar(id) == 0) {
        stop("Agent 'id' must be a non-empty character string.")
      }
      if (!is.list(agent_details)) {
        stop("'agent_details' must be a list.")
      }
      if (!is.null(config) && !inherits(config, "llm_config")) {
        stop("'config' must be NULL or an 'llm_config' object from LLMR::llm_config().")
      }
      if (!is.null(.runner) && !is.function(.runner)) {
        stop("'.runner' must be NULL or a function.")
      }

      self$id <- id
      self$config <- config
      self$.runner <- .runner
      self$is_moderator <- is_moderator
      self$role <- if (is_moderator) "moderator" else "participant"
      self$demographics <- agent_details$demographics %||% list()
      self$survey_responses <- agent_details$survey_responses %||% list()
      self$history <- list()
      self$tokens_sent_agent <- 0
      self$tokens_received_agent <- 0
      self$tokens_total_agent <- 0
      self$usage_unknown_agent <- 0

      private$details <- agent_details
      persona_elements <- agent_details$rendered %||%
        private$construct_persona_elements(agent_details, is_moderator)
      private$templates <- agent_details$templates
      private$rendered <- persona_elements
      self$persona_description <- persona_elements$description
      self$communication_style_instruction <- persona_elements$style_instruction

      if (is.null(self$persona_description) || nchar(trimws(self$persona_description)) == 0) {
        stop(paste("Persona description for agent", id, "could not be established or is empty."))
      }
    },

    #' @description Generate an utterance for the agent.
    #' @param topic Character. The current discussion topic.
    #' @param conversation_history_string Character. Formatted string of recent conversation history.
    #' @param utterance_prompt_template Character. The prompt template to use.
    #' @param max_tokens_utterance Optional token limit when the configuration
    #'   has none. A capped empty or cut-off reply gets one retry with a
    #'   larger limit. An uncapped incomplete reply stops the turn.
    #' @param current_moderator_question Character. The current question posed by the moderator.
    #' @param conversation_summary_so_far Character. A summary of earlier parts of the conversation.
    #' @param current_phase Character. The current phase of the focus group (e.g., "icebreaker", "exploration").
    #' @param conversation_log List of turns with speakers labeled by handle.
    #'   The agent reads its own turns as `assistant` messages and the other
    #'   speakers' turns as labeled `user` messages. It matches its turns by
    #'   handle or, if it has no handle, by ID. The agent receives one user
    #'   message when the log is `NULL` or when the template contains a
    #'   conversation history or persona placeholder. In a session, that
    #'   message starts by naming the participant's handle.
    #' @param template_values Additional values for moderator templates.
    #' @param standing_rules Character or NULL. The system-message standing rules
    #'   (persona-anchoring, safety, etc.) for the role-flipped path; `NULL` uses a
    #'   built-in default appropriate to the agent's role.
    #' @param self_state Logical. If `TRUE` (default), a compact "points you have
    #'   already made" digest of the agent's own prior turns is added to the system
    #'   message for participant turns in roleflip mode. See
    #'   `self_state_header` in [get_default_prompt_templates()].
    #' @param call_params Optional named list of model parameters written over
    #'   the agent's configuration for this utterance and its retry, such as
    #'   `list(reasoning_effort = "low")`.
    #' @return A list with `text` (the generated utterance) and `meta` (a list
    #'   of call metadata: `response_id`, `finish_reason`, `sent_tokens`,
    #'   `rec_tokens`, `total_tokens`, `usage_unknown`, `duration_s`,
    #'   `provider`, `model`, and `metadata`). The token counts cover the first call and,
    #'   when the reply was incomplete, its retry; each is `NA` unless every
    #'   one of those calls reported it, and `usage_unknown` counts the calls
    #'   whose usage was incomplete. The other fields describe the final reply.
    #'   A label the agent wrote for itself at the start of the reply, such as
    #'   `P3:` or `**MOD:**`, is removed from `text`, and `metadata` then
    #'   holds `self_label_removed = TRUE`; another speaker's label is kept.
    #'   A short opening self-introduction ("As a retired nurse, ") is
    #'   removed too, and `metadata` then holds `preamble_removed = TRUE`; a
    #'   longer opening clause, or one that is part of the statement, is kept.
    #'   The agent's token fields are updated even when the retry fails.
    generate_utterance = function(topic,
                                  conversation_history_string,
                                  utterance_prompt_template,
                                  max_tokens_utterance = NULL,
                                  current_moderator_question = "N/A",
                                  conversation_summary_so_far = "N/A",
                                  current_phase = "discussion",
                                  conversation_log = NULL,
                                  standing_rules = NULL,
                                  self_state = TRUE,
                                  call_params = NULL, template_values = list()) {

      if (is.null(self$config)) {
        stop("An explicit config is required to generate an utterance.", call. = FALSE)
      }

      templates <- self$prompt_templates %||% get_default_prompt_templates()
      prompt_values <- list(
        persona_description = self$persona_description,
        communication_style_instruction = self$communication_style_instruction %||% "",
        topic = topic,
        conversation_history = conversation_history_string %||% templates$empty_segment,
        current_moderator_question = current_moderator_question %||% "N/A",
        conversation_summary_so_far = conversation_summary_so_far %||% "N/A",
        current_phase = current_phase
      )
      # Remove an empty topic line before inserting any conversation text.
      if (is.null(topic) || !nzchar(trimws(topic))) {
        utterance_prompt_template <- gsub("(?mi)^.*\\b(main topic|focus group topic)\\b.*$", "", utterance_prompt_template, perl = TRUE)
        utterance_prompt_template <- gsub("\n{3,}", "\n\n", utterance_prompt_template)
        utterance_prompt_template <- sub("^(\n)+", "", utterance_prompt_template)
      }

      final_prompt <- replace_placeholders(utterance_prompt_template, c(prompt_values, template_values))
      current_config <- .fg_with_params(self$config, call_params, max_tokens_utterance)

      # Templates with history or persona placeholders put that content in
      # one user message. A turn instruction uses separate messages for context.
      legacy_template <- grepl("\\{\\{(conversation_history|persona_description)\\}\\}",
                               utterance_prompt_template)
      if (legacy_template || is.null(conversation_log)) {
        msgs <- .fg_flat_messages(self, final_prompt)
      } else {
        transcript <- .fg_log_to_transcript(conversation_log)
        own <- .fg_agent_label(self)
        sys_text <- paste(c(
          self$persona_description,
          .fg_handle_sentence(self),
          self$communication_style_instruction %||% "",
          if (!is.null(conversation_summary_so_far) &&
              nzchar(conversation_summary_so_far) &&
              !identical(conversation_summary_so_far, "N/A"))
            replace_placeholders(templates$earlier_summary, list(summary = conversation_summary_so_far)),
          standing_rules %||% if (self$is_moderator) templates$moderator_rules else templates$participant_rules
        ), collapse = "\n\n")
        instruction <- final_prompt   # the filled template = this turn's task/question
        ss <- if (isTRUE(self_state) && !self$is_moderator)
          .fg_self_state(transcript, own, header = templates$self_state_header) else NULL
        msgs <- .fg_build_agent_messages(transcript, own, sys_text,
                                         instruction = instruction, self_state = ss, templates = templates)
      }

      usage <- .fg_usage_recorder()
      on.exit(.fg_add_agent_usage(self, usage$value()), add = TRUE)
      call_type <- if (isTRUE(self$is_moderator)) "moderator" else "participant"
      reply <- .fg_reply(current_config, msgs, self$.runner, usage$add, call_type,
        replace_placeholders(templates$utterance_retry,
                             list(current_moderator_question = current_moderator_question)),
        self$id, labels = .fg_self_labels(self))
      utterance_text <- reply$text
      final_response_obj <- reply$response

      observed <- usage$value()
      meta <- list(
        response_id   = .fg_response_field(final_response_obj, "response_id", NA_character_),
        finish_reason = .fg_response_finish(final_response_obj),
        sent_tokens   = .fg_message_count(observed, "sent"),
        rec_tokens    = .fg_message_count(observed, "rec"),
        total_tokens  = .fg_message_count(observed, "total"),
        usage_unknown = observed$unknown,
        duration_s    = .fg_response_field(final_response_obj, "duration_s", NA_real_),
        provider      = self$config$provider %||% NA_character_,
        model         = self$config$model %||% NA_character_,
        metadata      = reply$metadata
      )

      self$history <- c(self$history, list(list(topic = topic, text = utterance_text, timestamp = Sys.time(), phase = current_phase)))
      return(list(text = utterance_text, meta = meta))
    },

    #' @description Get the agent's "desire to talk" score.
    #' This method queries the LLM to rate how strongly the agent feels the need to
    #' contribute to the discussion at the current moment.
    #' @param topic Character. The current discussion topic.
    #' @param conversation_history_string Character. Formatted string of recent conversation history.
    #' @param desire_prompt_template Character. The prompt template to use for this query.
    #' @param max_tokens_desire Optional limit for a desire score when the
    #'   configuration has none.
    #' @param current_moderator_question Character. The current question posed by the moderator.
    #' @param last_speaker_id Character. The label of the agent who spoke last,
    #'   as the agents see it.
    #' @param last_utterance_text Character. The text of the last utterance.
    #' @param conversation_log List of turns with speakers labeled by handle.
    #'   The agent reads its own turns as `assistant` messages. It receives one
    #'   user message when the log is `NULL` or when the template contains a
    #'   conversation history or persona placeholder.
    #' @param max_tokens_retry Optional limit for a second attempt. A capped
    #'   empty or cut-off reply gets one retry. The limit doubles if this
    #'   value does not exceed the first limit.
    #' @param call_params Optional named list of model parameters written over
    #'   the agent's configuration for these calls, such as
    #'   `list(reasoning_effort = "low")`.
    #' @return Numeric. A score from 0 (no desire) to 10 (very strong desire),
    #'   read from the reply's final answer only: reasoning the provider
    #'   returns separately, or that the model writes inside `<think>` tags or
    #'   the gpt-oss channel markup, is never read. A reply that cannot be read
    #'   as a score is an error; the usage of the calls made, including a
    #'   retry, is recorded on the agent first. The configuration's
    #'   temperature, when it sets one, is used; none is added when it does
    #'   not.
    get_need_to_talk = function(topic,
                                conversation_history_string,
                                desire_prompt_template,
                                max_tokens_desire = NULL,
                                current_moderator_question = "N/A",
                                last_speaker_id = "N/A",
                                last_utterance_text = "N/A",
                                conversation_log = NULL,
                                max_tokens_retry = NULL,
                                call_params = NULL) {
      if (is.null(self$config)) {
        stop("An explicit config is required for desire scoring.", call. = FALSE)
      }
      templates <- self$prompt_templates %||% get_default_prompt_templates()
      prompt_values <- list(
        persona_description = self$persona_description,
        topic = topic,
        conversation_history = conversation_history_string %||% templates$empty_segment,
        current_moderator_question = current_moderator_question %||% "N/A",
        last_speaker_id = last_speaker_id %||% templates$another_participant,
        last_utterance_text = last_utterance_text %||% templates$no_utterance
      )
      final_prompt <- replace_placeholders(desire_prompt_template, prompt_values)

      current_config <- .fg_with_params(self$config, call_params, max_tokens_desire)

      # Assistant messages let the agent recognize its own prior turns when
      # rating its wish to speak. Templates that inline context stay flat.
      legacy_template <- grepl("\\{\\{(conversation_history|persona_description)\\}\\}",
                               desire_prompt_template)
      if (legacy_template || is.null(conversation_log)) {
        desire_msgs <- .fg_flat_messages(self, final_prompt)
      } else {
        transcript <- .fg_log_to_transcript(conversation_log)
        desire_msgs <- .fg_build_agent_messages(transcript, .fg_agent_label(self),
                                                .fg_desire_system_text(self),
                                                instruction = final_prompt,
                                                self_state = NULL, templates = templates)
      }

      usage <- .fg_usage_recorder()
      on.exit(.fg_add_agent_usage(self, usage$value()), add = TRUE)
      reply <- .fg_reply(current_config, desire_msgs, self$.runner, usage$add, "desire",
                         templates$desire_retry, self$id, retry = max_tokens_retry)
      sc <- parse_score_0_10(reply$text)
      if (is.na(sc)) {
        problem <- "Desire scoring returned no valid score from 0 to 10."
        .fg_note_call(reply$response, error = problem)
        stop(problem, call. = FALSE)
      }
      .fg_note_call(reply$response, score = as.numeric(sc))
      as.numeric(sc)
    },

    #' @description Answer a private question put by the researcher. The
    #'   agent reads its persona, standing rules, and discussion history. The
    #'   question comes last. The method returns the answer without adding it
    #'   to the discussion or the agent's `history`.
    #' @param question Character. The question.
    #' @param conversation_log List. The discussion so far, with speakers under
    #'   the labels this agent is to see.
    #' @param topic Character or NULL. The session topic, available to the
    #'   template as `{{topic}}`.
    #' @param template Character. The instruction template; `{{probe_question}}`
    #'   is replaced by the question.
    #' @param max_tokens Integer or NULL. The budget; `NULL` uses the
    #'   configuration's limit if it has one.
    #' @param conversation_summary Character or NULL. A summary of earlier
    #'   discussion to add to the system message.
    #' @param call_params Optional named list of model parameters written over
    #'   the configuration for this call.
    #' @param scale Optional two whole numbers, `c(lo, hi)`. When given, the
    #'   answer is read as one number on that scale, and an answer from which
    #'   none can be read is followed by one re-ask (see [fg_probe()]).
    #' @param language Language of the answer, as for [fg_probe()].
    #' @param reask_template Character or NULL. The re-ask, with placeholders
    #'   `{{lo}}`, `{{hi}}`, and `{{probe_question}}`; `NULL` uses
    #'   `participant_probe_reask` of [get_default_prompt_templates()].
    #' @return A list with `answer` (the final answer, trimmed, or `NA` when
    #'   the reply is empty or cut off after any permitted retry), `raw_text`
    #'   (the reply as returned), `finish_reason`, `call_id` (the call's
    #'   position in the session's call record, or `NA` outside a session),
    #'   `value` (the number read from the answer on `scale`, or `NA`),
    #'   `checks` (a note for an inapplicable language check), and
    #'   `attempts` (the number of calls made). After a re-ask that returned
    #'   text, `answer`, `raw_text`, `finish_reason`, and `call_id` describe
    #'   the re-ask.
    answer_probe = function(question, conversation_log, topic = NULL,
                            template = "{{probe_question}}", max_tokens = NULL,
                            conversation_summary = NULL, call_params = NULL,
                            scale = NULL, reask_template = NULL, language = "en") {
      if (is.null(self$config)) {
        stop("An explicit config is required to answer a probe.", call. = FALSE)
      }
      templates <- self$prompt_templates %||% get_default_prompt_templates()
      if (!is.null(scale)) {
        reask <- replace_placeholders(
          reask_template %||% templates$participant_probe_reask,
          list(lo = .fg_number_text(scale[[1]]), hi = .fg_number_text(scale[[2]]),
               probe_question = question, topic = topic %||% ""))
      }
      instruction <- replace_placeholders(
        template, list(probe_question = question, topic = topic %||% ""))
      transcript <- .fg_log_to_transcript(conversation_log)
      sys_text <- paste(c(
        self$persona_description,
        .fg_handle_sentence(self),
        self$communication_style_instruction %||% "",
        if (!is.null(conversation_summary) && nzchar(conversation_summary) &&
            !identical(conversation_summary, "N/A"))
          replace_placeholders(templates$earlier_summary, list(summary = conversation_summary)),
        if (self$is_moderator) templates$moderator_rules else templates$participant_rules
      ), collapse = "\n\n")
      msgs <- .fg_build_agent_messages(transcript, .fg_agent_label(self), sys_text,
                                       instruction = instruction, self_state = NULL, templates = templates)
      config <- .fg_with_params(self$config, call_params, max_tokens)
      usage <- .fg_usage_recorder()
      on.exit(.fg_add_agent_usage(self, usage$value()), add = TRUE)
      reply <- .fg_reply(config, msgs, self$.runner, usage$add, "probe",
                         templates$probe_retry, self$id)
      attempts <- reply$attempt
      value <- NA_real_
      checks <- character()
      if (!is.null(scale) && !is.na(reply$text)) {
        read <- function(text) {
          number <- .fg_parse_number(text, scale[[1]], scale[[2]], language)
          checks <<- attr(number, "check") %||% checks
          as.numeric(number)
        }
        value <- read(reply$text)
        if (is.na(value)) {
          follow_up <- LLMR::ensure_alternating_messages(c(
            reply$messages, list(list(role = "assistant", content = reply$text),
                                 list(role = "user", content = reask))))
          second <- .fg_reply(reply$config, follow_up, self$.runner, usage$add, "probe",
                              templates$probe_retry, self$id, attempt = attempts + 1L,
                              allow_retry = FALSE)
          attempts <- second$attempt
          if (!is.na(second$text)) {
            reply <- second
            value <- read(reply$text)
          }
        }
      }
      if (length(checks)) warning("Probe for ", self$id, ": ", checks, ".", call. = FALSE)
      response <- reply$response
      handle <- attr(response, "focusgroup_call", exact = TRUE)
      list(answer = reply$text, checks = checks,
           raw_text = .fg_raw_text(response),
           finish_reason = .fg_response_finish(response),
           call_id = as.integer(if (is.null(handle)) NA_integer_ else handle$index %||% NA_integer_),
           value = value, attempts = attempts)
    }
  ),

  active = list(
    #' @field persona_source How to render this agent for another session.
    #'   A supplied description stays as written.
    persona_source = function() {
      d <- private$details
      kind <- if (!identical(self$persona_description, private$rendered$description)) "direct" else
        if (isTRUE(d$moderator_persona)) "moderator" else
          if (!is.null(d$persona_fields)) "fields" else
            if (!is.null(d$direct_persona_description)) "direct" else "attributes"
      source <- list(kind = kind)
      if (kind == "fields") source$style <- d$persona_fields$style
      if (!is.null(d$communication_style)) source$communication_style <- d$communication_style
      source
    },
    #' @field prompt_templates The session's wording. Only text the agent
    #'   generated from its fields changes with the templates.
    prompt_templates = function(value) {
      if (missing(value)) return(private$templates)
      if (identical(value, private$templates)) return(invisible(value))
      before <- private$rendered
      private$templates <- value
      after <- private$construct_persona_elements(private$details, self$is_moderator)
      private$rendered <- after
      if (identical(self$persona_description, before$description)) {
        self$persona_description <- after$description
      }
      if (identical(self$communication_style_instruction, before$style_instruction) ||
          !nzchar(value$communication_style)) {
        self$communication_style_instruction <- after$style_instruction
      }
      invisible(value)
    }
  ),
  private = list(
    templates = NULL,
    details = NULL,
    rendered = NULL,
    construct_persona_elements = function(details, is_moderator_flag) {
      templates <- private$templates %||% get_default_prompt_templates()
      desc_parts <- c()
      style_instr <- ""

      if (isTRUE(details$moderator_persona)) {
        desc_parts <- templates$moderator_persona
      } else if (!is.null(details$persona_fields)) {
        fields <- details$persona_fields
        desc_parts <- generate_persona(fields$demographics, fields$survey_responses,
                                       fields$style, templates)
      } else if (!is.null(details$direct_persona_description) && nzchar(details$direct_persona_description)) {
        desc_parts <- c(desc_parts, details$direct_persona_description)
      } else {
        if (!is.null(details$demographics) && is.list(details$demographics) && length(details$demographics) > 0) {
          desc_parts <- c(desc_parts, replace_placeholders(templates$persona_characteristics,
            list(background = format_demographics(details$demographics, templates))))
        }
        if (!is.null(details$survey_responses) && is.list(details$survey_responses) && length(details$survey_responses) > 0) {
          desc_parts <- c(desc_parts, format_survey_responses(details$survey_responses, templates))
        }
      }

      if (!is.null(details$communication_style) && nzchar(details$communication_style)) {
        style_instr <- replace_placeholders(templates$communication_style,
                                           list(style = details$communication_style))
      }

      final_description <- paste(desc_parts, collapse = "\n\n")

      if (is_moderator_flag) {
        if (nchar(trimws(final_description)) == 0) { # No specific details for moderator
          final_description <- templates$moderator_role
        }
        if (!nzchar(trimws(style_instr))) style_instr <- templates$moderator_style
      } else {
        if (!nzchar(trimws(final_description))) final_description <- templates$participant_persona
        if (!nzchar(trimws(style_instr))) style_instr <- templates$participant_style
      }
      return(list(description = trimws(final_description), style_instruction = trimws(style_instr)))
    }
  )
)

# A saved R6 agent can carry its own implementation of generation. For
# standard agents without template support, copy the persona into a fresh
# instance. Subclasses retain their own methods.
.fg_copy_agent <- function(agent, report = NULL) {
  if (!inherits(agent, "R6")) return(agent)
  if (!identical(class(agent), c("FGAgent", "R6")) || "prompt_templates" %in% names(agent)) {
    return(agent$clone(deep = TRUE))
  }
  if (is.data.frame(report)) report <- report[report$agent_id == agent$id, , drop = FALSE]
  details <- .fg_persona_details(agent$persona_description, agent$demographics,
                                 agent$survey_responses, agent$is_moderator, report = report)
  out <- FGAgent$new(agent$id, details,
                     config = agent$config, is_moderator = isTRUE(agent$is_moderator),
                     .runner = agent$.runner)
  fields <- c("persona_description", "communication_style_instruction", "role",
              "demographics", "survey_responses", "history", "handle")
  for (field in intersect(fields, names(agent))) out[[field]] <- agent[[field]]
  out
}

# Recover the source fields of a rendered persona. For records without a
# source marker, require an exact match to a complete built-in rendering.
# A phrase within a supplied description is never removed.
.fg_persona_details <- function(persona, demographics, survey, moderator,
                                source = NULL, report = NULL) {
  details <- list(demographics = demographics, survey_responses = survey,
                  communication_style = source$communication_style)
  kind <- source$kind
  if (is.null(kind) && isTRUE(moderator) &&
      identical(persona, get_default_prompt_templates()$moderator_persona)) kind <- "moderator"
  if (identical(kind, "moderator")) {
    details$moderator_persona <- TRUE
  } else if (!identical(kind, "attributes")) {
    details$direct_persona_description <- persona
    if (identical(kind, "fields") || (is.null(kind) && !isTRUE(moderator))) {
      if (is.data.frame(report)) {
        shown <- report[report$status != "dropped", , drop = FALSE]
        fields <- function(type) {
          rows <- shown[shown$kind == type, , drop = FALSE]
          stats::setNames(as.list(rows$text), rows$question)
        }
        demo <- fields("demographic")
        answers <- fields("item")
      } else {
        demo <- .fg_without_identifiers(demographics)
        answers <- .fg_without_identifiers(survey)
      }
      # A file without a report may include missing-data labels that
      # were kept in the data but left out of the description.
      for (style in source$style %||% c("labeled", "paragraph")) {
        if (identical(kind, "fields") || identical(persona, generate_persona(demo, answers, style))) {
          details$persona_fields <- list(demographics = demo, survey_responses = answers, style = style)
          break
        }
        if (!is.data.frame(report)) {
          keep <- function(v) !isTRUE(.fg_missing_text(v, fg_default_na_strings()))
          screened <- Filter(keep, demo)
          items <- Filter(keep, answers)
          if (identical(persona, generate_persona(screened, items, style))) {
            details$persona_fields <- list(demographics = screened, survey_responses = items, style = style)
            break
          }
        }
      }
    }
  }
  details
}
