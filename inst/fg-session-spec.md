# FocusGroup session files

A `.fg.jsonl` file holds one session. Each line is a JSON object with a
`type` field. Use UTF-8 and escape line breaks inside strings as `\n`.
The reader accepts blank lines, Windows line endings and an initial
byte-order mark. It rejects a JSON array of records or a single object
spread over multiple lines.

## Convert a transcript

Only messages are required. This file has one question and one reply.

```jsonl
{"type":"message","speaker_id":"Moderator","text":"How do you get to the clinic?"}
{"type":"message","speaker_id":"Ana","text":"By bus. [laughs] Two buses, actually."}
```

Keep one line per turn in the original order. Put the speaker label in
`speaker_id`. Copy the spoken text exactly, including fillers and remarks
in brackets. Omit notes outside turns. Leave unknown details out.

Add a session line for the topic or purpose. Use participant lines to
identify the moderator or include people who did not speak. Supply a
persona only if you have a description for that person. For example,
a transcript with times recorded in UTC could give this file.

```jsonl
{"type":"session","format":"fg-session","version":2,"topic":"Clinic access","x_source":"page 3"}
{"type":"participant","id":"Rosa","is_moderator":true}
{"type":"participant","id":"Ana","persona":"Works evenings."}
{"type":"participant","id":"Ben","persona":"Retired nurse."}
{"type":"message","speaker_id":"Rosa","text":"How do you get to the clinic?","timestamp":"2026-03-01T14:30:05Z"}
{"type":"message","speaker_id":"Ana","text":"By bus. [laughs] Two buses, actually.","timestamp":"2026-03-01T14:30:21Z"}
{"type":"message","speaker_id":"Ben","text":"I drive, but parking is a problem.","timestamp":"2026-03-01T14:30:40Z"}
```

Read the path or the lines with `focus_group_from_transcript()`. The
function returns a `FocusGroup` object without a model configuration.
For a continuation, supply a topic and personas for all participants.
The transcript needs a moderator line and a participant turn to branch
from. Use `run_focus_group_arms()` with a configuration and
`fg_before_turn(t)`.

## How the reader fills gaps

- A message needs a nonblank string `speaker_id` and a string `text`.
  An empty string is valid text. Supply positive, strictly increasing
  whole numbers for every `message_id` or omit them all. The reader
  assigns missing IDs from 1 in file order.
- Each participant needs a unique, nonblank string `id`. Reserve
  `System` for the roster message. If you declare participants, include
  the moderator and every speaker except the roster and outside voices
  marked as injected. Without a roster the reader uses the speakers.
  Handles default to IDs. Without participant lines the reader can
  also take handles from messages.
- Mark one moderator with `is_moderator: true` or the participant role
  `"moderator"`. Message flags must agree. You can also pass
  `moderator_id` to the reader. In the absence of role information,
  the reader recognizes the labels mod, moderator, facilitator and
  interviewer, ignoring case and surrounding spaces. Multiple matches
  need an explicit choice. Set every message flag to false for an
  unmoderated transcript. The reader adds a silent moderator if it
  finds none.
- Without round numbers, each moderator message starts a round.
  Without item numbers, each moderator line starts an item except
  injections and calls on silent participants. Counts start at zero
  before the first such line. With partial numbering, omitted fields
  inherit the preceding number.
- Without a guide the reader uses the recorded moderator lines verbatim
  when they contain text. A recognized phase on the line sets the phase.
  Otherwise an item with participant replies becomes `generic_discussion`.
  An unanswered item becomes `transition` or, at the end, `closing`.
  Without moderator lines the reader supplies a discussion item for
  analysis. The default continuation uses round robin, with call-ons off
  and a response limit equal to the longest run of participant turns
  between moderator lines, at least one.

## Records written by FocusGroup

`writeLines(format(result), "session.fg.jsonl")` writes the following
types in order. For several arms, save each arm or the shared prefix
separately. The reader uses the declared version even if the session
line comes later. A missing version means 1. Runs from
`run_focus_group()` use version 2. The reader treats a header with
`versions` or `started` as a recorded run.

| Type | Fields |
| --- | --- |
| `session` | At most one. The writer sets `format` to `"fg-session"` and includes `version`. See the header fields below. |
| `participant` | `id`, `handle`, `role`, `is_moderator`, `persona`, `communication_style`, `demographics`, `survey_responses`, `provider`, `model`. The last two identify the requested model. |
| `item` | Required positive integer `item` and nonempty `phase`. Number items from 1 without duplicates or gaps. Optional `text` and `verbatim`. A verbatim item needs text. |
| `message` | `message_id`, `round`, `item`, `speaker_id`, `handle`, `is_moderator`, `text`, `phase`, `response_id`, `finish_reason`, `sent_tokens`, `rec_tokens`, `total_tokens`, `duration_s`, `provider`, `model`, `timestamp`, `metadata`. The roster uses item 0. |
| `routing` | `pick`, `round`, `phase`, `turn`, `flow`, `rule`, `selected_id`, `message_id`, `trigger_message_id`, `threshold`, `tie_break`, `scoring_mode`, `candidates`, `excluded`, `scores`, `tied`, `arm`. |
| `probe` | `probe`, `point`, `agent_id`, `question`, `answer`, `value`, `raw_text`, `finish_reason`, `attempts`, `call_id`, `round`, `phase`, `turn`, `after_message_id`, `arm`. |
| `injection` | `label`, `arm`, `point`, `delivered`, `message_id`, `speaker_id`, `from`, `visibility`, `text`, `cut_after_message_id`, `round`, `phase`, `turn`, `as_turn`, `replaced`. |
| `call` | `call_id`, `call_type`, `agent_id`, `attempt`, `round`, `phase`, `message_id`, `provider`, `model`, `settings`, `raw_text`, `thinking`, `cleaned_text`, `score`, `finish_reason`, `response_id`, `sent_tokens`, `rec_tokens`, `total_tokens`, `reasoning_tokens`, `duration_s`, `error`, `timestamp`, `arm`. Version 2 also carries the response details below. |

### Header fields

Both versions can store `topic`, `purpose`, `flow`, `flow_params`,
`message_mode` ("roleflip" or "flat"), `n_participants`, `estimated_calls`,
`provider`, `model`, `complete`, `failure`, `max_participant_responses`,
`seed`, `on_desire_failure`, `reasoning_effort`, `max_tokens`,
`call_settings`, `prompt_templates`, `standing_rules`, `disclosure`,
`versions`, `started`, `branch`, `call_on_silent`, `call_on_text`,
`final_summary`, `summary` and `usage`. Participant lines carry handles.
Item lines carry the guide.

- `final_summary` is a flag. The writer omits `summary` when there
  is no summary and writes `null` when the final call failed.
  The `usage` object gives `sent`, `rec`, `total` and `unknown`.
- `max_tokens` maps task names to limits or null. `call_settings` is an
  array of rows with `call_type`, `agent_id`, `provider`, `model` and
  `settings`. `reasoning_effort` can be a string or an object keyed by task.
- `call_on_silent` pairs arrays of `points` and `items`.
  `flow_params` holds `initial_propensities` and `recovery_increment`
  for probabilistic selection or `min_desire_threshold` and
  `on_desire_failure` for desire scoring. Round robin uses `{}`.
- `branch` can hold `arm`, `role`, `point`, `prefix_messages`,
  `prefix_last_message_id` and `prefix_calls`.

Version 2 also recognizes `template_set`, `context_limit`,
`persona_sources`, `rendering_report`, `checks`, `group_id` and
`flow_fallback`. The rendering report uses the columns of
`persona_rendering_report()`. A custom flow causes a warning. The
reader keeps its name and records the substitute under `flow_fallback`
as `recorded` and `used`. The object uses round robin for analysis
and cannot continue that session.

Version 2 call lines add `model_version` (the served
model), `adjustments` and `reused`. Each adjustment has `param`,
`action`, `declared`, `sent` and `reason`. An empty array means no
adjustments. A null means unknown. Version 1 has no such call fields.

### Values and extensions

The writer escapes non-ASCII characters and writes missing values as
`null`. Times use UTC to microsecond precision. The reader accepts ISO
dates and times or seconds since 1970-01-01 UTC. It treats times without
an offset as UTC. Token counts are nonnegative whole numbers. Durations
are nonnegative seconds. Named values such as scores use objects.
Empty exclusions can appear as `[]`. Candidates and tied IDs use arrays.

Unknown top-level fields on a line are errors unless they start with
`x_`. The reader keeps session extensions in `records$info$extra` and
item extensions on the guide item. It strips one prefix unless the
remaining name is empty or reserved for that line type and version.
It ignores extensions on other lines. The writer warns and omits extra
table columns. A `focusgroup_format_error` carries a `problems` table
with `row`, `field` and `problem` for the errors in that validation pass.

The file omits model configurations, runners and the messages sent with
each call. Keep it private. It can contain identifiers in the rendering
report, raw replies and private answers.
