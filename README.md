# FocusGroup

<img src="man/figures/logo.png" alt="FocusGroup icon" width="120" class="d-none" />

[![R-CMD-check](https://github.com/asanaei/FocusGroup/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/asanaei/FocusGroup/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-pkgdown-blue.svg)](https://asanaei.github.io/FocusGroup/)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

FocusGroup simulates moderated discussions with language models. You can
pilot a question guide or compare how a discussion unfolds with and
without an objection. You can also analyze a transcript from fieldwork.

## Install

```r
install.packages("FocusGroup")
```

## Run a group

First [set up LLMR](https://asanaei.github.io/LLMR/articles/setup.html) with
a key for one provider. This short guide takes about 30 model calls.

```r
library(FocusGroup)

config <- LLMR::llm_config("groq", "openai/gpt-oss-20b")
result <- run_focus_group(
  "Library hours", config, n_participants = 4,
  guide = c(Opening = 1, Engagement = 2, Closing = 1), seed = 110
)
result$transcript[, c("speaker_id", "text")]
```

The replies describe the model under these personas. They cannot tell you
what residents would say. To keep every call with its full reply, run
`LLMR::llm_log_enable("session.jsonl")` first.

## Count turns and words by speaker

You can analyze a transcript of a real group too. This example runs
offline. FocusGroup recognizes the moderator by the
label "Facilitator" and leaves the moderator out of the counts by default.

```r
library(FocusGroup)

discussion <- data.frame(
  speaker = c("Facilitator", "Ana", "Ben", "Ana"),
  text = c("When would you use the library?",
           "After work.",
           "Saturday mornings with my kids.",
           "Saturday could work for me too.")
)
group <- focus_group_from_transcript(discussion, topic = "Library hours")
analysis <- analyze_focus_group(group, include_plots = FALSE)
analysis$basic_stats$speaker_stats
```

Ana spoke twice and Ben spoke once. See [Focus Group Analysis](https://asanaei.github.io/FocusGroup/articles/focus-group-analysis.html)
for summaries with citations to the transcript. To design a simulation,
read [FocusGroup Architecture](https://asanaei.github.io/FocusGroup/articles/architecture.html)
or open the demo in `run_focus_studio()`.
