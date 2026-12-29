# Compare a draw from the bundled records with a draw restricted to
# respondents who follow politics closely. Both draws run offline.
library(FocusGroup)
cfg <- LLMR::llm_config("openai", "gpt-5.4-nano")
people <- FocusGroup::anes_2024_personas
set.seed(110)
all_rows <- create_agents_from_data(people, 6, cfg)
attentive <- create_agents_from_data(
  people, 6, cfg,
  rows = function(df) df[["attention to politics"]] %in% c("Always", "Most of the time")
)
for (roster in list(all_rows, attentive)) {
  rows <- attr(roster, "source_rows")
  print(people[rows, c("demo_attention_to_politics", "att_id_party_identification")])
}

# Call discuss(attentive) to send the selected profiles to the provider.
discuss <- function(roster) {
  run_focus_group("Trust in government", agents = roster, flow = "round_robin",
                  guide = list(Engagement = "What shapes your trust in government?"),
                  moderator_verbatim = TRUE, seed = 110)
}
