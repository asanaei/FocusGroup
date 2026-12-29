#' Persona profiles of 100 respondents to the ANES 2024 Time Series Study
#'
#' This data frame describes 100 respondents to the American National Election
#' Studies (ANES) 2024 Time Series Study. Their demographics and political
#' attitudes are written as text a language model can read.
#' [create_agents_from_data()] builds participants from any subset of the
#' rows and columns. LLMRpanel ships an identical copy.
#'
#' @format A data frame with 100 rows and 123 columns. Each row represents one
#'   respondent; ANES case identifiers are not included. Column names are
#'   handles whose prefixes name the blocks. For example,
#'   `startsWith(names(x), "att_iss_")` selects the issue positions.
#'   \itemize{
#'     \item `demo_`: 17 demographic fields: age band, sex, education,
#'       race/ethnicity, marital status, household income, religion and its
#'       importance, religious attendance, census region, rural-urban
#'       self-identification, employment status, home ownership, children in
#'       the household, union household, military service, and attention to
#'       politics.
#'     \item `att_id_`: 9 fields of party identification, ideology, and vote
#'       choice.
#'     \item `att_aff_`: 18 feeling thermometers toward candidates, parties,
#'       institutions, and groups.
#'     \item `att_eval_`: 14 evaluations: approval of the President, Congress,
#'       and the Supreme Court, the economy, personal finances, feelings about
#'       the country, and which party would better handle the economy and
#'       immigration.
#'     \item `att_iss_`: 47 issue positions, including taxes and spending,
#'       immigration, guns, climate, health care, abortion, policing, race,
#'       and foreign policy.
#'     \item `att_val_`: 17 fields of trust, values, and views of democracy.
#'     \item `ideology_score`: A number placing the respondent on one
#'       liberal-conservative dimension (see Details). The rows are sorted by
#'       this score.
#'   }
#'   Every column except `ideology_score` holds character values.
#'   \itemize{
#'     \item Answers with value labels use those labels without their codes
#'       ("Strong Democrat", "Favor a great deal"). Parenthetical qualifiers
#'       are kept, but the interviewer notes "\{VOL\}" and "\{SPECIFY\}" are
#'       removed. The four labels of the immigration policy item (V241386)
#'       that the Stata file cuts at 80 characters are restored in full from
#'       the codebook.
#'     \item The six 7-point scales that ANES labels only at their ends are
#'       written as sentences that include the endpoints, such as "5 on a
#'       scale from 1 (Government should provide many fewer services) to 7
#'       (Government should provide many more services)".
#'     \item Feeling thermometers are written as "70 on a 0-100 feeling
#'       thermometer".
#'     \item "Haven't thought much about this" is kept as an answer where ANES
#'       offered it.
#'     \item Age is given in six bands and children in the household as "Yes"
#'       or "No". Employment status is written from the full ANES labels
#'       without their "R " prefix ("Retired (if also working, working < 20
#'       hrs/wk)"). Religious attendance is "Never" for respondents who said
#'       they never attend services (V241439 = 2) and were not asked how
#'       often (V241440).
#'     \item `NA` marks missing-data codes such as refused, don't know,
#'       inapplicable, and no post-election interview. It also marks
#'       thermometer ratings outside 0-100 ("don't know where to rate",
#'       "don't recognize"). The 100 rows contain 246 such cells, most in the
#'       vote items, which do not apply to everyone.
#'   }
#'
#'   The data frame carries these attributes.
#'   \itemize{
#'     \item `dictionary`: A data frame with one row per column except
#'       `ideology_score`. Its columns are `handle`; `question`, the short
#'       phrase shown with an answer ("Abortion position"); `anes_variable`,
#'       the ANES variable; `domain`, "demographic" or the attitude block;
#'       `wording`, the question as printed in the ANES codebook;
#'       `wording_variable` and `wording_page`, the variable whose question
#'       that is and the codebook page where it begins; and `wording_status`.
#'       A status of "verbatim" means the wording is the variable's own
#'       question. "from_source_item" means the variable is a summary without
#'       its own question, and the wording comes from the item it summarizes
#'       (for party identification, V241221). "stem_only" means the codebook
#'       prints only a shared stem ("Where would you place yourself on this
#'       scale, or haven't you thought much about this?") and the subject of
#'       the scale is in its end labels. "none" means no single question
#'       exists (census region, age), and `wording` is `NA`.
#'     \item `demographic_fields`: The handles of the demographic columns.
#'     \item `n_demographics`, `n_attitudes`: 17 and 105.
#'     \item `source`, `citation`: The citation of the ANES release.
#'     \item `build`: Records the R and package versions and the MD5 sums of
#'       the two ANES files. It also records the seed and label overrides.
#'     \item `build_audit`: For each column, the number of `NA` cells and the
#'       number of missing-data codes in the raw file for the same
#'       respondents; the two are equal.
#'   }
#'
#' @details
#' The respondents were drawn from the 4,710 of 5,521 who completed both the
#' pre-election and the post-election interview without using paper and
#' answered at least 75 percent of the 122 fields. For each code of party
#' identification, race/ethnicity, and liberal-conservative self-placement
#' not yet covered, one respondent with that code was drawn at random (seed
#' 110). The remaining places were filled by greedy maximin selection. At
#' each step, the respondent farthest from those already chosen was added.
#' Distance was measured using Gower distance, with weights 0.25, 0.25, 0.20,
#' 0.15, 0.15, and 0.15 for the demographic, identity, thermometer,
#' evaluation, issue, and value blocks, respectively. Each respondent's
#' answers are kept together.
#'
#' The sample spans unusual combinations of answers and does not reproduce
#' population proportions. It carries no survey weights and does not support
#' population inference. Maximin selection over-represents people with no
#' 2024 presidential vote recorded (38 of the 100, against 18.5 percent of
#' the eligible respondents). Within each party, it favors members whose
#' other answers depart from the party's usual positions.
#'
#' `ideology_score` comes from a one-dimensional graded-response item response
#' model fitted to 89 attitude items over the 4,710 eligible respondents.
#' Categories follow the order of their ANES codes. Thermometers are grouped
#' into five bands, and off-scale answers such as "Haven't thought much about
#' this" are left out. Items are reversed where they correlate negatively
#' with party identification and ideology. The expected a posteriori scores
#' are standardized over the eligible respondents and oriented so that low is
#' liberal and high is conservative. They correlate 0.89 with party
#' identification and ideology among the eligible respondents and 0.58 among
#' the 100, whose scores have a standard deviation of 0.55.
#'
#' Items on sexual orientation and gender identity are excluded, as are
#' restricted-use variables, geography below the census region, open-ended
#' answers, and items asked only of the spouse/partner sample, only on paper,
#' or only of the GSS re-interview sample, which this release does not include.
#'
#' @source American National Election Studies. 2026. ANES 2024 Time Series
#'   Study Full Release \[dataset and documentation\]. May 19, 2026 version.
#'   www.electionstudies.org. Work that uses these profiles
#'   should cite ANES. ANES bears no responsibility for the analyses or
#'   interpretations presented here.
#' @keywords datasets
#' @examples
#' dim(anes_2024_personas)
#' dictionary <- attr(anes_2024_personas, "dictionary")
#' dictionary[dictionary$handle == "att_iss_abortion_position",
#'            c("question", "wording", "wording_status")]
#' table(anes_2024_personas$att_id_party_identification)
#' issues <- anes_2024_personas[, startsWith(names(anes_2024_personas), "att_iss_")]
#' ncol(issues)
#' # The subset has lost the dictionary; create_agents_from_data() restores
#' # it, so the answers are shown under their questions.
#' cfg <- LLMR::llm_config("groq", "openai/gpt-oss-20b",
#'                         api_key = LLMR::llm_api_key_env("GROQ_API_KEY"))
#' agents <- create_agents_from_data(issues[1:10, 1:3], n_participants = 2,
#'                                   config = cfg, rows = 1:2)
#' cat(agents$P1$persona_description)
"anes_2024_personas"
