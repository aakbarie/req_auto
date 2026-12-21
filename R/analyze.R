# From the employee's two inputs to a requirements package.
#
# Goal: with a short questionnaire, a small local model and a reviewer's
# limited time, get the most actionable information out of what the employee
# gave us. So code does everything that is deterministic (classification, the
# facts in the multiple-choice answers, IDs, checks) and the model is used only
# where judgment is needed, in four small structured steps:
#
#   1. Today      the 20 answers            -> current-state operational model
#   2. The wish   the problem + the wishlist -> pain points, capabilities,
#                                               stated solutions and the needs under them
#   3. Reconcile  both                       -> gaps, problem statements, requirements
#   4. Use        the requirements           -> use cases (alternate flows from exceptions),
#                                               unresolved decisions, assumptions
#
# Each step has a fixed-rule fallback, used when the model is off or fails, so
# a draft always comes back and says how it was made. No Shiny dependency.

OWNER_ROLES <- c("Requester", "Business owner", "Business analyst", "App Services", "Data Analytics", "QA", "Compliance")
CONSTRAINT_KINDS <- c("regulatory", "privacy", "schedule", "volume", "technical", "organizational")
DECISION_KINDS <- c("contradiction", "missing evidence", "decision")
FROM_LABEL <- c(problem = "The problem", wishlist = "The wish")
STAGE_LABELS <- c(
  "Reading the 20 answers: how the work runs today",
  "Reading the problem and the wish: what should change",
  "Comparing the two: gaps and requirements",
  "Use cases and decisions to make"
)

# --- small text helpers --------------------------------------------------------

s1 <- function(x) {
  x <- chr(x)
  if (!length(x)) "" else trimws(paste(x, collapse = " "))
}
s1v <- function(x) { x <- trimws(chr(x)); x[nzchar(x)] }
items <- function(x) {
  if (is.null(x) || !length(x)) return(list())
  if (!is.null(names(x)) && any(nzchar(names(x)))) return(list(x))
  x
}
# Content words cut to four letters, so "assign" meets "assigning" and
# "moved" meets "moving". Used only to pair a pain point with a wish.
STOPWORDS <- c("that", "this", "with", "have", "they", "them", "their", "what", "when", "would", "could", "should",
               "about", "from", "there", "here", "just", "like", "love", "wish", "want", "keep", "some", "someone",
               "sometimes", "every", "everyone", "much", "more", "than", "then", "into", "onto", "only", "also", "very",
               "were", "we're", "dont", "don't", "doesn't", "isn't", "being", "been", "does", "make", "made", "time",
               "system", "systems", "must", "need", "needs", "able", "should", "will")
word_stems <- function(x) {
  w <- tolower(unlist(strsplit(s1(x), "[^A-Za-z']+")))
  w <- w[nchar(w) >= 4 & !w %in% STOPWORDS]
  unique(substr(w, 1, 4))
}

# A need that mostly repeats its solution's words says nothing new.
restates_solution <- function(need, solution_text) {
  n <- word_stems(need)
  length(n) > 0 && length(intersect(n, word_stems(solution_text))) / length(n) >= 0.5
}

# The requester's part in the work (question 2), as a role for a use case.
role_actor <- function(role) {
  map <- c("I do the work" = "Staff member who does the work", "I supervise it" = "Supervisor",
           "I own the process" = "Process owner", "I support it from IT" = "IT support")
  if (nzchar(role %||% "") && role %in% names(map)) unname(map[role]) else "Staff member"
}

# Two sentences say the same thing: at least three words in common, and most
# of the shorter one's words.
repeats_text <- function(a, b) {
  wa <- word_stems(a); wb <- word_stems(b)
  k <- length(intersect(wa, wb))
  k >= 3 && k / min(length(wa), length(wb)) >= 0.6
}

split_sentences <- function(x) {
  x <- gsub("\\s+", " ", trimws(x %||% ""))
  if (!nzchar(x)) return(character(0))
  s <- unlist(strsplit(x, "(?<=[.!?])\\s+(?=[A-Z0-9\"\u201c'])", perl = TRUE))
  trimws(s[nzchar(trimws(s))])
}
ac <- function(given, when, then) list(given = given, when = when, then = then)

# The questions the model may cite: all but the approver's name.
prompt_qids <- function(org) {
  keep <- Filter(function(q) !identical(q$key, "approver"), org$questions)
  vapply(keep, `[[`, "", "qid")
}

answers_block <- function(rec, org) {
  lines <- character(0)
  for (q in org$questions) {
    if (identical(q$key, "approver")) next
    a <- rec$answers[[q$qid]] %||% empty_answer()
    txt <- if (length(chr(a$value))) answer_text(q, a) else "(left blank)"
    lines <- c(lines, sprintf("%s. %s\n    %s", q$qid, q$text, txt))
  }
  paste(lines, collapse = "\n")
}

classification_block <- function(cl) {
  paste0(sprintf("Project level %d (%s). Priority: %s. ", cl$project_level, cl$level_label, cl$priority),
         paste(cl$priority_reasons, collapse = " "))
}

to_json <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE)

SYSTEM_BASE <- paste(
  "You help a business analyst at a health plan turn an employee's request into requirements.",
  "Use only the information given. Do not invent facts, numbers, systems, names or deadlines.",
  "Write plain, short English. Refer to people by role, never by name.",
  "Every item must be specific to this request and actionable. Prefer a few sharp items to many vague ones.",
  "Never pad with generic items that would fit any project."
)

SOLUTION_GUIDANCE <- paste(
  "Tell a stated solution from a desired capability.",
  "A stated solution names a mechanism or a thing to build: 'the system would automatically assign ...', 'a dashboard', 'an alert', 'a button'.",
  "A desired capability says what the employee wants to be able to do, see or know, or what should happen, without naming a mechanism:",
  "'see at a glance who is free', 'urgent work handled first'. Put each phrase in one list only, never in both.",
  "A stated solution is not a requirement. For each one, find 3 to 6 underlying needs: what the people doing the work need to know,",
  "decide or be able to do, which the solution was meant to serve. Ask why the employee wants it, and what would still have to be true",
  "if it were built a different way. Read the problem text: it usually says what the solution is for.",
  "A need never names the solution's mechanism, never starts with 'The system', and never repeats the solution in other words.",
  "Write it as 'Supervisors need to ...', 'Staff need to ...' or 'Work must ...'.",
  "Example, from a claims team: the solution 'the system would flag duplicate claims automatically' has these needs:",
  "'Examiners need clear rules for when two claims count as duplicates.' 'Examiners need to see related claims side by side.'",
  "'An examiner must be able to override a flag.' 'Supervisors need a record of who cleared each flag and why.'",
  "Include the control needs a real operation has: how work is shared out, covering for someone who is out, overrides, exceptions,",
  "and what a supervisor needs to see."
)

RECONCILE_RULES <- paste(
  "Code has already written the requirements that follow directly from the questionnaire: the success measure, the business rules,",
  "privacy, regulations, moving information between systems, deadlines and decisions about members. They are listed under ALREADY WRITTEN.",
  "Do not repeat them or reword them.",
  "Write the requirements that meet what the employee wants: one for each underlying need of each stated solution (link it to that solution),",
  "one for each desired capability, and one for each gap that nothing else closes. Combine two only when they say the same thing.",
  "Write who must be able to do, see or know what: 'Supervisors must be able to ...', 'Nurses must ...', 'The process must ...'.",
  "Never write 'The system must', and never name a product or a mechanism.",
  "Pain points become problem statements. Expected improvements and the success measure become acceptance criteria.",
  "An exception in the current state that reveals a need, such as covering for someone who is out, gets a requirement.",
  "Origin: explicit when the employee states this need in their own words (copy the words into quote) or in an answer (cite the question);",
  "derived when it follows from their words or answers (cite them, or link the solution or the gap);",
  "proposed when it is your own recommendation with nothing in the inputs behind it (give a rationale specific to this request).",
  "Acceptance criteria must be observable, and use the employee's own numbers where they gave any."
)

priority_guidance <- function(org, cl) {
  sprintf(paste("Priority values, highest first: %s. The request as a whole is %s.",
                "Give a requirement Regulatory only when a regulation, contract or audit requires that requirement."),
          paste(org$priority_values, collapse = ", "), cl$priority)
}

# --- step 1: today -------------------------------------------------------------

stage_current_model <- function(rec, org, cfg) {
  qe <- s_arr(s_enum(prompt_qids(org)), "The question numbers this comes from.")
  schema <- s_obj(
    summary = s_str("Two or three sentences on how the work runs today, from the answers only."),
    actors = s_arr(s_obj(role = s_str("A role or team."), part = s_str("What they do in the work today.")), "Who takes part today."),
    steps = s_arr(s_obj(step = s_str("What happens in this step, in a few words (not its number)."), who = s_str("The role that does it."),
                        system = s_str("The system or tool used, or an empty string.")), "The process as it runs today, in order."),
    business_rules = s_arr(s_obj(rule = s_str(), questions = qe), "Rules that decide how the work is done. Only rules the answers state."),
    exceptions = s_arr(s_obj(exception = s_str("A case that does not fit the usual way, and what happens today."), questions = qe),
                       "Exceptions to the usual flow."),
    constraints = s_arr(s_obj(constraint = s_str(), kind = s_enum(CONSTRAINT_KINDS), questions = qe),
                        "Limits any change must respect: regulations, privacy, deadlines, volume, systems.")
  )
  system <- paste(SYSTEM_BASE,
    "Your task: describe the CURRENT state of the work as the questionnaire answers describe it.",
    "You will not see the employee's wishes; do not guess them.")
  llm_structured(cfg, system, paste0("THE QUESTIONNAIRE ANSWERS\n\n", answers_block(rec, org)),
                 schema, "current_state", max_tokens = 3000)
}

current_state_rules <- function(rec, org) {
  a <- function(k) answer_string(rec$answers, org, k)
  q <- function(k) qid_for(org, k)
  role <- a("role")
  steps <- lapply(split_sentences(a("current_process")), function(s) list(step = s, who = "", system = ""))
  rules <- lapply(split_sentences(a("business_rules")), function(s) list(rule = s, questions = q("business_rules")))
  exceptions <- lapply(split_sentences(a("exceptions")), function(s) list(exception = s, questions = q("exceptions")))
  constraints <- list()
  addc <- function(text, kind, key) constraints[[length(constraints) + 1]] <<- list(constraint = text, kind = kind, questions = q(key))
  sens <- answer_values(rec$answers, org, "sensitive_data")
  if (any(sens %in% c("Member health information", "Other confidential data"))) addc(paste("The work involves", tolower(sens[1]), "."), "privacy", "sensitive_data")
  regs <- setdiff(answer_values(rec$answers, org, "regulations"), c("None", "Not sure"))
  if (length(regs)) addc(paste("These rules or audits apply:", paste(regs, collapse = ", "), "."), "regulatory", "regulations")
  if (nzchar(rec$answers[[q("deadline")]]$detail %||% "")) addc(paste("It must be done by", rec$answers[[q("deadline")]]$detail, "."), "schedule", "deadline")
  md <- answer_values(rec$answers, org, "member_decisions")
  if (any(md %in% c("Yes, directly", "Indirectly"))) addc("The work affects decisions about members.", "organizational", "member_decisions")
  dm <- answer_values(rec$answers, org, "data_movement")
  if (any(dm %in% c("Between our systems", "With outside partners"))) addc(paste("Information moves", tolower(dm[1]), "."), "technical", "data_movement")
  constraints <- lapply(constraints, function(x) { x$constraint <- gsub(" [.]$", ".", x$constraint); x })
  list(
    summary = "",   # the steps below already say it; a summary would only repeat them
    actors = if (nzchar(role)) list(list(role = "The requester", part = role)) else list(),
    steps = steps, business_rules = rules, exceptions = exceptions, constraints = constraints
  )
}

# Facts the multiple-choice answers state outright. Code, not the model.
current_facts <- function(rec, org) {
  facts <- list()
  add <- function(key, fmt) {
    txt <- answer_string(rec$answers, org, key)
    if (nzchar(txt) && !identical(txt, "Not sure")) facts[[length(facts) + 1]] <<- list(fact = sprintf(fmt, txt), questions = qid_for(org, key))
  }
  add("people", "%s people do this work.")
  add("frequency", "It comes up: %s.")
  add("weekly_time", "It takes %s a week, across everyone involved.")
  add("affected", "Who depends on it or is affected: %s.")
  add("data_movement", "Information moving between systems: %s.")
  add("stoppage", "If it stopped for a day: %s.")
  facts
}

finish_current_state <- function(cs, rec, org) {
  qids <- vapply(org$questions, `[[`, "", "qid")
  clean_q <- function(x) intersect(toupper(chr(x)), qids)
  out <- list(
    summary = s1(cs$summary),
    actors = Filter(function(x) nzchar(x$role), lapply(items(cs$actors), function(x) list(role = s1(x$role), part = s1(x$part)))),
    steps = Filter(function(x) nzchar(x$step), lapply(items(cs$steps), function(x) list(step = s1(x$step), who = s1(x$who), system = s1(x$system)))),
    business_rules = Filter(function(x) nzchar(x$rule), lapply(items(cs$business_rules), function(x) list(rule = s1(x$rule), questions = clean_q(x$questions)))),
    exceptions = Filter(function(x) nzchar(x$exception), lapply(items(cs$exceptions), function(x) list(exception = s1(x$exception), questions = clean_q(x$questions)))),
    constraints = Filter(function(x) nzchar(x$constraint), lapply(items(cs$constraints), function(x) {
      kind <- s1(x$kind)
      list(constraint = s1(x$constraint), kind = if (kind %in% CONSTRAINT_KINDS) kind else "organizational", questions = clean_q(x$questions))
    }))
  )
  # A "rule" that cites only the exceptions question is an exception. If it
  # repeats one already listed, it goes; otherwise it moves there.
  q_rules <- qid_for(org, "business_rules"); q_exc <- qid_for(org, "exceptions")
  notes <- character(0)
  is_exc <- vapply(out$business_rules, function(r) length(r$questions) > 0 && all(r$questions == q_exc), logical(1))
  for (r in out$business_rules[is_exc]) {
    same <- which(vapply(out$exceptions, function(e) repeats_text(r$rule, e$exception), logical(1)))
    if (!length(same)) {
      out$exceptions[[length(out$exceptions) + 1]] <- list(exception = r$rule, questions = q_exc)
    } else if (nchar(r$rule) > nchar(out$exceptions[[same[1]]]$exception)) {
      out$exceptions[[same[1]]]$exception <- r$rule   # keep the fuller wording
    }
    notes <- c(notes, sprintf("Today: \u201c%s\u201d came from question %s, the exceptions, so it was %s, not kept as a business rule.",
                              r$rule, sub("^Q", "", q_exc), if (length(same)) "merged with the same exception" else "moved to the exceptions"))
  }
  out$business_rules <- out$business_rules[!is_exc]
  # Steps that are only a number ("1", "Step 2") say nothing; if the model
  # wrote any, the answer to the process question gives the steps instead.
  bare <- vapply(out$steps, function(x) grepl("^\\W*(step\\W*)?\\d+\\W*$", x$step, ignore.case = TRUE), logical(1))
  if (any(bare)) {
    q3 <- answer_string(rec$answers, org, "current_process")
    out$steps <- lapply(split_sentences(q3), function(x) list(step = x, who = "", system = ""))
    notes <- c(notes, sprintf("Today: the model numbered %d step(s) without saying what happens in them, so the steps are the sentences of the answer to question %s.",
                              sum(bare), sub("^Q", "", qid_for(org, "current_process"))))
  }
  out$notes <- notes
  systems <- answer_values(rec$answers, org, "systems")
  other <- rec$answers[[qid_for(org, "systems")]]$detail %||% ""
  out$systems <- c(setdiff(systems, c("Other", "Not sure")), if (nzchar(other)) other)
  out$facts <- current_facts(rec, org)
  out$success_measure <- answer_string(rec$answers, org, "success_measure")
  out
}

# --- step 2: the wish ----------------------------------------------------------

stage_desired_model <- function(rec, org, cfg) {
  from <- s_enum(c("problem", "wishlist"), "Which of the two texts the quote is copied from.")
  quote <- s_str("The employee's exact words, copied character for character: a phrase or one sentence.")
  schema <- s_obj(
    summary = s_str("Two sentences: what gets in the employee's way, and what they wish for."),
    pain_points = s_arr(s_obj(pain = s_str("The frustration or cost, in a few words."), quote = quote, from = from),
                        "What frustrates the employee or wastes time. One item per distinct pain."),
    stated_solutions = s_arr(s_obj(solution = s_str("The mechanism or thing the employee proposes, in a few words."), quote = quote, from = from,
                                   underlying_needs = s_arr(s_str("What people doing the work need to know, decide or be able to do. Never 'The system ...', never the solution again."),
                                                            "3 to 6 needs this solution was meant to serve.")),
                             "Only wishes that name a mechanism or a thing to build. A solution is not a requirement."),
    desired_capabilities = s_arr(s_obj(capability = s_str("What the employee wants to be able to do, see or know, or what should happen."), quote = quote, from = from),
                                 "What the employee wants without naming a mechanism. Never a phrase already used as a stated solution."),
    expected_improvements = s_arr(s_obj(improvement = s_str("What would be faster, easier, more accurate or less work."), quote = quote, from = from),
                                  "Improvements the employee expects. These become acceptance criteria.")
  )
  system <- paste(SYSTEM_BASE,
    "Your task: describe the DESIRED state from the employee's own words only: the problem they spelled out,",
    "and their wishlist, written in answer to 'If you had a genie, what would you ask for?'.",
    "Quotes must be copied exactly from the text, character for character.", SOLUTION_GUIDANCE)
  prompt <- paste0("THE PROBLEM, in the employee's words:\n", rec$narrative$problem,
                   "\n\nTHE WISHLIST, in the employee's words:\n", rec$narrative$wishlist)
  llm_structured(cfg, system, prompt, schema, "desired_state", max_tokens = 3000)
}

SOLUTION_SIGNAL <- "\\b(automatic|automatically|system|tool|app|dashboard|software|portal|screen|button|bot|AI)\\b"
IMPROVEMENT_SIGNAL <- "\\b(faster|quicker|easier|accurate|fewer|less time|no longer|without|at a glance|so that|so I don't|instead of)\\b"
SO_CLAUSE <- "\\bso (that |I |we |they |staff |nobody |no one )?(don't|do not|can|could|would|won't|no longer|never|always)?\\b.*$"
PAIN_SIGNAL <- "\\b(too much|by hand|manually|sit for|wait|late|mistake|errors?|constantly|have to|hours|delay|missing|copies|copy)\\b"

desired_state_rules <- function(rec, org) {
  pains <- split_sentences(rec$narrative$problem)
  pains <- c(pains[grepl(PAIN_SIGNAL, pains, ignore.case = TRUE)], pains[!grepl(PAIN_SIGNAL, pains, ignore.case = TRUE)])[seq_len(min(4, length(pains)))]
  wishes <- split_sentences(rec$narrative$wishlist)
  is_solution <- grepl(SOLUTION_SIGNAL, wishes, ignore.case = TRUE)
  # Each sentence goes in one list only. What would get better is the
  # "so that ..." part of a wish, quoted as written, not the whole wish again.
  so <- regmatches(wishes, regexpr(SO_CLAUSE, wishes, ignore.case = TRUE, perl = TRUE))
  so <- sub("[.!]$", "", so[nchar(so) > 12])
  list(
    summary = "",
    pain_points = lapply(pains, function(s) list(pain = s, quote = s, from = "problem")),
    stated_solutions = lapply(wishes[is_solution], function(s) list(
      solution = s, quote = s, from = "wishlist",
      underlying_needs = "The need behind this suggestion, to be confirmed with the employee.")),
    desired_capabilities = lapply(wishes[!is_solution], function(s) list(capability = s, quote = s, from = "wishlist")),
    expected_improvements = lapply(so, function(s) list(improvement = s, quote = s, from = "wishlist"))
  )
}

# Quotes are checked against the words they claim to come from; a quote found
# in the other text is moved there; one found in neither is kept as a paraphrase.
place_quote <- function(quote, from, narrative) {
  quote <- s1(quote)
  from <- if (s1(from) %in% c("problem", "wishlist")) s1(from) else ""
  if (!nzchar(quote)) return(list(quote = "", from = "", verbatim = FALSE))
  if (nzchar(from) && quote_in_text(quote, narrative[[from]])) return(list(quote = quote, from = from, verbatim = TRUE))
  for (f in c("problem", "wishlist")) if (quote_in_text(quote, narrative[[f]])) return(list(quote = quote, from = f, verbatim = TRUE))
  list(quote = quote, from = from, verbatim = FALSE)
}

finish_desired_state <- function(ds, rec) {
  nar <- rec$narrative
  quoted <- function(x, field) {
    p <- place_quote(x$quote, x$from, nar)
    out <- list(text = s1(x[[field]]), quote = p$quote, from = p$from, verbatim = p$verbatim)
    names(out)[1] <- field
    out
  }
  keep <- function(lst, field) Filter(function(x) nzchar(x[[field]]), lapply(items(lst), quoted, field = field))
  sols <- keep(ds$stated_solutions, "solution")
  raw_sols <- Filter(function(x) nzchar(s1(x$solution)), items(ds$stated_solutions))
  notes <- character(0)
  for (k in seq_along(sols)) {
    sols[[k]]$id <- paste0("SOL-", k)
    needs <- unique(s1v(raw_sols[[k]]$underlying_needs))
    said <- paste(sols[[k]]$solution, sols[[k]]$quote)
    again <- vapply(needs, restates_solution, logical(1), solution_text = said)
    if (any(again)) notes <- c(notes, sprintf("%s: dropped %d need(s) that only repeated the solution: %s", sols[[k]]$id, sum(again),
                                              paste0("\u201c", needs[again], "\u201d", collapse = "; ")))
    sols[[k]]$underlying_needs <- needs[!again]
  }
  # Each phrase sits in one list: a capability that repeats a solution's quote goes.
  overlaps <- function(a, b) { a <- normalize_for_match(a); b <- normalize_for_match(b)
    nzchar(a) && nzchar(b) && (grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE)) }
  caps <- keep(ds$desired_capabilities, "capability")
  dup <- vapply(caps, function(c) any(vapply(sols, function(x) overlaps(c$quote, x$quote), logical(1))), logical(1))
  if (any(dup)) notes <- c(notes, sprintf("Dropped %d desired capabilit%s that repeated a stated solution.", sum(dup), if (sum(dup) == 1) "y" else "ies"))
  list(
    summary = s1(ds$summary),
    pain_points = keep(ds$pain_points, "pain"),
    stated_solutions = sols,
    desired_capabilities = caps[!dup],
    expected_improvements = keep(ds$expected_improvements, "improvement"),
    notes = notes
  )
}

# --- step 3: reconcile ---------------------------------------------------------

stage_reconcile_model <- function(rec, org, cfg, cs, ds, code_reqs = answer_requirements(rec, org, cs)) {
  sol_ids <- vapply(ds$stated_solutions, `[[`, "", "id")
  schema <- s_obj(
    gaps = s_arr(s_obj(area = s_str("The part of the work, in a few words."),
                       today = s_str("How it works today, from the current state."),
                       desired = s_str("What the employee wants, from the desired state."),
                       gap = s_str("What is missing or wrong today compared with the wish, in a few words. Not a requirement.")),
                 "The differences between today and the wish. One item per distinct gap."),
    problem_statements = s_arr(s_obj(statement = s_str("Who is affected, what happens, and what it costs."),
                                     quote = s_str("The employee's exact words behind it, or an empty string."),
                                     from = s_enum(c("problem", "wishlist", "none"))),
                               "One problem statement per pain point."),
    requirements = s_arr(s_obj(
      statement = s_str("One testable requirement, written 'The process must ...' or 'Staff must be able to ...'. A need, not a product or a feature."),
      type = s_enum(org$requirement_types),
      origin = s_enum(c("explicit", "derived", "proposed")),
      quote = s_str("The employee's exact words this comes from, copied character for character, or an empty string."),
      quote_from = s_enum(c("problem", "wishlist", "none")),
      questions = s_arr(s_enum(prompt_qids(org)), "The question numbers this comes from."),
      solution = s_enum(c("none", sol_ids), "The stated solution whose underlying need this meets, or none."),
      gaps = s_arr(s_int(), "The numbers of the gaps this requirement closes, counting the first gap as 1."),
      rationale = s_str("Why it is needed. Required when the origin is proposed."),
      priority = s_enum(org$priority_values),
      scope_category = s_enum(org$scope_categories),
      scenario = s_str("When it applies, in a few words."),
      acceptance_criteria = s_arr(s_obj(given = s_str(), when = s_str(), then = s_str("An observable, measurable result.")),
                                  "At least one.")
    ), "Requirements for the employee's needs: one per underlying need and per desired capability. Not the ones ALREADY WRITTEN.")
  )
  view_cs <- cs[c("summary", "steps", "business_rules", "exceptions", "constraints", "facts", "systems", "success_measure")]
  view_ds <- ds[c("summary", "pain_points", "stated_solutions", "desired_capabilities", "expected_improvements")]
  written <- paste0("- ", vapply(code_reqs, `[[`, "", "statement"), collapse = "\n")
  system <- paste(SYSTEM_BASE,
    "Your task: reconcile the current state (from the questionnaire) with the desired state (from the employee's words), then write the requirements.",
    RECONCILE_RULES, priority_guidance(org, rec$classification))
  prompt <- paste0(
    "CURRENT STATE, from the questionnaire\n", to_json(view_cs),
    "\n\nDESIRED STATE, from the employee's words\n", to_json(view_ds),
    "\n\nTHE EMPLOYEE'S WORDS\nThe problem: ", rec$narrative$problem, "\nThe wishlist: ", rec$narrative$wishlist,
    "\n\nTHE QUESTIONNAIRE ANSWERS\n", answers_block(rec, org),
    "\n\nCLASSIFICATION, fixed by rules\n", classification_block(rec$classification),
    "\n\nALREADY WRITTEN by code from the answers (do not repeat these)\n", if (length(code_reqs)) written else "(none)")
  res <- llm_structured(cfg, system, prompt, schema, "requirements", max_tokens = 7000)
  # The model's own requirements first, then the ones code wrote. A model
  # requirement that repeats one of code's is dropped and noted.
  mine <- Filter(function(r) nzchar(s1(r$statement)), items(res$value$requirements))
  again <- vapply(mine, function(r) any(vapply(code_reqs, function(c) similar_statements(s1(r$statement), c$statement, 0.6), logical(1))), logical(1))
  res$value$requirements <- c(mine[!again], code_reqs)
  if (any(again)) res$value$notes <- sprintf("Dropped %d model requirement(s) that repeated ones written from the answers: %s", sum(again),
                                             paste0("\u201c", vapply(mine[again], function(r) s1(r$statement), ""), "\u201d", collapse = "; "))
  res
}

# Requirements that follow straight from the answers. Code writes these, in
# both paths: the model is told they exist and doesn't spend tokens on them.
new_req_list <- function(org, prio) {
  reqs <- list()
  add <- function(statement, type, origin, quote = "", from = "none", questions = character(0), solution = "none",
                  gaps = integer(0), rationale = "", priority = prio, scenario = "", acceptance = list()) {
    reqs[[length(reqs) + 1]] <<- list(statement = statement, type = type, origin = origin, quote = quote, quote_from = from,
      questions = questions, solution = solution, gaps = gaps, rationale = rationale, priority = priority,
      scope_category = org$scope_categories[1], scenario = scenario, acceptance_criteria = acceptance)
  }
  list(add = add, get = function() reqs)
}

answer_requirements <- function(rec, org, cs, measure_gaps = integer(0)) {
  q <- function(k) qid_for(org, k)
  a <- function(k) answer_string(rec$answers, org, k)
  reg <- "Regulatory"
  L <- new_req_list(org, rec$classification$priority)
  add <- L$add
  measure <- a("success_measure")
  if (nzchar(measure)) {
    add(paste("The process must meet this success measure:", measure), "Business", "explicit", questions = q("success_measure"),
        scenario = "Measuring whether the change worked.", gaps = measure_gaps,
        acceptance = list(ac("a baseline measured before the change", "the same measure is taken after go-live", sub("[.]$", "", measure))))
  }
  for (r in cs$business_rules) {
    add(paste("The process must apply this rule:", r$rule), "Decision logic", "derived", questions = r$questions,
        scenario = "Every case the rule covers.",
        acceptance = list(ac("a case the rule covers", "the case is handled", "the outcome follows the rule, and a reviewer can see which rule applied")))
  }
  sens <- answer_values(rec$answers, org, "sensitive_data")
  if (any(sens %in% c("Member health information", "Other confidential data"))) {
    add(sprintf("Only people who need %s for this work may see it, and access must be logged.", tolower(sens[1])), "Nonfunctional", "derived",
        questions = q("sensitive_data"), priority = reg, scenario = "Anyone opening member information during the work.",
        acceptance = list(ac("a user without a business need for the record", "they try to open it", "access is refused and the attempt is logged")))
  }
  regs <- setdiff(answer_values(rec$answers, org, "regulations"), c("None", "Not sure"))
  if (length(regs)) {
    add(sprintf("The changed process must stay compliant with %s, confirmed by Compliance before go-live.", paste(regs, collapse = ", ")),
        "Nonfunctional", "derived", questions = q("regulations"), priority = reg, scenario = "Any audit or review of the changed process.",
        acceptance = list(ac("the changed process is ready for go-live", "Compliance reviews it", "Compliance records that it meets the named rules")))
  }
  dm <- answer_values(rec$answers, org, "data_movement")
  if (any(dm %in% c("Between our systems", "With outside partners"))) {
    sys <- cs$systems
    add(sprintf("Information must move %s%s without being typed in again by hand.", tolower(dm[1]),
                if (length(sys)) paste0(" (", paste(sys, collapse = ", "), ")") else ""),
        "Functional", "derived", questions = c(q("data_movement"), q("systems")), scenario = "Information created in one place is needed in another.",
        acceptance = list(ac("information is entered once", "the next step needs it", "it is available there without re-entry")))
  }
  md <- answer_values(rec$answers, org, "member_decisions")
  if ("Yes, directly" %in% md) {
    add("A qualified person must remain responsible for every decision about a member's care, coverage, authorization, payment or appeal.",
        "Decision logic", "derived", questions = q("member_decisions"), priority = reg, scenario = "Any step that affects a decision about a member.",
        acceptance = list(ac("a decision about a member is affected by the change", "the decision is made", "a named, qualified person made or approved it")))
  }
  deadline <- rec$answers[[q("deadline")]]
  if (nzchar(deadline$detail %||% "")) {
    add(sprintf("The change must be in place by %s.", deadline$detail), "Transition", "explicit", questions = q("deadline"),
        priority = if ("Required by regulation or contract" %in% chr(deadline$value)) reg else rec$classification$priority, scenario = "Planning.",
        acceptance = list(ac("the project plan", "the date arrives", "the change is live and in use")))
  }
  # Proposed only where this request gives a reason, never as boilerplate.
  if (nzchar(measure)) {
    add("Before go-live, today's value of the success measure must be recorded, so the improvement can be shown.", "Transition", "proposed",
        rationale = sprintf("The success measure in question %s can't show improvement without a baseline.", sub("^Q", "", q("success_measure"))),
        scenario = "Preparing for go-live.",
        acceptance = list(ac("the success measure", "the project prepares for go-live", "a dated baseline value is recorded")))
  }
  if (length(regs) || "Yes, directly" %in% md) {
    add("The process must record who or what made each decision or assignment, and when.", "Nonfunctional", "proposed",
        rationale = "Rules or audits apply, or members are affected, so each decision needs to be traceable.", scenario = "Reviewing past work.",
        acceptance = list(ac("a decision made in the changed process", "someone reviews it later", "they can see who or what made it and when")))
  }
  L$get()
}

reconcile_rules <- function(rec, org, cs, ds) {
  measure <- answer_string(rec$answers, org, "success_measure")
  L <- new_req_list(org, rec$classification$priority)
  add <- L$add
  # Each pain point is paired with the wish that shares most words with it.
  wanted <- c(lapply(ds$desired_capabilities, function(x) list(text = x$capability, kind = "capability")),
              lapply(ds$stated_solutions, function(x) list(text = x$solution, kind = "solution", id = x$id)))
  pains <- ds$pain_points[seq_len(min(3, length(ds$pain_points)))]
  match_of <- vapply(pains, function(p) {
    if (!length(wanted)) return(0L)
    score <- vapply(wanted, function(w) length(intersect(word_stems(p$pain), word_stems(w$text))), 0L)
    if (max(score) == 0) 0L else which.max(score)
  }, 0L)
  gaps <- lapply(seq_along(pains), function(k) {
    w <- if (match_of[k] > 0) wanted[[match_of[k]]]$text else measure
    list(area = sprintf("Pain point %d", k), today = pains[[k]]$pain, desired = w,
         gap = if (match_of[k] > 0) "Not worked out by the fixed rules: for the business owner and the employee to settle." else
               "No wish speaks to this pain point; the success measure is the only target.")
  })
  gaps_for <- function(i) which(match_of == i)
  for (i in seq_along(ds$desired_capabilities)) {
    s <- ds$desired_capabilities[[i]]
    add(sprintf("Staff must be able to do what the employee asked for: \u201c%s\u201d", sub("[.]$", "", s$quote)), "Functional", "explicit",
        quote = s$quote, from = s$from, scenario = "The work described in the wishlist.", gaps = gaps_for(i),
        acceptance = list(ac("the change is in place", "a staff member does the work described", "they can do what was asked for, as confirmed by the requester")))
  }
  for (j in seq_along(ds$stated_solutions)) {
    s <- ds$stated_solutions[[j]]
    add(sprintf("The process must meet the need behind the employee's suggestion (%s). The need must be confirmed before design.", s$id),
        "Functional", "derived", quote = s$quote, from = s$from, solution = s$id, scenario = "The need behind a suggested solution.",
        gaps = gaps_for(length(ds$desired_capabilities) + j),
        acceptance = list(ac("the underlying need is confirmed with the employee", "the change is in place", "the need is met without relying on the suggested solution being built as described")))
  }
  list(
    gaps = gaps,
    problem_statements = lapply(ds$pain_points, function(p) list(statement = p$pain, quote = p$quote, from = p$from)),
    requirements = c(L$get(), answer_requirements(rec, org, cs, measure_gaps = gaps_for(0L)))
  )
}

finish_reconcile <- function(rq) {
  list(
    gaps = Filter(function(g) nzchar(g$gap) || nzchar(g$area), lapply(items(rq$gaps), function(g) {
      list(area = s1(g$area), today = s1(g$today), desired = s1(g$desired), gap = s1(g$gap))
    })),
    problem_statements = Filter(function(p) nzchar(p$statement), lapply(items(rq$problem_statements), function(p) {
      list(statement = s1(p$statement), quote = s1(p$quote), from = s1(p$from))
    })),
    requirements = items(rq$requirements),
    notes = s1v(rq$notes)
  )
}

# --- step 4: use -----------------------------------------------------------------

stage_usecases_model <- function(rec, org, cfg, draft) {
  reqs <- draft$requirements
  req_ids <- vapply(reqs, `[[`, "", "id")
  enum_ids <- if (length(req_ids)) req_ids else "none"
  schema <- s_obj(
    summary = s_str("Three sentences for the business owner: the problem, what is wanted, and the biggest gap."),
    use_cases = s_arr(s_obj(
      title = s_str(), actor = s_str("A role."), trigger = s_str("What starts it."),
      main_flow = s_arr(s_str("One step."), "The normal flow once the needs are met, in order."),
      alternate_flows = s_arr(s_obj(condition = s_str("The exception that starts this flow."), steps = s_arr(s_str())),
                              "One for each exception in the current state that applies."),
      requirements = s_arr(s_enum(enum_ids), "The requirement IDs this use case exercises.")
    ), "How the work will flow. Use cases are not tests."),
    unresolved_decisions = s_arr(s_obj(
      question = s_str("A question someone must answer before design."),
      why = s_str("What the answer changes."),
      kind = s_enum(DECISION_KINDS), owner = s_enum(OWNER_ROLES),
      blocks = s_arr(s_enum(enum_ids), "The requirement IDs that wait on the answer.")
    ), "Contradictions between the questionnaire and the employee's words, missing evidence, and decisions only the business owner can make."),
    assumptions = s_arr(s_str(), "Assumptions you made that someone should check.")
  )
  req_lines <- vapply(reqs, function(r) sprintf("%s [%s, %s] %s", r$id, r$type, r$origin, r$statement), "")
  cs <- draft$current_state
  system <- paste(SYSTEM_BASE,
    "Your task: write the use cases and list what is still unresolved.",
    "Alternate flows come from the exceptions in the current state.",
    "Look for contradictions between the questionnaire and the employee's words (for example, the answers say weekly but the words say every day),",
    "and for missing evidence (an unstated rule a requirement depends on, no baseline for the success measure).",
    "Each unresolved decision must say who decides and which requirements wait on it. Put the decisions that unblock the most first.")
  prompt <- paste0(
    "REQUIREMENTS\n", paste(req_lines, collapse = "\n"),
    "\n\nCURRENT STATE\n", to_json(cs[c("steps", "business_rules", "exceptions", "facts")]),
    "\n\nSTATED SOLUTIONS\n", to_json(draft$desired_state$stated_solutions),
    "\n\nTHE EMPLOYEE'S WORDS\nThe problem: ", rec$narrative$problem, "\nThe wishlist: ", rec$narrative$wishlist,
    "\n\nTHE QUESTIONNAIRE ANSWERS\n", answers_block(rec, org))
  llm_structured(cfg, system, prompt, schema, "use_cases", max_tokens = 4000)
}

usecases_rules <- function(rec, org, draft) {
  q <- function(k) qid_for(org, k)
  reqs <- draft$requirements
  functional <- vapply(Filter(function(r) r$type %in% c("Functional", "Decision logic"), reqs), `[[`, "", "id")
  cs <- draft$current_state
  alternates <- lapply(cs$exceptions, function(e) list(condition = e$exception,
    steps = c("The case is flagged to the responsible person.", "They resolve it, and the outcome is recorded.")))
  decisions <- list()
  addd <- function(question, why, kind, owner, blocks = character(0)) {
    decisions[[length(decisions) + 1]] <<- list(question = question, why = why, kind = kind, owner = owner, blocks = blocks)
  }
  for (s in draft$desired_state$stated_solutions) {
    blocked <- vapply(Filter(function(r) identical(r$solution_ref, s$id), reqs), `[[`, "", "id")
    addd(sprintf("What need is behind the suggestion \u201c%s\u201d?", s$quote),
         "Requirements describe needs; the suggested solution is one way to meet them.", "missing evidence", "Requester", blocked)
  }
  if (!length(cs$business_rules)) {
    addd("Which rules decide how this work is done?", "Question 11 was left blank, and decision logic can't be written without the rules.",
         "missing evidence", "Business owner", functional)
  }
  if (!length(cs$exceptions)) {
    addd("What happens today when a case doesn't fit the usual way?", "Question 12 was left blank, so the use cases have no alternate flows.",
         "missing evidence", "Requester", character(0))
  }
  if (nzchar(answer_string(rec$answers, org, "success_measure"))) {
    addd("What is today's value of the success measure?", "Without a baseline nobody can tell whether the change worked.",
         "missing evidence", "Requester", character(0))
  }
  list(
    summary = "",
    use_cases = list(list(
      title = "Handle the work through the changed process", actor = role_actor(answer_string(rec$answers, org, "role")),
      trigger = "The work described in the request arrives.",
      main_flow = c("The work arrives.", "It is routed and handled as the requirements describe.", "The responsible person checks the result.", "The outcome is recorded."),
      alternate_flows = alternates, requirements = functional)),
    unresolved_decisions = decisions,
    assumptions = c("These requirements were drafted by fixed rules, not the language model; a person should rewrite each as a testable statement.",
                    if (length(cs$systems)) paste("The systems named in question", q("systems"), "are the ones that would change."))
  )
}

# --- running the four steps --------------------------------------------------------

# progress(stage, label) is called before each step, for the progress display.
run_draft <- function(rec, org, cfg, progress = function(stage, label) invisible()) {
  t0 <- Sys.time()
  use_model <- isTRUE(cfg$llm_enabled)
  stages <- list()
  retries <- character(0)
  step <- function(i, model_fn, rules_fn) {
    progress(i, STAGE_LABELS[i])
    s0 <- Sys.time()
    err <- ""
    if (use_model) {
      res <- tryCatch(model_fn(), error = function(e) e)
      if (!inherits(res, "error")) {
        stages[[i]] <<- list(stage = i, label = STAGE_LABELS[i], by = "model",
                             seconds = round(as.numeric(difftime(Sys.time(), s0, units = "secs")), 1),
                             output_tokens = res$stats$output_tokens %||% NA, error = "")
        if (nzchar(res$stats$retry_reason %||% ""))
          retries <<- c(retries, sprintf("Step %d: %s; the second try worked.", i, res$stats$retry_reason))
        return(res$value)
      }
      err <- conditionMessage(res)
    }
    out <- rules_fn()
    stages[[i]] <<- list(stage = i, label = STAGE_LABELS[i], by = "rules",
                         seconds = round(as.numeric(difftime(Sys.time(), s0, units = "secs")), 1), output_tokens = NA, error = err)
    out
  }

  cs <- finish_current_state(step(1, function() stage_current_model(rec, org, cfg), function() current_state_rules(rec, org)), rec, org)
  ds <- finish_desired_state(step(2, function() stage_desired_model(rec, org, cfg), function() desired_state_rules(rec, org)), rec)
  rq <- finish_reconcile(step(3, function() stage_reconcile_model(rec, org, cfg, cs, ds), function() reconcile_rules(rec, org, cs, ds)))
  draft <- list(current_state = cs, desired_state = ds, pre_log = c(retries, cs$notes, ds$notes, rq$notes))
  draft$current_state$notes <- NULL
  draft$desired_state$notes <- NULL
  rq$notes <- NULL
  draft <- check_requirements(c(draft, rq), rec, org)
  draft$pre_log <- NULL
  uc <- step(4, function() stage_usecases_model(rec, org, cfg, draft), function() usecases_rules(rec, org, draft))
  draft <- check_use_cases(draft, uc, org)
  late <- setdiff(retries, draft$check_log)                # a retry in step 4
  if (length(late)) draft$check_log <- c(draft$check_log, late)

  by <- unique(vapply(stages, `[[`, "", "by"))
  draft$generated_by <- if (identical(by, "model")) "model" else if (identical(by, "rules")) "rules" else "mixed"
  draft$model <- if (use_model) cfg$llm_model else ""
  draft$stages <- stages
  draft$seconds <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")))
  draft$note <- draft_note(draft, cfg)
  if (!nzchar(draft$summary)) draft$summary <- fallback_summary(rec, draft)
  draft
}

draft_note <- function(draft, cfg) {
  if (!isTRUE(cfg$llm_enabled)) return("The local model is switched off (REQAUTO_LLM_ENABLED=0), so fixed rules drafted this.")
  failed <- Filter(function(s) identical(s$by, "rules"), draft$stages)
  if (!length(failed)) return("")
  steps <- vapply(failed, function(s) sprintf("step %d (%s)", s$stage, tolower(s$label)), "")
  reason <- s1(failed[[1]]$error)
  sprintf("Fixed rules drafted %s because the model failed%s.", paste(steps, collapse = " and "),
          if (nzchar(reason)) paste0(": ", substr(reason, 1, 160)) else "")
}

fallback_summary <- function(rec, draft) {
  first <- split_sentences(rec$narrative$problem)[1] %||% ""
  wish <- split_sentences(rec$narrative$wishlist)[1] %||% ""
  paste0(if (nzchar(first)) paste0("The employee describes this problem: \u201c", sub("[.]$", "", first), "\u201d. ") else "",
         if (nzchar(wish)) paste0("They wish for: \u201c", sub("[.]$", "", wish), "\u201d.") else "")
}
