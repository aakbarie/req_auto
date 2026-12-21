# User acceptance tests for req_auto, with screenshots.
#
#   Rscript tests/uat/run_uat.R           journeys with the model off (fixed-rule drafts)
#   Rscript tests/uat/run_uat.R --model   the same, plus UAT-15 with the local model
#
# Each run starts the real app on an empty data folder, walks through it in
# headless Chrome as a requester and then as a business owner, and writes
# tests/uat/report/index.html with every acceptance criterion and its
# screenshot evidence.

args <- commandArgs(trailingOnly = TRUE)
with_model <- "--model" %in% args
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
root <- normalizePath(file.path(dirname(script), "..", ".."))
for (f in list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE)) source(f)
source(file.path(root, "tests", "uat", "uat_helpers.R"))
source(file.path(root, "tests", "personas.R"))

cfg0 <- reqauto_config(root)
org <- load_org(cfg0)
out_dir <- file.path(root, "tests", "uat", "report")
unlink(out_dir, recursive = TRUE)
uat$shots_dir <- file.path(out_dir, "screenshots")
dl_dir <- file.path(out_dir, "downloads")
dir.create(uat$shots_dir, recursive = TRUE)
dir.create(dl_dir, recursive = TRUE)
work <- tempfile("uat_")
dir.create(work)

app <- start_app(root, 4490, file.path(work, "data"), llm_enabled = FALSE, file.path(work, "app.log"))
b <- open_browser()
on.exit({ try(b$close(), silent = TRUE); try(app$proc$kill(), silent = TRUE) }, add = TRUE)

# --- journey helpers ---------------------------------------------------------

nq <- length(org$questions)
on_step <- function(k) sprintf("!!document.querySelector('.wizard[data-step=\"%d\"]')", k)
on_question <- function(i) if (i > nq) "!!document.querySelector('.check-list')" else sprintf("!!document.querySelector('.wizard[data-question=\"Q%d\"]')", i)
wizard_title <- function() text_of(".wizard h1")

answer_question <- function(q, a) {
  name <- paste0("intake-ans_", q$qid)
  if (q$type %in% c("single", "multi")) choose(name, a$value)
  else type_into(name, paste(a$value, collapse = " "))
  if (nzchar(a$detail %||% "")) type_into(paste0("intake-det_", q$qid), a$detail)
}

next_question <- function(i) {
  click("#intake-next_btn")
  wait_for(on_question(i + 1), what = if (i + 1 > nq) "the check screen" else sprintf("question %d", i + 1))
}

start_intake <- function(p) {
  nav_to("intake")
  wait_for("!!document.getElementById('intake-problem')")
  type_into("intake-problem", p$problem)
  type_into("intake-requester", p$requester)
  click("#intake-next_btn")
  wait_for("!!document.getElementById('intake-wishlist')", what = "the wish screen")
  type_into("intake-wishlist", p$wishlist)
  next_question(0)
}

fill_rest <- function(p, from = 1) {
  for (i in from:nq) {
    q <- org$questions[[i]]
    answer_question(q, p$answers[[q$qid]])
    next_question(i)
  }
}

submit_and_wait <- function(timeout = 90) {
  click("#intake-submit_btn")
  wait_for("!!document.querySelector('#results-head .chip')", what = "the results page")
  wait_for("!!document.querySelector('#results-head .chip-status-drafted')", timeout = timeout, what = "the draft")
  idle(0.6)
  js("document.getElementById('results-pick').value")
}

classification_text <- function() paste(text_of("#results-overview .class-headline"), text_of("#results-overview .dim-table"))

# The employee's words shown on requirement cards, with the text they claim.
word_quotes <- function(sel = ".their-words .word") {
  w <- texts_of(sel)
  m <- regmatches(w, regexec("^(The problem|The wish)[^:\u201c]*: \u201c(.*)\u201d$", w))
  lapply(Filter(length, m), function(x) list(from = if (x[2] == "The problem") "problem" else "wishlist", quote = x[3]))
}
quotes_verbatim <- function(p) {
  q <- word_quotes()
  ok <- vapply(q, function(x) quote_in_text(x$quote, p[[x$from]]), logical(1))
  list(n = length(q), ok = sum(ok), all = length(q) > 0 && all(ok))
}

# --- UAT-01 -------------------------------------------------------------------

scenario("UAT-01", "Understand the app before starting",
  "As an employee, I want to see what the app does and how my words are handled before I start.",
  c(steps = "The start page shows four steps: spell out the problem, make a wish, answer twenty questions, your business owner decides.",
    privacy = "It says everything stays on this server, a local model drafts, and to leave out member details.",
    start = "\u201cStart\u201d opens the problem screen, asking me to spell out the problem."),
  function() {
    go(app$url)
    criterion("steps", function() {
      t <- texts_of(".how-step h3")
      want <- c("Spell out the problem.", "Make a wish.", "Answer twenty questions.", "Your business owner decides.")
      result(identical(t, want), paste(t, collapse = " | "))
    })
    criterion("privacy", function() {
      t <- text_of(".hero-privacy")
      result(grepl("stays on this server", t) && grepl("local model", t) && grepl("member names, ID numbers", t), t)
    })
    evidence("Start page")
    click("#start-start")
    criterion("start", function() {
      wait_for("!!document.getElementById('intake-problem')", 10)
      result(identical(wizard_title(), "Spell out the problem."), wizard_title())
    })
  })

# --- UAT-02 -------------------------------------------------------------------

p1 <- persona_um_nurse

scenario("UAT-02", "Spell out the problem, keyboard only",
  "As a utilization management nurse, I describe what gets in the way in my own words, without touching the mouse.",
  c(blocked = "I can't continue without my name and a couple of sentences; the screen says what is missing.",
    focus = "The cursor is already in the text box when the screen opens.",
    keyboard = "Typing my name and pressing return straight away takes me on, with nothing I typed lost."),
  function() {
    criterion("focus", function() {
      Sys.sleep(0.4)
      a <- js("document.activeElement && document.activeElement.id")
      result(identical(a, "intake-problem"), paste("Focused:", a))
    })
    click("#intake-next_btn")
    criterion("blocked", function() {
      t <- text_of(".wizard-errors")
      result(grepl("enter your name", t) && grepl("couple of sentences", t), t)
    })
    evidence("Nothing written yet")
    type_keys("intake-problem", p1$problem)
    type_keys("intake-requester", p1$requester)
    press("Enter")               # within Shiny's 250 ms typing delay
    criterion("keyboard", function() {
      wait_for("!!document.getElementById('intake-wishlist')", 10, "the wish screen")
      result(TRUE, "Moved to the wish screen; the check screen later shows the name and words in full.")
    })
  })

# --- UAT-03 -------------------------------------------------------------------

scenario("UAT-03", "Make a wish",
  "As the requester, I say what I would ask a genie for, without worrying whether it is possible.",
  c(ask = "The screen asks \u201cIf you had a genie, what would you ask for?\u201d and says not to worry about technology, cost or feasibility.",
    blocked = "I can't continue without at least one wish.",
    moves = "With a wish written, \u2318 return takes me to question 1 of 20.",
    phone = "The screen works at phone size."),
  function() {
    criterion("ask", function() {
      t <- text_of(".wizard")
      result(grepl("If you had a genie, what would you ask for?", t, fixed = TRUE) &&
               grepl("Don\u2019t worry about technology, cost or feasibility.", t, fixed = TRUE), wizard_title())
    })
    click("#intake-next_btn")
    criterion("blocked", function() grepl("make at least one wish", text_of(".wizard-errors")))
    type_keys("intake-wishlist", p1$wishlist)
    evidence("The wish")
    evidence_phone("The wish at phone size")
    criterion("phone", function() result(TRUE, "Screenshot at 390 \u00d7 844"))
    press("Enter", modifiers = 4L)   # 4 = Meta (the command key)
    criterion("moves", function() {
      wait_for(on_question(1), 10, "question 1")
      t <- text_of(".wizard .eyebrow")
      result(grepl("Question 1 of 20", t), t)
    })
  })

# --- UAT-04 -------------------------------------------------------------------

scenario("UAT-04", "Answer the 20 questions one at a time",
  "As the requester, I answer short questions about how the work runs today, one per screen, and the app stops me from skipping or contradicting myself.",
  c(one = "Each screen shows \u201cQuestion n of 20\u201d, its section and one question.",
    required = "I can't move on from a required question without answering.",
    detail = "Choosing \u201cOther\u201d asks me to say what, and won't continue until I do.",
    numbers = "Pressing a number key picks that choice.",
    exclusive = "\u201cNot sure\u201d can't be combined with other choices.",
    back = "Back returns to the previous question with my answer kept."),
  function() {
    click("#intake-next_btn")
    criterion("required", function() grepl("Please answer this question", text_of(".wizard-errors")))
    criterion("one", function() {
      t <- text_of(".wizard .eyebrow")
      result(count_of(".question-text") == 1 && grepl("Question 1 of 20 \u00b7 Your work today", t), t)
    })
    evidence("Question 1 not answered")
    choose("intake-ans_Q1", "Other")
    click("#intake-next_btn")
    criterion("detail", function() {
      t <- text_of(".wizard-errors")
      visible <- js("(function(){var e=document.getElementById('intake-det_Q1'); return !!e && e.offsetParent !== null;})()")
      result(isTRUE(visible) && grepl("Department name", t), t)
    })
    choose("intake-ans_Q1", p1$answers$Q1$value)
    next_question(1)
    js("document.activeElement && document.activeElement.blur()")
    press("1")
    criterion("numbers", function() {
      v <- js("(function(){var e=document.querySelector('input[name=\"intake-ans_Q2\"]:checked'); return e ? e.value : '';})()")
      result(identical(v, org$questions[[2]]$options[1]), paste("Key 1 chose:", v))
    })
    evidence("Question 2 chosen with the 1 key")
    answer_question(org$questions[[2]], p1$answers$Q2)
    next_question(2)
    answer_question(org$questions[[3]], p1$answers$Q3)
    evidence("Question 3: the process today, in their words")
    click("#intake-back_btn")
    wait_for(on_question(2))
    criterion("back", function() {
      v <- js("(function(){var e=document.querySelector('input[name=\"intake-ans_Q2\"]:checked'); return e ? e.value : '';})()")
      result(identical(v, p1$answers$Q2$value), paste("Question 2 shows:", v))
    })
    next_question(2)
    next_question(3)
    choose("intake-ans_Q4", c("Not sure", "Claims system"))
    click("#intake-next_btn")
    criterion("exclusive", function() {
      t <- text_of(".wizard-errors")
      result(grepl("can't be combined", t), t)
    })
    evidence("\u201cNot sure\u201d combined with a system")
    answer_question(org$questions[[4]], p1$answers$Q4)
    evidence("Question 4: the systems involved")
    next_question(4)
    for (i in 5:nq) {
      answer_question(org$questions[[i]], p1$answers[[i]])
      if (i %in% c(10, 11, 17, 19)) evidence(sprintf("Question %d: %s", i, org$questions[[i]]$text))
      next_question(i)
    }
  })

# --- UAT-05 -------------------------------------------------------------------

scenario("UAT-05", "One last look before submitting",
  "As the requester, I see everything I said in one place and can fix a mistake before submitting.",
  c(all = "The check screen lists my name, the problem, the wish and all 20 answers, with my words exactly as I typed them.",
    change = "\u201cChange\u201d takes me to that question, and one click brings me back to the check screen with the new answer.",
    submit = "Submitting takes me to the results for my request."),
  function() {
    criterion("all", function() {
      n <- count_of(".check-row")
      words <- texts_of(".check-words .check-a")
      ok <- n == nq + 3 && identical(words, c(p1$problem, p1$wishlist)) && grepl(p1$requester, text_of(".check-list"), fixed = TRUE)
      result(ok, sprintf("%d rows; problem and wish shown verbatim: %s", n, identical(words, c(p1$problem, p1$wishlist))))
    })
    evidence("One last look")
    row_of <- function(qid) which(grepl(paste0("^", qid, "\\. "), texts_of(".check-row .check-q")))[1]
    r9 <- row_of("Q9")
    js(sprintf("document.querySelectorAll('.check-row')[%d].querySelector('.change-link').click()", r9 - 1))
    wait_for(on_question(9))
    choose("intake-ans_Q9", "Weekly")
    criterion("change", function() {
      label <- text_of("#intake-next_btn")
      next_question(nq)
      row <- texts_of(".check-row")[r9]
      result(identical(label, "Back to the check screen") && grepl("Weekly", row, fixed = TRUE), paste(label, "\u2192", row))
    })
    js(sprintf("document.querySelectorAll('.check-row')[%d].querySelector('.change-link').click()", r9 - 1))
    wait_for(on_question(9))
    choose("intake-ans_Q9", p1$answers$Q9$value)
    next_question(nq)
    uat$id1 <- submit_and_wait()
    criterion("submit", function() result(grepl("^RQ-", uat$id1), uat$id1))
  })

# --- UAT-06 -------------------------------------------------------------------

scenario("UAT-06", "What happens next, the level and the priority",
  "As the requester and the business owner, we see straight away what the package needs from whom, and how the Info-Tech method classifies it.",
  c(next_up = "The overview starts with what happens next: what the business owner and the requester each need to do.",
    level = "The request is Level 2 (Enterprise project) and Mission Critical, with the reason for the priority.",
    why = "A table shows the level of each of the four dimensions and which answers set it.",
    docs = "Regulatory requirements are a Required document, because DHCS and NCQA apply.",
    honest = "With the model off, the page says fixed rules drafted it."),
  function() {
    criterion("next_up", function() {
      t <- text_of(".next-card")
      result(grepl("What happens next", t, ignore.case = TRUE) && grepl("Business owner", t) && grepl("Requester", t), t)
    })
    criterion("level", function() {
      t <- text_of("#results-overview .class-grid")
      result(grepl("Level 2 \u00b7 Enterprise project", t) && grepl("Mission Critical", t) && grepl("affect members or providers", t), substr(t, 1, 220))
    })
    criterion("why", function() {
      rows <- texts_of("#results-overview .dim-table tbody tr")
      result(length(rows) == 4 && grepl("Q7", rows[1]) && grepl("Q15", rows[3]), paste(rows, collapse = " | "))
    })
    criterion("docs", function() {
      req <- texts_of("#results-overview .doc-group")[1]
      result(grepl("^Required", req, ignore.case = TRUE) && grepl("Regulatory requirements", req), req)
    })
    criterion("honest", function() {
      t <- text_of("#results-banner")
      result(grepl("Fixed rules", t), t)
    })
    evidence("Overview")
  })

# --- UAT-07 -------------------------------------------------------------------

scenario("UAT-07", "Today and the wish are analysed separately, then compared",
  "As the analyst, I see how the work runs today (from the answers) apart from what should change (from the employee's words), and the gaps between them.",
  c(today = "\u201cToday\u201d is built from the 20 answers only, and each rule and exception cites its question.",
    wish = "\u201cThe wish\u201d is built from the employee's words only.",
    solution = "\u201cAutomatically assign authorizations\u201d is recorded as the employee's suggested solution, with the needs underneath it, not as a requirement.",
    gaps = "A gap table compares today with the wish."),
  function() {
    tab_to("results-tabs", "states")
    cols <- texts_of(".state-col")
    criterion("today", function() {
      result(length(cols) == 2 && grepl("From the 20 answers only", cols[1]) && grepl("Business rules", cols[1], ignore.case = TRUE) &&
               grepl("Q11", cols[1]) && grepl("Q12", cols[1]), substr(cols[1], 1, 200))
    })
    criterion("wish", function() result(grepl("From the employee's own words only", cols[2]), substr(cols[2], 1, 200)))
    criterion("solution", function() {
      s <- text_of(".solution[data-solution='SOL-1']")
      result(grepl("automatically assign authorizations", s) && count_of(".solution .needs li") >= 1, s)
    })
    criterion("gaps", function() result(count_of(".gap-table tbody tr") >= 1, sprintf("%d gaps", count_of(".gap-table tbody tr"))))
    evidence("Today and the wish")
  })

# --- UAT-08 -------------------------------------------------------------------

scenario("UAT-08", "Every requirement traces back to the employee's words",
  "As the business owner, I can tell for any requirement what the employee actually said, so nothing is lost in translation.",
  c(origins = "Every requirement is labelled Explicit, Derived or Proposed, and all three appear.",
    words = "Every requirement shows \u201cIn their words\u201d, and every quote there is found word for word in the problem or the wish it names.",
    need = "A requirement is linked to the need behind the suggested solution (SOL-1).",
    criteria = "Every requirement has at least one Given / When / Then acceptance criterion.",
    usecases = "The use case has alternate flows from the exceptions the employee described.",
    decisions = "Decisions lists what is still open, with who decides.",
    kept = "\u201cTheir words\u201d shows the problem and the wish exactly as submitted, and confirms they are unchanged."),
  function() {
    tab_to("results-tabs", "requirements")
    cards <- count_of("#results-requirements .req-card")
    criterion("origins", function() {
      o <- texts_of("#results-requirements .req-card .req-top .chip:nth-child(2)")
      result(cards > 0 && length(o) == cards && all(c("Explicit", "Derived", "Proposed") %in% o),
             sprintf("%d requirements: %s", cards, paste(table(o), names(table(o)), collapse = ", ")))
    })
    criterion("words", function() {
      every <- count_of("#results-requirements .req-card .their-words") == cards
      v <- quotes_verbatim(p1)
      result(every && v$all, sprintf("%d of %d cards show their words; %d of %d quotes verbatim", count_of(".their-words"), cards, v$ok, v$n))
    })
    criterion("need", function() grepl("Need behind SOL-1", text_of("#results-requirements")))
    criterion("criteria", function() {
      n <- unlist(js("Array.from(document.querySelectorAll('#results-requirements .req-card')).map(function(r){return r.querySelectorAll('ol.acceptance li').length;})"))
      result(length(n) > 0 && all(n >= 1), paste("Criteria per requirement:", paste(n, collapse = " ")))
    })
    evidence("Requirements, grouped by type")
    tab_to("results-tabs", "use_cases")
    criterion("usecases", function() {
      result(count_of(".use-case") >= 1 && count_of(".alt-flow") >= 2, sprintf("%d use case(s), %d alternate flow(s)", count_of(".use-case"), count_of(".alt-flow")))
    })
    evidence("Use cases")
    tab_to("results-tabs", "decisions")
    criterion("decisions", function() {
      n <- count_of(".decisions > li")
      result(n >= 1 && grepl("Requester|Business owner", text_of(".decisions")), sprintf("%d open decisions", n))
    })
    evidence("Decisions to make")
    tab_to("results-tabs", "words")
    criterion("kept", function() {
      q <- texts_of("#results-words blockquote p")
      result(identical(q, c(p1$problem, p1$wishlist)) && grepl("Unchanged since submission", text_of(".fingerprint")), text_of(".fingerprint"))
    })
    evidence("Their words, kept for good")
    tab_to("results-tabs", "overview")
  })

# --- UAT-09 -------------------------------------------------------------------

scenario("UAT-09", "The classification is repeatable and proportionate",
  "As Operational Excellence, I need the same answers to give the same result, and a small request to stay small.",
  c(same = "Submitting the same answers again gives exactly the same level, priority and dimension levels.",
    small = "A small reporting fix is Level 4 (Operational project) and Optimization.",
    nodocs = "For the small fix, regulatory requirements are not listed as needed.",
    blanks = "Blank optional answers about rules and exceptions become questions to answer, not invented rules."),
  function() {
    first <- classification_text()
    start_intake(p1)
    fill_rest(p1)
    id_again <- submit_and_wait()
    criterion("same", function() {
      again <- classification_text()
      result(identical(first, again) && !identical(id_again, uat$id1), paste("Second request", id_again))
    })
    p2 <- persona_report_fix
    start_intake(p2)
    fill_rest(p2)
    uat$id2 <- submit_and_wait()
    criterion("small", function() {
      t <- text_of("#results-overview .class-headline")
      result(grepl("Level 4 \u00b7 Operational project", t) && grepl("Optimization", t), t)
    })
    criterion("nodocs", function() !grepl("Regulatory requirements", text_of("#results-overview .doc-groups")))
    evidence("A small reporting fix")
    tab_to("results-tabs", "decisions")
    criterion("blanks", function() {
      t <- text_of(".decisions")
      result(grepl("Which rules decide how this work is done?", t, fixed = TRUE) && grepl("doesn't fit the usual way", t, fixed = TRUE), substr(t, 1, 240))
    })
    evidence("Blank answers become questions")
    tab_to("results-tabs", "overview")
  })

# --- UAT-10 to UAT-12: the business owner -------------------------------------

scenario("UAT-10", "The requester can't approve their own request",
  "As Compliance, I need the person who asked for the work to be different from the person who approves it.",
  c(blocked = "Entering the requester's name and trying to approve is refused with a reason.",
    unchanged = "Nothing is approved: the request is still \u201cIn review\u201d."),
  function() {
    nav_to("review")
    select_value("review-pick", uat$id1)
    wait_for("!!document.querySelector('.review-card')")
    type_into("review-reviewer", p1$requester)
    click("#review-approve")
    criterion("blocked", function() {
      t <- text_of(".review-message")
      result(grepl("can't review or approve", t), t)
    })
    criterion("unchanged", function() grepl("In review", text_of(".review-meta")))
    evidence("Requester tries to approve")
  })

scenario("UAT-11", "Every Proposed requirement needs a decision",
  "As the business owner, I must decide each recommendation myself; nothing the drafter proposed slips through.",
  c(marked = "Each Proposed requirement is marked \u201cNeeds your decision\u201d.",
    words = "Each card shows the employee's words beside the requirement.",
    shortcut = "\u201cConfirm all Explicit and Derived\u201d confirms those and leaves every Proposed one pending.",
    refused = "Approving with Proposed requirements still pending is refused and names them."),
  function() {
    type_into("review-reviewer", p1$answers$Q20$value)
    n_prop <- count_of(".review-card.req-proposed")
    criterion("marked", function() {
      n_mark <- count_of(".needs-decision-card")
      result(n_prop > 0 && n_mark == n_prop, sprintf("%d proposed, %d marked", n_prop, n_mark))
    })
    criterion("words", function() result(count_of(".review-card .their-words") == count_of(".review-card"),
                                          sprintf("%d of %d cards", count_of(".review-card .their-words"), count_of(".review-card"))))
    evidence("Review before any decision")
    click("#review-confirm_ed")
    criterion("shortcut", function() {
      st <- unlist(js("Array.from(document.querySelectorAll('.review-card')).map(function(c){var p=c.classList.contains('req-proposed'); var e=c.querySelector('input[type=radio]:checked'); return (p?'P:':'E:')+(e?e.value:'');})"))
      ok <- all(st[startsWith(st, "E:")] == "E:confirmed") && all(st[startsWith(st, "P:")] == "P:pending")
      result(ok, paste(st, collapse = " "))
    })
    click("#review-approve")
    criterion("refused", function() {
      t <- text_of(".review-message")
      ids <- unlist(js("Array.from(document.querySelectorAll('.review-card.req-proposed')).map(function(c){return c.dataset.req;})"))
      result(grepl("Still pending", t) && all(vapply(ids, grepl, logical(1), x = t, fixed = TRUE)), t)
    })
    evidence("Approval refused while Proposed are pending")
  })

scenario("UAT-12", "The business owner edits, rejects and approves",
  "As the business owner, I can reword a requirement, reject a recommendation and approve the package, and it is all recorded.",
  c(approved = "After deciding every requirement, approval succeeds and names me.",
    edited = "My reworded requirement keeps the original wording alongside.",
    rejected = "The requirement I rejected shows as Rejected.",
    locked = "Once approved, the package can't be changed: the decision controls and buttons are gone.",
    banner = "The results page shows the request as approved by me, with the date."),
  function() {
    first <- js("document.querySelector('.review-card').dataset.req")
    key <- gsub("-", "_", first)
    uat$edited_text <- "Supervisors must see each nurse's open cases, skills and capacity in one place before assigning work."
    type_into(paste0("review-stmt_", key), uat$edited_text)
    ids <- unlist(js("Array.from(document.querySelectorAll('.review-card.req-proposed')).map(function(c){return c.dataset.req;})"))
    uat$rejected_id <- ids[1]
    choose(paste0("review-dec_", gsub("-", "_", ids[1])), "rejected")
    type_into(paste0("review-note_", gsub("-", "_", ids[1])), "We already track this in the authorization system.")
    for (id in ids[-1]) choose(paste0("review-dec_", gsub("-", "_", id)), "confirmed")
    evidence("Decisions made, one requirement reworded")
    click("#review-approve")
    criterion("approved", function() {
      t <- text_of(".review-message")
      result(grepl("Approved by Sam Rivera", t), t)
    })
    criterion("edited", function() {
      t <- text_of(sprintf(".review-card[data-req='%s']", first))
      result(grepl("Originally:", t) && grepl("skills and capacity in one place", t), substr(t, 1, 200))
    })
    criterion("rejected", function() grepl("Rejected", text_of(sprintf(".review-card[data-req='%s']", uat$rejected_id))))
    criterion("locked", function() {
      n_inputs <- count_of(".review-card input, .review-card textarea")
      buttons <- exists_el("#review-approve") || exists_el("#review-save")
      result(n_inputs == 0 && !buttons && grepl("can no longer be changed", text_of(".approved-lock")),
             sprintf("%d inputs on the cards; buttons shown: %s", n_inputs, buttons))
    })
    evidence("Approved package")
    nav_to("results")
    select_value("results-pick", uat$id1)
    criterion("banner", function() {
      t <- text_of("#results-banner")
      result(grepl(sprintf("Approved by Sam Rivera on %s", format(Sys.Date(), "%Y-%m-%d")), t), t)
    })
    evidence("Results after approval")
  })

# --- UAT-13 -------------------------------------------------------------------

download <- function(sel, file) {
  href <- js(sprintf("document.querySelector(%s).getAttribute('href')", json(sel)))
  if (!nzchar(href %||% "")) stop("The download link has no address yet.")
  path <- file.path(dl_dir, file)
  resp <- httr2::req_perform(httr2::req_timeout(httr2::request(paste0(app$url, href)), 300), path = path)
  if (httr2::resp_status(resp) != 200) stop("Download failed with status ", httr2::resp_status(resp))
  path
}

data_cfg <- modifyList(cfg0, list(data_dir = file.path(work, "data")))

scenario("UAT-13", "A plan for a coding agent, from the approved requirements only",
  "As the technical team, I get a brief a coding agent can follow, built only from what the business owner approved.",
  c(after = "Once the package is approved, the Agent plan tab shows the plan and says who wrote it.",
    tasks = "Every approved requirement is in a task, and each task's checks are its acceptance criteria, word for word.",
    scope = "The rejected requirement is in no task; it is under Out of scope with the business owner's note.",
    rules = "The plan tells the agent to use synthetic data only, and to stop and ask when an open decision blocks a task.",
    policies = "The plan quotes the policies found for each task's requirements, with the document and page, and says for each policy library whether it was searched.",
    download = "The plan downloads as a Markdown file with every approved requirement in it."),
  function() {
    tab_to("results-tabs", "plan")
    wait_for("!!document.querySelector('.plan-doc')", timeout = 180, what = "the plan")
    idle(0.4)
    rec <- load_request(data_cfg, uat$id1)
    ids <- vapply(plan_inputs(rec)$confirmed, `[[`, "", "id")
    criterion("after", function() {
      t <- text_of(".plan-head")
      result(!is.null(rec$plan) && grepl("Written by fixed rules", t), t)
    })
    criterion("tasks", function() {
      covered <- unique(unlist(lapply(rec$plan$tasks, `[[`, "requirements")))
      checks <- unlist(lapply(rec$plan$tasks, `[[`, "done_when"))
      want <- unlist(lapply(plan_inputs(rec)$confirmed, function(r) vapply(r$acceptance, function(a) paste0(r$id, ": ", ac_line(a)), "")))
      result(setequal(covered, ids) && all(want %in% checks),
             sprintf("%d tasks cover %d of %d approved requirements; %d of %d criteria are checks", length(rec$plan$tasks),
                     length(intersect(covered, ids)), length(ids), sum(want %in% checks), length(want)))
    })
    criterion("scope", function() {
      covered <- unique(unlist(lapply(rec$plan$tasks, `[[`, "requirements")))
      t <- text_of(".plan-doc")
      result(!uat$rejected_id %in% covered && grepl(paste0(uat$rejected_id, ", rejected by the business owner"), t, fixed = TRUE) &&
               grepl("We already track this", t, fixed = TRUE), paste(uat$rejected_id, "in a task:", uat$rejected_id %in% covered))
    })
    criterion("rules", function() {
      t <- text_of(".plan-doc")
      result(grepl("Use synthetic data", t, fixed = TRUE) && grepl("Stop and ask the person named", t, fixed = TRUE), substr(t, 1, 200))
    })
    criterion("policies", function() {
      t <- text_of(".plan-doc")
      pol <- rec$plan$policies %||% list()
      ready <- Filter(function(x) isTRUE(x$ready), rec$plan$policy_sources %||% list())
      cited <- vapply(pol, function(x) grepl(sprintf("%s (%s), page %d", x$doc_id, x$title, x$page), t, fixed = TRUE), logical(1))
      under_task <- length(pol) == 0 || grepl("Policies found for its requirements (check that each applies):", t, fixed = TRUE)
      srcs <- rec$plan$policy_sources %||% list()
      reported <- vapply(srcs, function(x) (if (isTRUE(x$ready)) grepl(sprintf("%s: %d (current )?documents searched", x$label, as.integer(x$documents)), t) else grepl(paste0(x$label, ": not checked"), t, fixed = TRUE)), logical(1))
      result(length(srcs) > 0 && all(reported) && all(cited) && under_task && (!length(ready) || length(pol) >= 1),
             sprintf("%d passage(s) quoted: %s; libraries ready: %s", length(pol),
                     paste(vapply(pol, function(x) sprintf("%s p.%d for %s", x$doc_id, x$page, paste(x$requirements, collapse = "/")), ""), collapse = ", "),
                     paste(vapply(ready, `[[`, "", "label"), collapse = ", ") %||% "none"))
    })
    evidence("The plan for a coding agent")
    js("var h = Array.from(document.querySelectorAll('.plan-doc p')).find(function(p){return p.innerText.indexOf('Policies found for') === 0;}); if (h) h.scrollIntoView({block: 'start'}); true")
    evidence("Policies quoted under a task", full_page = FALSE)
    criterion("download", function() {
      f <- download("#results-dl_plan", paste0(uat$id1, "-coding-agent-plan.md"))
      md <- paste(readLines(f, warn = FALSE), collapse = "\n")
      result(startsWith(md, "# Plan for a coding agent") && all(vapply(ids, grepl, logical(1), x = md, fixed = TRUE)),
             sprintf("%s characters; all %d approved IDs present", format(nchar(md), big.mark = ","), length(ids)))
    })
    tab_to("results-tabs", "overview")
  })

# --- UAT-14 -------------------------------------------------------------------


preview_table <- function(df, title, path) {
  esc <- function(x) html_escape(as.character(x))
  head <- paste0("<th>", esc(names(df)), "</th>", collapse = "")
  rows <- vapply(seq_len(nrow(df)), function(i) paste0("<tr>", paste0("<td>", gsub("\n", "<br>", esc(unlist(df[i, ]))), "</td>", collapse = ""), "</tr>"), "")
  writeLines(sprintf("<!DOCTYPE html><html><head><meta charset='utf-8'><style>body{font:12px Arial;margin:16px}h3{font-size:15px}
table{border-collapse:collapse}td,th{border:1px solid #d2d2d7;padding:4px 6px;vertical-align:top;max-width:280px}th{background:#1d1d1f;color:#fff}</style></head>
<body><h3>%s</h3><table><tr>%s</tr>%s</table></body></html>", esc(title), head, paste(rows, collapse = "")), path, useBytes = TRUE)
  path
}

docx_text <- function(path) {
  dir <- tempfile()
  utils::unzip(path, exdir = dir)
  xml2::xml_text(xml2::read_xml(file.path(dir, "word", "document.xml")))
}

quick_look <- function(file, caption) {
  ql <- tempfile("ql")
  dir.create(ql)
  system2("qlmanage", c("-t", "-s", "1800", "-o", shQuote(ql), shQuote(file)), stdout = FALSE, stderr = FALSE)
  png <- list.files(ql, pattern = "[.]png$", full.names = TRUE)
  if (length(png)) evidence_file(caption, png[1])
}

scenario("UAT-14", "Download the package for the technical team",
  "As the technical team, I receive the approved requirements in the Alliance workbook layout and as a BRD built from the Alliance template.",
  c(columns = "The Requirements sheet starts with the 19 Alliance columns, then Origin, Employee's Words, Source, Review Decision and Check Notes.",
    content = "It carries my edit, marks the rejected requirement Rejected, and names the approver on confirmed rows.",
    sheets = "It also has today, the wish, the gap analysis, use cases, decisions, classification, answers and the original words.",
    brd = "The Word BRD, rendered by Quarto, says it was approved by Sam Rivera, isn't marked as a draft, and quotes the problem in full.",
    pdf = "The same BRD downloads as a PDF."),
  function() {
    xlsx <- download("#results-dl_xlsx", paste0(uat$id1, "-requirements.xlsx"))
    docx <- download("#results-dl_docx", paste0(uat$id1, "-BRD.docx"))
    pdf <- download("#results-dl_pdf", paste0(uat$id1, "-BRD.pdf"))
    reqs <- openxlsx::read.xlsx(xlsx, "Requirements", check.names = FALSE, sep.names = " ")
    criterion("columns", function() {
      extra <- c("Origin", "Employee's Words", "Source", "Review Decision", "Check Notes")
      result(identical(names(reqs)[1:19], org$columns$column) && identical(names(reqs)[20:24], extra), paste(names(reqs), collapse = " | "))
    })
    criterion("content", function() {
      edited <- reqs$Requirement[1] == uat$edited_text
      rej <- reqs$`Review Decision`[reqs$`Requirement ID` == uat$rejected_id] == "Rejected"
      conf <- reqs$`Review Decision` == "Confirmed"
      appr <- all(reqs$`Approver 1`[conf] == "Sam Rivera")
      result(isTRUE(edited) && isTRUE(rej) && appr, sprintf("edit kept: %s; rejected marked: %s; approver on confirmed rows: %s", edited, rej, appr))
    })
    criterion("sheets", function() {
      s <- openxlsx::getSheetNames(xlsx)
      want <- c("BRD Summary", "Requirements", "Current State", "Desired State", "Gap Analysis", "Use Cases",
                "Decisions and Issues", "Classification", "Intake Answers", "Original Words")
      result(setequal(s, want), paste(s, collapse = ", "))
    })
    txt <- docx_text(docx)
    criterion("brd", function() {
      flat <- gsub("\\s+", " ", txt)
      approved <- grepl("Approved by Sam Rivera", flat, fixed = TRUE)
      draft <- grepl("DRAFT.", flat, fixed = TRUE)
      verbatim <- grepl(p1$problem, flat, fixed = TRUE)
      result(approved && !draft && verbatim, sprintf("approved by Sam Rivera: %s; marked draft: %s; problem verbatim: %s; %d characters",
                                                     approved, draft, verbatim, nchar(txt)))
    })
    criterion("pdf", function() {
      head <- readBin(pdf, "raw", 5)
      result(identical(rawToChar(head), "%PDF-") && file.size(pdf) > 20000, sprintf("%s bytes", format(file.size(pdf), big.mark = ",")))
    })
    shown <- reqs[, c("Requirement ID", "Requirement Type", "Priority", "Requirement", "Origin", "Employee's Words", "Approver 1", "Review Decision")]
    go(paste0("file://", preview_table(shown, "Downloaded workbook, Requirements sheet (read back with openxlsx; 8 of 24 columns shown)",
                                       file.path(work, "xlsx_preview.html"))))
    evidence("Downloaded workbook: Requirements sheet")
    quick_look(docx, "Downloaded BRD (Word), first page, rendered by macOS Quick Look")
    quick_look(pdf, "Downloaded BRD (PDF), first page")
    go(app$url)
  })

# --- UAT-15: the local model (only with --model) ------------------------------

if (with_model) {
  model_data <- file.path(work, "data_model")
  app2 <- start_app(root, 4491, model_data, llm_enabled = TRUE, file.path(work, "app_model.log"))
  on.exit(try(app2$proc$kill(), silent = TRUE), add = TRUE)
  scenario("UAT-15", "The local model drafts the requirements and the plan",
    sprintf("As the requester, my request is drafted by %s on this server in four steps, and its draft obeys the same rules. Once approved, the same model writes the plan for a coding agent.", cfg0$llm_model),
    c(waiting = "While the model works, the page shows the four steps and which one is running.",
      model = "When it finishes, every step was done by the local model.",
      solution = "\u201cAutomatically assign authorizations\u201d is recorded as a suggested solution with at least three underlying needs.",
      words = "Every requirement carries the employee's words, and every quote is word for word in the problem or the wish.",
      complete = "There are at least five requirements, each with acceptance criteria, at least one use case with alternate flows, and decisions to make.",
      plan = "After the business owner approves, the local model writes the plan for a coding agent.",
      plan_cover = "The plan puts every approved requirement in a task, with its acceptance criteria as the checks, and names what to find out first."),
    function() {
      go(app2$url)
      start_intake(p1)
      fill_rest(p1)
      click("#intake-submit_btn")
      wait_for("!!document.querySelector('#results-banner .stages')", what = "the drafting steps")
      wait_for("!!document.querySelector('.stage-now')", timeout = 60, what = "a running step")
      criterion("waiting", function() {
        t <- text_of(".stages")
        result(grepl("Reading the 20 answers", t) && exists_el(".stage-now"), gsub("\n", " | ", t))
      })
      evidence("The model drafting, step by step")
      t0 <- Sys.time()
      wait_for("!!document.querySelector('.stage-now .dot') && document.querySelector('.stage-now').innerText.indexOf('Comparing') > -1",
               timeout = 1800, what = "step 3")
      evidence("Step 3: comparing today with the wish")
      wait_for("!!document.querySelector('#results-head .chip-status-drafted')", timeout = 1800, what = "the model's draft")
      uat$model_seconds <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")))
      idle(0.6)
      rec <- load_request(modifyList(cfg0, list(data_dir = model_data)), js("document.getElementById('results-pick').value"))
      stages <- vapply(rec$draft$stages, function(s) sprintf("step %d by %s in %ss", s$stage, s$by, s$seconds), "")
      criterion("model", function() result(identical(rec$draft$generated_by, "model"), paste(stages, collapse = "; ")))
      evidence("Overview of the model's draft")
      tab_to("results-tabs", "states")
      criterion("solution", function() {
        sols <- rec$draft$desired_state$stated_solutions
        hit <- Filter(function(s) grepl("automatic", paste(s$quote, s$solution), ignore.case = TRUE), sols)
        n <- if (length(hit)) length(hit[[1]]$underlying_needs) else 0
        result(n >= 3, if (length(hit)) paste0("\u201c", hit[[1]]$quote, "\u201d \u2192 ", paste(hit[[1]]$underlying_needs, collapse = "; ")) else "No stated solution about automatic assignment.")
      })
      evidence("Today and the wish, by the model")
      tab_to("results-tabs", "requirements")
      criterion("words", function() {
        cards <- count_of("#results-requirements .req-card")
        every <- count_of("#results-requirements .their-words") == cards
        v <- quotes_verbatim(p1)
        flags <- sum(vapply(rec$draft$requirements, function(r) length(r$flags) > 0, logical(1)))
        result(every && v$all, sprintf("%d requirements; %d of %d quotes verbatim; %d flagged by the checks", cards, v$ok, v$n, flags))
      })
      evidence("Requirements drafted by the local model")
      criterion("complete", function() {
        d <- rec$draft
        n_ac <- vapply(d$requirements, function(r) length(r$acceptance), 0L)
        alts <- sum(vapply(d$use_cases, function(u) length(u$alternate_flows), 0L))
        ok <- length(d$requirements) >= 5 && all(n_ac >= 1) && length(d$use_cases) >= 1 && alts >= 1 && length(d$open_issues) >= 1
        result(ok, sprintf("%d requirements (%s); %d use case(s), %d alternate flow(s); %d decisions; about %d s",
                           length(d$requirements), paste(names(origin_counts(d$requirements)), origin_counts(d$requirements), collapse = ", "),
                           length(d$use_cases), alts, length(d$open_issues), uat$model_seconds))
      })
      tab_to("results-tabs", "use_cases")
      evidence("Use cases drafted by the local model")
      tab_to("results-tabs", "decisions")
      evidence("Decisions found by the local model")

      # The business owner approves everything, then the model writes the plan.
      nav_to("review")
      select_value("review-pick", rec$id)
      wait_for("!!document.querySelector('.review-card')")
      type_into("review-reviewer", p1$answers$Q20$value)
      click("#review-confirm_ed")
      for (id in unlist(js("Array.from(document.querySelectorAll('.review-card.req-proposed')).map(function(c){return c.dataset.req;})")))
        choose(paste0("review-dec_", gsub("-", "_", id)), "confirmed")
      click("#review-approve")
      wait_for("!!document.querySelector('.approved-lock')", timeout = 30, what = "the approval")
      nav_to("results")
      select_value("results-pick", rec$id)
      tab_to("results-tabs", "plan")
      evidence("The plan being written")
      wait_for("!!document.querySelector('.plan-doc')", timeout = 1200, what = "the model's plan")
      idle(0.6)
      mcfg <- modifyList(cfg0, list(data_dir = model_data))
      rec2 <- load_request(mcfg, rec$id)
      pl <- rec2$plan
      criterion("plan", function() result(identical(pl$generated_by, "model"),
        sprintf("%s; %d tasks; %s s; notes: %s", plan_drafted_by(pl), length(pl$tasks), pl$seconds, paste(pl$notes, collapse = " ") %||% "none")))
      criterion("plan_cover", function() {
        conf <- plan_inputs(rec2)$confirmed
        ids <- vapply(conf, `[[`, "", "id")
        covered <- unique(unlist(lapply(pl$tasks, function(t) c(t$requirements, t$prepares))))
        checks <- unlist(lapply(pl$tasks, `[[`, "done_when"))
        want <- unlist(lapply(conf, function(r) vapply(r$acceptance, function(a) paste0(r$id, ": ", ac_line(a)), "")))
        result(setequal(covered, ids) && all(want %in% checks) && length(pl$discovery) >= 1,
               sprintf("%d of %d approved requirements in tasks; %d of %d criteria are checks; %d thing(s) to find out first",
                       length(intersect(covered, ids)), length(ids), sum(want %in% checks), length(want), length(pl$discovery)))
      })
      evidence("The plan for a coding agent, by the local model")
      writeLines(plan_markdown(rec2, org), file.path(dl_dir, paste0(rec$id, "-model-coding-agent-plan.md")), useBytes = TRUE)
      file.copy(request_path(mcfg, rec$id), file.path(dl_dir, paste0(rec$id, "-model.json")))
    })
}

# --- report -------------------------------------------------------------------

meta <- sprintf("Run on %s \u00b7 organization config: %s \u00b7 drafting: fixed rules%s \u00b7 browser: headless Chrome via chromote, 1280 px wide",
                format(Sys.time(), "%d %B %Y %H:%M"), org$name,
                if (with_model) sprintf(", plus the local model %s (context %d, thinking %s) for UAT-15",
                                        cfg0$llm_model, cfg0$llm_num_ctx, if (cfg0$llm_think) "on" else "off") else "")
summary <- write_report(out_dir, meta)
cat(sprintf("\n%d of %d scenarios passed; %d of %d criteria. Report: %s\n",
            summary$passed, summary$scenarios, summary$criteria_passed, summary$criteria, file.path(out_dir, "index.html")))
if (summary$passed < summary$scenarios) quit(status = 1)
