# The intake: one thing per screen.
#   0      the problem, in their words (and their name)
#   1      the wish: if you had a genie, what would you ask for?
#   2..21  the 20 questions
#   22     one last look, then submit

intake_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "intake-page", shiny::uiOutput(ns("step_ui")))
}

js_string <- function(x) gsub("'", "\\\\'", x)

detail_condition <- function(q) {
  opts <- paste0("'", js_string(q$detail_options), "'", collapse = ",")
  input <- paste0("input.ans_", q$qid)
  if (q$type == "multi") {
    sprintf("(%s || []).some(function(v) { return [%s].indexOf(v) > -1; })", input, opts)
  } else {
    sprintf("[%s].indexOf(%s) > -1", opts, input)
  }
}

question_input <- function(ns, q, answer) {
  id <- ns(paste0("ans_", q$qid))
  value <- chr(answer$value)
  input <- switch(q$type,
    single = shiny::radioButtons(id, label = NULL, choices = q$options, selected = if (length(value)) value[1] else character(0), width = "100%"),
    multi = shiny::checkboxGroupInput(id, label = NULL, choices = q$options, selected = value, width = "100%"),
    text = shiny::textAreaInput(id, label = NULL, value = paste(value, collapse = " "), rows = 4, width = "100%", resize = "vertical",
                                placeholder = if (isTRUE(q$required)) "In a few sentences\u2026" else "Optional. Leave it blank if nothing comes to mind."),
    name = shiny::textInput(id, label = NULL, value = paste(value, collapse = " "), width = "100%", placeholder = "Full name"),
    stop("Unknown question type: ", q$type)
  )
  detail <- if (length(q$detail_options)) {
    shiny::conditionalPanel(condition = detail_condition(q), ns = ns, class = "detail",
      shiny::textInput(ns(paste0("det_", q$qid)), label = q$detail_label, value = answer$detail %||% "", width = "100%"))
  }
  shiny::div(class = paste("question-input", if (q$type %in% c("single", "multi")) "choice-tiles", paste0("type-", q$type)), input, detail)
}

key_hint <- function(type) {
  switch(type,
    choice = shiny::div(class = "key-hint", "Press a number to choose, then ", shiny::tags$kbd("return"), " to continue"),
    multi = shiny::div(class = "key-hint", "Choose all that apply, then press ", shiny::tags$kbd("return")),
    area = shiny::div(class = "key-hint", shiny::tags$kbd(class = "mod", "\u2318"), shiny::tags$kbd("return"), " to continue"),
    line = shiny::div(class = "key-hint", shiny::tags$kbd("return"), " to continue"))
}

intake_server <- function(id, cfg, org, on_submit) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    qs <- org$questions
    nq <- length(qs)
    qids <- vapply(qs, `[[`, "", "qid")
    first_q <- 2L
    check_step <- nq + first_q
    step <- shiny::reactiveVal(0L)
    errors <- shiny::reactiveVal(character(0))
    returning <- shiny::reactiveVal(FALSE)   # TRUE after "Change" on the check screen
    state <- shiny::reactiveValues(requester = "", problem = "", wishlist = "", answers = list())

    q_index <- function(k) k - first_q + 1L
    read_answer <- function(i) {
      q <- qs[[i]]
      v <- trimws(chr(input[[paste0("ans_", q$qid)]]))
      v <- v[nzchar(v)]
      d <- trimws(input[[paste0("det_", q$qid)]] %||% "")
      list(value = v, detail = if (length(intersect(v, q$detail_options))) d else "")
    }
    store_current <- function() {
      k <- step()
      if (k == 0L) {
        state$requester <- trimws(input$requester %||% "")
        state$problem <- trimws(input$problem %||% "")
      } else if (k == 1L) {
        state$wishlist <- trimws(input$wishlist %||% "")
      } else if (k < check_step) {
        state$answers[[qids[q_index(k)]]] <- read_answer(q_index(k))
      }
    }
    problems_at <- function(k) {
      if (k == 0L) return(problem_problems(state$requester, state$problem))
      if (k == 1L) return(wishlist_problems(state$wishlist))
      answer_problems(qs[[q_index(k)]], state$answers[[qids[q_index(k)]]])
    }

    shiny::observeEvent(input$next_btn, {
      store_current()
      k <- step()
      if (k >= check_step) return()
      probs <- problems_at(k)
      if (length(probs)) {
        errors(probs)
        return()
      }
      errors(character(0))
      if (returning()) {
        returning(FALSE)
        step(check_step)
      } else {
        step(k + 1L)
      }
    })
    shiny::observeEvent(input$back_btn, {
      store_current()
      errors(character(0))
      returning(FALSE)
      step(max(0L, step() - 1L))
    })
    shiny::observeEvent(input$goto, {
      store_current()
      errors(character(0))
      returning(TRUE)
      step(as.integer(input$goto))
    })
    shiny::observeEvent(input$submit_btn, {
      answers <- shiny::isolate(state$answers)
      p0 <- problem_problems(state$requester, state$problem)
      if (length(p0)) { step(0L); errors(p0); return() }
      p1 <- wishlist_problems(state$wishlist)
      if (length(p1)) { step(1L); errors(p1); return() }
      problems <- validate_answers(qs, answers)
      if (length(problems)) {
        step(match(names(problems)[1], qids) + first_q - 1L)
        errors(problems[[1]])
        return()
      }
      rec <- new_request(org, state$requester, state$problem, state$wishlist, answers, classify_request(answers, org))
      on_submit(rec)
      state$requester <- ""
      state$problem <- ""
      state$wishlist <- ""
      state$answers <- list()
      errors(character(0))
      returning(FALSE)
      step(0L)
    })

    total <- check_step
    bar <- function(k) shiny::div(class = "wizard-bar", role = "progressbar", `aria-valuenow` = k, `aria-valuemin` = 0, `aria-valuemax` = total,
                                  shiny::div(class = "wizard-bar-fill", style = sprintf("width: %.1f%%", 100 * k / total)))
    error_box <- function(err) if (length(err)) notice(type = "danger", class = "wizard-errors", lapply(err, shiny::div))
    nav <- function(k, hint = NULL) {
      label <- if (shiny::isolate(returning())) "Back to the check screen" else "Continue"
      shiny::div(class = "wizard-nav",
        shiny::actionButton(ns("next_btn"), label, class = "btn-primary btn-lg", `data-primary` = "1"),
        if (k > 0) shiny::actionButton(ns("back_btn"), "Back", class = "btn-quiet"),
        hint)
    }
    screen <- function(k, ..., qid = NULL) {
      shiny::div(class = "wizard", `data-step` = k, `data-question` = qid, bar(k),
                 shiny::div(class = "wizard-card step-in", ...))
    }

    output$step_ui <- shiny::renderUI({
      k <- step()
      err <- errors()
      s <- shiny::isolate(shiny::reactiveValuesToList(state))

      if (k == 0L) {
        return(screen(k,
          eyebrow("The problem"),
          shiny::h1(class = "ask", "Spell out the problem."),
          shiny::p(class = "ask-sub", "What happens today, where it gets stuck, and what it costs: time, mistakes, waiting. ",
                   "Write it the way you\u2019d explain it to a colleague."),
          shiny::textAreaInput(ns("problem"), label = NULL, value = s$problem, rows = 7, width = "100%", resize = "vertical",
                               placeholder = "Every week we\u2026"),
          shiny::div(class = "name-row", shiny::textInput(ns("requester"), "Your name", value = s$requester, width = "100%")),
          shiny::p(class = "fine privacy-inline", "Leave out member names, ID numbers and other member details."),
          error_box(err),
          nav(k, key_hint("area"))
        ))
      }
      if (k == 1L) {
        return(screen(k,
          eyebrow("The wish"),
          shiny::h1(class = "ask", "If you had a genie, what would you ask for?"),
          shiny::p(class = "ask-sub", "Imagine you could redesign how you do your work. What would happen on its own? ",
                   "What would you know at a glance? What would be faster, easier or more accurate? ",
                   shiny::tags$b("Don\u2019t worry about technology, cost or feasibility.")),
          shiny::textAreaInput(ns("wishlist"), label = NULL, value = s$wishlist, rows = 6, width = "100%", resize = "vertical",
                               placeholder = "I wish\u2026"),
          shiny::p(class = "fine", "Wish as big as you like. We\u2019ll work out the needs underneath it."),
          error_box(err),
          nav(k, key_hint("area"))
        ))
      }
      if (k < check_step) {
        i <- q_index(k)
        q <- qs[[i]]
        hint <- switch(q$type, single = "choice", multi = "multi", text = "area", "line")
        return(screen(k, qid = q$qid,
          eyebrow(sprintf("Question %d of %d \u00b7 %s", i, nq, q$section)),
          shiny::h1(class = "ask question-text", q$text),
          if (nzchar(q$help %||% "")) shiny::p(class = "ask-sub question-help", q$help),
          question_input(ns, q, s$answers[[q$qid]] %||% empty_answer()),
          error_box(err),
          nav(k, key_hint(hint))
        ))
      }

      goto <- function(step_no) shiny::tags$a(href = "#", class = "change-link",
        onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'}); return false;", ns("goto"), step_no), "Change")
      row <- function(label, value, step_no, cls = NULL) shiny::div(class = paste("check-row", cls),
        shiny::div(class = "check-q", label), shiny::div(class = "check-a", value), goto(step_no))
      tab <- answers_table(qs, s$answers)
      sections <- unique(vapply(qs, `[[`, "", "section"))
      screen(k,
        eyebrow("Check"),
        shiny::h1(class = "ask", "One last look."),
        shiny::p(class = "ask-sub", "Change anything that isn\u2019t right, then submit. Your words are kept exactly as you wrote them."),
        shiny::div(class = "check-list",
          shiny::div(class = "check-section", "Your words"),
          row("Your name", s$requester, 0L),
          row("The problem", s$problem, 0L, "check-words"),
          row("The wish", s$wishlist, 1L, "check-words"),
          lapply(sections, function(sec) {
            idx <- which(vapply(qs, `[[`, "", "section") == sec)
            shiny::tagList(shiny::div(class = "check-section", sec),
                           lapply(idx, function(i) row(tab$Question[i], tab$Answer[i], i + first_q - 1L)))
          })),
        error_box(err),
        shiny::div(class = "wizard-nav",
          shiny::actionButton(ns("submit_btn"), "Submit request", class = "btn-primary btn-lg", `data-primary` = "1"),
          shiny::actionButton(ns("back_btn"), "Back", class = "btn-quiet"))
      )
    })
  })
}
