# Building blocks for the user acceptance tests (run_uat.R).
#
# A journey is a person working through the real app in headless Chrome
# (chromote). Each scenario is a user story "UAT-nn <title>" with acceptance
# criteria. A criterion that fails is recorded and the walk-through carries
# on collecting evidence. Screenshots are the evidence; write_report() turns
# everything into report/index.html.

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || identical(x, "")) y else x

uat <- new.env()
uat$scenarios <- list()
uat$current <- NULL

json <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE)

# --- the app ---------------------------------------------------------------

start_app <- function(root, port, data_dir, llm_enabled, log_file) {
  Sys.setenv(REQAUTO_DATA_DIR = data_dir, REQAUTO_LLM_ENABLED = if (llm_enabled) "1" else "0")
  proc <- callr::r_bg(function(root, port) {
    setwd(root)
    shiny::runApp(root, port = port, launch.browser = FALSE)
  }, args = list(root = root, port = port), stdout = log_file, stderr = "2>&1", supervise = TRUE)
  url <- sprintf("http://127.0.0.1:%d/", port)
  for (i in 1:120) {
    ok <- tryCatch(httr2::resp_status(httr2::req_perform(httr2::req_timeout(httr2::request(url), 1))) == 200,
                   error = function(e) FALSE)
    if (ok) return(list(proc = proc, url = url))
    if (!proc$is_alive()) stop("The app stopped while starting. See ", log_file)
    Sys.sleep(0.5)
  }
  stop("The app did not start on port ", port)
}

# --- the browser -----------------------------------------------------------

open_browser <- function(width = 1280, height = 900) {
  b <- chromote::ChromoteSession$new(width = width, height = height)
  b$Emulation$setDeviceMetricsOverride(width = width, height = height, deviceScaleFactor = 2, mobile = FALSE)
  uat$b <- b
  uat$width <- width
  uat$height <- height
  b
}

js <- function(expr) {
  r <- uat$b$Runtime$evaluate(expr, returnByValue = TRUE, awaitPromise = TRUE)
  if (!is.null(r$exceptionDetails)) {
    stop("Page script failed: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  }
  r$result$value
}

wait_for <- function(cond, timeout = 30, what = cond) {
  t0 <- Sys.time()
  repeat {
    ok <- tryCatch(isTRUE(js(cond)), error = function(e) FALSE)
    if (ok) return(invisible(TRUE))
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) stop("Timed out waiting for: ", what)
    Sys.sleep(0.2)
  }
}

idle <- function(extra = 0.35) {
  Sys.sleep(0.15)
  wait_for("(typeof window.Shiny === 'undefined') || (Shiny.shinyapp && Shiny.shinyapp.isConnected() && !document.documentElement.classList.contains('shiny-busy'))",
           what = "Shiny to be idle")
  Sys.sleep(extra)
}

go <- function(url) {
  uat$b$Page$navigate(url)
  wait_for("document.readyState === 'complete'")
  idle(0.6)
}

exists_el <- function(sel) isTRUE(js(sprintf("!!document.querySelector(%s)", json(sel))))
text_of <- function(sel) js(sprintf("(function(){var e=document.querySelector(%s); return e ? e.innerText : '';})()", json(sel)))
texts_of <- function(sel) unlist(js(sprintf("Array.from(document.querySelectorAll(%s)).map(function(e){return e.innerText;})", json(sel))))
count_of <- function(sel) js(sprintf("document.querySelectorAll(%s).length", json(sel)))

click <- function(sel) {
  js(sprintf("(function(){var e=document.querySelector(%s); if(!e) throw new Error('Nothing matches '+%s);
              e.scrollIntoView({block:'center'}); e.click(); return true;})()", json(sel), json(sel)))
  idle()
}

nav_to <- function(value) {
  click(sprintf(".navbar a[data-value='%s']", value))
}

tab_to <- function(tabs_id, value) click(sprintf("#%s a[data-value='%s']", tabs_id, value))

type_into <- function(id, text) {
  js(sprintf("(function(){var e=document.getElementById(%s); if(!e) throw new Error('No input '+%s);
              e.focus(); e.value=%s; $(e).trigger('input').trigger('change'); e.blur(); return true;})()",
             json(id), json(id), json(text)))
  idle(0.15)
}

choose <- function(name, values) {
  js(sprintf("(function(){var want=%s; var els=document.querySelectorAll('input[name=\"'+%s+'\"]');
              if(!els.length) throw new Error('No choices named '+%s);
              els.forEach(function(e){ var on = want.indexOf(e.value) > -1; if (e.checked !== on) e.click(); });
              return true;})()", json(I(values)), json(name), json(name)))
  idle(0.15)
}

# Real keystrokes, as a person types: the text arrives through Chrome's input
# pipeline, so Shiny's typing delay applies just as it does for people.
type_keys <- function(id, text) {
  js(sprintf("(function(){var e=document.getElementById(%s); e.focus(); e.value=''; return true;})()", json(id)))
  uat$b$Input$insertText(text = text)
}

KEYS <- list(Enter = list(code = "Enter", vk = 13L, text = "\r"))
press <- function(key, modifiers = 0L) {
  k <- KEYS[[key]] %||% list(code = paste0("Digit", key), vk = utf8ToInt(key), text = key)
  uat$b$Input$dispatchKeyEvent(type = "keyDown", key = key, code = k$code, windowsVirtualKeyCode = k$vk,
                               nativeVirtualKeyCode = k$vk, text = k$text, modifiers = modifiers)
  uat$b$Input$dispatchKeyEvent(type = "keyUp", key = key, code = k$code, windowsVirtualKeyCode = k$vk,
                               nativeVirtualKeyCode = k$vk, modifiers = modifiers)
  idle()
}

# A screenshot at phone size, then back to the desktop width.
evidence_phone <- function(caption, width = 390, height = 844) {
  w <- uat$width; h <- uat$height
  uat$width <- width; uat$height <- height
  uat$b$Emulation$setDeviceMetricsOverride(width = width, height = height, deviceScaleFactor = 2, mobile = TRUE)
  Sys.sleep(0.5)
  evidence(caption)
  uat$width <- w; uat$height <- h
  uat$b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = 2, mobile = FALSE)
  Sys.sleep(0.3)
}

select_value <- function(id, value) {
  js(sprintf("(function(){var e=document.getElementById(%s); if(e.selectize){e.selectize.setValue(%s);} else {e.value=%s; $(e).trigger('change');} return true;})()",
             json(id), json(value), json(value)))
  idle(0.5)
}

# --- scenarios, criteria, evidence ------------------------------------------

scenario <- function(id, title, story, criteria, body) {
  s <- list(id = id, title = title, story = story, criteria = criteria,
            results = list(), shots = list(), error = NULL)
  uat$current <- s
  cat(sprintf("\n%s %s\n", id, title))
  tryCatch(body(), error = function(e) {
    uat$current$error <- conditionMessage(e)
    cat("  STOPPED:", conditionMessage(e), "\n")
    try(evidence("State when the scenario stopped"), silent = TRUE)
  })
  s <- uat$current
  for (k in names(s$criteria)) {
    if (is.null(s$results[[k]])) s$results[[k]] <- list(pass = NA, detail = if (is.null(s$error)) "Not checked." else "Not run: the scenario stopped earlier.")
  }
  uat$scenarios[[id]] <- s
  uat$current <- NULL
  invisible(s)
}

criterion <- function(key, check) {
  s <- uat$current
  if (is.null(s$criteria[[key]])) stop("Unknown criterion '", key, "' in ", s$id)
  res <- tryCatch({
    out <- check()
    if (isTRUE(out)) list(pass = TRUE, detail = "")
    else if (is.list(out)) list(pass = isTRUE(out$pass), detail = out$detail %||% "")
    else list(pass = FALSE, detail = "The check returned FALSE.")
  }, error = function(e) list(pass = FALSE, detail = conditionMessage(e)))
  uat$current$results[[key]] <- res
  cat(sprintf("  [%s] %s%s\n", if (res$pass) "pass" else "FAIL", s$criteria[[key]],
              if (nzchar(res$detail)) paste0(" \u2014 ", res$detail) else ""))
  invisible(res$pass)
}

result <- function(pass, detail = "") list(pass = pass, detail = detail)

evidence <- function(caption, selector = NULL, full_page = TRUE) {
  s <- uat$current
  idle(0.3)
  n <- length(s$shots) + 1
  file <- sprintf("%s-%02d.png", s$id, n)
  path <- file.path(uat$shots_dir, file)
  b <- uat$b
  if (!is.null(selector)) {
    b$screenshot(path, selector = selector, scale = 1, show = FALSE, delay = 0.2)
  } else if (full_page) {
    h <- js("Math.ceil(Math.max(document.body.scrollHeight, document.documentElement.scrollHeight))")
    h <- min(max(h, uat$height), 7000)
    b$Emulation$setDeviceMetricsOverride(width = uat$width, height = h, deviceScaleFactor = 2, mobile = FALSE)
    Sys.sleep(0.4)
    # A tall page at 2x can take longer than chromote's 10-second default.
    shot <- b$Page$captureScreenshot(format = "png", timeout_ = 60)
    writeBin(jsonlite::base64_dec(shot$data), path)
    b$Emulation$setDeviceMetricsOverride(width = uat$width, height = uat$height, deviceScaleFactor = 2, mobile = FALSE)
    Sys.sleep(0.2)
  } else {
    shot <- b$Page$captureScreenshot(format = "png")
    writeBin(jsonlite::base64_dec(shot$data), path)
  }
  uat$current$shots[[n]] <- list(file = file, caption = caption)
  invisible(path)
}

# A picture made outside the browser (for example a document preview).
evidence_file <- function(caption, png) {
  s <- uat$current
  n <- length(s$shots) + 1
  file <- sprintf("%s-%02d.png", s$id, n)
  file.copy(png, file.path(uat$shots_dir, file), overwrite = TRUE)
  uat$current$shots[[n]] <- list(file = file, caption = caption)
  invisible(file)
}

# --- the report -------------------------------------------------------------

scenario_status <- function(s) {
  p <- vapply(s$results, function(r) if (is.na(r$pass)) NA else r$pass, logical(1))
  if (any(is.na(p)) && !is.null(s$error)) return(if (any(!p, na.rm = TRUE)) "Fail" else "Not run")
  if (!is.null(s$error)) return(if (any(!p)) "Fail" else "Stopped")
  if (all(p %in% TRUE)) "Pass" else "Fail"
}

html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE)
}

write_report <- function(out_dir, meta) {
  sc <- uat$scenarios
  status <- vapply(sc, scenario_status, "")
  n_crit <- sum(vapply(sc, function(s) length(s$results), 0L))
  n_pass <- sum(vapply(sc, function(s) sum(vapply(s$results, function(r) isTRUE(r$pass), logical(1))), 0L))
  rows <- vapply(sc, function(s) {
    st <- scenario_status(s)
    np <- sum(vapply(s$results, function(r) isTRUE(r$pass), logical(1)))
    sprintf("<tr><td><a href=\"#%s\">%s</a></td><td>%s</td><td><span class=\"st st-%s\">%s</span></td><td>%d / %d</td></tr>",
            s$id, s$id, html_escape(s$title), tolower(gsub(" ", "-", st)), st, np, length(s$results))
  }, "")
  sections <- vapply(sc, function(s) {
    st <- scenario_status(s)
    crit <- vapply(names(s$criteria), function(k) {
      r <- s$results[[k]]
      mark <- if (isTRUE(r$pass)) "<span class=\"ok\">\u2713 Pass</span>" else if (is.na(r$pass)) "<span class=\"nr\">Not run</span>" else "<span class=\"bad\">\u2717 Fail</span>"
      sprintf("<tr><td>%s</td><td>%s%s</td></tr>", mark, html_escape(s$criteria[[k]]),
              if (nzchar(r$detail)) sprintf("<div class=\"detail\">%s</div>", html_escape(r$detail)) else "")
    }, "")
    shots <- vapply(seq_along(s$shots), function(i) {
      sh <- s$shots[[i]]
      sprintf("<figure><a href=\"screenshots/%s\"><img src=\"screenshots/%s\" loading=\"lazy\" alt=\"%s\"></a><figcaption>%s \u2014 %02d %s</figcaption></figure>",
              sh$file, sh$file, html_escape(sh$caption), s$id, i, html_escape(sh$caption))
    }, "")
    sprintf("<section id=\"%s\"><h2>%s %s <span class=\"st st-%s\">%s</span></h2><p class=\"story\">%s</p>%s<table class=\"crit\"><thead><tr><th>Result</th><th>Acceptance criterion</th></tr></thead><tbody>%s</tbody></table><div class=\"shots\">%s</div></section>",
            s$id, s$id, html_escape(s$title), tolower(gsub(" ", "-", st)), st, html_escape(s$story),
            if (!is.null(s$error)) sprintf("<p class=\"stopped\">Stopped: %s</p>", html_escape(s$error)) else "",
            paste(crit, collapse = ""), paste(shots, collapse = ""))
  }, "")
  css <- "body{font:15px/1.5 -apple-system,BlinkMacSystemFont,'Segoe UI',Arial,sans-serif;color:#1d1d1f;max-width:1200px;margin:2rem auto;padding:0 1.2rem;background:#fbfbfd}
h1{font-size:1.7rem;margin-bottom:.2rem}h2{font-size:1.25rem;margin-top:0}.meta{color:#5b6b7a;margin-bottom:1.4rem}
table{border-collapse:collapse;width:100%;background:#fff}td,th{border:1px solid #dde3ea;padding:.45rem .6rem;text-align:left;vertical-align:top}
th{background:#eef2f6}section{background:#fff;border:1px solid #dde3ea;border-radius:12px;padding:1.2rem 1.4rem;margin:1.4rem 0}
.story{color:#33414f;font-style:italic}.crit td:first-child{width:7rem;white-space:nowrap}.detail{color:#5b6b7a;font-size:.88rem;margin-top:.2rem}
.ok{color:#1f5a33;font-weight:700}.bad{color:#9c2a00;font-weight:700}.nr{color:#7a4a00;font-weight:700}
.st{font-size:.8rem;padding:.15rem .55rem;border-radius:999px;font-weight:700;vertical-align:middle}.st-pass{background:#dcefe2;color:#1f5a33}.st-fail{background:#f8e1dc;color:#8a2410}.st-not-run{background:#fff0d1;color:#7a4a00}
.shots{display:grid;grid-template-columns:repeat(auto-fill,minmax(340px,1fr));gap:1rem;margin-top:1rem}figure{margin:0}
figure img{width:100%;border:1px solid #dde3ea;border-radius:8px;background:#fff}figcaption{font-size:.85rem;color:#5b6b7a;margin-top:.3rem}
.stopped{color:#9c2a00;font-weight:600}.summary td:nth-child(3),.summary td:nth-child(4){white-space:nowrap}"
  html <- sprintf("<!DOCTYPE html><html lang=\"en\"><head><meta charset=\"utf-8\"><title>req_auto UAT report</title><style>%s</style></head><body>
<h1>req_auto user acceptance tests</h1><div class=\"meta\">%s</div>
<p><b>%d of %d scenarios passed</b>, %d of %d acceptance criteria.</p>
<table class=\"summary\"><thead><tr><th>Scenario</th><th>Title</th><th>Status</th><th>Criteria passed</th></tr></thead><tbody>%s</tbody></table>%s</body></html>",
    css, html_escape(meta), sum(status == "Pass"), length(status), n_pass, n_crit, paste(rows, collapse = ""), paste(sections, collapse = ""))
  writeLines(html, file.path(out_dir, "index.html"), useBytes = TRUE)

  md <- c("# req_auto UAT report", "", meta, "",
          sprintf("**%d of %d scenarios passed**, %d of %d acceptance criteria.", sum(status == "Pass"), length(status), n_pass, n_crit), "",
          "| Scenario | Title | Status | Criteria |", "|---|---|---|---|",
          vapply(sc, function(s) sprintf("| %s | %s | %s | %d / %d |", s$id, s$title, scenario_status(s),
                 sum(vapply(s$results, function(r) isTRUE(r$pass), logical(1))), length(s$results)), ""),
          "", "Open `index.html` for the acceptance criteria and screenshots.")
  writeLines(md, file.path(out_dir, "README.md"))
  invisible(list(scenarios = length(status), passed = sum(status == "Pass"), criteria = n_crit, criteria_passed = n_pass))
}
