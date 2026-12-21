# Local model client. Structured output only: every call sends a JSON schema
# and gets back an object that matches it.
#
# Two providers:
#   ollama  Ollama's native API (/api/chat). Context length, temperature and
#           thinking are set per request, so no Modelfile is needed.
#   openai  Any OpenAI-compatible server (/v1/chat/completions) that supports
#           response_format json_schema: llama.cpp, vLLM, LM Studio.
# No Shiny dependency.

# --- JSON schema builders ----------------------------------------------------
# Lists always serialize as JSON arrays, so `required` and `enum` stay arrays
# even with one element.

drop_null <- function(x) x[!vapply(x, is.null, logical(1))]
s_str <- function(desc = NULL) drop_null(list(type = "string", description = desc))
s_int <- function(desc = NULL) drop_null(list(type = "integer", description = desc))
s_enum <- function(values, desc = NULL) drop_null(list(type = "string", enum = as.list(values), description = desc))
s_arr <- function(items, desc = NULL) drop_null(list(type = "array", items = items, description = desc))
s_obj <- function(..., .desc = NULL) {
  props <- drop_null(list(...))   # a property given as NULL is left out
  drop_null(list(type = "object", description = .desc, properties = props,
                 required = as.list(names(props)), additionalProperties = FALSE))
}

# --- calls ---------------------------------------------------------------------

llm_base_url <- function(cfg) {
  url <- sub("/+$", "", cfg$llm_url)
  if (identical(cfg$llm_provider, "ollama")) url <- sub("/v1$", "", url)
  url
}

# Returns list(value = parsed object, stats = list(...)). Errors on failure.
# A small model now and then repeats itself until it runs out of tokens, and
# GPU runs aren't exactly repeatable even with a seed. A cut-off or invalid
# answer is tried once more with another seed; other errors are not retried.
llm_structured <- function(cfg, system, prompt, schema, name = "result", max_tokens = 4096, attempts = 2) {
  first <- NULL
  for (k in seq_len(attempts)) {
    res <- tryCatch(llm_structured_once(cfg, system, prompt, schema, name, max_tokens, seed = 6 + k),
                    llm_bad_answer = function(e) e)
    if (!inherits(res, "llm_bad_answer")) {
      res$stats$attempts <- k
      if (k > 1) res$stats$retry_reason <- conditionMessage(first)
      return(res)
    }
    first <- first %||% res
  }
  stop(sprintf("%s (tried %d times)", conditionMessage(first), attempts), call. = FALSE)
}

bad_answer <- function(msg) stop(structure(class = c("llm_bad_answer", "error", "condition"), list(message = msg, call = NULL)))

llm_structured_once <- function(cfg, system, prompt, schema, name, max_tokens, seed = 7) {
  base <- llm_base_url(cfg)
  messages <- list(list(role = "system", content = system), list(role = "user", content = prompt))
  t0 <- Sys.time()
  if (identical(cfg$llm_provider, "ollama")) {
    body <- list(
      model = cfg$llm_model, messages = messages, stream = FALSE, format = schema,
      think = isTRUE(cfg$llm_think), keep_alive = "30m",
      options = list(num_ctx = cfg$llm_num_ctx, temperature = cfg$llm_temperature,
                     presence_penalty = 0, repeat_penalty = 1, seed = seed, num_predict = max_tokens)
    )
    req <- httr2::request(paste0(base, "/api/chat"))
  } else {
    body <- list(
      model = cfg$llm_model, messages = messages, temperature = cfg$llm_temperature, max_tokens = max_tokens, seed = seed,
      response_format = list(type = "json_schema", json_schema = list(name = name, schema = schema, strict = TRUE))
    )
    req <- httr2::req_auth_bearer_token(httr2::request(paste0(base, "/chat/completions")), cfg$llm_api_key)
  }
  req <- httr2::req_timeout(httr2::req_body_json(req, body, auto_unbox = TRUE, digits = NA), cfg$llm_timeout)
  req <- httr2::req_error(req, body = function(resp) {
    tryCatch(substr(httr2::resp_body_string(resp), 1, 300), error = function(e) "")
  })
  out <- httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
  if (identical(cfg$llm_provider, "ollama")) {
    content <- out$message$content
    cut_off <- identical(out$done_reason, "length")
    stats <- list(prompt_tokens = out$prompt_eval_count %||% NA, output_tokens = out$eval_count %||% NA)
  } else {
    content <- out$choices[[1]]$message$content
    cut_off <- identical(out$choices[[1]]$finish_reason, "length")
    stats <- list(prompt_tokens = out$usage$prompt_tokens %||% NA, output_tokens = out$usage$completion_tokens %||% NA)
  }
  if (cut_off) bad_answer(sprintf("The model's answer was cut off at %d tokens", max_tokens))
  if (!nzchar(content %||% "")) bad_answer("The model returned an empty answer")
  value <- tryCatch(jsonlite::fromJSON(content, simplifyVector = FALSE),
                    error = function(e) bad_answer(paste("The model's answer was not valid JSON:", conditionMessage(e))))
  stats$seconds <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  list(value = value, stats = stats)
}

# Is the model server up, and does it have the model? For the status pill.
check_model <- function(cfg) {
  if (!isTRUE(cfg$llm_enabled)) {
    return(list(state = "off", text = "Model off \u00b7 fixed rules draft"))
  }
  base <- llm_base_url(cfg)
  ollama <- identical(cfg$llm_provider, "ollama")
  path <- if (ollama) "/api/tags" else "/models"
  res <- tryCatch({
    req <- httr2::req_timeout(httr2::request(paste0(base, path)), 2)
    if (!ollama) req <- httr2::req_auth_bearer_token(req, cfg$llm_api_key)
    httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
  }, error = function(e) NULL)
  if (is.null(res)) {
    return(list(state = "unreachable", text = "Model unreachable \u00b7 fixed rules draft"))
  }
  names <- if (ollama) vapply(res$models, function(m) m$name %||% "", "") else vapply(res$data, function(m) m$id %||% "", "")
  if (!cfg$llm_model %in% names) {
    return(list(state = "missing", text = sprintf("Model %s not installed \u00b7 fixed rules draft", cfg$llm_model)))
  }
  list(state = "ready", text = sprintf("Local model \u00b7 %s", sub(":latest$", "", cfg$llm_model)))
}
