#' Query an LLM
#'
#' Ask a large language model (LLM) any question you want about a vector of
#' text or the text from a text_search(). When `type` is provided, uses
#' ellmer's structured output API to guarantee output conforming to the type
#' spec; otherwise returns free-text responses in an `answer` column.
#'
#' You will need to get your own API key from <https://console.groq.com/keys>. To avoid having to type it out, add it to the .Renviron file in the following format (you can use `usethis::edit_r_environ()` to access the .Renviron file)
#'
#' GROQ_API_KEY="key_value_asdf"
#'
#' See <https://console.groq.com/docs> for more information
#'
#' Each text is one request, and the requests are sent one after the other. Use
#' [llm_max_active()] to send several at once.
#'
#' @param text The text to send to the LLM (vector of strings, or data frame with the text in a column)
#' @param system_prompt A system prompt to set the behavior of the assistant
#' @param type An optional ellmer type specification for structured extraction
#'   (e.g., from `type_object()`, `type_from_schema()`). When provided, the
#'   provider enforces the schema and returns structured columns instead of
#'   free text.
#' @param text_col The name of the text column if text is a data frame
#' @param model the LLM model name (see `llm_model_list()`) in the format "provider" or "provider/model"
#' @param params a named list to pass to `ellmer::params()`
#' @param phase optional label naming the calling step (e.g. "Identifying scales") shown in the progress bar so a slow LLM pass is identifiable; the model name is appended automatically
#' @param capture_reasoning if `TRUE` (default `FALSE`), a structured call
#'   (`type` provided) adds a `.reasoning` column: the provider's own
#'   chain-of-thought text for that row (via ellmer's `ContentThinking`,
#'   e.g. from `reasoning_effort`/`think`), or `NA` when the provider/call
#'   returned none. Off by default since most callers never look at it and
#'   it costs nothing extra to skip; every existing caller is unaffected.
#'
#' @return a data frame of results
#'
#' @export
#' @examples
#' \dontrun{
#' # Free-text query
#' text <- c("hello", "number", "ten", 12)
#' system_prompt <- "Is this a number? Answer only 'TRUE' or 'FALSE'"
#' is_number <- llm(text, system_prompt)
#'
#' # Structured extraction
#' type_spec <- ellmer::type_object(
#'   is_number = ellmer::type_boolean("Whether the input is a number")
#' )
#' result <- llm(c("hello", "42"), "Classify the input.", type = type_spec)
#' }
llm <- function(text, system_prompt,
                type = NULL,
                text_col = "text",
                model = llm_model(),
                params = list(),
                phase = NULL,
                capture_reasoning = FALSE) {
  ## error detection ----
  if (!llm_use()) {
    stop("Set llm_use(TRUE) to use LLM functions")
  }

  if (is.null(model) || !is.character(model) || length(model) != 1 || !nzchar(model)) {
    stop(
      "No LLM model set. Use llm_model('provider/model') or pass model = 'provider/model'",
      call. = FALSE
    )
  }

  if (!is.list(params)) {
    stop("params must be a named list", call. = FALSE)
  }

  params_list <- params

  # make a data frame if text is a vector
  if (!is.data.frame(text)) {
    text <- data.frame(text = text)
    names(text) <- text_col
  }

  # set up answer data frame to return ----
  # orig_text: the distinct texts as given, which the answers are joined
  # back to; unique_text: the same texts sanitised, which are sent. Joining on
  # the sanitised text lost the answer of every text sanitising changed, and
  # numeric text failed at the join. NA texts are not sent (they went out as
  # the string "NA") (U19).
  orig_text <- unique(text[[text_col]])
  orig_text <- orig_text[!is.na(orig_text)]
  unique_text <- orig_text
  # Sanitise before anything downstream keys on the text (cache key, request
  # body). Research data routinely carries invalid UTF-8 (a mis-encoded
  # apostrophe/deg/e in a free-text survey answer) and stray control bytes; ellmer
  # serialises those into a JSON request body the provider then cannot parse
  # (Mistral: HTTP 400 "There was an error parsing the body"). One guard here
  # protects every caller and every provider. See .llm_sanitise_text().
  unique_text <- .llm_sanitise_text(unique_text)
  ncalls <- length(unique_text)

  # check if json schema type is set for a structured return
  structured <- !is.null(type)

  if (ncalls == 0 && nrow(text) == 0) stop("No calls to the LLM")
  if (ncalls == 0) {
    # every text is NA: nothing to ask, every answer is missing
    if (!structured) text$answer <- rep(NA_character_, nrow(text))
    class(text) <- c("metacheck_llm", "data.frame")
    attr(text, "llm") <- list(system_prompt = system_prompt, model = model, type = type)
    return(text)
  }
  if (ncalls > llm_max_calls()) {
    stop("This would make ", ncalls, " calls to the LLM, but your maximum number of calls is set to ", llm_max_calls(),
         ". Set `llm_max_calls(", ncalls, ")` (or higher) to allow this call.", call. = FALSE)
  }

  # Set up the llm ----
  # default temperature to 0 for deterministic extraction/classification
  if (is.null(params_list$temperature)) {
    params_list$temperature <- 0
  }

  # default max_tokens high enough for structured JSON. A caller's own
  # explicit params$max_tokens always wins; failing that, the session-wide
  # default set via llm_max_tokens() (so a script hitting truncation on ANY
  # module can raise it once, rather than passing params = list(max_tokens =
  # ...) into every module's own args individually); failing that, 4096.
  if (is.null(params_list$max_tokens)) {
    params_list$max_tokens <- llm_max_tokens() %||% 4096   # or 8192 for Groq models
  }

  # session-wide reasoning-effort default (llm_reasoning()), translated to
  # whichever parameter/channel the ACTIVE model family actually understands --
  # see .llm_apply_reasoning()'s own roxygen for why this is not a single
  # cross-provider knob, and specifically why "reasoning_effort" must travel
  # as `api_args` (a request-body override reaching Groq/OpenAI-compatible
  # providers directly) rather than through `params_list`/ellmer::params(),
  # which silently drops it for these providers today. A caller's own
  # explicit params$think / api_args always wins; a model family this does
  # not recognise is left untouched.
  reasoning <- .llm_apply_reasoning(params_list, model, api_args = list())
  params_list <- reasoning$params_list
  reasoning_api_args <- reasoning$api_args

  # check params early so malformed params fail before provider/network work
  params <- tryCatch({
    do.call(ellmer::params, params_list)
  }, error = \(e) {
    stop("Misspecified params argument:\n", e$message, call. = FALSE)
  })

  # ollama checks ----
  use_ollama_native <- FALSE
  if (grepl("^ollama", model)) {
    # ollama's /v1/ endpoint ignores think=FALSE; native /api/chat honours it.
    # Use the native path only for unstructured calls that are not "thinking";
    # structured output goes through the /v1/ endpoint (ellmer type schema).
    use_ollama_native <- !isTRUE(params_list$think) && !structured
    if (use_ollama_native) {
      ollama_options <- params_list
      ollama_options$think <- NULL
      # Ollama's own name for the length limit; it ignores max_tokens here
      ollama_options$num_predict <- ollama_options$num_predict %||%
        ollama_options$max_tokens
      ollama_options$max_tokens <- NULL
    }
    ollama_base_url <- rep_if(Sys.getenv("OLLAMA_BASE_URL"), "http://localhost:11434", replace = "")

    # check ollama is up
    ollama_up <- tryCatch({
      paste0(ollama_base_url, "/api/version") |>
        httr2::request() |>
        httr2::req_timeout(3) |>
        httr2::req_perform()
      TRUE
    }, error = \(e) FALSE)
    if (!ollama_up) stop("Ollama is not running at ", ollama_base_url,
                         ". Start ollama and try again.", call. = FALSE)

    # check model exists or set model if not specified
    ollama_model <- sub("^ollama\\/?", "", model)
    models <- ellmer::models_ollama(ollama_base_url)
    if (nrow(models) == 0) {
      stop("Ollama is installed, but there are no models loaded", call. = FALSE)
    } else if (is.null(ollama_model) || ollama_model == "") {
      ollama_model <- models$id[[1]]
      model <- paste0("ollama/", ollama_model)
      message(paste0("Using model = \"", ollama_model, "\"."))
    } else if (!ollama_model %in% models$id) {
      stop("Ollama is installed, but the model ", ollama_model,
           " is not available", call. = FALSE)
    }
  }

  # route vllm/<model> through chat_vllm() so custom endpoints can be used
  make_chat <- function() {
    # Structured calls to Ollama go to its OpenAI-compatible /v1 address
    # through ellmer's OpenAI-compatible provider (chat_vllm) rather than
    # chat_ollama() (#494). ellmer's Ollama provider marks optional schema
    # fields as not required, and small local models then leave them out
    # (qwen3.5:4b returned no sample size or power for the demo paper's power
    # analyses, and invented an effect size); the OpenAI-style schema makes
    # every field required but nullable. `think` is dropped: /v1 ignores it,
    # and .llm_apply_reasoning() sends reasoning_effort instead.
    if (startsWith(model, "ollama") && structured) {
      v1_params <- do.call(ellmer::params,
                           params_list[setdiff(names(params_list), "think")])
      v1_call_args <- list(
        model = ollama_model,
        base_url = paste0(sub("/+$", "", ollama_base_url), "/v1"),
        credentials = function() "ollama",
        system_prompt = system_prompt,
        params = v1_params,
        # ellmer sends the length limit as max_completion_tokens, which Ollama
        # reads only since version 0.40.23; an answer went on for 13,679 tokens
        # (#643). max_tokens is read by older versions as well.
        api_args = c(reasoning_api_args,
                     list(max_tokens = params_list$max_tokens))
      )
      return(do.call(ellmer::chat_vllm, v1_call_args))
    }

    if (startsWith(model, "vllm/")) {
      vllm_model <- sub("^vllm/", "", model)
      vllm_base_url <- getOption("metacheck.llm.vllm.base_url")

      if (!nzchar(vllm_model)) {
        stop("For vllm, set model as 'vllm/<model-name>'", call. = FALSE)
      }
      if (is.null(vllm_base_url) || !nzchar(vllm_base_url)) {
        stop(
          "Set options(metacheck.llm.vllm.base_url = '<vllm-endpoint>/v1') to use vllm models",
          call. = FALSE
        )
      }

      vllm_call_args <- list(
        model = vllm_model,
        base_url = vllm_base_url,
        credentials = function() Sys.getenv("VLLM_API_KEY"),
        system_prompt = system_prompt,
        params = params
      )
      if (length(reasoning_api_args) > 0) vllm_call_args$api_args <- reasoning_api_args
      return(do.call(ellmer::chat_vllm, vllm_call_args))
    }

    # api_args is only ever non-empty here for a model family
    # .llm_apply_reasoning() specifically recognised (gpt-oss/qwen3 on a
    # Groq-or-similar OpenAI-compatible host -- see that function's roxygen for
    # why reasoning_effort must travel this way, not through `params`), so
    # this never reaches an unrelated provider constructor that might reject
    # an unknown `api_args` argument (Anthropic, Gemini, ...) -- only added
    # to the call when non-empty, for exactly that reason.
    chat_call_args <- list(name = model, system_prompt = system_prompt, params = params)
    if (length(reasoning_api_args) > 0) chat_call_args$api_args <- reasoning_api_args
    do.call(ellmer::chat, chat_call_args)
  }

  # set up progress bar ----
  # `phase` names the calling step (e.g. "Identifying scales") so a slow LLM
  # pass is visible for what it is, rather than a generic "Extracting data".
  # The model is appended so the user sees which LLM is being queried.
  base_label <- if (structured) "Extracting data" else "Querying LLM"
  label <- if (!is.null(phase) && nzchar(phase)) phase else base_label
  if (!is.null(model) && nzchar(model)) label <- sprintf("%s (%s)", label, model)
  pb <- pb(ncalls, paste0(label, " [:bar] :current/:total :elapsedfull"))

  # response cache ----
  # A call at temperature 0 is deterministic in (model, prompt, text, type,
  # params), so replay a stored result instead of re-issuing (and re-billing)
  # the request. Errors are never cached. By default (option unset) the cache
  # lasts only for the session, llm_cache(TRUE) keeps it between sessions, and
  # llm_cache(FALSE) turns it off. See R/llm-cache.R.
  use_cache <- !isFALSE(getOption("metacheck.llm.cache"))
  cache_key <- function(i) {
    .llm_cache_key(unique_text[i], system_prompt, type, model, params,
                   reasoning_api_args)
  }

  # several requests at once ----
  # With llm_max_active() above 1, the texts without a stored answer (`ahead`)
  # are asked before their turn in the loop below, in blocks (#696). The loop
  # then handles these answers (`early`) as its own, and asks a text that got
  # none again, with its retries and error messages. The first text is asked on
  # its own: when the server cannot answer at all, the loop goes on one at a
  # time. The early answers have no reasoning, so capture_reasoning asks one at a
  # time.
  max_active <- if (isTRUE(capture_reasoning)) 1L else llm_max_active()
  early <- vector("list", ncalls)
  ahead <- integer(0)
  if (max_active > 1) {
    ahead <- which(!duplicated(unique_text))
    if (use_cache)
      ahead <- Filter(\(i) is.null(.llm_cache_get(cache_key(i))), ahead)
    ahead <- ahead[-1]
  }

  # iterate over the text ----
  responses <- lapply(seq_along(unique_text), function(i) {
    key <- if (use_cache) cache_key(i) else NULL
    if (!is.null(key)) {
      hit <- .llm_cache_get(key)
      if (!is.null(hit)) {
        pb$tick()
        df <- hit$df
        if (structured && nrow(df) > 0) {
          # the stored rows carry the text they were made for; a text that
          # differs from it only by a removed character has the same key
          df$.join_key. <- orig_text[i]
          # an answer stored without capture_reasoning has no such column
          if (isTRUE(capture_reasoning) && is.null(df$.reasoning))
            df$.reasoning <- hit$thinking %||% NA_character_
        }
        return(df)
      }
    }
    # Each request waits at most llm_timeout() (ellmer's own default is 5
    # minutes, with 3 tries). With metacheck's own 5 attempts below, one
    # answer could take over an hour, and a job hung at "Querying LLM"
    # until the server stopped it (Lakens/tue_datamanager_check#4, item 7).
    # Set here, outside tryCatch(), so on.exit() restores it when this
    # function ends; the native Ollama route does not use ellmer.
    old_timeout <- options(ellmer_timeout_s = llm_timeout())
    on.exit(options(old_timeout), add = TRUE)
    if (length(ahead) > 1 && i %in% ahead) {
      # In blocks: the answers of a block are stored before the next block is
      # sent, so a run that is stopped keeps them.
      block <- utils::head(ahead, 10 * max_active)
      answers <- tryCatch(
        if (use_ollama_native) {
          .llm_ollama_native(unique_text[block], system_prompt, ollama_model,
                             think = FALSE, options = ollama_options,
                             max_active = max_active)
        } else {
          .llm_ask_parallel(suppressMessages(make_chat()), unique_text[block],
                            type, max_active)
        },
        error = \(e) NULL)
      if (all(vapply(answers, is.null, NA))) {
        # the server is down, the key has expired, or it is too slow for this
        pb$message("Asking several texts at once gave no answer; going on one at a time")
        ahead <<- integer(0)
      } else {
        early[block] <<- answers
        ahead <<- setdiff(ahead, block)
      }
    }
    tryCatch({
      if (use_ollama_native) {
        # native ollama API: think=FALSE is honoured here, unlike /v1/
        answer <- early[[i]] %||% .llm_ollama_native(
          unique_text[i], system_prompt, ollama_model,
          think = FALSE, options = ollama_options
        )
        pb$tick()
        out <- list(answer = answer)
        if (!is.null(key)) .llm_cache_put(key, out)
        out
      } else {
        # fresh chat per call to avoid context accumulation
        msg <- utils::capture.output({
          chat <- make_chat()
        }, type = "message")
        # only show message first time
        if (length(msg) && i == 1) pb$message(msg)

        if (structured) {
          # Groq's structured-output mode sometimes rejects its own generation
          # (HTTP 400, "Failed to generate/validate JSON") when the model emits
          # JSON that does not match the schema. Generation is not
          # bit-reproducible server-side, so an identical retry usually
          # succeeds; allow four before recording the row as failed. Each retry
          # gets a fresh chat so the failed exchange cannot pollute the next
          # attempt.
          started <- Sys.time()
          result <- early[[i]]
          for (attempt in if (is.null(result)) 1:5) {
            result <- tryCatch(
              chat$chat_structured(unique_text[i], type = type),
              error = function(e) e
            )
            if (!inherits(result, "condition")) break
            # no new attempt once llm_timeout() has passed for this row
            out_of_time <- as.numeric(difftime(Sys.time(), started, units = "secs")) > llm_timeout()
            if (attempt == 5 || out_of_time || !.llm_json_retryable(result)) stop(result)
            chat <- make_chat()
          }
          df <- .unnest_result(result)
          # An empty result (e.g. the model returned an empty array, meaning
          # "nothing found") unnests to a 0-row frame; assigning a length-1
          # join key to a 0-row column errors, so only set it when there are
          # rows. A 0-row df drops out of the downstream left_join cleanly.
          if (nrow(df) > 0) df$.join_key. <- orig_text[i]
          # Reasoning trace (opt-in): read from the CHAT object's own last
          # turn, not from `result` itself -- chat_structured()'s return value
          # is only the parsed/validated structured object, the thinking
          # content (when the provider returned one) lives on the turn
          # ellmer recorded internally. .llm_extract_thinking() returns NA
          # when there is none (provider didn't think, or doesn't support
          # it), never errors.
          thinking <- if (isTRUE(capture_reasoning)) .llm_extract_thinking(chat) else NA_character_
          if (isTRUE(capture_reasoning) && nrow(df) > 0) df$.reasoning <- thinking
          pb$tick()
          # store the unnested df plus the raw result (which carries any
          # provider-returned reasoning content) for later inspection
          if (!is.null(key)) .llm_cache_put(key, df, raw = result, thinking = thinking)
          df
        } else {
          answer <- early[[i]] %||% chat$chat(unique_text[i], echo = FALSE)
          pb$tick()
          # plain text: bind_rows() could not combine an ellmer_output answer
          # with a failed call's NA, so one failure stopped the whole call (U19)
          out <- list(answer = trimws(as.character(answer)))
          if (!is.null(key)) .llm_cache_put(key, out)
          out
        }
      }
    }, error = function(e) {
      pb$tick()
      msg <- .llm_error_message(e)
      # A systemic failure (bad auth, server down, unreachable endpoint) means
      # every call this run will fail and checks fall back to rules only. Say so
      # loudly and immediately, once per session, so the run is not silently
      # label-blind -- the per-row warnings below still record each failure.
      if (.llm_is_systemic_error(e)) {
        # go on one at a time, unless texts that were asked together have
        # answers: then the server works, and only this text fails
        if (all(vapply(early, is.null, NA))) ahead <<- integer(0)
        .llm_systemic_notice$trip(paste0(
          "LLM appears unavailable this run -- checks will fall back to ",
          "RULES ONLY (no LLM inference). Check the endpoint and API key ",
          "(vllm reads Sys.getenv(\"VLLM_API_KEY\")).\n  First error: ", msg))
      }
      if (structured) {
        df <- data.frame(.error = TRUE, .error_msg = msg)
        df$.join_key. <- orig_text[i]
        df
      } else {
        list(answer = NA_character_, error = TRUE, error_msg = msg)
      }
    })
  })

  # terminate the progress bar so its line is closed off with a newline
  pb$terminate()

  # join responses back to input ----
  if (structured) {
    # A field with a list of values is a list column, but .unnest_result() makes
    # it a plain column in an answer with exactly one value (NA for a missing
    # list), and bind_rows() cannot combine a list with a plain value.
    lists <- unlist(lapply(responses, \(df) names(Filter(is.list, df))))
    responses <- lapply(responses, function(df) {
      for (field in intersect(lists, names(df))) {
        if (!is.list(df[[field]]))
          df[[field]] <- I(lapply(df[[field]], \(v) if (!is.na(v)) v))
      }
      df
    })
    response_df <- dplyr::bind_rows(responses)
    text$.join_key. <- text[[text_col]]
    # When every response was empty (the model found nothing in any input),
    # response_df has no `.join_key.` column, which would break the join. Add an
    # empty one so the left_join yields all-NA extracted columns instead.
    if (!".join_key." %in% names(response_df))
      response_df$.join_key. <- character(0)
    answer_df <- dplyr::left_join(text, response_df, by = ".join_key.",
                                  suffix = c("", ".extracted"))
    answer_df$.join_key. <- NULL
  } else {
    response_df <- do.call(dplyr::bind_rows, responses)
    response_df[text_col] <- orig_text
    answer_df <- dplyr::left_join(text, response_df, by = text_col)
  }

  # add metadata ----
  class(answer_df) <- c("metacheck_llm", "data.frame")
  attr(answer_df, "llm") <- list(
    system_prompt = system_prompt,
    model = model,
    type = type
  )

  # warn about errors ----
  if (structured && ".error" %in% names(answer_df)) {
    error_rows <- which(!is.na(answer_df$.error) & answer_df$.error)
    if (length(error_rows) > 0) {
      msgs <- unique(answer_df$.error_msg[error_rows])
      n_ok <- nrow(answer_df) - length(error_rows)
      warning(
        sprintf(
          "Note (not fatal): %d of %d LLM extraction%s failed and %s left blank; the other %d succeeded and all checks continued.\nRow%s %s: %s\n  %s",
          length(error_rows), nrow(answer_df), plural(nrow(answer_df)),
          if (length(error_rows) == 1) "was" else "were", n_ok,
          plural(length(error_rows)), paste(error_rows, collapse = ", "),
          if (length(error_rows) == 1) "reason" else "reasons",
          paste(msgs, collapse = "\n  ")),
        call. = FALSE)
    }
  } else if (!structured) {
    # every failed row, not isTRUE() of the column (never TRUE for several rows)
    error_indices <- if ("error" %in% names(answer_df)) answer_df$error %in% TRUE else FALSE
    if (any(error_indices)) {
      warn <- paste(which(error_indices), collapse = ", ") |>
        paste("There were errors in the following rows:", x = _)

      answer_df$error_msg[error_indices] |>
        unique() |>
        paste("\n  * ", x = _) |>
        paste(warn, x = _) |>
        warning()
    }
  }

  return(answer_df)
}

# Ask several texts at once, up to `max_active` at a time (#696). Returns a list
# with, for each text, what chat_structured() or chat() returns for it, or NULL
# when it got no answer or one that was cut off or blocked; llm() asks such a
# text again. ellmer writes the requests and reads the answers, as it does for
# one text, with functions that it does not export. Its own parallel calls do not
# say that a structured answer was cut off (tidyverse/ellmer#1126), and leave it
# to httr2 to repeat a refused request (see .llm_send_parallel()).
.llm_ask_parallel <- function(chat, text, type, max_active) {
  ellmer <- asNamespace("ellmer")
  provider <- chat$get_provider()
  model <- chat$get_model_object()
  structured <- !is.null(type)
  # some providers need an object around another type
  wrapped <- structured && ellmer$type_needs_wrapper(type, provider)
  if (wrapped) type <- ellmer::type_object(wrapper = type)

  reqs <- lapply(text, function(one) {
    turns <- c(chat$get_turns(include_system_prompt = TRUE),
               list(ellmer::UserTurn(one)))
    ellmer$chat_request(provider, model, stream = FALSE, turns = turns, type = type)
  })
  answer <- function(resp) {
    turn <- ellmer$value_turn(provider, model, httr2::resp_body_json(resp),
                              has_type = structured)
    ellmer$log_turn(provider, model, turn) # for ellmer::token_usage()
    # Claude ends a structured answer that it gives through a tool with "tool_use"
    whole <- turn@finish_reason %in% c("success", "stop_sequence", "tool_use", NA)
    if (!whole) return(NULL)
    if (!structured) return(turn@text)
    ellmer$extract_data(turn, type, needs_wrapper = wrapped)
  }
  # a failed request is an error object here, and stops in answer() as well
  .llm_send_parallel(reqs, max_active) |>
    lapply(\(resp) tryCatch(answer(resp), error = \(e) NULL))
}

# Send several requests, up to `max_active` at a time. A request that the server
# refuses because it is busy (HTTP 429 or 503) is sent again, but only within
# llm_timeout(): httr2 goes on without end when it has several requests, and
# waits as long as the server says ("Retry-After"), which can be hours.
.llm_send_parallel <- function(reqs, max_active) {
  end <- Sys.time() + llm_timeout()
  busy <- function(resp) {
    wait <- max(httr2::resp_retry_after(resp), 0, na.rm = TRUE)
    httr2::resp_status(resp) %in% c(429, 503) && Sys.time() + wait < end
  }
  lapply(reqs, httr2::req_retry, max_tries = 3, is_transient = busy) |>
    .http_perform_parallel(max_active = max_active)
}

#' Call ollama native API with think support
#'
#' ellmer routes ollama via the OpenAI-compatible /v1/ endpoint, which ignores
#' think=FALSE. This helper calls /api/chat directly where think is honoured.
#'
#' @param text The text to send to the LLM (vector of strings)
#' @param system_prompt A system prompt to set the behavior of the assistant
#' @param model the ollama model
#' @param think whether to use thinking mode (very slow)
#' @param options further options to pass to to the model
#' @param base_url the local URL
#' @param timeout request timeout in seconds; defaults to [llm_timeout()]. A
#'   stuck/overloaded local Ollama server otherwise blocks here with no log
#'   output for as long as curl is willing to wait -- this turns that into a
#'   visible, retriable per-call failure instead.
#' @param max_active how many requests to keep running at the same time when
#'   there are several texts
#'
#' @returns the model's answer (character), without leading or trailing
#'   white space; for several texts a list, with NULL for a text without an
#'   answer
#' @keywords internal
.llm_ollama_native <- function(text, system_prompt,
                               model = NULL,
                               think = FALSE,
                               options = list(),
                               base_url = rep_if(Sys.getenv("OLLAMA_BASE_URL"), "http://localhost:11434", replace = ""),
                               timeout = llm_timeout(),
                               max_active = 1L) {

  if (isFALSE(think)) {
    system_prompt <- paste0("/nothink\n\n", system_prompt)
  }

  reqs <- lapply(text, function(one) {
    body <- list(
      model = model,
      think = think,
      stream = FALSE,
      options = if (length(options)) options else NULL,
      messages = list(
        list(role = "system", content = system_prompt),
        list(role = "user", content = one)
      )
    )
    httr2::request(paste0(base_url, "/api/chat")) |>
      httr2::req_timeout(timeout) |>
      httr2::req_body_json(body)
  })
  answer <- function(resp) {
    reply <- httr2::resp_body_json(resp)
    if (!is.character(reply$message$content))
      stop("Ollama sent a reply without an answer", call. = FALSE)
    # as ellmer warns on the other routes
    if (identical(reply$done_reason, "length"))
      warning("Response was truncated because it hit the length limit. ",
              "Raise the limit with llm_max_tokens().", call. = FALSE)
    trimws(reply$message$content)
  }
  if (length(reqs) == 1) return(answer(httr2::req_perform(reqs[[1]])))

  # a failed request is an error object here, and stops in answer() as well
  .llm_send_parallel(reqs, max_active) |>
    lapply(\(resp) tryCatch(answer(resp), error = \(e) NULL))
}

# Build the message recorded for a failed LLM call. ellmer/httr2 HTTP errors
# carry the response object (on the condition itself or its parent), and its
# body holds the provider's actual reason -- e.g. behind a bare "HTTP 400 Bad
# Request", Groq says "Please reduce the length of the messages or completion".
# Without it a user cannot tell an oversized prompt from a malformed schema.
# TRUE when a structured-output failure is worth retrying verbatim: Groq
# returns HTTP 400 "Failed to generate JSON" / "Failed to validate JSON" when
# the model's output does not match the requested schema, and since generation
# is not deterministic server-side the same request usually succeeds on a
# second attempt. Genuine request errors (bad key, oversized prompt, rate
# limit) do not match and fail immediately as before.
.llm_json_retryable <- function(e) {
  msg <- .llm_error_message(e)
  grepl(
    paste(
      "Failed to (generate|validate) JSON",
      # jsonlite lexical/parse errors: the model returned text that is not valid
      # JSON (a prose list, a truncated object, a bare number). Generation is not
      # deterministic, so a fresh attempt usually yields schema-valid JSON. Covers
      # "invalid char in json text", "malformed number ...", "premature EOF",
      # "unallowed token", etc.
      "lexical error",
      "malformed number",
      "premature EOF",
      "parse error",
      "```json",
      sep = "|"
    ),
    msg,
    ignore.case = TRUE
  )
}

# Does this error mean the LLM is SYSTEMICALLY unavailable -- i.e. every LLM call
# this run will fail the same way, so all checks silently fall back to rules
# only? Three such classes: an authentication failure (HTTP 401/403, e.g. a
# missing/expired API key), the endpoint erroring server-side (HTTP >= 500), or a
# genuine transport failure (DNS, connection refused, timeout -- the endpoint is
# unreachable). Distinguished from a transient single-call failure (a one-off 400
# or a malformed-JSON reply), which is NOT systemic and keeps only its per-row
# warning.
#
# The subtle case: an error with NO response object is usually transport-level,
# BUT a jsonlite parse error (the request returned 200, the body just was not
# valid JSON) also has no response -- and is per-call, not systemic. So a
# no-response error only counts as systemic when it is NOT a retryable JSON/parse
# failure and its message looks like a real connection problem.
#
# A per-call REQUEST TIMEOUT (llm_timeout()/req_timeout(), curl class
# "curl_error_operation_timedout") is deliberately excluded here even though its
# message also contains "timed out": that class means curl gave up waiting on
# THIS one request (a stuck/overloaded local Ollama server, most often -- the
# server is up, just slow on this call), not that the endpoint is unreachable.
# Confirmed as a distinct, stable curl condition class from a genuine
# connection failure (DNS/refused, still caught by the transport-message check
# below). Treating a single slow call as "every call this run will fail" would
# be wrong -- it should fail fast and retry, not abandon the LLM for the
# session (the ollama-not-running check earlier in llm() already covers the
# server genuinely being down).
.llm_is_systemic_error <- function(e) {
  resp <- e$resp %||% e$parent$resp
  status <- tryCatch(httr2::resp_status(resp), error = function(e2) NA_integer_)
  if (isTRUE(status %in% c(401L, 403L))) return(TRUE)   # auth: every call fails
  if (isTRUE(status >= 500L)) return(TRUE)              # server down / erroring
  if (!is.null(resp)) return(FALSE)                     # got a response: per-call
  if (inherits(e$parent, "curl_error_operation_timedout") ||
      inherits(e, "curl_error_operation_timedout")) return(FALSE)
  # No response object. A malformed-JSON reply also has none -- that is a per-call
  # model hiccup, not the endpoint being down, so exclude it.
  if (.llm_json_retryable(e)) return(FALSE)
  # Otherwise treat it as systemic only if the message names a transport failure.
  transport <- paste(
    "could not resolve", "connection refused", "couldn't connect", "timed out",
    "timeout", "connection reset", "network is unreachable", "no route to host",
    "failed to connect", "empty reply from server", "handshake", "ssl",
    sep = "|")
  grepl(transport, conditionMessage(e), ignore.case = TRUE)
}

# Emit an explicit, immediate notice the FIRST time the LLM looks systemically
# unavailable in a session, then stay quiet -- the per-call warnings still record
# every failure for warnings(). Uses message() (prints to stderr immediately),
# not warning() (which R queues and shows only at the end, deduplicated and
# capped at 50 -- invisible mid-run, which is exactly the failure we are fixing).
.llm_systemic_notice <- local({
  done <- FALSE
  list(
    trip  = function(msg) { if (!done) { message(msg); done <<- TRUE }; invisible() },
    reset = function() done <<- FALSE
  )
})

# Make text safe to serialise into a JSON request body for any LLM provider.
# Two problems, both common in research data:
#   * invalid UTF-8 -- a mis-encoded byte (a Latin-1 apostrophe/deg/e a nominally-
#     UTF-8 file never validated) makes the JSON body unparseable. We reinterpret
#     invalid entries as Latin-1, a conversion that cannot fail (every byte is a
#     valid Latin-1 character), leaving valid text untouched.
#   * control characters -- raw NUL / C0 control bytes (except tab/newline) are
#     illegal in JSON strings; strip them.
# Applied to the vector of prompts before caching or sending, so no malformed
# text reaches the provider regardless of which upstream path built it.
.llm_sanitise_text <- function(x) {
  if (is.null(x) || !length(x)) return(x)
  x <- as.character(x)
  bad <- !is.na(x) & !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], from = "latin1", to = "UTF-8", sub = "")
  # Any residue still invalid (rare): drop the invalid bytes rather than fail.
  still <- !is.na(x) & !validUTF8(x)
  if (any(still)) x[still] <- iconv(x[still], from = "UTF-8", to = "UTF-8", sub = "")
  # Strip C0 control chars except tab (\t) and newline (\n). \x00 (NUL) cannot
  # appear in an R character string, so the range \x01-\x1f covers all that can.
  x <- gsub("[\\x01-\\x08\\x0B\\x0C\\x0E-\\x1F]", "", x, perl = TRUE)
  x
}

.llm_error_message <- function(e) {
  msg <- conditionMessage(e)
  resp <- e$resp %||% e$parent$resp
  if (is.null(resp)) return(msg)
  detail <- tryCatch({
    body <- httr2::resp_body_json(resp, check_type = FALSE)
    err <- body$error
    if (is.character(err)) err[1] else err$message %||% body$message
  }, error = function(e2) NULL)
  if (is.null(detail))
    detail <- tryCatch(httr2::resp_body_string(resp), error = function(e2) NULL)
  if (!is.character(detail) || length(detail) == 0 || !nzchar(detail[1]))
    return(msg)
  detail <- detail[1]
  if (nchar(detail) > 500) detail <- paste0(substr(detail, 1, 500), " [truncated]")
  paste0(msg, "\n  Provider says: ", detail)
}

# Read the provider's own chain-of-thought text for the most recent
# chat_structured()/chat() call on this ellmer Chat object, if any. The
# thinking content is NOT part of chat_structured()'s own return value (that
# is only the parsed/validated structured object) -- ellmer records it as a
# ContentThinking element within the Turn it appends to the chat's history,
# so it has to be read back from the chat object itself via last_turn().
# Returns NA_character_ (never errors) when: the chat has no last turn yet,
# the turn has no ContentThinking element (provider/model did not think, or
# does not support it), or ellmer's Content/ContentThinking classes are not
# present in the installed ellmer version (defensive -- an internal class
# structure, not part of ellmer's stable API).
.llm_extract_thinking <- function(chat) {
  turn <- tryCatch(chat$last_turn(), error = function(e) NULL)
  if (is.null(turn)) return(NA_character_)
  contents <- tryCatch(turn@contents, error = function(e) NULL)
  if (is.null(contents) || length(contents) == 0) return(NA_character_)
  is_thinking <- vapply(contents, function(c) inherits(c, "ellmer::ContentThinking"), logical(1))
  if (!any(is_thinking)) return(NA_character_)
  # Several thinking blocks in one turn (rare, but not disallowed by the
  # class) are joined -- keeping every block is more useful for inspection
  # than arbitrarily keeping only the first.
  texts <- vapply(contents[is_thinking], function(c) tryCatch(c@thinking, error = function(e) NA_character_),
                  character(1))
  texts <- texts[!is.na(texts) & nzchar(texts)]
  if (length(texts) == 0) return(NA_character_)
  paste(texts, collapse = "\n\n")
}

#' Convert structured LLM result to a data frame
#'
#' Handles single objects, wrapper objects with a single array field,
#' and data frames. Converts NULLs to NAs for data frame compatibility.
#'
#' @param result a list from `chat$chat_structured()`
#' @returns a data frame
#' @keywords internal
.unnest_result <- function(result) {
  if (is.data.frame(result)) return(result)

  # If result is a list with a single field containing an array of objects,
  # unnest the array into rows (e.g., { power_analyses: [{...}, {...}] })
  if (is.list(result) && length(result) == 1) {
    inner <- result[[1]]
    if (is.list(inner) && !is.data.frame(inner)) {
      if (length(inner) == 0) {
        return(data.frame())
      }
      if (all(vapply(inner, is.list, logical(1)))) {
        return(dplyr::bind_rows(lapply(inner, function(item) {
          item[vapply(item, is.null, logical(1))] <- NA
          as.data.frame(item)
        })))
      }
    }
  }

  # Single object -- convert NULLs to NAs and make one-row df
  if (is.list(result)) {
    result[vapply(result, is.null, logical(1))] <- NA
    # A field holding a list of values ({is_scale: true, remove: []}, or
    # remove: ["a", "b"]) is kept as a list column of the one row:
    # as.data.frame() stopped on an empty list ("differing number of rows:
    # 1, 0") and made one row per value of a longer one. Arrays of objects
    # (data frames) keep the path below.
    multi <- vapply(result, function(v) !is.data.frame(v) && (is.list(v) || length(v) != 1),
                    logical(1))
    if (any(multi) && !is.null(names(result)) &&
        !any(vapply(result, is.data.frame, logical(1)))) {
      out <- data.frame(row.names = 1L)
      for (nm in names(result)) {
        out[[nm]] <- if (multi[[nm]]) I(list(unlist(result[[nm]]))) else result[[nm]]
      }
      return(out)
    }
  }
  as.data.frame(result)
}

# Providers metacheck actually reviews and documents supporting, intersected
# below against whatever ellmer::models_* functions the installed ellmer
# version happens to export -- an ALLOWLIST, not "every models_* function
# ellmer exports minus the ones we've personally been burned by so far".
# That blocklist-style approach (excluding posit, see the 2026-09-09 fix
# below) broke again within the same ellmer version bump: ellmer 0.5.0 added
# models_update_prices() (a maintenance utility that refreshes cached
# pricing data and returns a plain logical, not a models data frame -- it
# still matches the "models_.+" pattern, so it was called and its boolean
# result crashed the dplyr::bind_rows() below with "Argument 2 must be a
# data frame or a named atomic vector") and made models_github() defunct
# (GitHub Models was retired 2026-07-30; calling it now just errors, safely
# caught below, but there is no reason to keep trying a permanently retired
# service). Confirmed live 2026-09-09 against a fresh install with ellmer
# 0.5.0: an allowlisted lookup, unlike the dynamic one, is unaffected by
# whatever ellmer adds or retires next -- a genuinely new PROVIDER ellmer
# adds in the future is simply not queried until someone deliberately
# reviews it and adds it here, rather than being auto-adopted the moment it
# starts existing.
.LLM_ALLOWED_PLATFORMS <- c(
  "anthropic", "aws_bedrock", "claude", "deepseek", "google_gemini",
  "google_vertex", "groq", "lmstudio", "mistral", "ollama", "openai",
  "portkey", "vllm"
)

#' List LLM Models
#'
#' List available LLM models for the specified platform.
#'
#' For platforms other than groq, returns the value from the corresponding ellmer::models_platform function.
#'
#' @param platform The platform. If NULL, checks all platforms for which you have a valid API_KEY.
#'
#' @returns a data frame of models and info
#' @export
#'
#' @examples
#' \dontrun{
#' llm_model_list()
#' }
llm_model_list <- function(platform = NULL) {
  # get all ellmer models_* functions, then keep only the ones on the
  # allowlist above (see its comment for why this is an allowlist, not a
  # blocklist over everything ellmer happens to export).
  ef <- getNamespaceExports("ellmer") |>
    grep("models_.+", x = _, value = TRUE)
  names(ef) <- gsub("models_", "", ef)
  ef <- ef[names(ef) %in% .LLM_ALLOWED_PLATFORMS]
  funcs <- lapply(ef, \(x) utils::getFromNamespace(x, "ellmer"))
  # ellmer doesn't have a groq or ollama model functions, so use ours
  funcs$groq <- .llm_model_list_groq
  #funcs$ollama <- .llm_model_list_ollama

  # if null, return all available platforms
  if (is.null(platform)) platform <- names(funcs)

  # error if any invalid platforms
  invalid <- setdiff(platform, names(funcs))
  if (length(invalid) > 0) {
    stop("Invalid platforms: ", paste(invalid, collapse = ", "))
  }

  # the connection is checked once, not once for each platform (without
  # internet each check is three tries); ollama is local and needs none
  is_online <- if (any(platform != "ollama")) online() else TRUE

  # get models and ignore errors, add platform name
  models <- lapply(platform, \(p) {
    if (p != "ollama" && !is_online) {
      return(NULL)
    }
    tryCatch({
        # skip if google api key isn't set, otherwise it requests login.
        # google_gemini takes GOOGLE_API_KEY or GEMINI_API_KEY (as ellmer
        # does), so a user with only GEMINI_API_KEY, whose default platform
        # is google_gemini (.onLoad()), sees its models (C-13)
      google_keys <- switch(p,
        google_gemini = c("GOOGLE_API_KEY", "GEMINI_API_KEY"),
        google_vertex = "GOOGLE_API_KEY"
      )
      if (!is.null(google_keys) && all(Sys.getenv(google_keys) == "")) {
        return(NULL)
      }

      model_func <- funcs[[p]]
      m <- model_func()
      # Defensive second layer, beyond the allowlist above: a provider
      # function that returns something other than a data frame (like
      # models_update_prices()'s plain logical, see the allowlist comment)
      # is treated the same as any other failure -- silently skipped --
      # rather than reaching m$platform <- p, coercing m into a list, and
      # crashing dplyr::bind_rows() below for every OTHER provider's
      # results too, not just this one's.
      if (!is.data.frame(m)) return(NULL)
      #cols <- c("platform", names(m))
      m$platform <- p

      m
    }, error = \(e) {})
  })

  # reorder columns
  all_models <- dplyr::bind_rows(models)
  if (nrow(all_models)) {
    start <- c("platform", "id")
    end <- setdiff(names(all_models), start)
    all_models <- all_models[, c(start, end)]
  }

  return(all_models)
}

#' Get Groq Models
#'
#' Returns a list of available models in groq, excluding whisper and vision models (for audio and images) See <https://console.groq.com/docs/models> for more information.
#'
#' @returns a table of model info
#'
#' @keywords internal
.llm_model_list_groq <- function() {
  API_KEY <- Sys.getenv("GROQ_API_KEY")
  url <- "https://api.groq.com/openai/v1/models"

  resp <- httr2::request(url) |>
    httr2::req_headers(Authorization = paste("Bearer", API_KEY)) |>
    httr2::req_perform()

  models <- do.call(
    dplyr::bind_rows,
    httr2::resp_body_json(resp)$data
  ) |>
    data.frame()

  models$created_at <- as.POSIXct(models$created) |>
    format("%Y-%m-%d") |>
    as.Date()
  rows <- models$active & !grepl("whisper|vision", models$id)
  cols <- names(models) |> setdiff(c("active", "created"))
  active <- models[rows, cols]

  return(active)
}

# One whole number, for the settings below
.llm_count <- function(n) {
  count <- if (is.numeric(n)) suppressWarnings(as.integer(n))
  if (length(count) != 1 || is.na(count))
    stop("n must be a number: one value, not missing or too large", call. = FALSE)
  count
}

#' Set the maximum number of calls to the LLM
#'
#' @param n The maximum number of calls that the llm() function can make
#'
#' @returns the maximum number of calls (integer); invisibly when setting it
#' @export
#'
#' @examples
#' llm_max_calls()
#' old <- llm_max_calls()
#' llm_max_calls(10)
#' llm_max_calls(old)
llm_max_calls <- function(n = NULL) {
  if (is.null(n)) {
    return(getOption("metacheck.llm_max_calls"))
  }
  n <- .llm_count(n)
  if (n < 1) {
    warning("n must be greater than 0; it was not changed from ", getOption("metacheck.llm_max_calls"))
  } else {
    options(metacheck.llm_max_calls = n)
  }

  invisible(getOption("metacheck.llm_max_calls"))
}

#' Set how many requests are sent to the LLM at once
#'
#' `llm()` sends one request for each text. By default it waits for each answer
#' before it sends the next request. With `llm_max_active(8)` it keeps about 8
#' requests running at the same time, which makes a call with many texts faster
#' when the server can answer several requests at once. The answers stand in the
#' same rows as with one request at a time.
#'
#' The first text is asked on its own, so that a wrong key or a server that is
#' down shows at once. A text that gets no answer with the others, or one that is
#' cut off or blocked, is asked again on its own. `llm()` always sends one request
#' at a time with `capture_reasoning = TRUE`, and when ellmer is older than
#' version 0.5.0 (except to Ollama for answers in plain text).
#'
#' The texts are sent in groups of 10 times `n`, and the progress bar moves when
#' a group is done. When a group gets no answer at all, the other texts are asked
#' one at a time. Interrupting the call (Ctrl-C) first ends only the running
#' group, whose other texts are then asked one at a time; interrupt it again to
#' stop the call.
#'
#' Ollama answers only as many requests at once as its setting
#' `OLLAMA_NUM_PARALLEL` allows, so set it to at least `n` on the server. With a
#' lower value the other requests wait on the server, and this time counts for
#' [llm_timeout()]: a request that waits too long is sent again, and the call can
#' take longer than with one request at a time. A cloud provider can refuse
#' requests above its rate limit; they are sent again later, and a lower `n` can
#' then be as fast.
#'
#' @param n how many requests to keep running at the same time, or `NULL` to
#'   read the current value without changing it
#'
#' @returns the current value (integer; 1 by default); invisibly when setting it
#' @export
#'
#' @examples
#' llm_max_active()
#' old <- llm_max_active()
#' llm_max_active(8)
#' llm_max_active(old)
llm_max_active <- function(n = NULL) {
  if (is.null(n)) {
    return(getOption("metacheck.llm_max_active", 1L))
  }
  n <- .llm_count(n)
  if (n < 1) {
    warning("n must be greater than 0; it was not changed from ", llm_max_active())
  } else {
    options(metacheck.llm_max_active = n)
  }

  invisible(llm_max_active())
}

#' Set the per-call timeout for LLM requests
#'
#' Every single request `llm()` makes (one item, or one batch, depending on
#' the caller) is bounded by this wall-clock limit. Without it, a stuck local
#' model (most often Ollama under load, or a batch too large for the model to
#' finish) blocks silently -- no log output, no progress, nothing -- for as
#' long as the underlying HTTP client is willing to wait, which can be hours.
#' A timeout turns that invisible stall into a fast, visible, per-row failure
#' (recorded the same way a provider error already is -- see `llm()`'s own
#' error handling), so a large batch run fails fast and retries instead of
#' hanging.
#'
#' @param seconds the timeout in seconds, or `NULL` to read the current value
#'   without changing it
#'
#' @return the current timeout in seconds (invisibly when setting)
#' @export
#'
#' @examples
#' old <- llm_timeout()
#' llm_timeout(120)
#' llm_timeout(old)
llm_timeout <- function(seconds = NULL) {
  if (is.null(seconds)) {
    return(getOption("metacheck.llm_timeout", 180))
  }
  if (!is.numeric(seconds) || length(seconds) != 1 || is.na(seconds) || seconds <= 0) {
    stop("seconds must be a single positive number", call. = FALSE)
  }
  options(metacheck.llm_timeout = seconds)
  invisible(getOption("metacheck.llm_timeout"))
}

#' Set the default max_tokens for LLM calls
#'
#' `llm()` needs SOME max_tokens value on every call (a provider truncates a
#' response with no clear error otherwise -- a codebook/data-check pass over
#' many columns at once is the case most likely to need more than the
#' built-in default). Rather than requiring every module call to repeat
#' `params = list(max_tokens = ...)` individually, set it once per session
#' here; `llm()` falls back to this whenever a caller's own `params` does not
#' already specify `max_tokens` (an explicit `params$max_tokens` on a single
#' call still wins, same precedence as every other `params` entry).
#'
#' @param n the default max_tokens value, or `NULL` to read the current value
#'   without changing it
#'
#' @return the current default max_tokens value (invisibly when setting)
#' @export
#'
#' @examples
#' old <- options(metacheck.llm_max_tokens = NULL)
#' llm_max_tokens(8192)
#' llm_max_tokens()
#' options(old)
llm_max_tokens <- function(n = NULL) {
  if (is.null(n)) {
    return(getOption("metacheck.llm_max_tokens"))
  }
  n <- .llm_count(n)
  if (n < 1) {
    warning("n must be greater than 0; it was not changed from ", getOption("metacheck.llm_max_tokens"))
  } else {
    options(metacheck.llm_max_tokens = n)
  }

  invisible(getOption("metacheck.llm_max_tokens"))
}

#' Set the default reasoning effort for LLM calls
#'
#' Every LLM call this package makes is a bounded, structured-extraction task
#' over text already given in the prompt (classify a file, extract a
#' variable's label, list the scales named in ~30 sentences, group files by
#' study) -- pattern-matching over given material, not multi-step reasoning
#' (no arithmetic, no multi-hop inference, no planning). A "thinking"/
#' "reasoning" model spending extra tokens re-deriving what the prompt already
#' states is close to pure overhead here: it inflates cost/latency and eats
#' into the same `max_tokens` budget as the visible answer, which is a
#' confirmed real cause of truncated structured responses on `gpt-oss` models
#' via Groq. Minimal reasoning effort is the right DEFAULT for what this
#' package does, not a tradeoff against quality.
#'
#' There is no single universal "reasoning" switch across providers -- this is
#' genuinely per model family, each verified rather than assumed:
#' \itemize{
#'   \item `openai/gpt-oss-*` (Groq or any OpenAI-compatible host): the
#'     `reasoning_effort` chat-completion parameter, accepting `"low"`,
#'     `"medium"`, or `"high"` -- `"low"` is the minimum; there is no full-off
#'     option for this family (verified against Groq's own docs).
#'   \item `qwen3*`-family models: also `reasoning_effort`, but accepting
#'     `"none"` or `"default"` -- `"none"` fully disables reasoning tokens,
#'     unlike gpt-oss.
#'   \item Mistral's reasoning-capable models (`mistral-small-latest`,
#'     `mistral-medium-3-5`): also `reasoning_effort`, but with only TWO
#'     values, `"high"` (full thinking chunk) or `"none"` (thinking chunk
#'     omitted) -- verified against Mistral's own docs, a third distinct shape
#'     from both gpt-oss and qwen3.
#'   \item Ollama-hosted reasoning models (DeepSeek-R1, Qwen3, ...): the
#'     native API's boolean `think` (`llm()` already sends this as a
#'     `/nothink` system-prompt prefix over Ollama's native `/api/chat`
#'     endpoint when `think = FALSE`, since Ollama's OpenAI-compatible `/v1/`
#'     endpoint ignores it) -- a genuinely different mechanism (a flag on the
#'     request, not a graded effort level), so `llm_reasoning()`'s `"low"`/
#'     `"none"` both map to `think = FALSE` for this family; there is no
#'     Ollama equivalent of `"medium"`/`"high"` to request.
#' }
#' A model family with none of the above (a plain non-reasoning model, or one
#' not yet covered here) is left untouched: `llm_reasoning()` never forces an
#' unsupported parameter onto a call, since providers vary in whether an
#' unrecognised parameter is silently ignored or rejected outright.
#'
#' @param effort one of `"low"`, `"medium"`, `"high"`, `"none"`, or `NULL` to
#'   read the current value without changing it. Default recommendation for
#'   this package's own calls is `"low"` (or `"none"` where the model family
#'   supports fully disabling reasoning).
#'
#' @return the current default reasoning effort (invisibly when setting)
#' @export
#'
#' @examples
#' old <- options(metacheck.llm_reasoning = NULL)
#' llm_reasoning("low")
#' llm_reasoning()
#' options(old)
llm_reasoning <- function(effort = NULL) {
  if (is.null(effort)) {
    return(getOption("metacheck.llm_reasoning"))
  }
  effort <- match.arg(effort, c("low", "medium", "high", "none"))
  options(metacheck.llm_reasoning = effort)
  invisible(getOption("metacheck.llm_reasoning"))
}

# Translate the session-wide llm_reasoning() setting into whatever parameter
# the ACTIVE model family actually understands, given a model name already
# known to be a real, dispatchable model string (e.g. "groq/openai/gpt-oss-
# 20b", "ollama/qwen3:latest").
#
# Returns a list(params_list, api_args): `reasoning_effort` is NOT put into
# `params_list` for a Groq/OpenAI-compatible host -- confirmed directly (a live
# call, not assumed) that ellmer's chat_params() method for
# ProviderOpenAICompatible (which Groq has no override of) only forwards a
# fixed allowlist (temperature/top_p/top_k/max_tokens/seed/...) through
# standardise_params(), silently DROPPING reasoning_effort with a
# "Ignoring unsupported parameters" warning -- ellmer has not wired this
# provider-specific field through to the request body yet. The escape hatch
# ellmer DOES provide is `api_args` (chat_groq()'s own parameter, reachable
# through ellmer::chat()'s `...`): whatever is in `api_args` is merged
# directly into the request body, bypassing that allowlist -- confirmed live,
# no warning, correct model behaviour. Ollama's `think` boolean is unaffected
# by any of this (it is not a chat_params()-standardised field at all -- see
# llm()'s existing native-Ollama-API path), so it still goes through
# `params_list` exactly as before.
#
# WITHOUT overwriting anything the caller already set explicitly
# (params$think, or a caller-supplied api_args), same override precedence
# max_tokens already uses. A model family this function does not recognise is
# returned unchanged -- never a guessed parameter name.
#
# A session that never calls llm_reasoning() at all defaults here to "low",
# not "do nothing": every call this package makes is a bounded, structured-
# extraction task (see llm_reasoning()'s own roxygen for the full case), so an
# UNSET session should get the minimal-reasoning behaviour that documentation
# already recommends, not whatever the provider's own server-side default
# happens to be. Confirmed as a real, live gap: gpt-oss-20b via Groq truncated
# structured JSON responses under max_tokens = 8192 because no reasoning_effort
# was ever sent at all, letting Groq apply its own (non-minimal) default --
# llm_reasoning() itself still returns the RAW, unset getOption() value (NULL)
# to any caller introspecting it, so this default lives only here, at the
# point of actual use, not as a silent mutation of the stored option.
.llm_apply_reasoning <- function(params_list, model, api_args = list()) {
  out <- list(params_list = params_list, api_args = api_args)
  effort <- getOption("metacheck.llm_reasoning") %||% "low"

  m <- tolower(model)
  is_gpt_oss <- grepl("gpt-oss", m, fixed = TRUE)
  is_qwen3   <- grepl("qwen3", m, fixed = TRUE)
  is_mistral <- grepl("^mistral", m)
  is_ollama  <- grepl("^ollama", m)

  if (is_mistral && is.null(api_args$reasoning_effort)) {
    # Mistral's reasoning-capable models (mistral-small-latest, mistral-
    # medium-3-5) accept reasoning_effort too, but with only TWO values --
    # "high" (full thinking chunk) or "none" (thinking chunk omitted) --
    # verified against Mistral's own docs, a genuinely different shape from
    # both gpt-oss's three levels and qwen3's "none"/"default". Same
    # api_args channel as Groq: ellmer's ProviderMistral chat_params()
    # allowlist also has no reasoning_effort entry, so it would be silently
    # dropped through `params` the same way -- confirmed live via chat_mistral(
    # api_args = list(reasoning_effort = "none")), no warning, correct
    # response. A plain (non-reasoning) Mistral model simply has nothing to
    # act on this field; sending it is a no-op there, not an error.
    out$api_args$reasoning_effort <- if (effort == "high") "high" else "none"
    return(out)
  }

  if (is_ollama && (is_qwen3 || grepl("deepseek-r1", m, fixed = TRUE))) {
    # Ollama's reasoning control is the boolean `think`, not a graded effort --
    # see the roxygen above. Both "low" and "none" mean "do not spend tokens
    # reasoning" here; "medium"/"high" have no Ollama equivalent to request,
    # so they are left as the model's own default (think left untouched)
    # rather than guessing a mapping the API does not have.
    if (effort %in% c("low", "none") && is.null(params_list$think))
      out$params_list$think <- FALSE
    # Structured calls use Ollama's OpenAI-compatible /v1 endpoint, which
    # ignores `think` but honours reasoning_effort = "none" (#494): measured on
    # qwen3.5:4b, 351 completion tokens with think = FALSE, 27 with "none".
    # The native /api/chat path used for free-text calls does not send api_args.
    if (effort %in% c("low", "none") && is.null(api_args$reasoning_effort))
      out$api_args$reasoning_effort <- "none"
    return(out)
  }
  if (is_qwen3 && is.null(api_args$reasoning_effort)) {
    # Qwen3 accepts "none"/"default" specifically (not low/medium/high); map
    # our 4-level setting onto its 2-level one, preferring the fullest
    # suppression available at or below the requested level.
    out$api_args$reasoning_effort <- if (effort %in% c("low", "none")) "none" else "default"
    return(out)
  }
  if (is_gpt_oss && is.null(api_args$reasoning_effort)) {
    # gpt-oss has no full-off option; "none" is downgraded to its floor, "low".
    out$api_args$reasoning_effort <- if (effort == "none") "low" else effort
    return(out)
  }
  out
}

#' Set the default LLM model
#'
#' Use `llm_model_list()` to get a list of available models
#'
#' @param model the name of the model
#'
#' @returns the name of the default model, or `NULL` when none is set;
#'   invisibly when setting it
#' @export
#'
#' @examples
#' llm_model()
llm_model <- function(model = NULL) {
  if (missing(model)) {
    return(getOption("metacheck.llm.model"))
  } else if (is.null(model)) {
    options(metacheck.llm.model = NULL)
    invisible(getOption("metacheck.llm.model"))
  } else if (is.character(model)) {
    options(metacheck.llm.model = model)
    invisible(getOption("metacheck.llm.model"))
  } else {
    stop("set llm_model with the name of a model, use `llm_model_list()` to get available models")
  }
}


#' Set or get metacheck LLM use
#'
#' Mainly for use in optional LLM workflows in modules
#'
#' This is the global setting. Every module copies it in its argument `llm`, unless that argument is given: `module_run(paper, "power", llm = TRUE)` lets one module use the model while the global setting is off.
#'
#' @param llm_use if logical, sets whether to use LLMs
#'
#' @returns the current option value (logical)
#' @export
#'
#' @examples
#' if (llm_use()) {
#'   print("We can use LLMs")
#' } else {
#'   print("We will not use LLMs")
#' }
llm_use <- function(llm_use = NULL) {
  if (is.null(llm_use)) {
    use <- getOption("metacheck.llm.use")
    if (!use) {
      return(FALSE)
    }

    return(TRUE)
  } else if (as.logical(llm_use) %in% c(TRUE, FALSE)) {
    options(metacheck.llm.use = as.logical(llm_use))
    invisible(getOption("metacheck.llm.use"))
  } else {
    stop("Set llm_use with TRUE or FALSE")
  }
}
