# Discovery is local to one generation. Only tools explicitly marked defer=TRUE
# enter the searchable set, after capability and child-session filtering.
catalog_tokens <- function(tools, prompt, model, text_fallback) {
  definitions <- if (text_fallback) {
    context_tokens(build_text_tool_system_prompt(tools))
  } else {
    request_schema_tokens(list(tools = tools), model)
  }
  ceiling(definitions + context_tokens(prompt))
}

catalog_choice_names <- function(choice) {
  if (is.character(choice)) return(choice)
  if (!is.list(choice)) return(character())
  fn <- choice[["function"]]
  unlist(c(choice$name, choice$toolName, choice$tool, if (is.list(fn)) fn$name else fn,
           choice$allowedFunctionNames, choice$allowed_function_names), use.names = FALSE)
}

catalog_terms <- function(query) {
  query <- tolower(query)
  pattern <- "[a-z0-9_-]+|\\p{Han}+|\\p{L}+"
  tokens <- unique(regmatches(query, gregexpr(pattern, query, perl = TRUE))[[1L]])
  # Contiguous CJK sentences have no spaces; emit 2-char bigrams for Han runs
  # so natural-language prompts match tool descriptions.
  han <- tokens[grepl("^\\p{Han}{3,}$", tokens, perl = TRUE)]
  if (length(han)) {
    bigrams <- unlist(lapply(han, function(s) {
      n <- nchar(s, type = "chars")
      starts <- seq_len(n - 1L)
      substring(s, starts, starts + 1L)
    }), use.names = FALSE)
    tokens <- unique(c(tokens, bigrams))
  }
  tokens
}

catalog_query <- function(prompt) {
  if (is.character(prompt)) return(paste(prompt, collapse = " "))
  for (m in rev(prompt)) {
    if (is.list(m) && identical(m$role, "user") && !is_tool_result_message(m)) {
      return(context_message_content_text(m$content))
    }
  }
  ""
}

rank_catalog_tools <- function(tools, query, limit) {
  if (!length(tools) || !nzchar(query)) return(integer())
  names <- tolower(vapply(tools, function(t) t$name, ""))
  exact <- which(names == tolower(query))
  if (length(exact)) return(exact)
  all_terms <- catalog_terms(query)
  terms <- all_terms[nchar(all_terms) >= 3L | grepl("[^ -~]", all_terms)]
  text <- tolower(paste(names, vapply(tools, function(t) t$description, "")))
  scores <- 100 * (names %in% all_terms)
  for (term in utils::head(terms, 64L)) scores <- scores + grepl(term, text, fixed = TRUE)
  hits <- which(scores > 0)
  utils::head(hits[order(-scores[hits], hits)], limit)
}

catalog_search_tool <- function(state, registry, limit) {
  force(registry)
  force(limit)
  tool("tool_search",
       paste("Search omitted tools and skills by name or keyword. Matched tools become",
             "callable on the next request. Read a skill with load_skill."),
       z_object(query = z_string("Name or keyword")),
       function(query) {
         query <- trimws(query)
         if (!nzchar(query)) return("Enter a name or keyword.")
         state$searches <- state$searches + 1L
         hits <- rank_catalog_tools(state$deferred, query, limit)
         matches <- state$deferred[hits]
         state$pending <- union(state$pending, hits)
         lines <- vapply(matches, function(t) {
           paste("Tool", t$name, trim_context_preview(t$description, 180L))
         }, "")
         if (!is.null(registry)) {
           skills <- registry$find_relevant_skills(query, limit = limit)
           if (nrow(skills)) {
             lines <- c(lines, paste("Skill", skills$name,
                                    vapply(skills$description, trim_context_preview, "", max_chars = 180L)))
           }
         }
         if (!length(lines)) return("No match. Try a different keyword.")
         paste(lines, collapse = "\n")
       }, meta = list(validate_arguments = TRUE, delegatable = FALSE))
}

prepare_tool_catalog <- function(tools, registry, model, session, prompt, params,
                                 sandbox, text_fallback) {
  full <- list(tools = tools, prompt = if (is.null(registry)) "" else registry$generate_prompt_section())
  # A standalone worker may use only its host-approved tools.
  if (inherits(session, "BoundedChatSession") && isTRUE(session$limits$strict_tools)) return(full)
  config <- getOption("aisdk.tool_discovery", FALSE)
  if (isTRUE(config)) config <- list()
  if (!is.list(config) || isTRUE(sandbox) || !length(tools)) return(full)
  names <- vapply(tools, function(t) t$name %||% "", "")
  # Ambiguous names or a user-supplied search tool retain existing dispatch.
  if (anyDuplicated(names) || "tool_search" %in% names || any(!nzchar(names))) return(full)
  core <- c(context_query_tool_names(), "load_skill", "list_skill_resources",
            "read_skill_resource", "execute_skill_script")
  eligible <- vapply(tools, function(t) {
    inherits(t, "Tool") && isTRUE(t$meta[["defer"]]) && !isTRUE(t$meta[["core"]])
  }, TRUE)
  if (!any(eligible) && !nzchar(full$prompt)) return(full)

  window <- runtime_window(model, session, params)
  max_tokens <- config$max_tokens %||% 4096
  limit <- config$limit %||% 3L
  if (!is.numeric(max_tokens) || length(max_tokens) != 1L || is.na(max_tokens) || max_tokens < 0 ||
      !is.numeric(limit) || length(limit) != 1L || !is.finite(limit) || limit < 1L) return(full)
  threshold <- min(max_tokens, window * 0.10)
  limit <- floor(limit)
  before <- catalog_tokens(tools, full$prompt, model, text_fallback)
  if (before <= threshold) return(full)

  query <- catalog_query(prompt)
  pinned <- c(core, catalog_choice_names(params$tool_choice))
  defer <- eligible & !names %in% pinned & !tolower(names) %in% catalog_terms(query)
  # Explicit names and forced tool choices are never displaced by a keyword.
  matches <- rank_catalog_tools(tools[defer], query, limit)
  defer[which(defer)[matches]] <- FALSE
  selected <- tools[!defer]
  summaries <- ""
  if (!is.null(registry)) {
    hits <- registry$find_relevant_skills(query, limit = limit)
    for (field in c("description", "aliases", "when_to_use", "paths")) {
      hits[[field]] <- vapply(hits[[field]], trim_context_preview, "", max_chars = 240L)
    }
    summaries <- render_skill_summaries(hits)
  }

  state <- new.env(parent = emptyenv())
  state$deferred <- tools[defer]
  state$pending <- integer()
  state$searches <- 0L
  selected <- c(selected, list(catalog_search_tool(state, registry, limit)))
  after <- catalog_tokens(selected, summaries, model, text_fallback)
  if (after >= before) return(full)
  state$before <- before
  state$after <- after
  list(tools = selected, prompt = summaries, state = state)
}

# A search and a speculative call in one response must not run the new tool.
# Apply the union of successful searches only after the current batch ends.
activate_catalog_tools <- function(state) {
  added <- state$deferred[state$pending]
  state$deferred <- state$deferred[-state$pending]
  state$pending <- integer()
  added
}
