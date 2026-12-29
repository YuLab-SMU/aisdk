test_that("classify_context_regime respects default thresholds", {
  expect_equal(aisdk:::classify_context_regime(0.10), "green")
  expect_equal(aisdk:::classify_context_regime(0.40), "yellow")
  expect_equal(aisdk:::classify_context_regime(0.70), "orange")
  expect_equal(aisdk:::classify_context_regime(0.90), "red")
  expect_equal(aisdk:::classify_context_regime(NA_real_), "unknown")
})

test_that("get_session_context_metrics estimates occupancy for known models", {
  session <- aisdk::create_chat_session(model = "openai:gpt-5-mini")
  session$append_message("user", "hello world")

  metrics <- aisdk:::get_session_context_metrics(session)

  expect_equal(metrics$provider, "openai")
  expect_equal(metrics$model_id, "gpt-5-mini")
  expect_equal(metrics$context_window, 400000L)
  expect_true(metrics$used_tokens > 0)
  expect_equal(metrics$regime, "green")
})

test_that("get_session_context_metrics uses DeepSeek V4 million-token metadata", {
  session <- aisdk::create_chat_session(model = "deepseek:deepseek-v4-flash")
  session$append_message("user", "hello world")

  metrics <- aisdk:::get_session_context_metrics(session)

  expect_equal(metrics$provider, "deepseek")
  expect_equal(metrics$model_id, "deepseek-v4-flash")
  expect_equal(metrics$context_window, 1000000L)
  expect_equal(metrics$max_output, 384000L)
  expect_false(metrics$estimated)
})

test_that("DeepSeek V4 fallback context is one million tokens", {
  expect_equal(aisdk:::infer_session_context_window("deepseek", "deepseek-v4"), 1000000L)
  expect_equal(aisdk:::infer_session_context_window("deepseek", "deepseek-v4-pro"), 1000000L)
  expect_equal(aisdk:::infer_session_context_window("deepseek", "deepseek-v4-flash"), 1000000L)
})

test_that("Gemini fallback context uses exact million-token metadata", {
  expect_equal(aisdk:::infer_session_context_window("gemini", "gemini-3-pro-preview"), 1048576L)
  expect_equal(aisdk:::infer_session_context_window("gemini", "gemini-2.5-flash"), 1048576L)
})

test_that("ChatSession context state helpers round-trip", {
  session <- aisdk::create_chat_session(model = MockModel$new())

  state <- session$get_context_state()
  expect_true(is.list(state))
  expect_equal(state$version, 1L)
  expect_equal(state$occupancy$status, "green")

  session$set_context_management_mode("basic")
  expect_equal(session$get_context_management_mode(), "basic")

  session$set_context_state(list(active_facts = list(list(text = "fact-a"))))
  expect_equal(session$get_context_state()$active_facts[[1]]$text, "fact-a")

  session$clear_context_state()
  expect_length(session$get_context_state()$active_facts, 0)
})

test_that("assemble_session_messages compacts older transcript in basic mode", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      context_window_override = 50L
    )
  )

  for (i in seq_len(10)) {
    session$append_message("user", paste(rep(sprintf("user-%02d", i), 5), collapse = " "))
    session$append_message("assistant", paste(rep(sprintf("assistant-%02d", i), 5), collapse = " "))
  }

  assembled <- aisdk:::assemble_session_messages(
    session = session,
    messages = session$get_history(),
    system = "Base system",
    persist = TRUE
  )

  expect_lt(length(assembled$messages), length(session$get_history()))
  expect_match(assembled$system, "\\[COMPACTED CONVERSATION CONTEXT\\]")
  expect_equal(assembled$metrics$regime, "red")

  state <- session$get_context_state()
  expect_true(nzchar(state$rolling_summary))
  expect_true(state$compacted_message_count > 0)
  expect_equal(state$occupancy$status, "red")
})

test_that("ChatSession send uses compacted prompt when context management is enabled", {
  mock_model <- MockModel$new()
  mock_model$add_response(text = "done")

  session <- aisdk::create_chat_session(
    model = mock_model,
    system_prompt = "Base system"
  )
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      context_window_override = 50L
    )
  )

  for (i in seq_len(10)) {
    session$append_message("user", paste(rep(sprintf("history-user-%02d", i), 4), collapse = " "))
    session$append_message("assistant", paste(rep(sprintf("history-assistant-%02d", i), 4), collapse = " "))
  }

  full_history_size <- length(session$get_history()) + 1L
  session$send("final request for compaction")

  expect_lt(length(mock_model$last_params$messages), full_history_size)
  expect_match(mock_model$last_params$messages[[1]]$content, "\\[COMPACTED CONVERSATION CONTEXT\\]")

  state <- session$get_context_state()
  expect_true(state$compacted_message_count > 0)
  expect_equal(state$occupancy$status, "red")
})

test_that("refresh_context_state builds live object cards and injects them into assembled prompt", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(mode = "basic"))
  env <- session$get_envir()
  env$demo_df <- data.frame(x = 1:3, y = c("a", "b", "c"))

  state <- session$refresh_context_state()
  expect_true("demo_df" %in% names(state$object_cards))
  expect_match(state$object_cards$demo_df$adapter, "generic")
  expect_match(state$object_cards$demo_df$inspection_hint$full_call, "inspect_r_object", fixed = TRUE)

  assembled <- session$assemble_messages()
  expect_match(assembled$system, "\\[STRUCTURED CONTEXT STATE\\]")
  expect_match(assembled$system, "demo_df", fixed = TRUE)
  expect_match(assembled$system, "Live object cards:", fixed = TRUE)
  expect_match(assembled$system, "deep inspect: inspect_r_object", fixed = TRUE)
})

test_that("adaptive prompt assembly includes compact context handle block", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(mode = "adaptive"))
  env <- session$get_envir()
  env$large_df <- data.frame(
    x = seq_len(100),
    y = rep(paste(rep("large-payload", 12), collapse = " "), 100),
    stringsAsFactors = FALSE
  )

  assembled <- session$assemble_messages()

  expect_match(assembled$system, "Available context handles:", fixed = TRUE)
  expect_match(assembled$system, "object:large_df", fixed = TRUE)
  expect_match(assembled$system, "Use context_search()", fixed = TRUE)
  expect_false(grepl(paste(rep("large-payload", 12), collapse = " "), assembled$system, fixed = TRUE))
})

test_that("adaptive ChatSession send auto-adds context query tools without duplicates", {
  mock_model <- MockModel$new()
  mock_model$add_response(text = "done")
  existing_tool <- create_context_query_tools()[[1]]
  session <- aisdk::create_chat_session(
    model = mock_model,
    tools = list(existing_tool)
  )
  session$set_context_management_config(create_context_management_config(mode = "adaptive"))

  session$send("hello")

  tool_names <- vapply(mock_model$last_params$tools, function(tool_obj) tool_obj$name, character(1))
  expect_true(all(c("context_search", "context_get", "object_peek", "sub_session_query") %in% tool_names))
  expect_equal(sum(tool_names == "context_search"), 1L)
})

test_that("assemble_session_messages can retrieve semantic object cards as ranked hits", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("semantic_objects"),
    retrieval_provider_order = c("semantic_objects")
  ))
  session$set_context_state(list(
    object_cards = list(
      sce = list(
        name = "sce",
        kind = "object",
        class = c("SingleCellExperiment"),
        adapter = "single-cell-experiment",
        summary = "Single-cell object with assays and reduced dimensions",
        workflow_hint = list(steps = c("inspect assays and cell metadata", "quality control", "cluster annotation")),
        accessors = c("assays()", "colData()", "reducedDims()"),
        inspection_hint = list(full_call = "inspect_r_object(name = \"sce\", detail = \"full\")")
      )
    )
  ))
  session$append_message("user", "inspect assays and reduced dimensions")

  assembled <- session$assemble_messages()

  expect_match(assembled$system, "Ranked retrieval hits:", fixed = TRUE)
  expect_match(assembled$system, "semantic_objects", fixed = TRUE)
  expect_match(assembled$system, "sce", fixed = TRUE)
  expect_match(assembled$system, "workflow:", fixed = TRUE)
  expect_match(assembled$system, "accessors:", fixed = TRUE)
})

test_that("refresh_context_state records tool digests and artifact cards from generation results", {
  mock_model <- MockModel$new()
  mock_model$add_response(
    tool_calls = list(list(
      id = "call_1",
      name = "emit_artifact",
      arguments = list()
    ))
  )
  mock_model$add_response(text = "artifact ready")

  emit_tool <- tool(
    name = "emit_artifact",
    description = "Emit a synthetic artifact",
    parameters = z_empty_object(),
    execute = function() {
      out <- "Created artifact summary"
      attr(out, "aisdk_artifacts") <- list(list(path = normalizePath(tempfile(fileext = ".txt"), winslash = "/", mustWork = FALSE)))
      out
    }
  )

  session <- aisdk::create_chat_session(
    model = mock_model,
    tools = list(emit_tool),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(mode = "basic"))

  session$send("make artifact")
  state <- session$get_context_state()

  expect_true(length(state$tool_digest) >= 1)
  expect_equal(state$tool_digest[[1]]$tool, "emit_artifact")
  expect_true(length(state$artifact_cards) >= 1)

  assembled <- session$assemble_messages()
  expect_match(assembled$system, "Recent tool digests:", fixed = TRUE)
  expect_match(assembled$system, "emit_artifact", fixed = TRUE)
  expect_match(assembled$system, "Recent artifacts:", fixed = TRUE)
})

test_that("inspect_r_object tool results enrich object cards with last inspection preview", {
  mock_model <- MockModel$new()
  mock_model$add_response(
    tool_calls = list(list(
      id = "call_1",
      name = "inspect_r_object",
      arguments = list(name = "demo_df", detail = "full")
    ))
  )
  mock_model$add_response(text = "done")

  session <- aisdk::create_chat_session(
    model = mock_model,
    tools = create_r_context_tools(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(mode = "basic"))
  env <- session$get_envir()
  env$demo_df <- data.frame(x = 1:3, y = c("a", "b", "c"))

  session$send("inspect demo_df deeply")
  state <- session$get_context_state()

  expect_true("demo_df" %in% names(state$object_cards))
  expect_equal(state$object_cards$demo_df$last_inspection$tool, "inspect_r_object")
  expect_equal(state$object_cards$demo_df$last_inspection$detail, "full")
  expect_true(nzchar(state$object_cards$demo_df$last_inspection$preview))

  assembled <- session$assemble_messages()
  expect_match(assembled$system, "last inspection:", fixed = TRUE)
  expect_match(assembled$system, "semantic_objects", fixed = TRUE)
})

test_that("SharedSession context assembly includes carryover state and append-only events", {
  session <- SharedSession$new(model = MockModel$new(), sandbox_mode = "permissive", trace_enabled = TRUE)
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      context_window_override = 80L
    )
  )

  session$push_context("Planner", "Coordinate the subtask", NULL)
  session$push_context("Worker", "Inspect project files", "Planner")
  state <- session$refresh_context_state()

  expect_equal(state$carryover$current_agent, "Worker")
  expect_equal(state$carryover$depth, 2)
  expect_true(length(state$event_log) >= 2)

  assembled <- session$assemble_messages()
  expect_match(assembled$system, "Carryover state:", fixed = TRUE)
  expect_match(assembled$system, "current_agent: Worker", fixed = TRUE)
  expect_match(assembled$system, "Recent context events:", fixed = TRUE)
  expect_match(assembled$system, "task_state", fixed = TRUE)
})

test_that("refresh_context_state synthesizes active facts, decisions, and open loops", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(mode = "basic"))
  env <- session$get_envir()
  env$demo_df <- data.frame(x = 1:3)

  session$append_message("user", "We must avoid rewriting the whole workflow.")
  session$append_message("assistant", "We will use the lightweight path first.")
  session$append_message("assistant", "Next step is wiring retrieval later.")

  state <- session$refresh_context_state()

  expect_true(length(state$active_facts) >= 1)
  expect_true(length(state$decisions) >= 1)
  expect_true(length(state$open_loops) >= 1)

  assembled <- session$assemble_messages()
  expect_match(assembled$system, "Active facts:", fixed = TRUE)
  expect_match(assembled$system, "Decisions:", fixed = TRUE)
  expect_match(assembled$system, "Open loops:", fixed = TRUE)
})

test_that("assemble_session_messages can inject project memory recalls when available", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")

  project_root <- tempfile("project-memory-root-")
  dir.create(project_root, recursive = TRUE)
  on.exit(unlink(project_root, recursive = TRUE), add = TRUE)

  memory <- project_memory(project_root = project_root)
  memory$store_snippet(
    code = "summarize_results(df)",
    description = "Summarize results table",
    tags = c("summarize", "results"),
    context = "Use this when summarizing results"
  )

  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      project_memory_root = project_root
    )
  )
  session$append_message("user", "Can you summarize the results?")

  state <- session$refresh_context_state()
  assembled <- session$assemble_messages()

  snippets <- state$retrieval_cache$snippets
  if (is.null(snippets)) {
    snippets <- list()
  }
  expect_true(length(snippets) >= 1)
  expect_match(assembled$system, "Ranked retrieval hits:", fixed = TRUE)
  expect_match(assembled$system, "project_memory_snippets", fixed = TRUE)
  expect_match(assembled$system, "Summarize results table", fixed = TRUE)
})

test_that("refresh_context_state can merge optional LLM synthesis into working memory", {
  mock_model <- MockModel$new()
  mock_model$add_response(text = '{"active_facts":["LLM fact about the task"],"decisions":["LLM decision to keep it small"],"open_loops":["LLM follow-up item"]}')

  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      llm_synthesis = TRUE,
      synthesis_model = mock_model
    )
  )
  session$append_message("user", "We should keep the summary tight.")

  state <- session$refresh_context_state()

  expect_true(any(vapply(state$active_facts, function(item) identical(item$source, "llm_synthesis"), logical(1))))
  expect_true(any(vapply(state$decisions, function(item) identical(item$source, "llm_synthesis"), logical(1))))
  expect_true(any(vapply(state$open_loops, function(item) identical(item$source, "llm_synthesis"), logical(1))))

  assembled <- session$assemble_messages()
  expect_match(assembled$system, "working_memory_llm_enriched", fixed = TRUE)
})

test_that("LLM synthesis policy min_regime can suppress synthesis at low occupancy", {
  mock_model <- MockModel$new()
  mock_model$add_response(text = '{"active_facts":["SHOULD NOT APPEAR"],"decisions":[],"open_loops":[]}')

  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      llm_synthesis = TRUE,
      synthesis_model = mock_model,
      llm_synthesis_policy = list(min_regime = "red")
    )
  )
  session$append_message("user", "We should keep the summary tight.")

  state <- session$refresh_context_state()

  expect_false(any(vapply(state$active_facts, function(item) identical(item$text, "SHOULD NOT APPEAR"), logical(1))))
  expect_false(any(vapply(state$event_log, function(event) identical(event$type, "working_memory_llm_enriched"), logical(1))))
})

test_that("LLM synthesis policy controls recent_messages and max_items", {
  capture_env <- new.env(parent = emptyenv())
  capturing_model <- structure(
    list(
      provider = "mock",
      model_id = "context-synth-capture",
      do_generate = function(params) {
        capture_env$last_prompt <- paste(vapply(params$messages, function(m) m$content, character(1)), collapse = "\n---\n")
        list(
          text = '{"active_facts":["fact 1","fact 2","fact 3"],"decisions":["decision 1","decision 2"],"open_loops":["loop 1","loop 2"]}',
          tool_calls = NULL,
          finish_reason = "stop",
          usage = list(total_tokens = 1)
        )
      },
      get_history_format = function() "openai"
    ),
    class = "LanguageModelV1"
  )

  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      llm_synthesis = TRUE,
      synthesis_model = capturing_model,
      llm_synthesis_policy = list(recent_messages = 2L, max_items = 1L)
    )
  )
  session$append_message("user", "first message")
  session$append_message("assistant", "second message")
  session$append_message("user", "third message")
  session$append_message("assistant", "fourth message")

  state <- session$refresh_context_state()

  expect_equal(sum(vapply(state$active_facts, function(item) identical(item$source, "llm_synthesis"), logical(1))), 1)
  expect_equal(sum(vapply(state$decisions, function(item) identical(item$source, "llm_synthesis"), logical(1))), 1)
  expect_equal(sum(vapply(state$open_loops, function(item) identical(item$source, "llm_synthesis"), logical(1))), 1)
  expect_false(grepl("first message", capture_env$last_prompt, fixed = TRUE))
  expect_false(grepl("second message", capture_env$last_prompt, fixed = TRUE))
  expect_true(grepl("third message", capture_env$last_prompt, fixed = TRUE))
  expect_true(grepl("fourth message", capture_env$last_prompt, fixed = TRUE))
})

test_that("assemble_session_messages can inject known similar fixes from project memory", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")

  project_root <- tempfile("project-memory-fix-root-")
  dir.create(project_root, recursive = TRUE)
  on.exit(unlink(project_root, recursive = TRUE), add = TRUE)

  memory <- project_memory(project_root = project_root)
  memory$store_fix(
    original_code = "bad code",
    error = "Error executing tool 'execute_r_code': object 'missing_df' not found",
    fixed_code = "good code",
    fix_description = "Load or create the missing data frame before executing."
  )

  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      project_memory_root = project_root
    )
  )
  session$set_context_state(list(
    open_loops = list(list(
      text = "Resolve tool error in `execute_r_code`: Error executing tool 'execute_r_code': object 'missing_df' not found",
      source = "tool_error"
    ))
  ))

  assembled <- session$assemble_messages()

  expect_match(assembled$system, "Ranked retrieval hits:", fixed = TRUE)
  expect_match(assembled$system, "project_memory_fixes", fixed = TRUE)
  expect_match(assembled$system, "Load or create the missing data frame before executing.", fixed = TRUE)
})

test_that("assemble_session_messages can retrieve matching session memory entries", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("session_memory"),
    retrieval_provider_order = c("session_memory")
  ))
  session$set_memory("analysis_plan", list(step = "Inspect assay counts and summarize cells"))
  session$append_message("user", "Can you inspect the assay counts?")

  assembled <- session$assemble_messages()

  expect_match(assembled$system, "Ranked retrieval hits:", fixed = TRUE)
  expect_match(assembled$system, "session_memory", fixed = TRUE)
  expect_match(assembled$system, "analysis_plan", fixed = TRUE)
})

test_that("assemble_session_messages can retrieve matching document context", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("documents"),
    retrieval_provider_order = c("documents")
  ))
  session$set_metadata("channel_documents", list(list(
    file_name = "protocol.pdf",
    summary = "Protocol summary about assay counts and cell QC",
    chunks = list("Assay counts should be inspected before clustering.")
  )))
  session$append_message("user", "Please inspect assay counts before clustering")

  assembled <- session$assemble_messages()

  expect_match(assembled$system, "Ranked retrieval hits:", fixed = TRUE)
  expect_match(assembled$system, "documents", fixed = TRUE)
  expect_match(assembled$system, "protocol.pdf", fixed = TRUE)
})

test_that("assemble_session_messages can retrieve matching compacted transcript segments", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("transcript_segments"),
    retrieval_provider_order = c("transcript_segments")
  ))
  session$set_context_state(list(
    transcript_segments = list(list(
      summary = "Earlier we agreed to inspect assay counts before normalization."
    ))
  ))
  session$append_message("user", "Can you inspect assay counts now?")

  assembled <- session$assemble_messages()

  expect_match(assembled$system, "Ranked retrieval hits:", fixed = TRUE)
  expect_match(assembled$system, "transcript_segments", fixed = TRUE)
  expect_match(assembled$system, "inspect assay counts before normalization", fixed = TRUE)
})

test_that("retrieval scoring can outrank provider order", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("documents", "session_memory"),
    retrieval_provider_order = c("documents", "session_memory")
    ,
    retrieval_scoring_policy = list(
      provider_weights = list(documents = 0.5, session_memory = 2.5),
      max_total_results = 4L
    )
  ))
  session$set_memory("analysis_plan", "Inspect assay counts before plotting")
  session$set_metadata("channel_documents", list(list(
    file_name = "protocol.pdf",
    summary = "Protocol summary about assay counts and QC",
    chunks = list("Inspect assay counts before any downstream plotting.")
  )))
  session$append_message("user", "Inspect assay counts before plotting")

  assembled <- session$assemble_messages()
  ranked_lines <- strsplit(assembled$system, "\n", fixed = TRUE)[[1]]
  ranked_lines <- ranked_lines[grepl("^\\- \\[", ranked_lines)]

  expect_true(length(ranked_lines) >= 2)
  expect_match(ranked_lines[[1]], "session_memory", fixed = TRUE)
  expect_match(ranked_lines[[2]], "documents", fixed = TRUE)
})

test_that("retrieval scoring can use richer semantic features beyond provider weights", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("documents", "session_memory"),
    retrieval_provider_order = c("session_memory", "documents"),
    retrieval_scoring_policy = list(
      provider_weights = list(documents = 1, session_memory = 1),
      title_match_weight = 0.8,
      summary_match_weight = 0.8,
      preview_match_weight = 0.1,
      bigram_match_weight = 0.4,
      coverage_weight = 0.4,
      max_total_results = 4L
    )
  ))
  session$set_memory("analysis_plan", "Inspect counts plotting note")
  session$set_metadata("channel_documents", list(list(
    file_name = "assay-counts-protocol.pdf",
    summary = "Detailed assay counts inspection protocol for downstream plotting",
    chunks = list("Inspect assay counts before plotting and normalization.")
  )))
  session$append_message("user", "Inspect assay counts before plotting")

  assembled <- session$assemble_messages()
  ranked_lines <- strsplit(assembled$system, "\n", fixed = TRUE)[[1]]
  ranked_lines <- ranked_lines[grepl("^\\- \\[", ranked_lines)]

  expect_true(length(ranked_lines) >= 2)
  expect_match(ranked_lines[[1]], "documents", fixed = TRUE)
})

test_that("task-aware semantic object features can outrank generic memory hits", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("semantic_objects", "session_memory"),
    retrieval_provider_order = c("session_memory", "semantic_objects"),
    retrieval_scoring_policy = list(
      provider_weights = list(session_memory = 1, semantic_objects = 1),
      workflow_hint_weight = 0.9,
      accessor_match_weight = 0.7,
      semantic_object_bonus = 0.3,
      max_total_results = 4L
    )
  ))
  session$set_memory("analysis_plan", "Inspect assays note")
  session$set_context_state(list(
    object_cards = list(
      sce = list(
        name = "sce",
        kind = "object",
        class = c("SingleCellExperiment"),
        adapter = "single-cell-experiment",
        summary = "Single-cell object with assays and reduced dimensions",
        workflow_hint = list(steps = c("inspect assays and cell metadata", "quality control", "cluster annotation")),
        accessors = c("assays()", "colData()", "reducedDims()"),
        inspection_hint = list(full_call = "inspect_r_object(name = \"sce\", detail = \"full\")")
      )
    )
  ))
  session$append_message("user", "inspect assays and reduced dimensions")

  assembled <- session$assemble_messages()
  ranked_lines <- strsplit(assembled$system, "\n", fixed = TRUE)[[1]]
  ranked_lines <- ranked_lines[grepl("^\\- \\[", ranked_lines)]

  expect_true(length(ranked_lines) >= 2)
  expect_match(ranked_lines[[1]], "semantic_objects", fixed = TRUE)
})

test_that("task_state retrieval can surface next-step and runtime state signals", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("task_state"),
    retrieval_provider_order = c("task_state")
  ))
  session$set_context_state(list(
    active_facts = list(list(text = "Current model is configured and ready.", source = "carryover")),
    decisions = list(list(text = "We decided to use the lightweight path first.", source = "message:assistant")),
    open_loops = list(list(text = "Next step is to inspect the assay counts.", source = "message:assistant")),
    tool_digest = list(list(tool = "execute_r_code", status = "error", summary = "object not found", timestamp = as.character(Sys.time()))),
    carryover = list(current_agent = "Planner", global_task = "Coordinate the subtask", stack = list(list(agent = "Planner", task = "Coordinate the subtask")))
  ))
  session$append_message("user", "what's next and what failed")

  assembled <- session$assemble_messages()
  ranked_lines <- strsplit(assembled$system, "\n", fixed = TRUE)[[1]]
  ranked_lines <- ranked_lines[grepl("^\\- \\[", ranked_lines)]

  expect_true(length(ranked_lines) >= 1)
  expect_match(ranked_lines[[1]], "task_state", fixed = TRUE)
  expect_match(assembled$system, "Open loop", fixed = TRUE)
})

test_that("learned retrieval reranking can reorder top hits after deterministic scoring", {
  reranker_env <- new.env(parent = emptyenv())
  reranker_model <- structure(
    list(
      provider = "mock",
      model_id = "retrieval-reranker",
      do_generate = function(params) {
        reranker_env$prompt <- paste(vapply(params$messages, function(m) m$content, character(1)), collapse = "\n---\n")
        list(
          text = '{"ordered_ids":["documents-02","session_memory-01"]}',
          tool_calls = NULL,
          finish_reason = "stop",
          usage = list(total_tokens = 1)
        )
      },
      get_history_format = function() "openai"
    ),
    class = "LanguageModelV1"
  )

  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("documents", "session_memory"),
    retrieval_provider_order = c("documents", "session_memory"),
    retrieval_scoring_policy = list(
      provider_weights = list(documents = 0.5, session_memory = 2.5),
      max_total_results = 4L
    ),
    retrieval_reranking = TRUE,
    retrieval_reranking_model = reranker_model,
    retrieval_reranking_policy = list(top_n = 2L)
  ))
  session$set_memory("analysis_plan", "Inspect assay counts before plotting")
  session$set_metadata("channel_documents", list(list(
    file_name = "protocol.pdf",
    summary = "Protocol summary about assay counts and QC",
    chunks = list("Inspect assay counts before any downstream plotting.")
  )))
  session$append_message("user", "Inspect assay counts before plotting")

  assembled <- session$assemble_messages()
  ranked_lines <- strsplit(assembled$system, "\n", fixed = TRUE)[[1]]
  ranked_lines <- ranked_lines[grepl("^\\- \\[", ranked_lines)]

  expect_true(length(ranked_lines) >= 2)
  expect_match(ranked_lines[[1]], "documents", fixed = TRUE)
  expect_match(ranked_lines[[2]], "session_memory", fixed = TRUE)
  expect_match(assembled$system, "retrieval_reranked", fixed = TRUE)
  expect_true(grepl("documents-02", reranker_env$prompt, fixed = TRUE))
})

test_that("retrieval matching threshold can filter weak transcript matches", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("transcript_segments"),
    retrieval_provider_order = c("transcript_segments"),
    retrieval_min_hits = list(transcript_segments = 2L)
  ))
  session$set_context_state(list(
    transcript_segments = list(list(
      summary = "Earlier we only discussed normalization."
    ))
  ))
  session$append_message("user", "Inspect assay counts now")

  assembled <- session$assemble_messages()
  expect_false(grepl("transcript_segments", assembled$system, fixed = TRUE))
})

test_that("retrieval scoring policy max_total_results truncates ranked hits", {
  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(create_context_management_config(
    mode = "basic",
    retrieval_providers = c("session_memory", "documents", "transcript_segments"),
    retrieval_scoring_policy = list(max_total_results = 2L)
  ))
  session$set_memory("analysis_plan", "Inspect assay counts before plotting")
  session$set_memory("analysis_notes", "Inspect assay counts before plotting and summarize")
  session$set_metadata("channel_documents", list(list(
    file_name = "protocol.pdf",
    summary = "Protocol summary about assay counts and QC",
    chunks = list("Inspect assay counts before any downstream plotting.")
  )))
  session$set_context_state(list(
    transcript_segments = list(list(
      summary = "Earlier we agreed to inspect assay counts before normalization."
    ))
  ))
  session$append_message("user", "Inspect assay counts before plotting")

  assembled <- session$assemble_messages()
  ranked_lines <- strsplit(assembled$system, "\n", fixed = TRUE)[[1]]
  ranked_lines <- ranked_lines[grepl("^\\- \\[", ranked_lines)]

  expect_equal(length(ranked_lines), 2)
})

test_that("refresh_context_state can write recovered tool fixes back into project memory", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")

  project_root <- tempfile("project-memory-writeback-root-")
  dir.create(project_root, recursive = TRUE)
  on.exit(unlink(project_root, recursive = TRUE), add = TRUE)

  session <- aisdk::create_chat_session(
    model = MockModel$new(),
    system_prompt = "Base system"
  )
  session$set_context_management_config(
    create_context_management_config(
      mode = "basic",
      project_memory_root = project_root
    )
  )

  generation_result <- list(
    all_tool_calls = list(
      list(id = "1", name = "execute_r_code", arguments = list(code = "bad_code()")),
      list(id = "2", name = "execute_r_code", arguments = list(code = "good_code()"))
    ),
    all_tool_results = list(
      list(id = "1", name = "execute_r_code", result = "Error: object 'x' not found", raw_result = "Error: object 'x' not found", is_error = TRUE),
      list(id = "2", name = "execute_r_code", result = "Result: ok", raw_result = "Result: ok", is_error = FALSE)
    )
  )

  state <- session$refresh_context_state(generation_result = generation_result)
  memory <- project_memory(project_root = project_root)
  retrieved <- memory$find_similar_fix("Error: object 'y' not found")

  expect_true(length(state$event_log) > 0)
  expect_true(any(vapply(state$event_log, function(event) identical(event$type, "project_memory_fix_stored"), logical(1))))
  expect_false(is.null(retrieved))
  expect_equal(retrieved$fixed_code, "good_code()")
})

# --- U4: tool-pair-safe compaction trim boundary ------------------------------

test_that("is_tool_result_message recognizes both provider shapes", {
  expect_true(aisdk:::is_tool_result_message(list(role = "tool", content = "r")))
  expect_true(aisdk:::is_tool_result_message(list(
    role = "user",
    content = list(list(type = "tool_result", tool_use_id = "x", content = "r"))
  )))
  expect_false(aisdk:::is_tool_result_message(list(role = "user", content = "hi")))
  expect_false(aisdk:::is_tool_result_message(list(role = "assistant", content = "a")))
})

test_that("adjust_compacted_count_for_tool_pairs never orphans a tool result", {
  msgs <- list(
    list(role = "user", content = "q"),
    list(role = "assistant", content = "a"),
    list(role = "assistant", content = "", tool_calls = list(list(id = "c1", name = "t"))),
    list(role = "tool", content = "tool result"),
    list(role = "assistant", content = "done")
  )
  # A naive cut at 3 would keep [tool_result, assistant] with no tool_use.
  expect_equal(aisdk:::adjust_compacted_count_for_tool_pairs(msgs, 3), 2)
  # A safe cut is left alone.
  expect_equal(aisdk:::adjust_compacted_count_for_tool_pairs(msgs, 2), 2)
  # Anthropic-shaped tool result is handled the same way.
  msgs2 <- list(
    list(role = "user", content = "q"),
    list(role = "assistant", content = list(list(type = "tool_use", id = "c1"))),
    list(role = "user", content = list(list(type = "tool_result", tool_use_id = "c1"))),
    list(role = "assistant", content = "done")
  )
  expect_equal(aisdk:::adjust_compacted_count_for_tool_pairs(msgs2, 2), 1)
})

# --- Z3: opt-in LLM recall-first compaction summary --------------------------

test_that("summarize_message_span uses deterministic truncation by default", {
  msgs <- lapply(1:12, function(i) {
    list(role = if (i %% 2) "user" else "assistant", content = paste("message", i))
  })
  out <- aisdk:::summarize_message_span(msgs)
  expect_match(out, "earlier message")  # deterministic path marker
})

test_that("summarize_message_span uses the configured compaction model when set", {
  source(test_path("helper-mock.R"))
  msgs <- lapply(1:12, function(i) list(role = "user", content = paste("m", i)))
  withr::local_options(aisdk.compaction_model = MockModel$new(list(
    list(text = "SUMMARY: chose Postgres; migration bug still open.", finish_reason = "stop")
  )))
  out <- aisdk:::summarize_message_span(msgs)
  expect_match(out, "SUMMARY: chose Postgres")
  expect_match(out, "Compacted 12 earlier message")
})

test_that("summarize_message_span falls back to deterministic when the LLM errors", {
  source(test_path("helper-mock.R"))
  msgs <- lapply(1:12, function(i) list(role = "user", content = paste("m", i)))
  withr::local_options(aisdk.compaction_model = MockModel$new(list(function(p) stop("model down"))))
  out <- aisdk:::summarize_message_span(msgs)
  expect_match(out, "earlier message") # deterministic fallback
})

# --- Layer 1: assemble_session_messages surfaces the stable system prefix ----

test_that("assemble_session_messages returns the base system prompt as the cache prefix", {
  source(test_path("helper-mock.R"))
  session <- create_chat_session(model = MockModel$new())
  session$set_context_management_mode("adaptive")
  for (i in 1:3) session$append_message("user", paste("message number", i))

  sys <- "YOU ARE A HELPFUL ASSISTANT. THIS IS THE STABLE BASE SYSTEM PROMPT."
  res <- aisdk:::assemble_session_messages(session, messages = session$get_history(),
                                           system = sys, persist = FALSE)

  # The stable prefix is exactly the base system prompt, and the assembled system
  # always begins with it (so a provider can split on it safely).
  expect_equal(res$system_cache_prefix, sys)
  expect_true(startsWith(res$system, res$system_cache_prefix))

  # No base prompt -> nothing to cache.
  res2 <- aisdk:::assemble_session_messages(session, messages = session$get_history(),
                                            system = NULL, persist = FALSE)
  expect_null(res2$system_cache_prefix)
})

# --- M1-M4: Systematic Large-Context Auto-Compaction Tests -------------------

test_that("M1: ChatSession$send runs LLM compaction at most once per turn, uses hysteresis & O(delta) folding, and accounts compaction cost", {
  source(test_path("helper-mock.R"))
  withr::local_options(aisdk.compaction_stride = 4L, aisdk.model_pricing = list(
    "mock-model" = list(input = 1.0, output = 2.0)
  ))

  comp_prompts <- character()
  comp_model <- R6::R6Class("CompactionSpyModel", inherit = MockModel, public = list(
    do_generate = function(params) {
      user_msg <- tail(params$messages, 1L)[[1L]]$content
      comp_prompts <<- c(comp_prompts, user_msg)
      GenerateResult$new(
        text = sprintf("<analysis>draft</analysis>\n<summary>Fold #%d: KEEP PROJECT-ALPHA-1.</summary>", length(comp_prompts)),
        finish_reason = "stop",
        usage = list(prompt_tokens = 200, completion_tokens = 50, total_tokens = 250)
      )
    }
  ))$new()
  withr::local_options(aisdk.compaction_model = comp_model)

  main_model <- R6::R6Class("MainSpyModel", inherit = MockModel, public = list(
    do_generate = function(params) {
      GenerateResult$new(
        text = "ok",
        finish_reason = "stop",
        usage = list(prompt_tokens = 150, completion_tokens = 20, total_tokens = 170)
      )
    }
  ))$new()

  s <- create_chat_session(model = main_model, system_prompt = "Base")
  s$set_model_options(context_window = 2400L, max_output_tokens = 256L)
  s$set_context_management_config(create_context_management_config(
    mode = "basic",
    context_window_override = 2400L
  ))
  # Pre-populate 14 turns (28 messages, ~2500+ tokens) so Turn 1 triggers initial compaction
  for (i in seq_len(14L)) {
    s$append_message("user", sprintf("Turn %02d note: %s", i, strrep("alpha ", 55L)))
    s$append_message("assistant", sprintf("Reply %02d: %s", i, strrep("beta ", 55L)))
  }

  # Turn 1: initial LLM compaction runs ONCE before send, NOT again in refresh_context_state()
  r1 <- s$send("continue step A")
  expect_equal(length(comp_prompts), 1L)
  # <analysis> scratchpad is stripped before saving rolling_summary
  expect_false(grepl("<analysis>", s$get_context_state()$rolling_summary, fixed = TRUE))
  expect_match(s$get_context_state()$rolling_summary, "Fold #1: KEEP PROJECT-ALPHA-1.", fixed = TRUE)
  # Compaction call is recorded in usage_records with purpose == "compaction" and priced
  purposes <- vapply(r1$usage_records, function(x) x$purpose %||% "", character(1))
  expect_true("compaction" %in% purposes)
  expect_equal(r1$usage_coverage$model_calls, 2L)
  expect_equal(r1$usage$total_tokens, 250 + 170)

  # Turn 2 (small follow-up): hysteresis holds summary byte-identical -> 0 extra LLM compaction calls!
  summary_after_t1 <- s$get_context_state()$rolling_summary
  r2 <- s$send("tiny follow-up")
  expect_equal(length(comp_prompts), 1L)
  expect_identical(s$get_context_state()$rolling_summary, summary_after_t1)
  expect_equal(r2$usage_coverage$model_calls, 1L)

  # Add enough turns to cross stride (4 messages) -> incremental O(delta) fold includes EXISTING SUMMARY
  for (j in 1:4) {
    s$append_message("user", sprintf("Extra %d: %s", j, strrep("gamma ", 60L)))
    s$append_message("assistant", sprintf("Ack %d: %s", j, strrep("delta ", 60L)))
  }
  r3 <- s$send("next milestone")
  expect_equal(length(comp_prompts), 2L)
  expect_match(comp_prompts[[2L]], "EXISTING SUMMARY", fixed = TRUE)
  expect_match(comp_prompts[[2L]], "Fold #1: KEEP PROJECT-ALPHA-1.", fixed = TRUE)
  expect_match(comp_prompts[[2L]], "NEWLY EVICTED MESSAGES", fixed = TRUE)
})

test_that("M1: LLM compaction circuit breaker trips after 3 consecutive failures and falls back cleanly", {
  source(test_path("helper-mock.R"))
  calls <- 0L
  broken <- R6::R6Class("BrokenCompactModel", inherit = MockModel, public = list(
    do_generate = function(params) {
      calls <<- calls + 1L
      stop("upstream 503")
    }
  ))$new()
  withr::local_options(aisdk.compaction_model = broken, aisdk.compaction_stride = 1L)

  s <- create_chat_session(model = MockModel$new(), system_prompt = "Base")
  s$set_context_management_config(create_context_management_config(
    mode = "basic",
    context_window_override = 100L
  ))
  for (i in seq_len(10L)) {
    s$append_message("user", paste("msg", i, strrep("word ", 20L)))
    s$append_message("assistant", paste("rep", i, strrep("word ", 20L)))
  }

  for (k in 1:5) {
    s$append_message("user", paste("extra-u", k, strrep("word ", 20L)))
    s$append_message("assistant", paste("extra-a", k, strrep("word ", 20L)))
    asmb <- aisdk:::assemble_session_messages(s, persist = TRUE, allow_llm_compaction = TRUE)
    expect_true(nzchar(asmb$state$rolling_summary))
  }
  # After 3 consecutive failures, circuit breaker opens and stops calling the broken model.
  expect_equal(calls, 3L)
  expect_gte(s$get_context_state()$compaction_failures, 3L)
})

test_that("M2: context_tokens charges dense code/JSON higher than plain prose and online calibration adjusts estimates", {
  prose <- paste(rep("hello world simple plain english prose text", 40L), collapse = " ")
  code_json <- paste(rep('{"id":12345,"fn":"edgeR::glmQLFit(y, design=d)","val":0.142}', 28L), collapse = "\n")
  # Roughly equal byte length, but dense code/JSON should produce a higher token estimate per byte
  expect_gt(
    aisdk:::context_tokens(code_json) / nchar(code_json, type = "bytes"),
    aisdk:::context_tokens(prose) / nchar(prose, type = "bytes")
  )

  # Online API calibration updates session metadata and tightens preflight estimates
  cal_env <- getFromNamespace(".aisdk_token_calibration", "aisdk")
  old_val <- cal_env[["mock:cal-model"]]
  on.exit({
    if (is.null(old_val)) {
      if (exists("mock:cal-model", envir = cal_env, inherits = FALSE)) rm("mock:cal-model", envir = cal_env)
    } else {
      cal_env[["mock:cal-model"]] <- old_val
    }
  }, add = TRUE)

  m <- R6::R6Class("CalModel", inherit = MockModel, public = list(
    do_generate = function(params) {
      GenerateResult$new(
        text = "ok",
        finish_reason = "stop",
        usage = list(prompt_tokens = 1100, completion_tokens = 10, total_tokens = 1110)
      )
    }
  ))$new()
  m$provider <- "mock"
  m$model_id <- "cal-model"

  s <- create_chat_session(model = m)
  s$set_model_options(context_window = 4096L)
  r1 <- s$send(strrep("calibration payload word ", 120L))
  cal <- s$get_metadata("token_calibration")
  expect_true(is.list(cal) && is.finite(cal$factor) && cal$factor > 1.0)
  expect_gt(aisdk:::get_token_calibration_factor(s, "mock:cal-model"), 1.0)

  # Clearing history resets session calibration cleanly
  s$clear_history()
  expect_null(s$get_metadata("token_calibration"))
})

test_that("M3: salience deterministic compaction filters boilerplate, preserves middle-span facts, and builds searchable transcript segments", {
  withr::local_options(aisdk.compaction_model = NULL)
  s <- create_chat_session(model = MockModel$new(), system_prompt = "Base")
  s$set_context_management_config(create_context_management_config(
    mode = "adaptive",
    context_window_override = 10000L
  ))

  filler <- paste(
    "QC metrics: reads_mapped=48,210,334; duplication_rate=0.142.",
    "fit_001 <- edgeR::glmQLFit(y_norm, design, robust = TRUE)",
    "Observation: cluster_01 shows stable marker expression across replicates.",
    sep = "\n"
  )
  for (turn in seq_len(24L)) {
    extra <- if (turn == 1L) {
      "PROJECT CODENAME: PROJECT-ATLAS-904. Hard constraint: MAX_RETRY_BUDGET = 7."
    } else if (turn == 7L) {
      "DECISION: Switch normalization pipeline from DESeq2 to edgeR-TMM with prior.count = 2."
    } else if (turn == 11L) {
      "UNRESOLVED BUG-412: Batch effect in lane_B causes FDR inflation above 0.15."
    } else if (turn == 14L) {
      "PARAMETER CONSTRAINT: CUTOFF_LFC = 1.75 and MIN_CELLS = 42."
    } else {
      ""
    }
    s$append_message("user", paste(sprintf("Turn %02d note. %s", turn, extra), strrep(filler, 4L), sep = "\n"))
    s$append_message("assistant", paste(sprintf("Acknowledged turn %02d.", turn), strrep(filler, 3L), sep = "\n"))
  }

  asmb <- aisdk:::assemble_session_messages(s, persist = TRUE)
  summary_txt <- asmb$state$rolling_summary
  expect_match(summary_txt, "ATLAS-904", fixed = TRUE)
  expect_match(summary_txt, "edgeR-TMM", fixed = TRUE)
  expect_match(summary_txt, "BUG-412", fixed = TRUE)
  expect_match(summary_txt, "CUTOFF_LFC = 1.75", fixed = TRUE)

  # Multiple chunked transcript segments are stored and inspectable via context_get(detail = "full")
  segs <- asmb$state$transcript_segments
  expect_gte(length(segs), 3L)
  expect_true(all(vapply(segs, function(seg) !is.null(seg$id) && nzchar(seg$detail %||% ""), logical(1))))
  handles <- list_context_handles(s, state = asmb$state, persist = FALSE)
  tr_handles <- Filter(function(h) identical(h$kind, "transcript"), handles)
  expect_gte(length(tr_handles), 3L)
  got <- context_get(s, tr_handles[[1L]]$id, detail = "full")
  expect_match(got$content, "Archived transcript segment", fixed = TRUE)
})

test_that("M4: token-budget cut triggers Layer 1 on few-message huge payloads and preserves deep tool-pair ID invariants", {
  withr::local_options(aisdk.compaction_model = NULL)
  # Case A: Only 8 messages (<= recent_n = 12), but ~40K tokens under 16K window -> Layer 1 MUST compact!
  s <- create_chat_session(model = MockModel$new(), system_prompt = "Base")
  s$set_context_management_config(create_context_management_config(
    mode = "basic",
    context_window_override = 16384L
  ))
  for (k in 1:4) {
    s$append_message("user", paste(sprintf("Document %d (DOC_ID=DOC-%02d):", k, k), strrep("telemetry_payload ", 2200L)))
    s$append_message("assistant", sprintf("Acknowledged document %d.", k))
  }
  asmb <- aisdk:::assemble_session_messages(s, persist = TRUE)
  expect_gt(asmb$state$compacted_message_count, 0L)
  expect_lt(length(asmb$messages), 8L)
  expect_match(asmb$state$rolling_summary, "DOC-01", fixed = TRUE)

  # Case B: Deep tool_use/tool_result closure across non-adjacent messages in kept tail
  msgs <- list(
    list(role = "user", content = "start"),
    list(role = "assistant", content = "", tool_calls = list(
      list(id = "tc_1", name = "fetch", arguments = list()),
      list(id = "tc_2", name = "fetch", arguments = list())
    )),
    list(role = "tool", tool_call_id = "tc_1", name = "fetch", content = "res1"),
    list(role = "user", content = "interleaved note"),
    list(role = "tool", tool_call_id = "tc_2", name = "fetch", content = "res2"),
    list(role = "assistant", content = "final")
  )
  # Cutting at index 3 would keep msg 4 (user) + msg 5 (tool tc_2) without msg 2 (assistant tool_calls)!
  adjusted <- aisdk:::adjust_compacted_count_for_tool_pairs(msgs, 3L)
  expect_equal(adjusted, 1L)
})
