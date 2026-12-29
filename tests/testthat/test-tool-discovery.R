catalog_fixture <- function(n = 12L, size = 450L) {
  lapply(seq_len(n), function(i) {
    id <- sprintf("station_%03d", i)
    tool(id, paste0("Measure rainfall at site", i, " ", strrep("x", size)),
         function() id, meta = list(defer = TRUE))
  })
}

catalog_names <- function(params) vapply(params$tools, function(t) t$name, "")

catalog_call <- function(name, args = list()) {
  list(text = "", finish_reason = "tool_calls",
       tool_calls = list(list(id = name, name = name, arguments = args)))
}

test_that("disabled discovery and small catalogs keep the full request unchanged", {
  m <- MockModel$new()
  tools <- catalog_fixture(10L, 60L)
  withr::local_options(aisdk.tool_discovery = FALSE)
  baseline <- generate_text(m, "question", tools = tools)
  original <- m$last_params
  expect_null(baseline$task_state$budget$discovery)
  withr::local_options(aisdk.tool_discovery = TRUE)
  x <- generate_text(m, "question", tools = tools)
  expect_identical(m$last_params, original)
  expect_null(x$task_state$budget$discovery)
  # A long definition crosses the threshold even with very few tools.
  large <- catalog_fixture(2L, 12000L)
  x <- generate_text(m, "question", tools = large)
  expect_identical(catalog_names(m$last_params), "tool_search")
  expect_lt(x$task_state$budget$discovery$first_tokens, x$task_state$budget$discovery$before_tokens)
  withr::local_options(aisdk.tool_discovery = FALSE)
  generate_text(m, "question", tools = large)
  expect_identical(m$last_params$tools, large)
})

test_that("pinned, core, requested and capability-filtered tools respect the same catalog", {
  withr::local_options(aisdk.tool_discovery = list(max_tokens = 100L, limit = 1L))
  tools <- catalog_fixture()
  tools[[1]]$meta$defer <- NULL
  tools[[2]]$meta$core <- TRUE
  tools[[3]]$meta$required_model_capabilities <- "vision_input"
  m <- MockModel$new()
  m$capabilities <- list(vision_input = FALSE)
  generate_text(m, "station_003 station_008 station_009", tools = tools,
                tool_choice = list(type = "tool", name = "station_010"))
  expect_identical(catalog_names(m$last_params),
                   c("station_001", "station_002", "station_008", "station_009", "station_010", "tool_search"))
  search <- find_tool(m$last_params$tools, "tool_search")
  expect_match(search$run(list(query = "station_003")), "No match")
  expect_match(search$run(list(query = "site4")), "station_004")
  expect_false("aisdk.tool_discovery" %in% names(m$last_params))
  custom <- tool("tool_search", "caller", function() "original")
  generate_text(m, "test", tools = c(tools, list(custom)))
  expect_identical(find_tool(m$last_params$tools, "tool_search"), custom)
  expect_length(m$last_params$tools, 12L)
})

test_that("selected schemas enter only the next request and expire at the end of a run", {
  withr::local_options(aisdk.tool_discovery = list(max_tokens = 200L))
  for (stream in c(FALSE, TRUE)) {
    tools <- catalog_fixture()
    events <- new.env(parent = emptyenv())
    hooks <- create_hooks(on_tool_approval = function(t, args) {
      events$approved <- c(events$approved, t$name)
      TRUE
    })
    m <- MockModel$new(list(
      function(params) {
        expect_identical(catalog_names(params), "tool_search")
        catalog_call("tool_search", list(query = "station_012"))
      },
      function(params) {
        expect_identical(catalog_names(params), c("tool_search", "station_012"))
        expect_match(tail(params$messages, 1)[[1]]$content, "station_012")
        catalog_call("station_012")
      },
      list(text = "done", finish_reason = "stop")
    ))
    s <- create_chat_session(model = m, tools = tools, hooks = hooks)
    x <- if (stream) s$send_stream("question", function(...) NULL) else s$send("question")
    expect_identical(x$all_tool_results[[2L]]$raw_result, "station_012")
    expect_identical(events$approved, c("tool_search", "station_012"))
    expect_equal(x$task_state$budget$discovery$searches, 1L)
    expect_equal(x$usage_coverage$model_calls, 3L)
    expect_identical(x$task_state$status, "completed")
    expect_length(s$get_history(), 6L)
    expect_identical(s$get_tools(), tools)
    s$send("unrelated")
    expect_identical(catalog_names(m$last_params), "tool_search")
  }
})

test_that("same-batch guesses cannot trigger deferred tools or fuzzy repairs", {
  withr::local_options(aisdk.tool_discovery = list(max_tokens = 100L))
  tools <- catalog_fixture()
  tools[[1L]]$meta$core <- TRUE
  batch <- catalog_call("tool_search", list(query = "station_002"))
  batch$tool_calls[[2]] <- catalog_call("station_002")$tool_calls[[1]]
  m <- MockModel$new(list(batch, list(text = "done", finish_reason = "stop")))
  x <- generate_text(m, "question", tools = tools, max_steps = 3)
  expect_identical(x$all_tool_results[[2L]]$name, "station_002")
  expect_false(x$tool_attempts[[2L]]$started)
  expect_match(x$all_tool_results[[2L]]$result, "tool_search")
  expect_true("station_002" %in% catalog_names(m$last_params))
  m <- MockModel$new(list(batch))
  x <- generate_text(m, "question", tools = tools,
                     hooks = create_hooks(on_tool_approval = function(...) FALSE))
  expect_identical(x$task_state$budget$discovery$searches, 0L)
  expect_identical(x$decision$reason, "tool_denied")
})

test_that("skills use the existing scoring rules and bodies stay on demand", {
  root <- withr::local_tempdir()
  write_skill <- function(i, description) {
    name <- sprintf("guide-%02d", i)
    path <- file.path(root, name)
    if (!dir.exists(path)) dir.create(path)
    writeLines(c("---", paste("name:", name), paste0("aliases: [alias", i, "]"),
                 paste("description:", description), "when_to_use: forecasts", "---",
                 paste("Body for", name)), file.path(path, "SKILL.md"))
  }
  for (i in 1:20) write_skill(i, paste("Measure", paste0("sample", i), strrep("x", 180)))
  registry <- SkillRegistry$new(root)
  # The file-path route also considers glob matches and uses the full scorer.
  for (q in c("alias17", "guide-05", "sample12", "forecasts", "none", "")) {
    expect_identical(registry$find_relevant_skills(q, limit = NULL),
                     registry$find_relevant_skills(q, file_paths = "unmatched", limit = NULL))
  }
  withr::local_options(aisdk.tool_discovery = list(max_tokens = 200, limit = 1L))
  m <- MockModel$new()
  generate_text(m, "see alias17", skills = registry)
  first <- m$last_params$messages[[1]]$content
  expect_match(first, "guide-17")
  expect_false(grepl("guide-20|Body for", first))
  search <- find_tool(m$last_params$tools, "tool_search")
  expect_match(search$run(list(query = "guide-20")), "guide-20")
  expect_match(find_tool(m$last_params$tools, "load_skill")$run(list(skill_name = "guide-20")),
               "Body for guide-20")
  skill <- registry$get_skill("guide-17")
  skill$aliases <- "renamed"
  expect_identical(registry$find_relevant_skills("renamed")$name, "guide-17")
  skill$name <- "temporary-name"
  expect_identical(registry$find_relevant_skills("temporary-name")$name, "temporary-name")
  write_skill(17L, "meteorology")
  registry$refresh()
  expect_identical(registry$find_relevant_skills("meteorology")$name, "guide-17")
  expect_length(registry$find_relevant_skills("renamed")$name, 0)
})

test_that("text-only models see newly selected schemas without changing the user transcript", {
  withr::local_options(aisdk.tool_discovery = list(max_tokens = 200L))
  m <- MockModel$new()
  m$capabilities <- list(native_tool_calling = FALSE)
  m$responses <- list(
    function(params) {
      expect_null(params$tools)
      expect_match(params$messages[[1L]]$content, "tool_search")
      expect_false(grepl("station_012", params$messages[[1L]]$content))
      list(text = '<tool_call>{"name":"tool_search","arguments":{"query":"station_012"}}</tool_call>',
           finish_reason = "stop")
    },
    function(params) {
      expect_null(params$tools)
      expect_match(params$messages[[1L]]$content, "station_012")
      expect_false(grepl("station_010", params$messages[[1L]]$content))
      list(text = '<tool_call>{"name":"station_012","arguments":{}}</tool_call>', finish_reason = "stop")
    },
    list(text = "<final_answer>finished</final_answer>", finish_reason = "stop")
  )
  x <- stream_text(m, "question", system = "stable", tools = catalog_fixture(),
                   max_steps = 4L, callback = function(...) NULL)
  expect_equal(x$text, "finished")
  expect_identical(x$all_tool_results[[2]]$raw_result, "station_012")
  expect_false(any(vapply(x$messages_added, function(msg) msg$role == "system", TRUE)))
})

test_that("a newly selected schema must also pass preflight before any execution", {
  withr::local_options(aisdk.tool_discovery = TRUE)
  m <- MockModel$new(list(catalog_call("tool_search", list(query = "station_002")),
                          catalog_call("station_002")))
  x <- generate_text(m, "question", tools = catalog_fixture(2L, 12000L),
                     max_steps = 4L, context_window = 2048L)
  expect_identical(x$decision$reason, "context_limit")
  expect_equal(x$task_state$budget$model_calls, 1L)
  expect_equal(x$task_state$budget$tool_calls_started, 1L)
  expect_identical(x$all_tool_calls[[1L]]$name, "tool_search")
  expect_false(x$task_state$budget$requests[[2L]]$sent)
  expect_length(m$responses, 1L)
})

test_that("explicit names late in a chat prompt and non-Latin keywords stay visible", {
  withr::local_options(aisdk.tool_discovery = list(max_tokens = 200L, limit = 1L))
  tools <- catalog_fixture()
  tools[[8]]$description <- "\u6c14\u8c61\u67e5\u8be2"
  s <- create_chat_session(model = MockModel$new(), tools = tools)
  s$send(paste0(strrep("x", 1500L), " station_007 station_009"))
  expect_true(all(c("station_007", "station_009") %in% catalog_names(s$get_model()$last_params)))
  s$send("\u6c14\u8c61")
  expect_true("station_008" %in% catalog_names(s$get_model()$last_params))
})

test_that("a provider receives only the active schemas and clears them on the next run", {
  withr::local_options(aisdk.tool_discovery = list(max_tokens = 200L))
  log <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(post_to_api = function(url, headers, body, ...) {
    names <- vapply(body$tools, function(t) t$`function`$name, "")
    log$names <- c(log$names, list(names))
    if (length(log$names) == 1L) {
      request <- list(id = "find", type = "function",
                      `function` = list(name = "tool_search", arguments = '{"query":"station_011"}'))
      return(list(choices = list(list(finish_reason = "tool_calls",
                                      message = list(role = "assistant", tool_calls = list(request))))))
    }
    list(choices = list(list(finish_reason = "stop", message = list(role = "assistant", content = "done"))))
  }, .package = "aisdk")
  m <- create_openai(api_key = "fake", api_format = "chat")$model("gpt-4o")
  tools <- catalog_fixture()
  x <- generate_text(m, "question", tools = tools, max_steps = 3L)
  expect_identical(x$text, "done")
  generate_text(m, "unrelated", tools = tools)
  expect_identical(log$names, list("tool_search", c("tool_search", "station_011"), "tool_search"))
})

test_that("Chinese sentence prompts match tool descriptions and short tool names are discoverable", {
  withr::local_options(aisdk.tool_discovery = list(max_tokens = 200L, limit = 1L))
  tools <- catalog_fixture()
  tools[[8]]$description <- "\u67e5\u8be2\u6c14\u8c61\u6570\u636e"
  short_tool <- tool("ls", paste("List directory", strrep("x", 450L)), function() "ok", meta = list(defer = TRUE))
  tools <- c(tools, list(short_tool))
  m <- MockModel$new()
  generate_text(m, "\u8bf7\u5e2e\u6211\u67e5\u8be2\u660e\u5929\u5317\u4eac\u7684\u6c14\u8c61\u6570\u636e", tools = tools)
  expect_true("station_008" %in% catalog_names(m$last_params))
  search <- find_tool(m$last_params$tools, "tool_search")
  expect_match(search$run(list(query = "use ls")), "Tool ls")
})

test_that("SkillRegistry candidate index tolerates NA queries, empty aliases, and multi-element fields", {
  root <- withr::local_tempdir()
  for (i in 1:18) {
    name <- sprintf("sk-%02d", i)
    dir.create(file.path(root, name))
    writeLines(c("---", paste("name:", name), paste("description: topic", i), "---", "body"),
               file.path(root, name, "SKILL.md"))
  }
  reg <- SkillRegistry$new(root)
  sk <- reg$get_skill("sk-01")
  sk$aliases <- c("", NA_character_, "alpha")
  sk$when_to_use <- c("forecasting", "meteorology")
  expect_equal(nrow(reg$find_relevant_skills(NA_character_)), 0L)
  expect_identical(reg$find_relevant_skills("alpha")$name, "sk-01")
  expect_identical(reg$find_relevant_skills("meteorology")$name, "sk-01")
})
