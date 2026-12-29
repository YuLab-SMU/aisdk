test_that("tool transport preserves code and strings containing JSON-like punctuation", {
  commands <- c("d[!is.na(d$arr_delay), ]", "df[df$x > 1,]", "d[['value']]",
                "message('field': 42)", "print('{literal: 1,}')",
                'cat("quoted,] and { unmatched")', "x <- 'café, ]'")
  for (command in commands) {
    args <- list(command = command, more = list("quote", command))
    json <- as.character(jsonlite::toJSON(args, auto_unbox = TRUE))
    expect_identical(parse_tool_arguments(json), args)
    expect_identical(parse_tool_arguments(sub("}$", ",}", json)), args)
    expect_identical(parse_tool_arguments(sub("}$", "", json)), args)
  }
})

test_that("a provider tool call retains the distinction between rows and columns", {
  model <- create_custom_provider("local", "http://127.0.0.1:3425/v1")$language_model("local")
  code <- "d[!is.na(d$arr_delay), ]"
  request <- list(id = "one", `function` = list(name = "subset_rows",
    arguments = as.character(jsonlite::toJSON(list(command = code), auto_unbox = TRUE))))
  response <- model$parse_response(list(choices = list(list(finish_reason = "tool_calls",
    message = list(tool_calls = list(request))))))
  expect_identical(response$tool_calls[[1]]$arguments$command, code)
})
