# Test Computer Abstraction Layer
# Tests for the 2026 agent design pattern: hierarchical action space

test_that("Computer class can be instantiated", {
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  expect_s3_class(comp, "R6")
  expect_equal(comp$working_dir, normalizePath(tempdir(), mustWork = FALSE))
  expect_equal(comp$sandbox_mode, "permissive")
})

test_that("Computer.bash executes simple commands", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  result <- comp$bash("echo 'hello world'")

  expect_false(result$error)
  expect_equal(result$exit_code, 0)
  expect_equal(trimws(result$stdout), "hello world")
})

test_that("artifact discovery stays at the top level of the home directory", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "Library"))
  plot <- file.path(home, "ggplot_demo.png")
  file.create(plot, file.path(home, "Library", "unrelated"))

  # Recursing into Library would exceed the two-entry budget.
  expect_identical(
    computer_file_snapshot(home, home = home, max_entries = 2L),
    normalizePath(plot, winslash = "/")
  )
})

test_that("artifact discovery skips cycles and links outside the project", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  outside <- withr::local_tempdir()
  dir.create(file.path(root, "plots"))
  plot <- file.path(root, "plots", "plot.png")
  file.create(plot, file.path(outside, "unrelated"))
  skip_if_not(file.symlink(root, file.path(root, "plots", "loop")))
  skip_if_not(file.symlink(outside, file.path(root, "linked")))

  expect_identical(computer_file_snapshot(root), normalizePath(plot, winslash = "/"))
})

test_that("incomplete snapshots cannot turn old files into new artifacts", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "nested"))
  file.create(file.path(root, "existing"))
  snapshot <- computer_file_snapshot
  expect_null(snapshot(root, max_dirs = 1L))
  expect_null(snapshot(root, max_entries = 1L))

  local_mocked_bindings(computer_file_snapshot = function(root) snapshot(root, max_entries = 1L))
  comp <- Computer$new(working_dir = root)
  result <- comp$execute_r_code("unlink('nested', recursive = TRUE); 42")
  expect_false(result$error)
  expect_equal(result$result, 42)
  expect_identical(result$created_files, character(0))
})

test_that("bash and isolated R both report newly created nested files", {
  skip_if(!nzchar(Sys.which("bash")))
  root <- withr::local_tempdir()
  comp <- Computer$new(working_dir = root)
  shell <- comp$bash("mkdir plots && echo hello > plots/first.txt")
  expect_false(shell$error)
  expect_identical(shell$created_files, normalizePath(file.path(root, "plots", "first.txt"), winslash = "/"))

  r <- comp$execute_r_code("writeLines('hello', 'plots/second.txt')")
  expect_false(r$error)
  expect_identical(r$created_files, normalizePath(file.path(root, "plots", "second.txt"), winslash = "/"))
})

test_that("Computer.bash handles command errors gracefully", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  result <- comp$bash("exit 1")

  expect_true(result$error)
  expect_equal(result$exit_code, 1)
})

test_that("Computer.bash respects strict sandbox mode", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "strict")

  # Test dangerous command blocking
  result <- comp$bash("rm -rf /")

  expect_true(result$error)
  expect_true(grepl("Sandbox violation", result$stderr))
})

test_that("Computer.read_file reads file contents", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  # Create test file
  test_file <- file.path(tempdir(), "test_read.txt")
  writeLines("test content", test_file)

  result <- comp$read_file("test_read.txt")

  expect_false(result$error)
  expect_equal(result$content, "test content")

  # Cleanup
  unlink(test_file)
})

test_that("Computer.read_file falls back for non-UTF-8 text", {
  skip_on_cran()
  workdir <- tempfile("computer-encoding-")
  dir.create(workdir, recursive = TRUE)
  on.exit(unlink(workdir, recursive = TRUE), add = TRUE)

  comp <- Computer$new(working_dir = workdir, sandbox_mode = "permissive")
  latin1_file <- file.path(workdir, "latin1.txt")
  writeBin(c(charToRaw("caf"), as.raw(0xe9), as.raw(0x0a)), latin1_file)

  result <- comp$read_file("latin1.txt")

  expect_false(result$error)
  expect_equal(result$content, "café")
  expect_true(validUTF8(result$content))
})

test_that("computer read_file tool exposes optional encoding override", {
  skip_on_cran()
  workdir <- tempfile("computer-tool-encoding-")
  dir.create(workdir, recursive = TRUE)
  on.exit(unlink(workdir, recursive = TRUE), add = TRUE)

  latin1_file <- file.path(workdir, "latin1.txt")
  writeBin(c(charToRaw("caf"), as.raw(0xe9), as.raw(0x0a)), latin1_file)

  tools <- create_computer_tools(working_dir = workdir)
  read_tool <- find_tool(tools, "read_file")
  schema <- schema_to_list(read_tool$parameters)

  expect_true("encoding" %in% names(schema$properties))
  expect_equal(unlist(schema$required), "path")

  result <- read_tool$run(list(path = "latin1.txt", encoding = "latin1"))

  expect_equal(result, "café")
  expect_true(validUTF8(result))
})

test_that("Computer.read_file handles missing files", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  result <- comp$read_file("nonexistent_file.txt")

  expect_true(result$error)
  expect_true(grepl("File not found", result$message))
})

test_that("Computer.write_file writes content", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  result <- comp$write_file("test_write.txt", "new content")

  expect_false(result$error)
  expect_true(result$success)

  # Verify file was written
  expect_equal(readLines(file.path(tempdir(), "test_write.txt")), "new content")

  # Cleanup
  unlink(file.path(tempdir(), "test_write.txt"))
})

test_that("Computer.write_file creates parent directories", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  result <- comp$write_file("subdir/nested/file.txt", "content")

  expect_false(result$error)
  expect_true(file.exists(file.path(tempdir(), "subdir/nested/file.txt")))

  # Cleanup
  unlink(file.path(tempdir(), "subdir"), recursive = TRUE)
})

test_that("Computer.write_file respects strict sandbox mode", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "strict")

  # Try to write outside working directory
  result <- comp$write_file("/tmp/outside.txt", "content")

  expect_true(result$error)
  expect_true(grepl("Sandbox violation", result$message))
})

test_that("Computer.execute_r_code executes simple code", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  result <- comp$execute_r_code("2 + 2")

  expect_false(result$error)
  expect_true(result$result == 4)
  expect_equal(result$execution_mode, "sandbox_exec")
})

test_that("Computer.execute_r_code handles errors", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  result <- comp$execute_r_code("stop('test error')")

  expect_true(result$error)
  expect_true(grepl("test error", result$message))
  expect_equal(result$execution_mode, "sandbox_exec")
})

test_that("Computer.execute_r_code respects strict sandbox mode", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "strict")

  # Test dangerous function blocking
  result <- comp$execute_r_code("system('ls')")

  expect_true(result$error)
  expect_true(grepl("Sandbox violation", result$message))
  expect_equal(result$execution_mode, "sandbox_exec")
})

test_that("Computer maintains execution log", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  comp$bash("echo test")
  comp$read_file(".nonexistent")
  log <- comp$get_log()

  expect_length(log, 2)
  expect_equal(log[[1]]$operation, "bash")
  expect_equal(log[[2]]$operation, "read_file")
})

test_that("Computer.clear_log clears execution log", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  comp$bash("echo test")
  comp$clear_log()
  log <- comp$get_log()

  expect_length(log, 0)
})

test_that("create_computer_tools returns list of Tools", {
  skip_on_cran()

  tools <- create_computer_tools(working_dir = tempdir())

  expect_length(tools, 5)
  expect_s3_class(tools[[1]], "R6")
  expect_equal(tools[[1]]$name, "bash")
  expect_equal(tools[[2]]$name, "read_file")
  expect_equal(tools[[3]]$name, "write_file")
  expect_equal(tools[[4]]$name, "edit_file")
  expect_equal(tools[[5]]$name, "execute_r_code")
})

test_that("computer tools have layer attribute set to 'computer'", {
  skip_on_cran()

  tools <- create_computer_tools(working_dir = tempdir())

  for (tool in tools) {
    expect_equal(tool$layer, "computer")
  }
})

test_that("computer tools are executable", {
  skip_on_cran()

  tools <- create_computer_tools(working_dir = tempdir())

  # Test bash tool
  result <- tools[[1]]$run(list(command = "echo 'test'"))
  expect_equal(trimws(result), "test")

  # Test write_file tool
  result <- tools[[3]]$run(list(path = "test.txt", content = "content"))
  expect_true(grepl("Successfully wrote", result))

  # Test edit_file tool
  result <- tools[[4]]$run(list(path = "test.txt", pattern = "content", replacement = "updated", all = FALSE))
  expect_true(grepl("Edited file", result))
  expect_equal(readLines(file.path(tempdir(), "test.txt"), warn = FALSE), "updated")

  # Cleanup
  unlink(file.path(tempdir(), "test.txt"))
})

test_that("Tool class supports layer attribute", {
  t <- tool(
    name = "test_tool",
    description = "Test tool",
    parameters = z_object(
      x = z_string("test param")
    ),
    execute = function(args) args$x,
    layer = "computer"
  )

  expect_equal(t$layer, "computer")
})

test_that("Tool layer defaults to 'llm'", {
  t <- tool(
    name = "test_tool",
    description = "Test tool",
    parameters = z_object(
      x = z_string("test param")
    ),
    execute = function(args) args$x
  )

  expect_equal(t$layer, "llm")
})

test_that("Tool layer validation works", {
  expect_error(
    tool(
      name = "test_tool",
      description = "Test tool",
      parameters = z_object(x = z_string("test")),
      execute = function(args) NULL,
      layer = "invalid_layer"
    ),
    "Tool layer must be 'llm' or 'computer'"
  )
})

test_that("Computer works with relative paths", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  # Create a subdirectory
  subdir <- file.path(tempdir(), "subdir")
  dir.create(subdir)

  # Write file using relative path
  result <- comp$write_file("subdir/test.txt", "content")
  expect_false(result$error)

  # Read file using relative path
  result <- comp$read_file("subdir/test.txt")
  expect_false(result$error)
  expect_equal(result$content, "content")

  # Cleanup
  unlink(subdir, recursive = TRUE)
})

test_that("Computer.bash handles timeout", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  # Command that sleeps longer than timeout
  result <- comp$bash("sleep 5", timeout_ms = 100)

  expect_true(result$error)
})

test_that("Computer execution log includes timestamps", {
  skip_on_cran()
  comp <- Computer$new(working_dir = tempdir(), sandbox_mode = "permissive")

  before <- Sys.time()
  comp$bash("echo test")
  after <- Sys.time()

  log <- comp$get_log()
  timestamp <- log[[1]]$timestamp

  expect_true(timestamp >= before)
  expect_true(timestamp <= after)
})

test_that("create_computer_tools accepts custom Computer instance", {
  skip_on_cran()

  custom_comp <- Computer$new(
    working_dir = tempdir(),
    sandbox_mode = "strict"
  )

  tools <- create_computer_tools(computer = custom_comp)

  expect_length(tools, 5)

  # Verify the tools use the strict computer instance
  result <- tools[[1]]$run(list(command = "rm -rf /"))
  expect_true(grepl("Sandbox violation", result) || grepl("Error", result))
})

# --- W1: strict-mode path confinement (regression for the review findings) ---

test_that("strict write_file blocks '..' escape and sibling-prefix paths", {
  skip_on_cran()
  base <- file.path(tempfile("w1-escape-"), "wd")
  dir.create(base, recursive = TRUE)
  on.exit(unlink(dirname(base), recursive = TRUE), add = TRUE)
  comp <- Computer$new(working_dir = base, sandbox_mode = "strict")

  # ".." escape: normalizePath(mustWork=FALSE) does not collapse this, so the
  # old textual startsWith check let the write land outside working_dir.
  esc <- comp$write_file("../wd_OUTSIDE/pwned.txt", "x")
  expect_true(esc$error)
  expect_match(esc$message, "Sandbox violation")
  expect_false(file.exists(file.path(dirname(base), "wd_OUTSIDE", "pwned.txt")))

  # Sibling directory sharing the working_dir as a string prefix.
  sib <- comp$write_file(paste0(base, "_secrets/y.txt"), "x")
  expect_true(sib$error)
  expect_match(sib$message, "Sandbox violation")

  # In-directory writes still succeed.
  ok <- comp$write_file("ok.txt", "x")
  expect_false(ok$error)
})

test_that("strict read_file is confined symmetrically with writes", {
  skip_on_cran()
  root <- tempfile("w1-read-")
  base <- file.path(root, "wd")
  dir.create(base, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  writeLines("inside", file.path(base, "in.txt"))
  # A real file OUTSIDE the working dir (portable; avoids OS-specific /etc paths).
  outside_file <- file.path(root, "outside.txt")
  writeLines("secret", outside_file)

  strict <- Computer$new(working_dir = base, sandbox_mode = "strict")
  blocked <- strict$read_file(outside_file)
  expect_true(blocked$error)
  expect_match(blocked$message, "Sandbox violation")
  expect_false(strict$read_file("in.txt")$error)

  # permissive keeps unrestricted reads of the same outside file.
  permissive <- Computer$new(working_dir = base, sandbox_mode = "permissive")
  allowed <- permissive$read_file(outside_file)
  expect_false(allowed$error)
  expect_equal(allowed$content, "secret")
})

test_that("strict bash/execute_r_code require approval, permissive does not", {
  skip_on_cran()
  base <- tempfile("w1-approval-")
  dir.create(base, recursive = TRUE)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)

  # No approver: strict denies arbitrary code (secure default).
  denied <- Computer$new(working_dir = base, sandbox_mode = "strict")
  b <- denied$bash("echo hi")
  expect_true(b$error)
  expect_match(b$stderr, "approval required")
  e <- denied$execute_r_code("1 + 1")
  expect_true(e$error)
  expect_match(e$message, "approval required")

  # Approver returning TRUE lets them through; the hard blocklist still wins.
  seen <- list()
  allow <- Computer$new(
    working_dir = base, sandbox_mode = "strict",
    approval_fn = function(action, detail, wd) {
      seen[[length(seen) + 1L]] <<- action
      TRUE
    }
  )
  # Positive proof the gate opens uses execute_r_code (portable; no shell dep).
  expect_equal(allow$execute_r_code("1 + 1")$result, 2)
  allow$bash("echo hi") # records "bash" approval; shell output not asserted
  expect_true(allow$bash("rm -rf /")$error) # blocklist beats approval
  expect_true("bash" %in% unlist(seen))
  expect_true("execute_r_code" %in% unlist(seen))

  # permissive never gates.
  expect_false(Computer$new(working_dir = base, sandbox_mode = "permissive")$bash("echo hi")$error)
})

test_that("execute_r_code subprocess does not inherit credentials by default", {
  skip_on_cran()
  base <- tempfile("w1-creds-")
  dir.create(base, recursive = TRUE)
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-secret-should-not-leak")

  comp <- Computer$new(
    working_dir = base, sandbox_mode = "strict",
    approval_fn = function(action, detail, wd) TRUE
  )
  res <- comp$execute_r_code('Sys.getenv("ANTHROPIC_API_KEY")')
  expect_false(res$error)
  expect_identical(res$result, "")

  shared <- Computer$new(
    working_dir = base, sandbox_mode = "strict",
    approval_fn = function(action, detail, wd) TRUE,
    share_credentials = TRUE
  )
  expect_identical(
    shared$execute_r_code('Sys.getenv("ANTHROPIC_API_KEY")')$result,
    "sk-secret-should-not-leak"
  )
})
