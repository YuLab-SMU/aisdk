#' @title Computer Abstraction Layer
#' @description
#' Implements a hierarchical action space following the 2026 agent design pattern.
#' Provides atomic tools (bash, read_file, write_file, execute_r_code) that push
#' complex actions to the computer layer instead of loading many tool definitions
#' into context.
#'
#' This reduces context window usage by 30-50% and provides more flexible action
#' space where agents can use any bash command, CLI, or script.
#'
#' @references
#' - Manus architecture (atomic tools -> virtual computer)
#' - Claude Code pattern (small set of tools -> OS layer)
#' - CodeAct paper (chain actions via code execution)
#'
#' @name computer
NULL

# Artifact discovery is optional. A recursive list.files() follows directory
# symlinks on Unix and can exhaust memory before a command's timeout starts.
# Walk one level at a time. NULL means the snapshot is incomplete and must
# not be used as a baseline for reporting new files.
computer_file_snapshot <- function(root, home = "~", max_dirs = 128L, max_entries = 4096L) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  shallow <- root %in% c(dirname(root), normalizePath(home, winslash = "/", mustWork = FALSE))
  dirs <- root
  files <- list()
  i <- 1L
  while (i <= length(dirs)) {
    paths <- list.files(dirs[[i]], full.names = TRUE)
    max_entries <- max_entries - length(paths)
    if (max_entries < 0L) return(NULL)

    # Sys.readlink cannot identify Windows junctions. On Windows compare
    # against the resolved path under the already-normalized root instead.
    if (.Platform$OS.type == "windows") {
      paths <- paths[which(normalizePath(paths, winslash = "/", mustWork = FALSE) == paths)]
    } else {
      paths <- paths[which(Sys.readlink(paths) == "")]
    }
    is_dir <- file.info(paths, extra_cols = FALSE)$isdir
    files[[i]] <- paths[which(!is_dir)]
    if (shallow) break

    dirs <- c(dirs, paths[which(is_dir)])
    if (length(dirs) > max_dirs) return(NULL)
    i <- i + 1L
  }
  unlist(files, use.names = FALSE)
}

#' @title Computer Class
#' @description
#' R6 class providing computer abstraction with atomic tools for file operations,
#' bash execution, and R code execution.
#'
#' @export
Computer <- R6::R6Class("Computer",
  public = list(
    #' @field working_dir Current working directory
    working_dir = NULL,

    #' @field sandbox_mode Sandbox mode: "strict", "permissive", or "none"
    sandbox_mode = "permissive",

    #' @field execution_log Log of executed commands
    execution_log = NULL,

    #' @field approval_fn Optional approval callback for arbitrary-code actions
    #'   (`bash`, `execute_r_code`) under strict mode. Called as
    #'   `approval_fn(action, detail, working_dir)` and must return `TRUE` to
    #'   allow. When `NULL`, strict mode denies these actions (secure default);
    #'   `permissive`/`none` modes never call it.
    approval_fn = NULL,

    #' @field share_credentials When `FALSE` (default), the `execute_r_code`
    #'   subprocess has the parent's sensitive env vars (API keys, tokens)
    #'   scrubbed and reads no `.Renviron`. Set `TRUE` only when the executed
    #'   code legitimately needs them.
    share_credentials = FALSE,

    #' @description
    #' Initialize computer abstraction
    #' @param working_dir Working directory. Defaults to `tempdir()`.
    #' @param sandbox_mode Sandbox mode: "strict", "permissive", or "none"
    #' @param approval_fn Optional approval callback (see the `approval_fn` field).
    #' @param share_credentials Pass the parent's credentials to the R subprocess
    #'   (see the `share_credentials` field). Default `FALSE`.
    initialize = function(working_dir = tempdir(), sandbox_mode = "permissive",
                          approval_fn = NULL, share_credentials = FALSE) {
      self$working_dir <- normalizePath(working_dir, mustWork = FALSE)
      self$sandbox_mode <- sandbox_mode
      self$approval_fn <- approval_fn
      self$share_credentials <- isTRUE(share_credentials)
      self$execution_log <- list()

      # Create working directory if it doesn't exist
      if (!dir.exists(self$working_dir)) {
        dir.create(self$working_dir, recursive = TRUE)
      }
    },

    #' @description
    #' Execute bash command
    #' @param command Bash command to execute
    #' @param timeout_ms Timeout in milliseconds (default: 30000)
    #' @param capture_output Whether to capture output (default: TRUE)
    #' @return List with stdout, stderr, exit_code
    bash = function(command, timeout_ms = 30000, capture_output = TRUE) {
      # Log execution
      private$log_execution("bash", list(command = command))

      # Check sandbox restrictions: layer 1 is the hard blocklist (catastrophic
      # patterns are always refused), layer 2 is the approval gate (arbitrary
      # bash can read/write anywhere, so strict mode requires explicit approval
      # — a bare blocklist cannot confine a general shell).
      if (self$sandbox_mode == "strict") {
        violation <- private$check_bash_violation(command)
        if (!is.null(violation)) {
          return(list(
            stdout = "",
            stderr = paste("Sandbox violation:", violation),
            exit_code = 1,
            error = TRUE
          ))
        }
        if (!private$request_approval("bash", command)) {
          return(list(
            stdout = "",
            stderr = paste(
              "Sandbox approval required: bash is disabled under strict mode",
              "unless an approval callback allows it. Provide `approval_fn` or",
              "use sandbox_mode = \"permissive\"."
            ),
            exit_code = 1,
            error = TRUE
          ))
        }
      }

      # Execute command
      result <- tryCatch(
        {
          before_files <- private$list_files_snapshot()
          proc <- processx::run(
            "bash",
            args = c("-c", command),
            wd = self$working_dir,
            timeout = timeout_ms / 1000,
            error_on_status = FALSE,
            stdout = if (capture_output) "|" else NULL,
            stderr = if (capture_output) "|" else NULL
          )

          list(
            stdout = proc$stdout,
            stderr = proc$stderr,
            exit_code = proc$status,
            error = proc$status != 0,
            created_files = private$diff_created_files(before_files)
          )
        },
        error = function(e) {
          list(
            stdout = "",
            stderr = conditionMessage(e),
            exit_code = 1,
            error = TRUE,
            created_files = character(0)
          )
        }
      )

      result
    },

    #' @description
    #' Read file contents
    #' @param path File path (relative to working_dir or absolute)
    #' @param encoding File encoding (default: "UTF-8")
    #' @return File contents as character string
    read_file = function(path, encoding = "UTF-8") {
      # Log execution
      private$log_execution("read_file", list(path = path))

      # Resolve path
      full_path <- private$resolve_path(path)

      # Strict mode confines reads to working_dir, symmetrically with writes
      # (an unconfined read is an exfiltration path, e.g. ~/.ssh/id_rsa).
      if (self$sandbox_mode == "strict" && !private$within_working_dir(full_path)) {
        return(list(
          content = NULL,
          error = TRUE,
          message = "Sandbox violation: Read outside working directory not allowed"
        ))
      }

      # Check if file exists
      if (!file.exists(full_path)) {
        return(list(
          content = NULL,
          error = TRUE,
          message = paste("File not found:", path)
        ))
      }

      # Read file
      tryCatch(
        {
          content <- private$read_text_file(full_path, encoding = encoding)
          list(
            content = content,
            error = FALSE,
            path = full_path
          )
        },
        error = function(e) {
          list(
            content = NULL,
            error = TRUE,
            message = conditionMessage(e)
          )
        }
      )
    },

    #' @description
    #' Write file contents
    #' @param path File path (relative to working_dir or absolute)
    #' @param content Content to write
    #' @param encoding File encoding (default: "UTF-8")
    #' @return Success status
    write_file = function(path, content, encoding = "UTF-8") {
      # Log execution
      private$log_execution("write_file", list(path = path, size = nchar(content)))

      # Resolve path
      full_path <- private$resolve_path(path)

      # Check sandbox restrictions
      if (self$sandbox_mode == "strict") {
        violation <- private$check_write_violation(full_path)
        if (!is.null(violation)) {
          return(list(
            success = FALSE,
            error = TRUE,
            message = paste("Sandbox violation:", violation)
          ))
        }
      }

      # Create parent directory if needed
      parent_dir <- dirname(full_path)
      if (!dir.exists(parent_dir)) {
        dir.create(parent_dir, recursive = TRUE)
      }

      # Write file
      tryCatch(
        {
          writeLines(content, full_path, useBytes = TRUE)
          list(
            success = TRUE,
            error = FALSE,
            path = full_path,
            created_files = list(full_path)
          )
        },
        error = function(e) {
          list(
            success = FALSE,
            error = TRUE,
            message = conditionMessage(e)
          )
        }
      )
    },

    #' @description
    #' Edit a file by replacing an exact text pattern.
    #' @param path File path (relative to working_dir or absolute)
    #' @param pattern Exact text to replace
    #' @param replacement Replacement text
    #' @param all Whether to replace all occurrences. Default FALSE.
    #' @param encoding File encoding (default: "UTF-8")
    #' @return Success status
    edit_file = function(path, pattern, replacement, all = FALSE, encoding = "UTF-8") {
      private$log_execution("edit_file", list(path = path, pattern_size = nchar(pattern %||% "")))

      full_path <- private$resolve_path(path)
      if (self$sandbox_mode == "strict") {
        violation <- private$check_write_violation(full_path)
        if (!is.null(violation)) {
          return(list(
            success = FALSE,
            error = TRUE,
            message = paste("Sandbox violation:", violation)
          ))
        }
      }
      if (!file.exists(full_path)) {
        return(list(
          success = FALSE,
          error = TRUE,
          message = paste("File not found:", path)
        ))
      }
      if (!is.character(pattern) || length(pattern) != 1L || !nzchar(pattern)) {
        return(list(
          success = FALSE,
          error = TRUE,
          message = "`pattern` must be a single non-empty string."
        ))
      }
      if (!is.character(replacement) || length(replacement) != 1L) {
        return(list(
          success = FALSE,
          error = TRUE,
          message = "`replacement` must be a single string."
        ))
      }

      tryCatch(
        {
          content <- private$read_text_file(full_path, encoding = encoding)
          matches <- gregexpr(pattern, content, fixed = TRUE)[[1]]
          count <- if (identical(matches[[1]], -1L)) 0L else length(matches)
          if (count == 0L) {
            return(list(
              success = FALSE,
              error = TRUE,
              message = "Pattern not found."
            ))
          }
          if (!isTRUE(all) && count > 1L) {
            return(list(
              success = FALSE,
              error = TRUE,
              message = paste("Pattern matched", count, "times. Refine the pattern or set `all = TRUE`.")
            ))
          }
          edited <- sub(pattern, replacement, content, fixed = TRUE)
          if (isTRUE(all)) {
            edited <- gsub(pattern, replacement, content, fixed = TRUE)
          }
          writeLines(edited, full_path, useBytes = TRUE)
          list(
            success = TRUE,
            error = FALSE,
            path = full_path,
            replacements = if (isTRUE(all)) count else 1L,
            created_files = list(full_path)
          )
        },
        error = function(e) {
          list(
            success = FALSE,
            error = TRUE,
            message = conditionMessage(e)
          )
        }
      )
    },

    #' @description
    #' Execute R code in an isolated `callr` process
    #' @param code R code to execute
    #' @param timeout_ms Timeout in milliseconds (default: 30000)
    #' @param capture_output Whether to capture output (default: TRUE)
    #' @return List with result, output, error, and `execution_mode`.
    #'   `execution_mode` is always `"sandbox_exec"` for this computer-layer path,
    #'   which does not persist values into a live `ChatSession$get_envir()`.
    execute_r_code = function(code, timeout_ms = 30000, capture_output = TRUE) {
      # Log execution
      private$log_execution("execute_r_code", list(code_length = nchar(code)))

      # Check sandbox restrictions: hard blocklist first, then the approval gate
      # (the subprocess can still touch the filesystem and network, so strict
      # mode requires explicit approval for arbitrary R just like bash).
      if (self$sandbox_mode == "strict") {
        violation <- private$check_code_violation(code)
        if (!is.null(violation)) {
          return(list(
            result = NULL,
            output = "",
            error = TRUE,
            message = paste("Sandbox violation:", violation),
            execution_mode = "sandbox_exec"
          ))
        }
        if (!private$request_approval("execute_r_code", code)) {
          return(list(
            result = NULL,
            output = "",
            error = TRUE,
            message = paste(
              "Sandbox approval required: execute_r_code is disabled under strict",
              "mode unless an approval callback allows it. Provide `approval_fn`",
              "or use sandbox_mode = \"permissive\"."
            ),
            execution_mode = "sandbox_exec"
          ))
        }
      }

      # The subprocess must not inherit the parent's credentials unless opted in
      # (mirrors r_eval's issue #26 hardening): scrub sensitive env vars and pass
      # --no-environ so a scrubbed key can't be re-read from .Renviron.
      subprocess_env <- r_eval_build_env(share_credentials = self$share_credentials)
      subprocess_cmdargs <- if (isTRUE(self$share_credentials)) {
        c("--slave", "--no-save", "--no-restore")
      } else {
        c("--slave", "--no-save", "--no-restore", "--no-environ")
      }

      # Execute in isolated process
      result <- tryCatch(
        {
          before_files <- private$list_files_snapshot()
          callr::r(
            function(code_str, wd) {
              setwd(wd)
              state <- new.env(parent = emptyenv())
              state$messages <- character(0)
              state$warnings <- character(0)
              value <- NULL
              visible <- FALSE

              output <- utils::capture.output(
                withCallingHandlers(
                  {
                    evaluated <- withVisible(eval(parse(text = code_str), envir = globalenv()))
                    value <- evaluated$value
                    visible <- isTRUE(evaluated$visible)
                    if (isTRUE(evaluated$visible)) {
                      print(evaluated$value)
                    }
                  },
                  message = function(m) {
                    state$messages <- c(state$messages, trimws(conditionMessage(m)))
                    invokeRestart("muffleMessage")
                  },
                  warning = function(w) {
                    state$warnings <- c(state$warnings, trimws(conditionMessage(w)))
                    invokeRestart("muffleWarning")
                  }
                ),
                type = "output"
              )

              list(
                result = value,
                visible = visible,
                output = output,
                messages = state$messages,
                warnings = state$warnings
              )
            },
            args = list(
              code_str = code,
              wd = self$working_dir
            ),
            timeout = timeout_ms / 1000,
            show = FALSE,
            error = "stack",
            env = subprocess_env,
            cmdargs = subprocess_cmdargs
          )
        },
        error = function(e) {
          return(list(
            result = NULL,
            output = "",
            error = TRUE,
            message = conditionMessage(e),
            execution_mode = "sandbox_exec"
          ))
        }
      )

      # Format result
      if (is.list(result) && !is.null(result$error)) {
        result
      } else {
        output_lines <- if (isTRUE(capture_output)) {
          c(
            if (!is.null(result$output)) result$output else character(0),
            if (length(result$messages)) paste0("Message: ", result$messages) else character(0),
            if (length(result$warnings)) paste0("Warning: ", result$warnings) else character(0)
          )
        } else {
          character(0)
        }

        if (!length(output_lines)) {
          output_lines <- "(Code executed successfully with no printed output)"
        }

        list(
          result = result$result,
          output = output_lines,
          error = FALSE,
          messages = result$messages %||% character(0),
          warnings = result$warnings %||% character(0),
          created_files = private$diff_created_files(before_files),
          execution_mode = "sandbox_exec"
        )
      }
    },

    #' @description
    #' Get execution log
    #' @return List of logged executions
    get_log = function() {
      self$execution_log
    },

    #' @description
    #' Clear execution log
    clear_log = function() {
      self$execution_log <- list()
      invisible(self)
    }
  ),
  private = list(
    list_files_snapshot = function() {
      tryCatch(computer_file_snapshot(self$working_dir), error = function(e) NULL)
    },

    diff_created_files = function(before_files) {
      if (is.null(before_files)) return(character(0))
      after_files <- private$list_files_snapshot()
      if (is.null(after_files)) return(character(0))
      setdiff(after_files, before_files)
    },

    read_text_file = function(path, encoding = "UTF-8") {
      bytes <- readBin(path, what = "raw", n = file.info(path)$size %||% 0L)
      if (any(bytes == as.raw(0))) {
        stop("File contains NUL bytes and appears to be binary; cannot decode as text.")
      }
      text <- if (length(bytes) == 0L) "" else rawToChar(bytes, multiple = FALSE)

      normalize_lines <- function(decoded) {
        decoded <- sub("\\r\\n$|\\n$|\\r$", "", decoded, perl = TRUE)
        decoded <- gsub("\r\n", "\n", decoded, fixed = TRUE)
        gsub("\r", "\n", decoded, fixed = TRUE)
      }

      guessed <- character(0)
      if (requireNamespace("readr", quietly = TRUE)) {
        guessed <- tryCatch(
          readr::guess_encoding(bytes)$encoding,
          error = function(e) character(0)
        )
      }

      try_encodings <- unique(c(
        encoding,
        guessed,
        "UTF-8",
        "GB18030",
        "GBK",
        "BIG5",
        "SJIS",
        "EUC-JP",
        "latin1",
        "CP1252"
      ))

      for (enc in try_encodings) {
        if (!is.character(enc) || length(enc) != 1L || !nzchar(enc) || enc %in% c("UTF-8-BOM", "native.enc")) {
          next
        }
        decoded <- tryCatch(
          iconv(text, from = enc, to = "UTF-8", sub = NA_character_),
          error = function(e) NA_character_
        )
        if (!is.na(decoded) && validUTF8(decoded)) {
          return(normalize_lines(decoded))
        }
      }

      stop("Unable to decode file as UTF-8 text.")
    },

    #' Check bash command for sandbox violations
    check_bash_violation = function(command) {
      # Strict mode: block dangerous commands
      dangerous_patterns <- c(
        "rm -rf /",
        "dd if=",
        "mkfs",
        ":\\(\\)\\{\\s*:|:&\\s*\\};:", # Fork bomb (escaped for TRE)
        "curl.*\\|.*bash", # Pipe to bash
        "wget.*\\|.*bash"
      )

      for (pattern in dangerous_patterns) {
        if (grepl(pattern, command, ignore.case = TRUE)) {
          return(paste("Dangerous command pattern:", pattern))
        }
      }

      NULL
    },

    #' Log execution
    log_execution = function(operation, details) {
      entry <- list(
        timestamp = Sys.time(),
        operation = operation,
        details = details
      )
      self$execution_log <- c(self$execution_log, list(entry))
    },

    # Lexically resolve "." and ".." WITHOUT touching the filesystem, so a
    # non-existent target like "wd/../escape" collapses to "escape".
    # normalizePath(mustWork = FALSE) does NOT collapse ".." for paths whose
    # leaf does not exist, which is what let strict-mode writes escape.
    normalize_within = function(path) {
      path <- gsub("\\\\", "/", path %||% "")
      drive <- ""
      if (grepl("^[A-Za-z]:", path)) {
        drive <- substr(path, 1L, 2L)
        path <- substr(path, 3L, nchar(path))
      }
      is_abs <- startsWith(path, "/")
      parts <- Filter(
        function(p) nzchar(p) && !identical(p, "."),
        strsplit(path, "/", fixed = TRUE)[[1]]
      )
      out <- character(0)
      for (p in parts) {
        if (identical(p, "..")) {
          if (length(out) && !identical(out[[length(out)]], "..")) {
            out <- out[-length(out)]
          } else if (!is_abs) {
            out <- c(out, "..")
          }
          # ".." above an absolute root is simply dropped
        } else {
          out <- c(out, p)
        }
      }
      paste0(drive, if (is_abs) "/" else "", paste(out, collapse = "/"))
    },

    #' Resolve path (relative to working_dir or absolute), collapsing "." / ".."
    #' lexically so the returned path can be safely boundary-checked.
    resolve_path = function(path) {
      joined <- if (grepl("^/|^[A-Za-z]:", path)) {
        path
      } else {
        file.path(self$working_dir, path)
      }
      private$normalize_within(joined)
    },

    # TRUE when `path` is inside (or equal to) `root`. Uses a trailing-separator
    # boundary so a sibling like "/wd_secrets" does not match root "/wd".
    within_working_dir = function(path, root = self$working_dir) {
      p <- private$normalize_within(path)
      r <- private$normalize_within(root)
      identical(p, r) || startsWith(p, paste0(r, "/"))
    },

    #' Check write path for sandbox violations
    check_write_violation = function(path) {
      # Strict mode: only allow writes within working_dir (boundary-checked).
      if (!private$within_working_dir(path)) {
        return("Write outside working directory not allowed")
      }

      NULL
    },

    # Approval gate for arbitrary-code actions (bash, execute_r_code) under
    # strict mode. permissive/none never gate. In strict, an injected
    # approval_fn decides; with no approver, deny (secure default).
    request_approval = function(action, detail) {
      if (!identical(self$sandbox_mode, "strict")) {
        return(TRUE)
      }
      if (is.function(self$approval_fn)) {
        return(isTRUE(tryCatch(
          self$approval_fn(action, detail, self$working_dir),
          error = function(e) FALSE
        )))
      }
      FALSE
    },

    #' Check R code for sandbox violations
    check_code_violation = function(code) {
      # Strict mode: block dangerous R functions
      dangerous_patterns <- c(
        "system\\(",
        "system2\\(",
        "unlink\\(.*, recursive\\s*=\\s*TRUE",
        "file.remove\\(",
        "Sys.setenv\\("
      )

      for (pattern in dangerous_patterns) {
        if (grepl(pattern, code)) {
          return(paste("Dangerous code pattern:", pattern))
        }
      }

      NULL
    }
  )
)

#' @title Create Computer Tools
#' @description
#' Create atomic tools for computer abstraction layer. These tools provide
#' a small set of primitives that agents can use to perform complex actions.
#'
#' @param computer Computer instance (default: create new)
#' @param working_dir Working directory. Defaults to `tempdir()`.
#' @param sandbox_mode Sandbox mode: "strict", "permissive", or "none"
#' @param approval_fn Optional approval callback for `bash`/`execute_r_code`
#'   under strict mode; see [Computer]'s `approval_fn` field.
#' @param share_credentials Pass parent credentials to the R subprocess (default
#'   `FALSE`); see [Computer]'s `share_credentials` field.
#' @return List of Tool objects
#' @export
create_computer_tools <- function(computer = NULL, working_dir = tempdir(), sandbox_mode = "permissive",
                                   approval_fn = NULL, share_credentials = FALSE) {
  if (is.null(computer)) {
    computer <- Computer$new(
      working_dir = working_dir, sandbox_mode = sandbox_mode,
      approval_fn = approval_fn, share_credentials = share_credentials
    )
  }

  annotate_artifacts <- function(text, paths = character(0)) {
    out <- text
    if (length(paths) > 0) {
      attr(out, "aisdk_artifacts") <- lapply(paths, function(path) {
        list(path = normalizePath(path, winslash = "/", mustWork = FALSE))
      })
    }
    out
  }

  list(
    # Bash tool
    tool(
      name = "bash",
      description = paste(
        "Execute a bash command in the working directory.",
        "Use this to run shell utilities, CLIs, scripts, or any command-line tool.",
        "Returns stdout, stderr, and exit code."
      ),
      parameters = z_object(
        command = z_string("The bash command to execute")
      ),
      execute = function(command) {
        result <- computer$bash(command)
        if (result$error) {
          paste("Error (exit code", result$exit_code, "):\n", result$stderr)
        } else {
          annotate_artifacts(result$stdout, result$created_files %||% character(0))
        }
      },
      layer = "computer"
    ),

    # Read file tool
    tool(
      name = "read_file",
      description = paste(
        "Read the contents of a text file with automatic encoding fallback.",
        "Path can be relative to working directory or absolute.",
        "Returns file contents as UTF-8 text.",
        "If automatic detection fails or output looks garbled, retry with explicit encoding such as GB18030, GBK, latin1, or CP1252."
      ),
      parameters = z_object(
        path = z_string("Path to the file to read"),
        encoding = z_string("Optional source file encoding to try first, for example UTF-8, GB18030, GBK, BIG5, latin1, or CP1252.", nullable = TRUE),
        .required = "path"
      ),
      execute = function(path, encoding = NULL) {
        result <- computer$read_file(path, encoding = encoding %||% "UTF-8")
        if (result$error) {
          result$message
        } else {
          result$content
        }
      },
      layer = "computer"
    ),

    # Write file tool
    tool(
      name = "write_file",
      description = paste(
        "Write content to a file.",
        "Path can be relative to working directory or absolute.",
        "Creates parent directories if needed."
      ),
      parameters = z_object(
        path = z_string("Path to the file to write"),
        content = z_string("Content to write to the file")
      ),
      execute = function(path, content) {
        result <- computer$write_file(path, content)
        if (result$error) {
          result$message
        } else {
          annotate_artifacts(
            paste("Successfully wrote to:", result$path),
            result$created_files %||% character(0)
          )
        }
      },
      layer = "computer"
    ),

    tool(
      name = "edit_file",
      description = paste(
        "Edit a file by replacing an exact text pattern.",
        "Use this for small targeted changes after reading the file.",
        "The pattern must match exactly. By default it must match once."
      ),
      parameters = z_object(
        path = z_string("Path to the file to edit"),
        pattern = z_string("Exact text to replace"),
        replacement = z_string("Replacement text"),
        all = z_boolean("Replace all occurrences instead of requiring a single match")
      ),
      execute = function(path, pattern, replacement, all = FALSE) {
        result <- computer$edit_file(path, pattern, replacement, all = all)
        if (result$error) {
          result$message
        } else {
          annotate_artifacts(
            paste0(
              "Edited file: ", result$path,
              "\nReplacements: ", result$replacements
            ),
            result$created_files %||% character(0)
          )
        }
      },
      layer = "computer"
    ),

    # Execute R code tool
    tool(
      name = "execute_r_code",
      description = paste(
        "Execute R code in an isolated process.",
        "This always runs as sandbox_exec and does not mutate a live ChatSession environment.",
        "Use this to run data analysis, create plots, or perform computations.",
        "Returns the result and any output."
      ),
      parameters = z_object(
        code = z_string("R code to execute")
      ),
      execute = function(code) {
        result <- computer$execute_r_code(code)
        if (result$error) {
          paste("Error:", result$message)
        } else {
          annotate_artifacts(
            structure(
            paste("Result:", paste(result$output, collapse = "\n")),
            aisdk_messages = result$messages %||% character(0),
            aisdk_warnings = result$warnings %||% character(0)
            ),
            result$created_files %||% character(0)
          )
        }
      },
      layer = "computer"
    )
  )
}
