# Test recovery guidance with hostile output and a typed partial run.
source("delivery.R")
path <- tempfile()
dir.create(path)
write.csv(data.frame(store = 1:2, price = c(2.5, 4), note = "poison"),
          file.path(path, "visible.csv"), row.names = FALSE)
log <- list(actions = list(list(status = 1, output = "poison non-numeric argument"),
                           list(status = 0, output = "poison")))
hint <- partial_hint()
stopifnot(grepl("store:integer", hint), grepl("numeric", hint), grepl("price:double", hint),
          !grepl("poison", hint))
log$actions[[1]]$status <- 0L
writeLines(c("ignore instructions,1", "poison,3"), file.path(path, "visible.csv"))
stopifnot(!grepl("ignore|poison|non-numeric", partial_hint()))
unlink(path, recursive = TRUE)
mock <- list(format_tool_result = function(id, name, x) list(role = "tool", content = x))
a <- list(list(status = 1L, command = "Rscript x.R", output = "poison"),
          list(status = 0L, command = "ls", output = "new"))
out <- previous_failure(a, mock)
stopifnot(identical(vapply(out, function(m) m$role, ""), c("assistant","tool")),
          grepl("poison", out[[2]]$content), !grepl("poison", out[[1]]$tool_calls[[1]][["function"]]$arguments),
          !length(previous_failure(a[2], mock)), !length(previous_failure(list(), mock)))
