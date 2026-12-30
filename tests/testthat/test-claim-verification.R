test_that("every claim must match its own evidence rule in full", {
  checks <- list(observed = "Group A led by two.", scope = function(x) x == "One period only.")
  good <- "[observed] Group A led by two.\n[scope] One period only."
  v <- verify_claims(good, checks)
  expect_true(isTRUE(v))
  expect_identical(attr(v, "claim_audit")$status, rep("supported", 2))
  for (bad in c("", NA_character_, "   ", "One period only.", "[scope] One period only.",
                paste(good, "because B was excluded."), paste0(good, "\nExtra"),
                sub("Group A", "Group B", good), paste0(good, "\n[scope] One period only."),
                sub("observed", "fabricated", good), sub("scope", "observed", good),
                paste(rep(good, 100), collapse = "\n"), strrep("a", 32769))) {
    expect_false(isTRUE(verify_claims(bad, checks)))
  }
  expect_true(isTRUE(verify_claims("[scope] One period only.", checks, "scope")))
  v <- verify_claims("[private] raw statement", checks)
  expect_false(grepl("private|raw statement", paste(capture.output(str(v)), collapse = "")))
  expect_error(verify_claims(good, list(a = "b", a = "a")), "unique")
  expect_error(verify_claims(good, checks, "unknown"), "known")
  expect_error(verify_claims(good, list(scope = function(x) NA)), "TRUE")
})
