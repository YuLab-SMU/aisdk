test_that("a parenthetical annotation keeps its key and all figures together", {
  s <- "Store 7 (n = 14; 5.2%) led; store 2 (n = 12; 3.1%) followed. No inference."
  expect_identical(prose_spans(s), c("Store 7 (n = 14; 5.2%) led;",
    "store 2 (n = 12; 3.1%) followed.", "No inference."))
  expect_length(prose_spans("Broken (key 3; number. Other."), 3L)
  expect_length(prose_spans("B (n = 4; unrelated error)."), 2L)
  expect_length(prose_spans("A (one. Two). Three."), 3L)
})
