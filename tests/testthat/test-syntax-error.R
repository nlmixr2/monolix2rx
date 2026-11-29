# Pins what monolix2rxSyntaxError() prints for a syntax error: the header, the
# lines before the error, and the highlighted line with its caret.  The error
# message itself is pinned in test-mem-rc-dup-str.R.

.syntaxErrorReport <- function(text) {
  .out <- capture.output(.err <- tryCatch(.equation(text, .pk("")), error = function(e) e))
  .Call(`_monolix2rx_r_parseFree`)
  list(out = .out, err = .err)
}

test_that("a syntax error report prints the same lines every time", {
  .expected <- c(
    "[LONGITUDINAL] EQUATION: syntax error:",
    strrep("=", 80),
    ":001: x = 1",
    "",
    "[LONGITUDINAL] EQUATION: syntax error:",
    ":002: y = *",
    "          ^",
    strrep("=", 80)
  )
  .first <- .syntaxErrorReport("x = 1\ny = *")
  expect_s3_class(.first$err, "error")
  expect_identical(.first$out, .expected)
  # an earlier failed parse does not change the report
  expect_s3_class(.syntaxErrorReport(strrep("x = *\n", 5L))$err, "error")
  .again <- .syntaxErrorReport("x = 1\ny = *")
  expect_identical(.again$out, .expected)
})
