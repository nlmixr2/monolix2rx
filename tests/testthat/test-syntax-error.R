# Pins what monolix2rxSyntaxError() prints for a syntax error: the header, the
# lines before the error, the highlighted line with its caret, and the lines
# after the last error.  The error message itself is pinned in
# test-mem-rc-dup-str.R.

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

test_that("a report shows each source line once, with its own number", {
  # the first error's line is not printed again before the second error, and
  # the lines after the last error, an empty one included, are numbered from
  # the line below it
  .rep <- .syntaxErrorReport("x = 1\n) y = 2\n) z = 3\nw = 4\n\nv = 5")
  expect_s3_class(.rep$err, "error")
  expect_identical(.rep$out, c(
    "[LONGITUDINAL] EQUATION: syntax error:",
    strrep("=", 80),
    ":001: x = 1",
    "",
    "[LONGITUDINAL] EQUATION: syntax error:",
    ":002: ) y = 2",
    "      ^",
    "",
    "[LONGITUDINAL] EQUATION: syntax error:",
    ":003: ) z = 3",
    "      ^",
    ":004: w = 4",
    ":005: ",
    ":006: v = 5",
    strrep("=", 80)
  ))
})

test_that("a translation error report has its header and the whole record", {
  .rep <- .syntaxErrorReport("x = 1\ny = inftDose\nz = 2")
  expect_identical(conditionMessage(.rep$err),
                   "'inftDose' Monolix declaration not supported in translation")
  expect_identical(.rep$out, c(
    "[LONGITUDINAL] EQUATION: syntax error:",
    strrep("=", 80),
    ":ERR: 'inftDose' Monolix declaration not supported in translation:",
    "",
    ":001: x = 1",
    ":002: y = inftDose",
    ":003: z = 2",
    strrep("=", 80)
  ))
})
