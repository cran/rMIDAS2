# ---------------------------------------------------------------------------
# Regression tests for column-type handling.
#
# Before 0.2.0 the client sent data through as.matrix(), which coerces a mixed
# data frame to a character matrix, so any frame containing a factor was
# rejected by the server's numeric parser. Returned tables were rebuilt with
# do.call(rbind, ...), which coerced every column -- including numeric ones --
# to character. These tests pin both directions.
# ---------------------------------------------------------------------------

test_that("has_categorical detects factor, character and logical columns", {
  expect_false(has_categorical(data.frame(a = 1:3, b = c(1.5, 2.5, 3.5))))
  expect_true(has_categorical(data.frame(a = 1:3, g = factor(c("x","y","x")))))
  expect_true(has_categorical(data.frame(a = 1:3, s = c("x","y","x"),
                                         stringsAsFactors = FALSE)))
  expect_true(has_categorical(data.frame(a = 1:3, l = c(TRUE, FALSE, TRUE))))
})

test_that("prepare_categorical converts character and logical to factor", {
  d <- data.frame(n = c(1.5, 2.5), s = c("a","b"), l = c(TRUE, FALSE),
                  f = factor(c("p","q")), stringsAsFactors = FALSE)
  out <- prepare_categorical(d)
  expect_true(is.numeric(out$n))
  expect_s3_class(out$s, "factor")
  expect_s3_class(out$l, "factor")
  expect_s3_class(out$f, "factor")
})

test_that("capture_col_meta records classes and factor levels", {
  d <- data.frame(n = 1.5, i = 2L, f = factor("b", levels = c("a","b","c")),
                  s = "x", l = TRUE, stringsAsFactors = FALSE)
  m <- capture_col_meta(d)
  expect_equal(m$n$type, "numeric")
  expect_equal(m$i$type, "integer")
  expect_equal(m$f$type, "factor")
  expect_equal(m$f$levels, c("a","b","c"))
  expect_equal(m$s$type, "character")
  expect_equal(m$l$type, "logical")
})

test_that("restore_col_types round-trips every supported class", {
  d <- data.frame(n = c(1.5, 2.5), i = c(2L, 3L),
                  f = factor(c("b","a"), levels = c("a","b","c")),
                  s = c("x","y"), l = c(TRUE, FALSE), stringsAsFactors = FALSE)
  m <- capture_col_meta(d)
  # as the server hands it back: everything stringified
  chr <- as.data.frame(lapply(d, as.character), stringsAsFactors = FALSE)
  out <- restore_col_types(chr, m)
  expect_true(is.numeric(out$n));  expect_equal(out$n, d$n)
  expect_true(is.integer(out$i));  expect_equal(out$i, d$i)
  expect_s3_class(out$f, "factor")
  expect_equal(levels(out$f), c("a","b","c"))
  expect_equal(as.character(out$f), c("b","a"))
  expect_true(is.character(out$s))
  expect_true(is.logical(out$l));  expect_equal(out$l, d$l)
})

test_that("restore_col_types preserves ordered factors", {
  d <- data.frame(f = factor(c("lo","hi"), levels = c("lo","hi"), ordered = TRUE))
  m <- capture_col_meta(d)
  out <- restore_col_types(data.frame(f = c("lo","hi"), stringsAsFactors = FALSE), m)
  expect_true(is.ordered(out$f))
  expect_equal(levels(out$f), c("lo","hi"))
})

test_that("parse_table keeps numeric columns numeric alongside a character column", {
  # the exact shape that used to return all-character
  res <- list(
    columns = list("num", "grp"),
    data = list(list(1.5, "a"), list(2.5, "b"), list(3.5, "a"))
  )
  out <- parse_table(res)
  expect_true(is.numeric(out$num))
  expect_equal(out$num, c(1.5, 2.5, 3.5))
  expect_true(is.character(out$grp))
  expect_equal(out$grp, c("a","b","a"))
})

test_that("parse_table applies column metadata when supplied", {
  res <- list(columns = list("num", "grp"),
              data = list(list(1.5, "a"), list(2.5, "b")))
  meta <- list(num = list(type = "numeric"),
               grp = list(type = "factor", levels = c("a","b","c"),
                          ordered = FALSE))
  out <- parse_table(res, meta)
  expect_s3_class(out$grp, "factor")
  expect_equal(levels(out$grp), c("a","b","c"))
  expect_true(is.numeric(out$num))
})

test_that("parse_table handles nulls as NA", {
  res <- list(columns = list("a", "b"),
              data = list(list(1.0, "x"), list(NULL, NULL)))
  out <- parse_table(res)
  expect_true(is.na(out$a[2]))
  expect_true(is.na(out$b[2]))
})

test_that("to_nested_list rejects non-numeric input rather than coercing", {
  expect_error(
    to_nested_list(data.frame(a = 1:2, g = factor(c("x","y")))),
    "non-numeric column"
  )
  expect_type(to_nested_list(data.frame(a = c(1, 2), b = c(3, 4))), "list")
})

test_that("check_arrow_available errors informatively without arrow", {
  local_mocked_bindings(is_installed = function(...) FALSE, .package = "rlang")
  expect_error(check_arrow_available(TRUE), class = "rMIDAS2_arrow_missing")
  expect_error(check_arrow_available(TRUE), "arrow")
  expect_error(check_arrow_available(FALSE), class = "rMIDAS2_arrow_missing")
})

test_that("midas_fit errors clearly on categorical data when arrow is absent", {
  fake_server_running()
  on.exit(reset_server_state())
  local_mocked_bindings(is_installed = function(...) FALSE, .package = "rlang")
  d <- data.frame(a = c(1, NA, 3), g = factor(c("x","y","x")))
  expect_error(midas_fit(d, epochs = 1L), class = "rMIDAS2_arrow_missing")
})

test_that("imp_mean refuses categorical columns with an actionable message", {
  fake_server_running()
  on.exit(reset_server_state())
  set_col_meta("mod-cat", list(a = list(type = "numeric"),
                               g = list(type = "factor", levels = c("x","y"))))
  expect_error(imp_mean("mod-cat"), class = "rMIDAS2_imp_mean_categorical")
  expect_error(imp_mean("mod-cat"), "not defined for categorical")
})

test_that("combine returns numeric statistics, not character", {
  fake_server_running()
  on.exit(reset_server_state())
  mock_resp <- mock_json_response(list(
    model_id = "mod-123",
    columns = list("term", "estimate", "std.error", "statistic", "df", "p.value"),
    data = list(list("const", 0.1, 0.05, 2.0, 50.0, 0.05),
                list("X1", 0.3, 0.1, 3.0, 48.0, 0.004))
  ))
  httr2::with_mocked_responses(mock_resp, {
    res <- combine("mod-123", y = "Y")
  })
  expect_true(is.character(res$term))
  expect_true(is.numeric(res$estimate))
  expect_true(is.numeric(res$std.error))
  expect_true(is.numeric(res$p.value))
  expect_equal(res$estimate, c(0.1, 0.3))
})

test_that("midas_fit attaches column metadata and registers it by model id", {
  fake_server_running()
  on.exit(reset_server_state())
  mock_resp <- mock_json_response(list(
    model_id = "mod-meta", n_rows = 3, n_cols = 2,
    col_types = list("num", "num")
  ))
  d <- data.frame(X1 = c(1, NA, 3), X2 = c(2, 4, 6))
  httr2::with_mocked_responses(mock_resp, { res <- midas_fit(d, epochs = 1L) })
  expect_false(is.null(res$col_meta))
  expect_equal(res$col_meta$X1$type, "numeric")
  expect_equal(get_col_meta("mod-meta")$X2$type, "numeric")
})
