# ---------------------------------------------------------------------------
# Observed cells must come back exactly.
#
# The engine ingests float32, so an observed numeric value returns as the
# binary32 round-trip of the input (relative change ~6e-8). These tests pin
# the restoration path that repairs it.
# ---------------------------------------------------------------------------

test_that("restore_observed replaces observed cells and leaves imputed ones", {
  orig <- data.frame(X1 = c(1.5, NA, 3.5), X2 = c(2, 4, 6))
  imputed <- data.frame(X1 = c(9.9, 7.7, 9.9), X2 = c(9.9, 9.9, 9.9))
  out <- restore_observed(imputed, orig)
  expect_equal(out$X1, c(1.5, 7.7, 3.5))   # row 2 was missing: imputed kept
  expect_equal(out$X2, c(2, 4, 6))         # fully observed: all restored
})

test_that("restore_observed is bit-exact against a float32 round-trip", {
  as_float32 <- function(x) readBin(writeBin(x, raw(), size = 4), "double",
                                    size = 4, n = length(x))
  set.seed(1)
  orig <- data.frame(big = rnorm(50) * 1000)
  # what the server would hand back: the float32 round-trip
  imputed <- data.frame(big = as_float32(orig$big))
  expect_false(identical(imputed$big, orig$big))       # lossy as received
  out <- restore_observed(imputed, orig)
  expect_identical(out$big, orig$big)                  # exact after restore
})

test_that("restore_observed handles factor columns", {
  orig <- data.frame(g = factor(c("a", NA, "c"), levels = c("a","b","c")))
  imputed <- data.frame(g = factor(c("b","b","b"), levels = c("a","b","c")))
  out <- restore_observed(imputed, orig)
  expect_equal(as.character(out$g), c("a","b","c"))
  expect_equal(levels(out$g), c("a","b","c"))
})

test_that("restore_observed rejects a mismatched frame", {
  imputed <- data.frame(X1 = c(1, 2, 3))
  expect_error(restore_observed(imputed, data.frame(X1 = c(1, 2))), "rows")
  expect_error(restore_observed(imputed, data.frame(Z = c(1, 2, 3))),
               "shares no column names")
})

test_that("midas_transform(data =) restores observed cells", {
  fake_server_running()
  on.exit(reset_server_state())
  orig <- data.frame(X1 = c(1.5, NA, 3.5), X2 = c(2, 4, 6))

  call_count <- 0L
  mock_resp <- function(req) {
    call_count <<- call_count + 1L
    body <- if (call_count == 1L) {
      list(model_id = "mod-1", m = 1, n_rows = 3, n_cols = 2)
    } else {
      list(model_id = "mod-1", index = 0L, columns = list("X1", "X2"),
           data = list(list(9.9, 9.9), list(7.7, 9.9), list(9.9, 9.9)))
    }
    httr2::response(status_code = 200L,
                    headers = list("Content-Type" = "application/json"),
                    body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE)))
  }

  httr2::with_mocked_responses(mock_resp, {
    plain <- midas_transform("mod-1", m = 1L)
  })
  call_count <- 0L
  httr2::with_mocked_responses(mock_resp, {
    kept <- midas_transform("mod-1", m = 1L, data = orig)
  })

  expect_equal(plain[[1]]$X1, c(9.9, 7.7, 9.9))   # unrestored: server values
  expect_equal(kept[[1]]$X1, c(1.5, 7.7, 3.5))    # restored, imputation kept
  expect_equal(kept[[1]]$X2, c(2, 4, 6))
})

test_that("midas() restores observed cells without being asked", {
  fake_server_running()
  on.exit(reset_server_state())
  orig <- data.frame(X1 = c(1.5, NA), X2 = c(2, 4))
  mock_resp <- mock_json_response(list(
    model_id = "mod-2", m = 2, columns = list("X1", "X2"),
    imputations = list(
      list(list(9.9, 9.9), list(7.7, 9.9)),
      list(list(9.9, 9.9), list(8.8, 9.9))
    )
  ))
  httr2::with_mocked_responses(mock_resp, {
    res <- midas(orig, m = 2L, epochs = 1L)
  })
  expect_equal(res$imputations[[1]]$X1, c(1.5, 7.7))
  expect_equal(res$imputations[[2]]$X1, c(1.5, 8.8))
  expect_equal(res$imputations[[1]]$X2, c(2, 4))
})
