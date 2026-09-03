# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

#' Extract model ID from a string or fitted model object
#'
#' Accepts either a bare character model ID or a list with a `$model_id`
#' element (as returned by [midas_fit()] or [midas()]).
#'
#' @param x A character string or a list with a `$model_id` element.
#' @return Character model ID.
#' @keywords internal
extract_model_id <- function(x) {
  if (is.character(x)) return(x)
  if (is.list(x) && !is.null(x$model_id)) return(x$model_id)
  rlang::abort(
    paste0(
      "`model_id` must be a character string or a list with a `$model_id` ",
      "element (as returned by midas_fit() or midas())."
    )
  )
}

#' Convert an all-numeric data frame to a nested list suitable for JSON
#'
#' The `/fit` and `/complete` endpoints accept numbers only. Categorical data
#' must go through the parquet transport instead (see [midas_fit()]), which
#' preserves column types; this helper therefore validates that it has been
#' handed numeric data rather than silently coercing.
#'
#' @param x A matrix or data frame with numeric / logical columns only.
#' @return A nested list of rows.
#' @keywords internal
to_nested_list <- function(x) {
  x <- as.data.frame(x)
  bad <- names(x)[!vapply(x, function(v) is.numeric(v) || is.logical(v), logical(1))]
  if (length(bad)) {
    rlang::abort(
      paste0(
        "Internal error: to_nested_list() received non-numeric column(s): ",
        paste(bad, collapse = ", "), ". Categorical data must use the parquet ",
        "transport."
      )
    )
  }
  x <- as.matrix(x)
  lapply(seq_len(nrow(x)), function(i) {
    row <- unname(as.list(x[i, ]))
    lapply(row, function(v) if (is.na(v)) NULL else v)
  })
}

#' Does a data frame contain categorical columns?
#'
#' Factor, character and logical columns are all treated as categorical: the
#' MIDAS engine models them with a softmax (multi-level) or binary head.
#'
#' @param data A data frame.
#' @return `TRUE` if any column is a factor, character or logical.
#' @keywords internal
has_categorical <- function(data) {
  any(vapply(data, function(v) is.factor(v) || is.character(v) || is.logical(v),
             logical(1)))
}

#' Coerce categorical columns to factor for the parquet transport
#'
#' `arrow` writes a factor as a dictionary-typed column, which `pandas` reads
#' back as a `category` dtype; that is what makes the MIDAS engine give the
#' column a softmax head. Bare character and logical columns are written as
#' plain strings/booleans, which the engine rejects, so they are converted to
#' factors here.
#'
#' @param data A data frame.
#' @return The data frame with character and logical columns coerced to factor.
#' @keywords internal
prepare_categorical <- function(data) {
  for (j in names(data)) {
    v <- data[[j]]
    if (is.character(v) || is.logical(v)) data[[j]] <- factor(v)
  }
  data
}

#' Record the column types of the user's data
#'
#' The server returns imputed categorical values as level strings. Capturing
#' the input types lets [midas_transform()] hand back a data frame with the
#' same column classes (and factor levels) the user supplied.
#'
#' @param data A data frame.
#' @return A named list of per-column type descriptors.
#' @keywords internal
capture_col_meta <- function(data) {
  lapply(data, function(v) {
    if (is.factor(v)) {
      list(type = "factor", levels = levels(v), ordered = is.ordered(v))
    } else if (is.character(v)) {
      list(type = "character")
    } else if (is.logical(v)) {
      list(type = "logical")
    } else if (is.integer(v)) {
      list(type = "integer")
    } else {
      list(type = "numeric")
    }
  })
}

#' Registry of column metadata, keyed by model id
#'
#' [midas_transform()] may be called with a bare model id, so the types
#' captured at fit time are stashed here rather than only on the fit object.
#' @keywords internal
midas_col_meta_registry <- new.env(parent = emptyenv())

#' @keywords internal
set_col_meta <- function(model_id, meta) {
  assign(model_id, meta, envir = midas_col_meta_registry)
  invisible(meta)
}

#' @keywords internal
get_col_meta <- function(model_id) {
  if (!is.character(model_id) || !nzchar(model_id)) return(NULL)
  if (exists(model_id, envir = midas_col_meta_registry, inherits = FALSE)) {
    get(model_id, envir = midas_col_meta_registry, inherits = FALSE)
  } else {
    NULL
  }
}

#' Restore the column types the user supplied
#'
#' @param df A data frame of returned values.
#' @param meta Column metadata from [capture_col_meta()], or `NULL`.
#' @return `df` with columns coerced back to their original classes.
#' @keywords internal
restore_col_types <- function(df, meta) {
  if (is.null(meta)) return(df)
  for (j in intersect(names(df), names(meta))) {
    m <- meta[[j]]
    v <- df[[j]]
    df[[j]] <- switch(
      m$type,
      factor = factor(as.character(v), levels = m$levels,
                      ordered = isTRUE(m$ordered)),
      character = as.character(v),
      logical = as.logical(as.character(v)),
      integer = as.integer(round(as.numeric(v))),
      numeric = as.numeric(v),
      v
    )
  }
  df
}

#' Restore the observed cells of the user's data exactly
#'
#' The engine ingests data as float32 (`midas2/dataset.py`), and writes
#' observed cells straight back from that downcast copy, so an observed
#' numeric value returns as the binary32 round-trip of what was supplied --
#' a relative change of about 6e-8, which on data of order 1000 is a visible
#' 1e-4. Nothing is being re-estimated: the intent is that observed cells are
#' untouched, and this restores them bit-exactly from the original frame.
#'
#' Categorical cells already round-trip exactly (they travel as level
#' strings), so they are unaffected; they are restored here too so that the
#' guarantee is uniform across column types.
#'
#' @param imputed A completed data frame returned by the server.
#' @param data The original data frame passed to [midas_fit()].
#' @return `imputed`, with every cell that was observed in `data` replaced by
#'   its original value.
#' @keywords internal
restore_observed <- function(imputed, data) {
  if (nrow(imputed) != nrow(data)) {
    rlang::abort(
      paste0("`data` has ", nrow(data), " rows but the imputations have ",
             nrow(imputed), ". `data` must be the frame passed to midas_fit().")
    )
  }
  shared <- intersect(names(imputed), names(data))
  if (!length(shared)) {
    rlang::abort(
      "`data` shares no column names with the imputations. `data` must be the frame passed to midas_fit()."
    )
  }
  for (j in shared) {
    keep <- !is.na(data[[j]])
    if (any(keep)) imputed[[j]][keep] <- data[[j]][keep]
  }
  imputed
}

#' POST JSON and return parsed body
#' @param path API path.
#' @param body List to send as JSON.
#' @param timeout Request timeout in seconds.
#' @param simplify Passed to `httr2::resp_body_json()` as `simplifyVector`.
#'   Use `FALSE` for table responses so that per-column JSON types survive.
#' @return Parsed JSON response as a list.
#' @keywords internal
post_json <- function(path, body, timeout = 600, simplify = TRUE) {
  resp <- base_req(path) |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_timeout(timeout) |>
    httr2::req_perform()
  httr2::resp_body_json(resp, simplifyVector = simplify)
}

#' GET and return parsed body
#' @param path API path.
#' @param timeout Request timeout in seconds.
#' @param simplify Passed to `httr2::resp_body_json()` as `simplifyVector`.
#' @return Parsed JSON response as a list.
#' @keywords internal
get_json <- function(path, timeout = 60, simplify = TRUE) {
  resp <- base_req(path) |>
    httr2::req_timeout(timeout) |>
    httr2::req_perform()
  httr2::resp_body_json(resp, simplifyVector = simplify)
}

#' Parse a JSON table response into a data.frame
#'
#' Builds the frame column by column from the unsimplified JSON body. The
#' previous implementation went through `do.call(rbind, ...)`, which produces a
#' character matrix as soon as one column is non-numeric and so returned every
#' column -- including numeric ones -- as character.
#'
#' @param res List with `data` and `columns` elements, parsed with
#'   `simplifyVector = FALSE`.
#' @param meta Optional column metadata from [capture_col_meta()].
#' @return A data frame with per-column types preserved.
#' @keywords internal
parse_table <- function(res, meta = NULL) {
  cols <- unlist(res$columns, use.names = FALSE)
  rows <- res$data

  if (is.matrix(rows)) {
    # already simplified by jsonlite (all columns shared a type)
    df <- as.data.frame(rows, stringsAsFactors = FALSE)
  } else if (is.data.frame(rows)) {
    df <- rows
  } else {
    n <- length(rows)
    cells <- lapply(seq_along(cols), function(j) {
      vals <- lapply(rows, function(r) {
        v <- r[[j]]
        if (is.null(v)) NA else v
      })
      # keep the column atomic and typed: numeric stays numeric, strings stay
      # strings, and an all-NA column stays logical NA
      if (all(vapply(vals, function(v) is.numeric(v) || is.na(v), logical(1)))) {
        as.numeric(unlist(lapply(vals, function(v) if (is.na(v[1])) NA_real_ else v)))
      } else {
        as.character(unlist(lapply(vals, function(v) if (is.na(v[1])) NA_character_ else as.character(v))))
      }
    })
    df <- as.data.frame(cells, stringsAsFactors = FALSE)
    if (n == 0L) df <- as.data.frame(matrix(nrow = 0, ncol = length(cols)))
  }
  colnames(df) <- cols
  restore_col_types(df, meta)
}


#' Check that arrow is available for the parquet transport
#'
#' @param categorical Logical. `TRUE` when arrow is needed because the data
#'   contain categorical columns (rather than merely being large).
#' @return Invisibly `TRUE`, or throws an error.
#' @keywords internal
check_arrow_available <- function(categorical) {
  if (rlang::is_installed("arrow")) return(invisible(TRUE))
  if (categorical) {
    rlang::abort(
      paste0(
        "Categorical columns require the 'arrow' package.\n",
        "The MIDAS server's JSON endpoint accepts numeric values only, so ",
        "factor, character and logical columns are sent as Parquet, which ",
        "preserves their type and lets the engine fit a softmax head.\n",
        "Install it with: install.packages(\"arrow\")"
      ),
      class = "rMIDAS2_arrow_missing"
    )
  }
  rlang::abort(
    paste0("Data with more than 100,000 rows require the 'arrow' package. ",
           "Install it with: install.packages(\"arrow\")"),
    class = "rMIDAS2_arrow_missing"
  )
}

#' Send a data frame to a parquet endpoint as multipart form data
#'
#' @param path API path (`"/fit_parquet"` or `"/complete_parquet"`).
#' @param data A data frame, already passed through [prepare_categorical()].
#' @param params Named list of form fields (all coerced to character).
#' @param timeout Request timeout in seconds.
#' @return Parsed JSON response.
#' @keywords internal
post_parquet <- function(path, data, params, timeout = 600) {
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp), add = TRUE)
  arrow::write_parquet(data, tmp)
  fields <- lapply(params, function(v) if (is.null(v)) "" else as.character(v))
  parts <- c(list(file = curl::form_file(tmp, type = "application/octet-stream")),
             fields)
  req <- do.call(httr2::req_body_multipart, c(list(base_req(path)), parts)) |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(body = function(resp) {
      tryCatch({
        detail <- httr2::resp_body_json(resp)$detail
        if (is.character(detail)) detail else paste(unlist(detail), collapse = "; ")
      }, error = function(e) NULL)
    })
  httr2::resp_body_json(httr2::req_perform(req), simplifyVector = TRUE)
}

#' Assemble the shared training form fields
#' @keywords internal
train_params <- function(hidden_layers, dropout_prob, epochs, batch_size, lr,
                         corrupt_rate, num_adj, cat_adj, bin_adj, pos_adj,
                         omit_first, seed) {
  list(
    hidden_layers = paste(hidden_layers, collapse = ","),
    dropout_prob = dropout_prob, epochs = epochs, batch_size = batch_size,
    lr = lr, corrupt_rate = corrupt_rate, num_adj = num_adj, cat_adj = cat_adj,
    bin_adj = bin_adj, pos_adj = pos_adj, omit_first = omit_first,
    seed = if (is.null(seed)) "" else seed
  )
}


# ---------------------------------------------------------------------------
# Fit
# ---------------------------------------------------------------------------

#' Fit a MIDAS model
#'
#' Sends data to the server and fits a MIDAS denoising autoencoder.
#'
#' @section Column types:
#' Numeric columns are sent as numbers. Factor, character and logical columns
#' are categorical: they are sent via Parquet, which preserves their type so
#' that the engine fits a softmax head over the levels of a multi-level factor
#' and a binary head over a two-level one. Character and logical columns are
#' converted to factors on the way out. The Parquet transport requires the
#' `arrow` package; without it, data containing categorical columns raise an
#' error rather than being silently mangled.
#'
#' @section Choosing `dropout_prob`:
#' The default of 0.5 suits wide data with many columns. On narrow frames --
#' fewer than roughly 15 columns -- it removes most of the signal available to
#' reconstruct each cell, and a smaller value (around 0.2) can substantially
#' improve reconstruction accuracy. `corrupt_rate` is generally best left at
#' its default. If imputations on a narrow data set look poor, lower
#' `dropout_prob` before changing anything else.
#'
#' @param data A data frame (may contain `NA` for missing values).
#' @param hidden_layers Integer vector of hidden layer sizes
#'   (default `c(256, 128, 64)`).
#' @param dropout_prob Numeric. Dropout probability (default 0.5). See
#'   "Choosing `dropout_prob`" above.
#' @param epochs Integer. Number of training epochs (default 75).
#' @param batch_size Integer. Mini-batch size (default 64).
#' @param lr Numeric. Learning rate (default 0.001).
#' @param corrupt_rate Numeric. Corruption rate for denoising (default 0.8).
#' @param num_adj Numeric. Loss multiplier for numeric columns (default 1).
#' @param cat_adj Numeric. Loss multiplier for categorical columns (default 1).
#' @param bin_adj Numeric. Loss multiplier for binary columns (default 1).
#' @param pos_adj Numeric. Loss multiplier for positive columns (default 1).
#' @param omit_first Logical. Omit first column from encoder input
#'   (default `FALSE`).
#' @param seed Integer. Random seed (default 89).
#' @param ... Arguments forwarded to [ensure_server()].
#'
#' @return A list with `model_id`, `n_rows`, `n_cols`, `col_types` and
#'   `col_meta` (the column types of `data`, used by [midas_transform()] to
#'   return imputations with the classes you supplied).
#'
#' @examples
#' \dontrun{
#' df <- data.frame(X1 = rnorm(200), X2 = rnorm(200), X3 = rnorm(200))
#' df$X2[sample(200, 40)] <- NA
#' fit <- midas_fit(df, epochs = 10L)
#' fit$model_id
#'
#' # categorical columns are supported directly
#' df$grp <- factor(sample(c("a", "b", "c"), 200, TRUE))
#' df$grp[sample(200, 30)] <- NA
#' fit2 <- midas_fit(df, epochs = 10L)
#' fit2$col_types
#' }
#' @export
midas_fit <- function(data, hidden_layers = c(256L, 128L, 64L),
                      dropout_prob = 0.5, epochs = 75L, batch_size = 64L,
                      lr = 0.001, corrupt_rate = 0.8,
                      num_adj = 1, cat_adj = 1, bin_adj = 1, pos_adj = 1,
                      omit_first = FALSE, seed = 89L, ...) {
  data <- as.data.frame(data)
  ensure_server(...)

  meta <- capture_col_meta(data)
  categorical <- has_categorical(data)
  use_parquet <- categorical || nrow(data) > 100000L

  rlang::inform(paste0("Training MIDAS model (", epochs, " epochs)..."))
  if (use_parquet) {
    check_arrow_available(categorical)
    res <- post_parquet(
      "/fit_parquet", prepare_categorical(data),
      train_params(hidden_layers, dropout_prob, epochs, batch_size, lr,
                   corrupt_rate, num_adj, cat_adj, bin_adj, pos_adj,
                   omit_first, seed)
    )
  } else {
    body <- list(
      data = to_nested_list(data),
      columns = colnames(data),
      hidden_layers = as.list(hidden_layers),
      dropout_prob = dropout_prob,
      epochs = epochs,
      batch_size = batch_size,
      lr = lr,
      corrupt_rate = corrupt_rate,
      num_adj = num_adj,
      cat_adj = cat_adj,
      bin_adj = bin_adj,
      pos_adj = pos_adj,
      omit_first = omit_first,
      verbose = FALSE,
      seed = seed
    )
    res <- post_json("/fit", body, timeout = 600)
  }
  rlang::inform("Training complete.")

  if (!is.null(res$model_id)) set_col_meta(res$model_id, meta)
  res$col_meta <- meta
  res
}


# ---------------------------------------------------------------------------
# Transform
# ---------------------------------------------------------------------------

#' Generate multiple imputations
#'
#' Generates `m` imputed datasets from a fitted MIDAS model.
#'
#' @section Observed values:
#' The imputation engine ingests data as float32, and returns observed cells
#' from that downcast copy rather than re-estimating them. An observed numeric
#' value therefore comes back as the binary32 round-trip of what you supplied
#' -- a relative change of roughly 6e-8, which is invisible on standardised
#' covariates but is a change of about 1e-4 on data of order 1000. Pass the
#' original frame as `data` to have observed cells restored exactly.
#' [midas()] does this automatically, since it is given the data.
#'
#' @param model_id A character model ID, or a fitted model object (list with
#'   a `$model_id` element) as returned by [midas_fit()] or [midas()].
#' @param m Integer. Number of imputations (default 5).
#' @param data Optional. The data frame passed to [midas_fit()]. When
#'   supplied, every cell that was observed in `data` is restored to its
#'   original value, so only missing cells differ from the input. Must have
#'   the same number of rows as the data the model was fitted to.
#' @param ... Arguments forwarded to [ensure_server()].
#'
#' @return A list of `m` data frames, each with imputed values. Columns are
#'   returned with the classes supplied to [midas_fit()], including factor
#'   levels and ordering.
#'
#' @examples
#' \dontrun{
#' df <- data.frame(X1 = rnorm(200), X2 = rnorm(200))
#' df$X1[sample(200, 40)] <- NA
#' fit <- midas_fit(df, epochs = 10L)
#' imps <- midas_transform(fit, m = 10)
#' head(imps[[1]])
#'
#' # restore observed cells exactly
#' imps <- midas_transform(fit, m = 10, data = df)
#' identical(imps[[1]]$X2[!is.na(df$X2)], df$X2[!is.na(df$X2)])
#' }
#' @export
midas_transform <- function(model_id, m = 5L, data = NULL, ...) {
  # take the metadata off the fit object if we were given one, before it is
  # reduced to a bare id
  meta <- if (is.list(model_id) && !is.null(model_id$col_meta)) model_id$col_meta else NULL
  model_id <- extract_model_id(model_id)
  if (is.null(meta)) meta <- get_col_meta(model_id)
  ensure_server(...)

  # Trigger transform on server
  post_json(
    paste0("/model/", model_id, "/transform"),
    list(m = m),
    timeout = 600
  )

  # Fetch each imputation. simplify = FALSE keeps per-column JSON types, which
  # a simplified character matrix would destroy.
  imps <- vector("list", m)
  for (i in seq_len(m)) {
    res <- get_json(
      paste0("/model/", model_id, "/imputations/", i - 1L),
      timeout = 60, simplify = FALSE
    )
    imps[[i]] <- parse_table(res, meta)
    if (!is.null(data)) imps[[i]] <- restore_observed(imps[[i]], data)
  }
  imps
}


# ---------------------------------------------------------------------------
# All-in-one
# ---------------------------------------------------------------------------

#' Multiple imputation (all-in-one)
#'
#' Convenience function that fits a MIDAS model and generates imputations
#' in a single call. Equivalent to calling [midas_fit()] followed by
#' [midas_transform()].
#'
#' @inheritParams midas_fit
#' @param m Integer. Number of imputations (default 5).
#'
#' @return A list with `model_id` and `imputations` (a list of data frames).
#'   Columns keep the classes of `data`, and cells that were observed in
#'   `data` are returned exactly (see the "Observed values" section of
#'   [midas_transform()]).
#'
#' @examples
#' \dontrun{
#' df <- data.frame(X1 = rnorm(200), X2 = rnorm(200))
#' df$X1[sample(200, 40)] <- NA
#' result <- midas(df, m = 5, epochs = 10)
#' head(result$imputations[[1]])
#' }
#' @export
midas <- function(data, m = 5L, hidden_layers = c(256L, 128L, 64L),
                  dropout_prob = 0.5, epochs = 75L, batch_size = 64L,
                  lr = 0.001, corrupt_rate = 0.8,
                  num_adj = 1, cat_adj = 1, bin_adj = 1, pos_adj = 1,
                  omit_first = FALSE, seed = 89L, ...) {
  data <- as.data.frame(data)
  ensure_server(...)

  meta <- capture_col_meta(data)
  categorical <- has_categorical(data)
  use_parquet <- categorical || nrow(data) > 100000L

  rlang::inform(paste0("Training MIDAS model (", epochs, " epochs)..."))
  if (use_parquet) {
    check_arrow_available(categorical)
    params <- c(list(m = m),
                train_params(hidden_layers, dropout_prob, epochs, batch_size,
                             lr, corrupt_rate, num_adj, cat_adj, bin_adj,
                             pos_adj, omit_first, seed))
    res <- post_parquet("/complete_parquet", prepare_categorical(data), params)
  } else {
    body <- list(
      data = to_nested_list(data),
      columns = colnames(data),
      m = m,
      hidden_layers = as.list(hidden_layers),
      dropout_prob = dropout_prob,
      epochs = epochs,
      batch_size = batch_size,
      lr = lr,
      corrupt_rate = corrupt_rate,
      num_adj = num_adj,
      cat_adj = cat_adj,
      bin_adj = bin_adj,
      pos_adj = pos_adj,
      omit_first = omit_first,
      verbose = FALSE,
      seed = seed
    )
    res <- post_json("/complete", body, timeout = 600, simplify = FALSE)
  }
  rlang::inform("Training complete.")

  if (!is.null(res$model_id)) set_col_meta(unlist(res$model_id)[1], meta)

  cols <- unlist(res$columns, use.names = FALSE)
  raw <- res$imputations
  imp_list <- if (is.array(raw) && length(dim(raw)) == 3L) {
    # simplified 3-D array: [imputation, row, column]
    lapply(seq_len(dim(raw)[1]), function(i) {
      df <- as.data.frame(raw[i, , ], stringsAsFactors = FALSE)
      colnames(df) <- cols
      restore_col_types(df, meta)
    })
  } else {
    lapply(raw, function(imp_data) parse_table(list(data = imp_data,
                                                    columns = cols), meta))
  }
  # midas() was handed the data, so observed cells are restored exactly with
  # no need for the caller to pass them back (see restore_observed()).
  imp_list <- lapply(imp_list, restore_observed, data = data)

  list(model_id = unlist(res$model_id)[1], imputations = imp_list)
}


# ---------------------------------------------------------------------------
# imp_mean
# ---------------------------------------------------------------------------

#' Compute mean imputation
#'
#' Calculates the element-wise mean across all stored imputations for a model.
#'
#' @param model_id A character model ID, or a fitted model object (list with
#'   a `$model_id` element) as returned by [midas_fit()] or [midas()].
#' @param ... Arguments forwarded to [ensure_server()].
#'
#' @return A data frame with the mean imputed values.
#'
#' @examples
#' \dontrun{
#' df <- data.frame(X1 = rnorm(200), X2 = rnorm(200))
#' df$X1[sample(200, 40)] <- NA
#' fit <- midas_fit(df, epochs = 10L)
#' midas_transform(fit, m = 10)
#' mean_df <- imp_mean(fit)
#' }
#' @export
imp_mean <- function(model_id, ...) {
  meta <- if (is.list(model_id) && !is.null(model_id$col_meta)) model_id$col_meta else NULL
  model_id <- extract_model_id(model_id)
  if (is.null(meta)) meta <- get_col_meta(model_id)
  ensure_server(...)

  # An element-wise mean is not defined for a categorical column, and the
  # server cannot compute one. Fail here with an actionable message rather
  # than surfacing an HTTP 500.
  if (!is.null(meta)) {
    cat_cols <- names(meta)[vapply(meta, function(m)
      m$type %in% c("factor", "character", "logical"), logical(1))]
    if (length(cat_cols)) {
      rlang::abort(
        paste0(
          "`imp_mean()` is not defined for categorical columns: ",
          paste(cat_cols, collapse = ", "), ".\n",
          "An element-wise mean over factor levels has no meaning. Use ",
          "`midas_transform()` to obtain the imputed data sets and pool them ",
          "in the way appropriate to your analysis (for regression, see ",
          "`combine()`)."
        ),
        class = "rMIDAS2_imp_mean_categorical"
      )
    }
  }

  res <- post_json(paste0("/model/", model_id, "/imp_mean"), list(),
                   simplify = FALSE)
  parse_table(res, meta)
}


# ---------------------------------------------------------------------------
# Combine (Rubin's rules)
# ---------------------------------------------------------------------------

#' Combine results using Rubin's rules
#'
#' Runs a GLM across all stored imputations and combines the results
#' using Rubin's combination rules for multiple imputation inference.
#'
#' @param model_id A character model ID, or a fitted model object (list with
#'   a `$model_id` element) as returned by [midas_fit()] or [midas()].
#' @param y Character. Name of the outcome variable.
#' @param ind_vars Character vector of independent variable names, or `NULL`
#'   for all non-outcome columns.
#' @param dof_adjust Logical. Apply Barnard-Rubin degrees-of-freedom
#'   adjustment (default `TRUE`).
#' @param incl_constant Logical. Include an intercept (default `TRUE`).
#' @param ... Arguments forwarded to [ensure_server()].
#'
#' @return A data frame with columns `term`, `estimate`, `std.error`,
#'   `statistic`, `df`, and `p.value`.
#'
#' @examples
#' \dontrun{
#' df <- data.frame(Y = rnorm(200), X1 = rnorm(200), X2 = rnorm(200))
#' df$X1[sample(200, 40)] <- NA
#' fit <- midas_fit(df, epochs = 10L)
#' midas_transform(fit, m = 10)
#' results <- combine(fit, y = "Y")
#' results
#' }
#' @export
combine <- function(model_id, y, ind_vars = NULL, dof_adjust = TRUE,
                    incl_constant = TRUE, ...) {
  model_id <- extract_model_id(model_id)
  ensure_server(...)
  body <- list(y = y, dof_adjust = dof_adjust, incl_constant = incl_constant)
  if (!is.null(ind_vars)) body$ind_vars <- as.list(ind_vars)
  res <- post_json(paste0("/model/", model_id, "/combine"), body, timeout = 300,
                   simplify = FALSE)
  # This is a coefficient table, not user data, so no column metadata applies;
  # parse_table() keeps `term` character and the statistics numeric.
  parse_table(res)
}


# ---------------------------------------------------------------------------
# Overimpute diagnostic
# ---------------------------------------------------------------------------

#' Overimputation diagnostic
#'
#' Masks a fraction of observed values, re-imputes them, and computes
#' RMSE to assess imputation quality.
#'
#' @param model_id A character model ID, or a fitted model object (list with
#'   a `$model_id` element) as returned by [midas_fit()] or [midas()].
#' @param mask_frac Numeric. Fraction of observed values to mask (default 0.1).
#' @param m Integer. Number of imputations for the diagnostic (default 5).
#' @param seed Integer or `NULL`. Random seed.
#' @param ... Arguments forwarded to [ensure_server()].
#'
#' @return A list with `rmse` (named numeric vector) and `mean_rmse`.
#'
#' @examples
#' \dontrun{
#' df <- data.frame(X1 = rnorm(200), X2 = rnorm(200))
#' df$X1[sample(200, 40)] <- NA
#' fit <- midas_fit(df, epochs = 10L)
#' diag <- overimpute(fit, mask_frac = 0.1)
#' diag$mean_rmse
#' }
#' @export
overimpute <- function(model_id, mask_frac = 0.1, m = 5L, seed = NULL, ...) {
  model_id <- extract_model_id(model_id)
  ensure_server(...)
  body <- list(mask_frac = mask_frac, m = m)
  if (!is.null(seed)) body$seed <- seed
  post_json(paste0("/model/", model_id, "/overimpute"), body, timeout = 300)
}
