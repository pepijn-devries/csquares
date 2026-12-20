#' Expand c-squares with wildcards to all matching c-squares
#'
#' The asterisk (*) can be used as a wildcard, for a compact
#' notation of c-squares. `expand_wildcards` will replace all
#' wild cards with valid combinations of values and expands
#' the compact notation to an explicit notation without
#' wildcards.
#' Check out `vignette("wildcards")` for more details.
#' @param x A `character` string containing c-squares codes with
#' wildcards (asterisk character); or a `data.frame` that contains
#' a column with csquares codes with wildcards
#' @param csquares When `x` is `data.frame` this argument should
#' specify the column name that contains the c-squares codes with wildcards.
#' @inheritDotParams as_csquares
#' @returns Returns a `csquares` object with full notation
#' @author Pepijn de Vries
#' @examples
#' expand_wildcards("1000:*")
#' expand_wildcards("1000:***")
#' expand_wildcards("1000:1**")
#' expand_wildcards("1000:***:*")
#' expand_wildcards(c("1000:*", "1000:***", "1000:1**", "1000:***:*"))
#'
#' expand_wildcards(data.frame(csq = "1000:*", foo = "bar"), csquares = "csq")
#' @family csquares-handlers
#' @export
expand_wildcards <- function(x, csquares, ...) {
  csquares_missing <- missing(csquares)
  prep <- .validate_wildcard_input(x, csquares, csquares_missing)
  copy <- prep$copy
  x <- prep$tbl

  x <-
    x |>
    dplyr::mutate(
      codes = lapply(.data$codes, \(x) strsplit(x, "|", fixed = TRUE)[[1]]),
      row = dplyr::row_number()
    ) |>
    tidyr::unnest("codes") |>
    dplyr::mutate(
      code_id = dplyr::row_number(),
      valid = .check_csquare_validity(.data$codes, allow_wildcards = TRUE),
      wildcard_pos = lapply(x$codes, \(x) gregexpr("*", x, fixed = TRUE)[[1]])
    ) |>
    tidyr::unnest("wildcard_pos")

  wildcard_opts <- .get_wildcard_options(x$wildcard_pos)
  x <- .expand_wildcard_codes(x, wildcard_opts)

  if (csquares_missing) {
    x
  } else {
    dplyr::mutate(copy, !!csquares := x) |>
      as_csquares(csquares = csquares)
  }
}

.validate_wildcard_input <- function(x, csquares, csquares_missing) {
  is_char <- inherits(x, "character")
  if (csquares_missing) {
    if (inherits(x, "data.frame")) {
      rlang::abort(c(
        x = "`csquares` argument is missing",
        i = "Specify which column contains csquares codes"
      ))
    }
    return(list(tbl = dplyr::tibble(codes = x), copy = NULL))
  }
  if (is_char) {
    rlang::abort(c(
      x = paste(
        "Cannot assign `csquares` column when `x` inherits",
        "from `character`"
      ),
      i = "Coerce `x` to a data.frame or omit the `csquares` argument"
    ))
  }
  if (inherits(x, "data.frame")) {
    return(list(
      tbl = dplyr::tibble(codes = x[[csquares]] |> unclass()),
      copy = x
    ))
  }
  list(tbl = dplyr::tibble(codes = x), copy = NULL)
}

.get_wildcard_options <- function(wildcard_pos) {
  dplyr::tibble(
    wildcard_pos = wildcard_pos |> unique() |> sort()
  ) |>
    dplyr::mutate(
      type = dplyr::recode_values(
        .data$wildcard_pos,
        1L ~ 0L,
        2L ~ 1,
        3L ~ 2L,
        default = 3L + ((.data$wildcard_pos - 5L) %% 4L > 1L)
      )
    ) |>
    dplyr::left_join(
      dplyr::tibble(
        type = 0L:4L,
        opts = list(
          1L + 2L * (0L:3L),
          0L:8L,
          0L:1L,
          1L:4L,
          0L:9L
        )
      ),
      "type"
    )
}

.expand_wildcard_codes <- function(x, wildcard_opts) {
  x |>
    dplyr::left_join(wildcard_opts, "wildcard_pos") |>
    dplyr::group_by(.data$codes, .data$row, .data$code_id) |>
    dplyr::summarise(
      wildcard_pos = list(.data$wildcard_pos),
      opts = list(
        apply(
          do.call(expand.grid, .data$opts),
          1,
          as.character,
          simplify = FALSE
        )
      )
    ) |>
    dplyr::mutate(
      codes_exp = {
        lapply(.data$opts, \(x) {
          result <- rep(.data$codes, length(x))
          regmatches(result, gregexpr("*", result, fixed = TRUE)) <- x
          result <- result[.check_csquare_validity(result)] |>
            unique() |>
            sort()
          stringr::str_flatten(result, collapse = "|")
        })
      },
      codes_exp = unlist(.data$codes_exp)
    ) |>
    dplyr::group_by(.data$row) |>
    dplyr::summarise(
      codes_exp = stringr::str_flatten(
        sort(unique(.data$codes_exp)),
        collapse = "|"
      ),
      .groups = "keep"
    ) |>
    dplyr::arrange(.data$row) |>
    dplyr::pull("codes_exp") |>
    as_csquares()
}
