#' @include js-block.R expr-builders.R
#' @rdname new_slice_block
#' @format NULL
#' @export
slice_block <- new_js_block_class(
  "slice_block",
  "slice",
  expr = function(type = "head", n = 5L, prop = NULL, order_by = "",
                  with_ties = TRUE, weight_by = "", replace = FALSE,
                  rows = "1:5", by = list()) {
    make_slice_expr(type, n, prop, order_by, with_ties, weight_by, replace,
                    rows, by)
  }
)

#' Slice block
#'
#' Keeps rows by position, a sample, or the smallest or largest values of a
#' column, as the `slice_*()` functions of dplyr do.
#'
#' @param type Slice type: one of `"head"`, `"tail"`, `"min"`, `"max"`,
#'   `"sample"`, `"custom"`.
#' @param n Integer number of rows to keep.
#' @param prop Proportion of rows to keep (numeric or `NULL`); takes
#'   precedence over `n` when set.
#' @param order_by Column name used to order rows for `min`/`max` slices.
#' @param with_ties Logical; whether to keep tied rows for `min`/`max`.
#' @param weight_by Column name used as sampling weights for `sample`.
#' @param replace Logical; whether to sample with replacement.
#' @param rows Row index expression (e.g. `"1:5"`) for positional slicing.
#' @param by Grouping columns (`.by`).
#'
#' @examples
#' new_slice_block(type = "max", n = 3L, order_by = "mpg")
#'
#' @block Slice Rows
#' @blockDescr Pick rows by position, random sample, or min/max of a column. (dplyr: slice)
#' @blockCategory transform
#' @blockIcon scissors
#' @blockKeywords slice, head, tail, top, sample, rows
#' @export
new_slice_block <- blockr.core::block_constructor(slice_block)
