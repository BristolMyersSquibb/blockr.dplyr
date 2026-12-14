#' @include js-block.R expr-builders.R
#' @rdname new_join_block
#' @format NULL
#' @export
join_block <- new_js_block_class(
  "join_block",
  "join",
  inputs = function(x, y) {
    if (!is.data.frame(x) || !is.data.frame(y)) {
      blockr.core::blockr_abort(
        "The join block joins two data frames.",
        class = "join_block_inputs_invalid"
      )
    }
  },
  expr = function(type = "left_join", keys = list(), exprs = list(),
                  suffix_x = ".x", suffix_y = ".y") {
    expr <- make_join_expr(type, keys, unlist(exprs), suffix_x, suffix_y)
    bbquote(.(expr), list(expr = expr))
  },
  requests = list(
    columns = function(x, y) {
      list(
        xColumns = build_column_picker_meta(x),
        yColumns = build_column_picker_meta(y)
      )
    }
  )
)

#' Join block
#'
#' Joins two data frames by key columns (equi and non-equi) or by R
#' expressions, as the `*_join()` functions of dplyr do.
#'
#' @param type Join function name ("left_join", "inner_join", "right_join",
#'   "full_join", "semi_join", "anti_join").
#' @param keys List of key objects, each with `xCol`, `op`, `yCol`.
#' @param exprs Character vector of R expression strings for `join_by()`.
#' @param suffix_x Suffix for x columns (default ".x").
#' @param suffix_y Suffix for y columns (default ".y").
#'
#' @examples
#' new_join_block(keys = list(list(xCol = "id", op = "==", yCol = "id")))
#'
#' @block Join
#' @blockDescr Combine two tables by matching values in shared columns. Left, inner, right, full, anti, semi joins. (dplyr: *_join)
#' @blockCategory transform
#' @blockIcon bezier2
#' @blockKeywords join, merge, combine, lookup
#' @export
new_join_block <- blockr.core::block_constructor(join_block)
