#' @include js-block.R expr-builders.R
#' @rdname new_separate_block
#' @format NULL
#' @export
separate_block <- new_js_block_class(
  "separate_block",
  "separate",
  expr = function(col = "", into = list(), sep = "[^[:alnum:]]+",
                  remove = TRUE, convert = FALSE, extra = "warn",
                  fill = "warn") {
    make_separate_expr(col, into, sep, remove, convert, extra, fill)
  }
)

#' Separate block
#'
#' Splits one column into several, as [tidyr::separate()] does.
#'
#' @param col Source column name to split.
#' @param into New column names.
#' @param sep Separator string or regular expression used to split `col`.
#' @param remove Logical; whether to drop the source column.
#' @param convert Logical; whether to run type conversion on the new columns.
#' @param extra How to handle extra pieces (e.g. `"warn"`, `"drop"`, `"merge"`).
#' @param fill How to handle too few pieces (e.g. `"warn"`, `"right"`, `"left"`).
#'
#' @examples
#' new_separate_block(col = "name", into = c("first", "last"), sep = " ")
#'
#' @block Separate Column
#' @blockDescr Split one column into multiple columns using a delimiter. (tidyr: separate)
#' @blockCategory transform
#' @blockIcon distribute-horizontal
#' @blockKeywords separate, split, column, delimiter
#' @export
new_separate_block <- blockr.core::block_constructor(separate_block)
