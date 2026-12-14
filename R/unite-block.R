#' @include js-block.R expr-builders.R
#' @rdname new_unite_block
#' @format NULL
#' @export
unite_block <- new_js_block_class(
  "unite_block",
  "unite",
  expr = function(col = "united", cols = list(), sep = "_", remove = TRUE,
                  na_rm = FALSE) {
    make_unite_expr(col, cols, sep, remove, na_rm)
  }
)

#' Unite block
#'
#' Pastes columns together into one, as [tidyr::unite()] does.
#'
#' @param col Name of the new united column.
#' @param cols Columns to paste together.
#' @param sep Separator placed between values.
#' @param remove If `TRUE`, remove the input columns from the output.
#' @param na_rm If `TRUE`, drop missing values before uniting.
#'
#' @examples
#' new_unite_block(col = "full", cols = c("first", "last"), sep = " ")
#'
#' @block Unite Columns
#' @blockDescr Merge multiple columns into one by pasting values together. (tidyr: unite)
#' @blockCategory transform
#' @blockIcon link
#' @blockKeywords unite, paste, combine, concatenate
#' @export
new_unite_block <- blockr.core::block_constructor(unite_block)
