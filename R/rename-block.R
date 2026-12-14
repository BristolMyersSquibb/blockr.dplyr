#' @include js-block.R expr-builders.R
#' @rdname new_rename_block
#' @format NULL
#' @export
rename_block <- new_js_block_class(
  "rename_block",
  "rename",
  expr = function(renames = structure(list(), names = character())) {
    make_rename_expr(renames)
  }
)

#' Rename block
#'
#' Renames columns, as [dplyr::rename()] does.
#'
#' @param renames Named list where names are new column names and values are
#'   old column names.
#'
#' @examples
#' new_rename_block(renames = list(miles_per_gallon = "mpg"))
#'
#' @block Rename
#' @blockDescr Change column names without modifying data. (dplyr: rename)
#' @blockCategory transform
#' @blockIcon tags
#' @blockKeywords rename, columns, names
#' @export
new_rename_block <- blockr.core::block_constructor(rename_block)
