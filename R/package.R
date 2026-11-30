#' @importFrom ggplot2 aes coord_cartesian element_blank
#'                     element_text facet_grid facet_wrap geom_point
#'                     geom_segment ggplot ggplotGrob guides guide_legend
#'                     labs scale_color_manual stat_ellipse theme theme_bw 
#' @importFrom Matrix rowScale
#' @importFrom rlang .data
#' @importFrom stats as.dist median na.omit setNames var
#' @importFrom utils head tail
NULL


#' Pipe
#'
#' Pipe an object forward into a function or call expression.
#' Magrittr imported function, see details and examples in the magrittr package.
#'
#' @importFrom magrittr %>%
#' @name %>%
#' @rdname pipe
#' @export
NULL

#' Assignment pipe
#'
#' Pipe an object forward into a function or call expression and update the
#' `lhs` object with the resulting value.
#' Magrittr imported function, see details and examples in the magrittr package.
#'
#' @importFrom magrittr %<>%
#' @name %<>%
#' @rdname compound
#' @export
NULL

#' Exposition pipe
#'
#' Expose the names in `lhs` to the `rhs` expression.
#' Magrittr imported function, see details and examples in the magrittr package.
#'
#' @importFrom magrittr %$%
#' @name %$%
#' @rdname exposition
#' @export
NULL



