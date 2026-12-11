#' Polygon for a house event
#'
#' Produces the polygon of a house event for fault trees: a five-sided house,
#' a square with a pitched roof.
#'
#' @param size (Default = 2) Numeric value controlling the base size of the
#'   shape. The house fits in a square of side `size`.
#' @param res (Required) Accepted for consistency with the other gate
#'   functions; it does not change the house.
#'
#' @return A data.frame (tibble) with columns `x` and `y`: the five vertices of
#'   the house, centered at the origin.
#'
#' @examples
#' # Polygon of a house event: five vertices, columns x and y
#' gate_house(size = 1, res = 12)
#'
#' @keywords fault tree gate polygon maker
#' @importFrom dplyr tibble
#' @export

gate_house = function(size = 2, res){
  tibble(
    x = c(0, 1, 1, 0.5, 0) - 0.5,
    y = c(0, 0, 0.6, 1, 0.6) - 0.5) %>%
    dplyr::mutate(x = x * size, y = y * size)
}
