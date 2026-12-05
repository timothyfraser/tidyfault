#' Polygon for a NOT gate
#'
#' Produces the polygon of a NOT gate for fault trees: a triangle with a small
#' circle at its tip, the standard symbol of an inverter.
#'
#' @param size (Default = 2) Numeric value controlling the base size of the
#'   shape. The shape fits in a square of side `size`.
#' @param res (Required) Number of line segments used to draw the circle at the
#'   tip.
#'
#' @return A data.frame (tibble) with columns `x` and `y`: the vertices of one
#'   polygon, centered at the origin.
#'
#' @examples
#' # Polygon of a NOT gate: one row per vertex, columns x and y
#' head(gate_not(size = 1, res = 12))
#'
#' @keywords fault tree gate polygon maker
#' @importFrom dplyr tibble
#' @export

gate_not = function(size = 2, res){
  r = 0.1
  theta = seq(-pi/2, 3*pi/2, length.out = max(res, 8))
  # Triangle from the base up to the circle, then once around the circle
  tibble(
    x = c(0, 1, 0.5, 0.5 + r*cos(theta), 0.5),
    y = c(0, 0, 0.8, 0.9 + r*sin(theta), 0.8)) %>%
    dplyr::mutate(x = (x - 0.5) * size, y = (y - 0.5) * size)
}
