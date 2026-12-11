#' Polygon for a voting gate
#'
#' Produces the polygon of a voting (k out of n) gate for fault trees: a
#' hexagon.
#'
#' @param size (Default = 2) Numeric value controlling the base size of the
#'   shape. The hexagon fits in a square of side `size`.
#' @param res (Required) Accepted for consistency with the other gate
#'   functions; it does not change the hexagon.
#'
#' @return A data.frame (tibble) with columns `x` and `y`: the six vertices of
#'   the hexagon, centered at the origin.
#'
#' @examples
#' # Polygon of a voting gate: six vertices, columns x and y
#' gate_vote(size = 1, res = 12)
#'
#' @keywords fault tree gate polygon maker
#' @importFrom dplyr tibble
#' @export

gate_vote = function(size = 2, res){
  theta = (0:5) * pi/3
  tibble(x = size/2 * cos(theta), y = size/2 * sin(theta))
}
