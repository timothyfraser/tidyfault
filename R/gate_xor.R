#' Polygon for an XOR gate
#'
#' Produces the polygon of an XOR (exclusive or) gate for fault trees: the OR
#' shape with a second curve behind its base.
#'
#' @param size (Default = 2) Numeric value controlling the base size of the
#'   shape. The shape is scaled proportionally.
#' @param res (Required) Number of line segments used to draw each curve.
#'
#' @return A data.frame (tibble) with columns `x` and `y`: the vertices of one
#'   polygon, centered at the origin.
#'
#' @examples
#' # Polygon of an XOR gate: one row per vertex, columns x and y
#' head(gate_xor(size = 1, res = 12))
#'
#' @keywords fault tree gate polygon maker
#' @importFrom dplyr %>% tibble bind_rows mutate
#' @export

gate_xor = function(size = 2, res){
  g = gate_or(size = size, res = res)
  # The base of the OR shape is its lower curve, whichever way `size` scales it
  curves = list(g[seq_len(res), ], g[res + seq_len(res), ])
  base = curves[[which.min(vapply(curves, function(d) mean(d$y), numeric(1)))]]
  base = base[order(base$x), ]
  # The back curve: the base, lower, joined at both ends and traced out and back
  # so it adds an outline but no area
  low = base
  low$y = low$y - 0.3*diff(range(g$y))
  n = nrow(base)
  bind_rows(g, low, base[n, ], low[n, ], low[rev(seq_len(n)), ])
}
