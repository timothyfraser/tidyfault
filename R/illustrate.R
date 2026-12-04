#' Lay out a fault tree for plotting
#'
#' This function takes nodes and edges from a fault tree, computes a **tree** layout using `tidygraph` and `igraph`, and returns ggplot-friendly data.frames of nodes, edges, and gate polygons. 
#' 
#' @param nodes (Required) dataset of nodes, including an `id` field (or whatever is written in `node_key`)
#' @param edges (Required) dataset of edges, including `from` and `to` fields corresponding to the `id` of each node
#' @param type (Optional) Character string specifying output format. Default is `"both"`, which returns a list with `"nodes"`, `"edges"`, and `"gates"`. Other options: `"nodes"` returns only node coordinates, `"edges"` returns only edge coordinates, `"all"` returns nodes, edges, gates, and pairwise edge data.
#' @param node_key (Optional) Character string naming the column in `nodes` that contains unique node identifiers. Default is `"id"`.
#' @param layout (Optional) Character string specifying the graph layout algorithm. Default is `"tree"`, the Reingold-Tilford tree layout of `igraph`. Other igraph layouts work by short name (e.g., `"fr"`, `"kk"`, `"nicely"`, `"sugiyama"`). Layouts that only `ggraph` provides, such as `"dendrogram"`, need `ggraph` installed.
#' @param size (Optional) Numeric value passed to `gate()` function for constructing polygons. Controls the diameter of gate shapes. Defaults to `0.25`. When \code{scale_size = TRUE}, this is scaled by the layout extent.
#' @param scale_size (Optional) Logical. If \code{TRUE}, scale gate size to the layout extent. Default is \code{FALSE}; set to \code{TRUE} to try consistent proportions across very different trees.
#' @param res (Optional) Numeric value passed to `gate()` function for constructing polygons. Controls the number of line segments used to draw curved gate shapes. Defaults to `50`.
#' 
#' @return The return type depends on the `type` parameter:
#'   \itemize{
#'     \item For `type = "nodes"`: A data.frame with node coordinates (`x`, `y`) and all original columns from `nodes`
#'     \item For `type = "edges"`: A data.frame with edge coordinates formatted for `geom_line()`, containing columns `direction`, `id`, `x`, `y`, `edge_id`
#'     \item For `type = "both"` (default): A named list of class `c("tidyfault_tree", "list")` (so `plot()` dispatches to `plot.tidyfault_tree()`) with three elements:
#'       \itemize{
#'         \item `nodes`: Node coordinates data.frame
#'         \item `edges`: Edge coordinates data.frame
#'         \item `gates`: Gate polygon coordinates data.frame with `x`, `y` columns for drawing gate shapes
#'       }
#'     \item For `type = "all"`: A named list of class `c("tidyfault_tree", "list")` with four elements: `nodes`, `edges`, `gates`, and `pairwise` (edge data with from/to coordinates)
#'   }
#' 
#' @details This function prepares fault tree data for visualization with ggplot2 by:
#'   \itemize{
#'     \item Creating a `tidygraph` object from nodes and edges
#'     \item Computing graph layout coordinates with the specified `igraph` layout algorithm, as `ggraph::create_layout()` does
#'     \item Extracting node coordinates and preserving original node attributes
#'     \item Computing edge coordinates by joining node positions to edge endpoints
#'     \item Generating gate polygon shapes for AND, OR, and top event gates using the `gate()` function
#'   }
#'   The output is designed to work seamlessly with ggplot2. Nodes can be plotted with `geom_point()`, edges with `geom_line()`, and gates with `geom_polygon()`. The tree layout algorithm positions nodes hierarchically, making fault tree structure easy to visualize.
#' 
#' @examples
#' data(db_nodes, db_edges, package = "tidyfault")
#'
#' # A tibble of laid-out nodes, with x and y coordinates added
#' illustrate(db_nodes, db_edges, type = "nodes")
#'
#' # A list of nodes, edges and gate polygons; plot() draws it
#' ill <- illustrate(db_nodes, db_edges, type = "both")
#' plot(ill)
#'
#' @seealso \code{\link{gate}} for generating gate polygons, \code{\link[tidygraph]{tbl_graph}} for creating graph objects, \code{\link[igraph]{layout_as_tree}} for the tree layout
#' 
#' @keywords ggplot visualize network
#' @importFrom dplyr %>% select left_join mutate group_by reframe any_of n
#' @importFrom tidygraph tbl_graph
#' @importFrom purrr set_names
#' @importFrom rlang sym
#' @export

illustrate = function(nodes, edges, type = c("nodes", "edges", "both", "all"), node_key = "id", layout = "tree", size = 0.25, scale_size = FALSE, res = 50){
  
  # Match type argument
  type = match.arg(type)

  nodes = as_tree(nodes, edges)
  
  # get the tidygraph of our rooted fault tree
  g = tbl_graph(
    nodes = nodes, edges = edges, 
    directed = TRUE, node_key = node_key)
  
  # Get graph layout data
  gnodes = g %>%
    layout_nodes(layout = layout) %>%
    # Keep any columns that match x and y plus the names from nodes
    select(any_of(c("x", "y", names(nodes))))
  
  # If the user requests the nodes, return g
  if(type == "nodes"){
    return(gnodes)
  }else{
    # Scale gate size to layout extent so proportions look consistent across trees
    if (scale_size) {
      xr <- diff(range(gnodes$x, na.rm = TRUE))
      yr <- diff(range(gnodes$y, na.rm = TRUE))
      extent <- min(xr, yr)
      if (extent < 1e-6) extent <- 1
      size <- size * extent / 4
    }

    gpairs = edges %>%
      # Join in coordinates for from id
      left_join(by = c("from" = node_key), 
                y = gnodes %>% select(!!sym(node_key), from_x = x, from_y = y)) %>%
      # Join in coordinates for to id
      left_join(by = c("to" = node_key),
                y = gnodes %>% select(!!sym(node_key), to_x = x, to_y = y))  %>%
      # give each edge an id
      mutate(edge_id = seq_len(n()))
    
    # Then simplify this into something readable by geom_line
    gedges = gpairs %>%
      # For each edge,
      group_by(edge_id) %>%
      reframe(
        # I'm stacking an identifier for direction atop each other
        direction = c("from", "to"),
        # I'm just stacking the from and to ids on top of each other, in that order
        id = c(from, to),
        # I'm also stacking the variables for x
        x = c(from_x, to_x),
        # and the variables for y
        y = c(from_y, to_y))

    # Extract the gate polygons for this network
    ggates = gnodes %>%
      gate(group = "id", gate = "type", size = size, res = res)
    
    # If the user requests edges
    if(type == "edges"){
      return(gedges)
      
      # alternatively, if the use requests BOTH
    }else if(type == "both"){
      # Bind the nodes and edges together as a list and return them!
      list(gnodes, gedges, ggates) %>% 
        purrr::set_names(nm = c("nodes", "edges", "gates")) %>%
        structure(class = c("tidyfault_tree", "list")) %>%
        return()
    }else if(type == "all"){
      # Alternatively, if you select "all"
      # then return every version of the data
      list(gnodes, gedges, ggates, gpairs) %>% 
        purrr::set_names(nm = c("nodes", "edges", "gates", "pairwise")) %>%
        structure(class = c("tidyfault_tree", "list")) %>%
        return()
    }
  }
}
# Node coordinates for a tbl_graph, computed the way ggraph::create_layout()
# computes them for igraph layouts, so drawing a tree needs neither ggraph nor
# its ggforce dependency. Ported from ggraph (MIT licence, Thomas Lin Pedersen):
# the short layout names, the sugiyama unpacking, and the tree layout's shift of
# each connected component along x. Layouts only ggraph has (e.g. "dendrogram")
# still go through ggraph when it is installed.
igraph_layouts = c(
  "as_bipartite", "as_star", "as_tree", "in_circle", "nicely", "with_dh",
  "with_drl", "with_gem", "with_graphopt", "on_grid", "with_mds",
  "with_sugiyama", "on_sphere", "randomly", "with_fr", "with_kk", "with_lgl")

layout_nodes = function(g, layout = "tree"){
  # Resolve a short name ("tree", "kk") to its igraph layout ("as_tree", "with_kk")
  algorithm = c(layout, paste0(c("as_", "in_", "with_", "on_"), layout))
  algorithm = algorithm[algorithm %in% igraph_layouts][1]

  if (is.na(algorithm)) {
    if (!requireNamespace("ggraph", quietly = TRUE)) {
      stop(
        "illustrate(): layout \"", layout, "\" is not an igraph layout; ",
        "install the ggraph package to use it, or use layout = \"tree\".",
        call. = FALSE)
    }
    return(ggraph::create_layout(g, layout = layout))
  }

  xy = getExportedValue("igraph", paste0("layout_", algorithm))(g)
  if (algorithm == "with_sugiyama") xy = xy$layout
  # Place separate trees side by side rather than on top of each other
  if (algorithm == "as_tree") xy[, 1] = xy[, 1] + igraph::components(g)$membership - 1

  node_data = tibble::as_tibble(g, active = "nodes")
  dplyr::bind_cols(
    tibble::tibble(x = xy[, 1], y = xy[, 2]),
    node_data[, !names(node_data) %in% c("x", "y"), drop = FALSE])
}
