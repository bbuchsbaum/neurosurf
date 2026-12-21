#' @importMethodsFrom neuroim2 indices conn_comp map_values series_roi data_reader load_data values series
NULL

# Explicitly define generics from neuroim2 to ensure they're available during package loading
if (!isGeneric("data_reader"))
  setGeneric("data_reader", function(x, offset=NULL) standardGeneric("data_reader"))

if (!isGeneric("load_data"))
  setGeneric("load_data", function(x, ...) standardGeneric("load_data"))


if (!isGeneric("plot"))
  setGeneric("plot", function(x, y, ...) standardGeneric("plot"))




#' Construct Neighborhood Graph from Surface Mesh
#'
#' @description
#' This generic function constructs a neighborhood graph from a surface mesh using edge weights.
#' It allows for flexible definition of neighborhoods based on edge radius and custom edge weights.
#'
#' @param x An object representing a surface mesh. The specific class depends on the method implementation.
#' @param radius Numeric. The edge radius defining the neighborhood extent.
#' @param edgeWeights Numeric vector. Custom weights for edges, used to define edge distances.
#' @param nodes Integer-valued numeric vector (integer or double storage). The subset of nodes to use in graph construction. If NULL, all nodes are used.
#' @param ... Additional arguments passed to methods.
#'
#' @return An object representing the constructed neighborhood graph. The specific class depends on the method implementation.
#'
#' @details
#' The neighborhood graph is constructed by considering edges within the specified radius
#' and applying the provided edge weights. This function is particularly useful in
#' neuroimaging analyses for defining local connectivity on brain surfaces.
#'
#' @examples
#' \donttest{
#' geom <- example_surface_geometry()
#' graph <- neighbor_graph(geom, radius = 1)
#' igraph::vcount(graph)
#' }
#'
#' @seealso \code{\link{graph}}, \code{\link{vertices}}
#'
#' @export
#' @rdname neighbor_graph-methods
setGeneric(name = "neighbor_graph",
           def = function(x, radius, edgeWeights=missing(), nodes=missing(), ...)
             standardGeneric("neighbor_graph"))



#' Extract Vertices from a Surface Object
#'
#' @description
#' Extracts the vertices from a surface object, providing a standardized
#' interface across different surface representations.
#'
#' @param x An object representing a surface.
#' @param ... Additional arguments passed to methods.
#'
#' @return A matrix or data structure containing vertex information.
#'
#' @examples
#' \donttest{
#' vertex_data <- vertices(example_surface_geometry())
#' num_vertices <- nrow(vertex_data)
#' }
#'
#' @seealso \code{\link{nodes}}, \code{\link{faces}}
#'
#' @export
#' @rdname vertices-methods
setGeneric(name = "vertices", def = function(x, ...) standardGeneric("vertices"))

#' Extract Faces from a Surface Object
#'
#' @description
#' Extracts the triangle faces from a surface object, providing a standardized
#' interface across different surface representations.
#'
#' @param x An object representing a surface.
#' @param ... Additional arguments passed to methods.
#'
#' @return A matrix where each row represents a triangular face,
#'   containing the 1-based vertex indices that form the triangle.
#'
#' @examples
#' \donttest{
#' geom <- example_surface_geometry()
#' face_data <- faces(geom)
#' num_faces <- nrow(face_data)
#' }
#'
#' @seealso \code{\link{vertices}}, \code{\link{nodes}}
#'
#' @export
#' @rdname faces-methods
setGeneric(name = "faces", def = function(x, ...) standardGeneric("faces"))

#' Extract Surface Node Numbers
#'
#' @description
#' Retrieves the node numbers from a surface object.
#'
#' @param x An object representing a surface.
#'
#' @return A vector of node numbers.
#'
#' @examples
#' geom <- example_surface_geometry()
#' nodes(geom)
#'
#' @seealso \code{\link{vertices}}
#'
#' @export
#' @rdname nodes-methods
setGeneric(name = "nodes", def = function(x) standardGeneric("nodes"))

#' Extract Geometry from Surface Object
#'
#' @description
#' Extracts the geometric representation from a surface object.
#'
#' @param x A surface object
#' @return A geometry object representing the surface structure
#'
#' @examples
#' \donttest{
#' # Load a sample surface
#' surf_file <- system.file("extdata", "std.8_lh.smoothwm.asc", package = "neurosurf")
#' surf <- read_surf_geometry(surf_file)
#' # Create a NeuroSurface with some data
#' ns <- NeuroSurface(surf, indices = 1:100, data = rnorm(100))
#' # Extract the geometry
#' geom <- geometry(ns)
#' class(geom)
#' }
#'
#' @seealso \code{\link{vertices}}, \code{\link{nodes}}
#'
#' @export
#' @rdname geometry-methods
setGeneric(name="geometry", def=function(x) standardGeneric("geometry"))


#' extract \code{igraph} object
#'
#' @param x the object to extract the graph from
#' @param ... extra args
#' @return An \code{igraph} object representing the surface mesh connectivity
#' @export
#' @rdname graph-methods
setGeneric(name="graph", def=function(x, ...) standardGeneric("graph"))

#' Generic Function for Smoothing a Surface or Associated Data
#'
#' The \code{smooth} function is a generic function designed to apply smoothing operations to various surface objects. The specific behavior of the function depends on the class of the object passed as the \code{x} argument. It can be used to smooth the geometry of a surface, the data associated with a surface, or other related operations depending on the method implemented for the object's class.
#'
#' @param x The surface object to smooth. The specific class of \code{x} determines the type of smoothing applied.
#' @param ... Additional arguments passed to the specific method for smoothing the surface object.
#'
#' @details
#' The \code{smooth} function provides a common interface for smoothing operations on different types of surface objects. The actual smoothing process varies based on the class of the object provided:
#' \itemize{
#'   \item For \code{\linkS4class{SurfaceGeometry}} objects, the function smooths the surface geometry, modifying the shape of the mesh to reduce noise.
#'   \item For \code{\linkS4class{NeuroSurface}} objects, the function smooths the data values associated with each vertex, preserving the surface geometry but producing a smoother dataset.
#' }
#'
#' Users should refer to the specific method documentation for the class of object they are working with to understand the exact behavior and parameters.
#'
#' @examples
#' \donttest{
#'   sg <- example_surface_geometry()
#'   smoothed_geom <- smooth(sg, type="taubin", lambda=0.7, iteration=10)
#' }
#'
#' @seealso \code{\link{smooth,SurfaceGeometry-method}}, \code{\link{smooth,NeuroSurface-method}}
#' @rdname smooth-methods
#' @export
setGeneric(name="smooth", def=function(x, ...) standardGeneric("smooth"))



#' Compute Graph Laplacian
#'
#' @param x Object to compute Laplacian from
#' @param normalized Logical; whether to normalize the Laplacian
#' @param weights Edge weights for weighted Laplacian matrix
#' @param ... Additional arguments
#' @return A sparse Laplacian matrix of class \code{dgCMatrix}
#' @export
#' @rdname laplacian-methods
setGeneric(name="laplacian", def=function(x, normalized, weights, ...) standardGeneric("laplacian"))


#' Get Adjacency Graph
#'
#' @param x Graph structure
#' @param attr Character; edge attribute for weights in igraph object. If absent, weights are 0 or 1.
#' @param ... Additional arguments
#' @return A sparse adjacency matrix of class \code{dgCMatrix}
#' @export
#' @rdname adjacency-methods
setGeneric(name="adjacency", def=function(x, attr, ...) standardGeneric("adjacency"))



#' Compute Surface Curvature Vector
#'
#' @param x Object to compute curvature from
#' @param ... Additional arguments
#' @return A numeric vector with one value per vertex: mean curvature
#'   rescaled to \[0, 1\] over the mesh. Higher values are convex (gyral
#'   crowns), lower values concave (sulcal fundi). The rescaling makes it a
#'   display index rather than a quantity in 1/mm; for FreeSurfer-style
#'   shading pass it to \code{\link{curv_cols_smooth}}.
#' @export
#' @rdname curvature-methods
setGeneric(name="curvature", def=function(x, ...) standardGeneric("curvature"))


#' Get Left Hemisphere
#'
#' @param x Surface object
#' @return Left hemisphere of the surface
#'
#' @examples
#' \donttest{
#' # Requires bilateral surface data
#' # lh <- left(bilat_surface)
#' }
#'
#' @export
#' @rdname left-methods
setGeneric(name="left", def=function(x) standardGeneric("left"))



#' Get Right Hemisphere
#'
#' @param x Surface object
#' @return Right hemisphere of the surface
#'
#' @examples
#' \donttest{
#' # Requires bilateral surface data
#' # rh <- right(bilat_surface)
#' }
#'
#' @export
#' @rdname right-methods
setGeneric(name="right", def=function(x) standardGeneric("right"))

#' Apply Cluster-Extent Threshold to Surface Data
#'
#' @param x Object to threshold
#' @param threshold Numeric vector of length 2, \code{c(lower, upper)}. Vertices
#'   with values \code{<= lower} or \code{>= upper} are retained (a two-tailed
#'   test); values strictly between the two are set to 0.
#' @param size Minimum cluster size in nodes
#' @param ... Additional arguments
#' @return A \code{NeuroSurface} in which vertices outside the retained clusters
#'   are 0 and missing values remain \code{NA}. For a
#'   \code{NeuroSurfaceVector}, it holds the column selected by \code{index}.
#' @seealso \code{\link[neuroim2]{conn_comp}}
#' @export
#' @rdname cluster_threshold-methods
setGeneric(name="cluster_threshold", def=function(x, threshold, size, ...) standardGeneric("cluster_threshold"))


#' Plot Surface as an HTMLWidget
#'
#' `plot_js()` is the older name for the interactive HTML widget; new code
#' should call [surfwidget()] directly.
#'
#' @param x Surface object to plot
#' @param width The width of the widget (optional)
#' @param height The height of the widget (optional)
#' @param ... Additional arguments passed to the plotting function
#' @return An HTMLWidget object
#'
#' @examples
#' \donttest{
#' geom <- example_surface_geometry()
#' widget <- plot_js(geom)
#' }
#'
#' @export
#' @rdname plot_js-methods
setGeneric(name="plot_js", def=function(x, width = NULL, height = NULL, ...) standardGeneric("plot_js"))



#' Read Meta Information
#'
#' Generic function to read image meta info given a file and a
#' \code{\link[neuroim2:FileFormat-class]{FileFormat}} instance from \pkg{neuroim2}.
#'
#' @param x file format descriptor
#' @param file_name file name containing meta information
#' @return A meta info object containing header information from the surface file
#'
#' @export
#' @rdname read_meta_info-methods
#' @name read_meta_info
NULL

if (!isGeneric("read_meta_info")) {
  setGeneric(name = "read_meta_info",
             def = function(x, file_name) standardGeneric("read_meta_info"))
}





#' Create an interactive surface viewer
#'
#' @description
#' Create an HTML widget from a portable \code{SurfaceScene} or adapt a legacy
#' single-surface object to one. Use \code{SurfaceScene} for bilateral viewers,
#' multiple named maps, authored fallbacks, and portable report assets.
#'
#' @param x A \code{SurfaceScene}, \code{SurfaceGeometry}, \code{NeuroSurface},
#'   \code{ColorMappedNeuroSurface}, or \code{VertexColoredNeuroSurface}.
#' @param width Optional widget width.
#' @param height Optional widget height.
#' @param ... Arguments passed to the method for \code{x}.
#'
#' @return An \code{htmlwidget} containing the local surfview runtime and scene.
#'
#' @details
#' The browser renders the values supplied by R. Perform statistical
#' thresholding, capping, atlas projection, and other scientific
#' transformations before constructing the widget. The legacy single-surface
#' methods create a one-hemisphere \code{SurfaceScene}; they do not expose the full
#' bilateral and portable-scene contract.
#'
#' \code{preset = "paper-light"} controls appearance. \code{mode = "report"}
#' controls behavior and enables the compact map, anatomical-view, reset, and
#' PNG controls. Set these fields on \code{\link{surface_scene}} for an explicit
#' scene.
#'
#' @seealso \code{\link{surface_scene}}, \code{\link{surface_layer}},
#'   \code{\link{write_surface_scene}}, \code{\link{plot_js}}
#'
#' @export
#' @rdname surfwidget-methods
setGeneric(name = "surfwidget",
           def = function(x, width = NULL, height = NULL, ...)
             standardGeneric("surfwidget"))


#' Find Boundaries Between Regions on a Surface
#'
#' @description
#' This generic function identifies boundaries between different regions or parcellations
#' on a surface. The implementation depends on the class of the input object.
#'
#' @param x An object representing a surface with region information.
#' @param method A character string specifying the boundary detection method.
#' @param ... Additional arguments passed to methods.
#'
#' @return An object containing boundary information. The specific structure depends
#' on the method implementation.
#'
#' @details
#' This function provides a high-level interface for finding boundaries between
#' different regions on a surface mesh. It typically returns coordinates and metadata
#' describing the boundaries between regions.
#'
#' @seealso \code{\link{find_roi_boundaries}}
#'
#' @examples
#' \donttest{
#' # Requires surface with ROI labels
#' # boundaries <- findBoundaries(labeled_surface)
#' }
#'
#' @export
#' @rdname findBoundaries-methods
setGeneric(name = "findBoundaries",
           def = function(x, method = "midpoint", ...)
             standardGeneric("findBoundaries"))


#' Get Surface-to-World Transform
#'
#' @description
#' Retrieves the 4x4 affine transformation matrix that converts surface coordinates
#' to world (scanner RAS) coordinates.
#'
#' @param x An object containing surface geometry (e.g., \code{SurfaceGeometry}).
#'
#' @return A 4x4 numeric matrix representing the affine transformation.
#'
#' @details
#' The surface-to-world transform handles coordinate system conventions (e.g., RAS vs LPI),
#' reference space alignment (e.g., MNI305 vs MNI152), and any embedded transforms from
#' file formats (e.g., GIFTI CoordinateSystemTransformMatrix).
#'
#' To transform surface vertices to world coordinates:
#' \code{world_coords = surf_to_world(geom) \%*\% rbind(t(vertices), 1)}
#'
#' @examples
#' \donttest{
#' surf_file <- system.file("extdata", "std.8_lh.white.asc", package = "neurosurf")
#' geom <- read_surf_geometry(surf_file)
#' xform <- surf_to_world(geom)
#' print(xform)
#' }
#'
#' @seealso \code{\link{surf_to_world<-}}, \code{\link{SurfaceGeometry-class}}
#'
#' @export
#' @rdname surf_to_world-methods
setGeneric(name = "surf_to_world",
           def = function(x) standardGeneric("surf_to_world"))


#' Set Surface-to-World Transform
#'
#' @description
#' Sets the 4x4 affine transformation matrix that converts surface coordinates
#' to world (scanner RAS) coordinates.
#'
#' @param x An object containing surface geometry (e.g., \code{SurfaceGeometry}).
#' @param value A 4x4 numeric matrix representing the affine transformation.
#'
#' @return The modified object with the updated transform.
#'
#' @examples
#' \donttest{
#' surf_file <- system.file("extdata", "std.8_lh.white.asc", package = "neurosurf")
#' geom <- read_surf_geometry(surf_file)
#' new_xform <- diag(4)
#' surf_to_world(geom) <- new_xform
#' }
#'
#' @seealso \code{\link{surf_to_world}}, \code{\link{SurfaceGeometry-class}}
#'
#' @export
#' @rdname surf_to_world-set-methods
setGeneric(name = "surf_to_world<-",
           def = function(x, value) standardGeneric("surf_to_world<-"))
