#' Map CIFTI cortex samples onto a surface mesh
#'
#' Converts samples for one CIFTI cortical hemisphere into a
#' [NeuroSurfaceVector]. CIFTI vertex indices are file-native and zero-based;
#' the returned `indices` are the corresponding one-based mesh-node indices.
#' Data are stored in mesh-node order, with `NA` at vertices not sampled by the
#' CIFTI image.
#'
#' The CIFTI surface model identifies vertex numbers, but it does not establish
#' a spatial registration. The caller must supply the matching mesh in the same
#' vertex numbering and registration. When the CIFTI model records a total
#' vertex count, it must equal the mesh count. A recorded left/right mesh
#' hemisphere must also match `hemi`.
#'
#' This adapter requires a version of neuroim2 that exports `read_cifti()`,
#' `cifti_axes()` and `surface_values()`. The reader is available from the
#' [neuroim2 R-universe repository](https://bbuchsbaum.r-universe.dev/neuroim2).
#' To install it, run
#' `install.packages("neuroim2", repos = c("https://bbuchsbaum.r-universe.dev", "https://cloud.r-project.org"))`.
#'
#' @param x A `CiftiImage` returned by `neuroim2::read_cifti()`.
#' @param hemi One of `"left"` or `"right"` (short forms `"L"`, `"R"`, `"lh"` and `"rh"`
#'   are accepted).
#' @param mesh A [SurfaceGeometry] for the requested hemisphere.
#' @param maps Optional one-based CIFTI measurement indices, forwarded to
#'   `neuroim2::cifti_values()`. `NULL` selects every measurement.
#' @return A [NeuroSurfaceVector]. Its rows are in one-based `mesh` node order;
#'   its columns are the selected CIFTI measurements.
#' @examples
#' # Replace these with your own CIFTI file and the matching left-cortex mesh.
#' cifti_file <- "contrast.dscalar.nii"
#' mesh_file <- "sub-01_hemi-L_midthickness.surf.gii"
#' has_reader <- "surface_values" %in% getNamespaceExports("neuroim2")
#' if (has_reader && file.exists(cifti_file) && file.exists(mesh_file)) {
#'   x <- getExportedValue("neuroim2", "read_cifti")(cifti_file)
#'   left_values <- as_surface_vector(x, "left", read_surf_geometry(mesh_file))
#' }
#' @export
as_surface_vector <- function(x, hemi, mesh, maps = NULL) {
  if (!all(c("cifti_axes", "surface_values") %in% getNamespaceExports("neuroim2"))) {
    stop("CIFTI support requires neuroim2 with cifti_axes() and surface_values(). ",
         "See ?as_surface_vector for installation instructions.", call. = FALSE)
  }
  cifti_axes <- getExportedValue("neuroim2", "cifti_axes")
  surface_values <- getExportedValue("neuroim2", "surface_values")
  if (!methods::is(x, "CiftiImage")) {
    stop("x must be a neuroim2 CiftiImage.", call. = FALSE)
  }
  if (!methods::is(mesh, "SurfaceGeometry")) {
    stop("mesh must be a SurfaceGeometry.", call. = FALSE)
  }

  hemisphere <- .cifti_surface_hemisphere(hemi, "hemi")
  mesh_hemisphere <- .cifti_surface_hemisphere(mesh@hemi, "mesh@hemi",
                                                allow_unknown = TRUE)
  if (!is.null(mesh_hemisphere) && !identical(mesh_hemisphere, hemisphere)) {
    stop("mesh@hemi does not match the requested CIFTI hemisphere.",
         call. = FALSE)
  }

  axes <- cifti_axes(x)
  structure <- paste0("CIFTI_STRUCTURE_CORTEX_", toupper(hemisphere))
  models <- axes$brain_models$models
  matches <- vapply(models, function(model) {
    identical(model$type, "surface") && identical(model$structure, structure)
  }, logical(1))
  if (!any(matches)) {
    stop("CIFTI image has no ", structure, " surface model.", call. = FALSE)
  }
  if (sum(matches) != 1L) {
    stop("CIFTI image has multiple ", structure, " surface models.",
         call. = FALSE)
  }
  model <- models[[which(matches)]]

  node_count <- nrow(coords(mesh))
  if (!is.null(model$surface_total) && model$surface_total != node_count) {
    stop("CIFTI surface vertex count does not match mesh node count.",
         call. = FALSE)
  }
  indices <- as.integer(model$indices + 1L)
  data <- t(surface_values(x, tolower(hemisphere), maps = maps))
  if (nrow(data) != node_count) {
    stop("CIFTI surface vertex count does not match mesh node count.",
         call. = FALSE)
  }
  measurement_names <- axes$measurements$names
  if (length(measurement_names)) {
    if (!is.null(maps)) measurement_names <- measurement_names[maps]
    colnames(data) <- measurement_names
  }

  NeuroSurfaceVector(mesh, indices, data)
}

.cifti_surface_hemisphere <- function(hemi, field, allow_unknown = FALSE) {
  if (!is.character(hemi) || length(hemi) != 1L || is.na(hemi) || !nzchar(hemi)) {
    stop(field, " must be one non-empty hemisphere identifier.", call. = FALSE)
  }
  key <- toupper(gsub("[[:space:]_-]", "", hemi))
  # CIFTI and GIFTI may qualify the side with a cortical structure name.
  side <- .hemisphere_side(sub("^(CIFTISTRUCTURE)?CORTEX", "", key))
  if (!is.na(side)) return(toupper(side))
  if (allow_unknown && key %in% c("UNKNOWN", "UNSPECIFIED")) return(NULL)
  if (allow_unknown) {
    stop(field, " must identify the left or right hemisphere or be unknown.",
         call. = FALSE)
  }
  stop(field, " must identify the left or right hemisphere.", call. = FALSE)
}
