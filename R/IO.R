#' @include all_class.R
#' @include all_generic.R
NULL

#' @noRd
#' @keywords internal
.readHeader <- function(file_name) {
  desc <- findSurfaceDescriptor(file_name)
  if (is.null(desc)) {
    stop(paste("could not find reader for file: ", file_name))
  }

  read_meta_info(desc, file_name)
}


#' Read Freesurfer Annotation File
#'
#' @description
#' Reads a Freesurfer annotation file and creates a LabeledNeuroSurface object.
#'
#' @param file_name Character string; path to the '.annot' file
#' @param geometry A SurfaceGeometry object representing the surface structure
#'
#' @return A LabeledNeuroSurface object containing:
#'   \item{indices}{Integer vector of vertex indices}
#'   \item{data}{Numeric vector of label codes}
#'   \item{labels}{Character vector of label names}
#'   \item{cols}{Character vector of label colors in hex format}
#'
#' @details
#' This function reads binary data from a FreeSurfer annotation file,
#' which includes vertex labels, color information, and label names.
#' It then constructs a LabeledNeuroSurface object using this information
#' along with the provided surface geometry.
#'
#'
#' @examples
#' \donttest{
#' # Read a FreeSurfer annotation file (requires actual annotation file)
#' geom <- example_surface_geometry()
#' # labeled_surface <- read_freesurfer_annot("lh.aparc.annot", geom)
#' }
#'
#' @export
read_freesurfer_annot <- function(file_name, geometry) {
  fp <- file(file_name, "rb")
  on.exit(close(fp))
  nvertex <- readBin(fp, integer(),n = 1, size=4, endian="big")
  vertex_dat <- readBin(fp, integer(),n = nvertex*2, size=4, endian="big")
  vertices <- vertex_dat[seq(1,length(vertex_dat), by=2)]
  clabs <- vertex_dat[seq(2,length(vertex_dat), by=2)]
  tags <- readBin(fp, integer(),n=4, size=4, endian="big")
  ## the third and fourth elements of `tags` contain the maximum
  ## structure index and the length of the following filename.  These
  ## values are not currently used, so we simply skip over the filename
  ## string.
  readChar(fp, tags[4], useBytes=TRUE)
  nlut <- readBin(fp, integer(),n=1, size=4, endian="big")
  labs <- vector(nlut, mode="list")
  for (i in 1:nlut) {
    lnum <- readBin(fp, integer(),n=1, size=4, endian="big")
    len <- readBin(fp, integer(),n=1, size=4, endian="big")
    label <- readChar(fp, len, useBytes=TRUE)
    rgba <- readBin(fp, integer(),n=4, size=4, endian="big")
    #(B * 256^2) + (G * 256) + (R)
    labs[[i]] <- list(
      num=lnum,
      label=label,
      red=rgba[1],
      green=rgba[2],
      blue=rgba[3],
      col=grDevices::rgb(rgba[1]/255, rgba[2]/255, rgba[3]/255),
      code=rgba[3] * 256^2 + (rgba[2] * 256) + rgba[1]
    )
  }

  codes <- match(clabs, sapply(labs, "[[", "code"))
  labels <- sapply(labs, "[[", "label")
  cols <- sapply(labs, "[[", "col")

  new("LabeledNeuroSurface", geometry=geometry,
      indices=as.integer(vertices+1),
      data=as.numeric(codes),
      labels=as.character(labels),
      cols=as.character(cols))

}

#' @noRd
#' @keywords internal
readGIFTIHeader <- function(file_name) {
  hdr <- gifti::readgii(file_name)
  list(header_file=file_name, data_file=file_name,
       info=hdr,
       label=neuroim2::strip_extension(GIFTI_SURFACE_DSET, basename(file_name)))
}

#' @noRd
#' @keywords internal
readGIFTIGZHeader <- function(file_name) {
  hdr <- gifti::readgii(file_name)
  list(header_file=file_name, data_file=file_name,
       info=hdr,
       label=neuroim2::strip_extension(GIFTI_GZ_SURFACE_DSET, basename(file_name)))
}


#' Hemisphere from a FreeSurfer-style file name
#' @noRd
#' @keywords internal
.freesurfer_hemi <- function(file_name) {
  # Match .lh. or _lh. or _lh_ patterns (same as GIFTI)
  bn <- basename(file_name)
  if (grepl("\\.lh\\.|_lh[._]|^lh\\.", bn)) {
    "lh"
  } else if (grepl("\\.rh\\.|_rh[._]|^rh\\.", bn)) {
    "rh"
  } else {
    "unknown"
  }
}

#' Vertex and face counts from line 2 of a FreeSurfer ASCII surface
#' @noRd
#' @keywords internal
.freesurfer_ascii_counts <- function(file_name) {
  counts <- strsplit(trimws(readLines(file_name, n = 2L)[2L]), "[[:space:]]+")
  as.integer(counts[[1L]])
}

#' readFreesurferAsciiHeader
#'
#' @param file_name the file
#' @noRd
#' @keywords internal
readFreesurferAsciiHeader <- function(file_name) {
  ninfo <- .freesurfer_ascii_counts(file_name)
  list(vertices=ninfo[1], faces=ninfo[2], label=neuroim2::strip_extension(FREESURFER_ASCII_SURFACE_DSET, basename(file_name)),
       embed_dimension=3, header_file=file_name, data_file=file_name,
       hemi=.freesurfer_hemi(file_name))
}

#' readFreesurferAsciiGeometry
#'
#' @param file_name the file
#' @return list with `vertices` and zero-based `nodes` (triangles)
#' @noRd
#' @keywords internal
readFreesurferAsciiGeometry <- function(file_name) {
  ninfo <- .freesurfer_ascii_counts(file_name)
  # Vertex rows are "x y z flag"; face rows are "a b c flag".
  vals <- scan(file_name, what = double(), skip = 2L, quiet = TRUE)
  if (length(vals) != 4 * sum(ninfo[1:2])) {
    stop("FreeSurfer ASCII surface does not contain the ", ninfo[1L],
         " vertices and ", ninfo[2L], " faces its header declares: ",
         file_name, call. = FALSE)
  }
  tab <- matrix(vals, ncol = 4L, byrow = TRUE)
  is_vertex <- seq_len(nrow(tab)) <= ninfo[1L]
  list(vertices = tab[is_vertex, 1:3, drop = FALSE],
       nodes = tab[!is_vertex, 1:3, drop = FALSE],
       header_file = file_name, data_file = file_name)
}

#' Read the magic number, comment and counts of a binary triangle surface
#'
#' Leaves the connection positioned at the first vertex coordinate.
#' @noRd
#' @keywords internal
.read_freesurfer_binary_counts <- function(fp, file_name) {
  if (file.info(file_name)$size < 7) {
    stop("File too small to be a valid FreeSurfer binary surface: ",
         file_name, call. = FALSE)
  }
  magic <- readBin(fp, what = "raw", n = 3L)
  if (!identical(magic, as.raw(c(0xff, 0xff, 0xfe)))) {
    stop("Not a supported surface file: ", file_name, ". Expected a ",
         "FreeSurfer binary triangle surface, or a file ending in .asc, ",
         ".gii, .gii.gz, .1D.dset or .niml.dset.", call. = FALSE)
  }
  # "created by ..." followed by an empty line
  readLines(fp, 2L)
  counts <- readBin(fp, what = "integer", n = 2L, size = 4L, endian = "big")
  if (length(counts) != 2L || anyNA(counts) || any(counts < 1L)) {
    stop("Unable to read vertex/face counts from FreeSurfer file: ",
         file_name, call. = FALSE)
  }
  counts
}

#' readFreesurferBinaryHeader
#'
#' @param file_name the file
#' @noRd
#' @keywords internal
readFreesurferBinaryHeader <- function(file_name) {
  fp <- file(file_name, "rb")
  on.exit(close(fp))
  counts <- .read_freesurfer_binary_counts(fp, file_name)

  list(vertices=counts[1L], faces=counts[2L], label=basename(file_name),
       embed_dimension=3, header_file=file_name, data_file=file_name,
       hemi=.freesurfer_hemi(file_name))
}

#' readFreesurferBinaryGeometry
#'
#' @param file_name the file
#' @return list with `coords`, zero-based `faces` and the 4x4 `surf_to_world`
#' @noRd
#' @keywords internal
readFreesurferBinaryGeometry <- function(file_name) {
  fp <- file(file_name, "rb")
  on.exit(close(fp))
  counts <- .read_freesurfer_binary_counts(fp, file_name)
  vcount <- counts[1L]
  fcount <- counts[2L]

  coords <- readBin(fp, what="double", n=vcount*3, size=4, endian="big")
  if (length(coords) < vcount*3) {
    stop("Unable to read all vertex coordinates from FreeSurfer file")
  }
  coords <- matrix(coords, vcount, 3, byrow=TRUE)

  faces <- readBin(fp, what="integer", n=fcount*3, size=4, endian="big")
  if (length(faces) < fcount*3) {
    stop("Unable to read all face indices from FreeSurfer file")
  }
  faces <- matrix(faces, fcount, 3, byrow=TRUE)

  list(coords=coords, faces=faces,
       surf_to_world=.read_freesurfer_volume_geometry(fp),
       header_file=file_name, data_file=file_name)
}

#' Surface-to-scanner transform from a FreeSurfer volume-geometry footer
#'
#' Binary surfaces store vertices in "surface" (tkregister) RAS, whose origin is
#' the centre of the source volume. The optional footer records that volume's
#' direction cosines (`xras`, `yras`, `zras`) and centre (`cras`). The voxel
#' sizes and dimensions cancel in `vox2ras %*% solve(vox2ras_tkr)`, leaving a
#' rotation and the translation `cras`.
#'
#' @param fp connection positioned just after the face indices
#' @return a 4x4 matrix; identity when the footer is absent, is marked invalid,
#'   or states that the vertices are already in scanner RAS
#' @noRd
#' @keywords internal
.read_freesurfer_volume_geometry <- function(fp) {
  TAG_USEREALRAS <- 2L
  TAG_OLD_SURF_GEOM <- 20L
  read_int <- function() readBin(fp, "integer", n = 1L, size = 4L, endian = "big")

  tag <- read_int()
  if (identical(tag, TAG_USEREALRAS)) {
    if (!identical(read_int(), 0L)) return(diag(4))
    tag <- read_int()
  }
  if (!identical(tag, TAG_OLD_SURF_GEOM)) return(diag(4))

  # Later tags are binary, so read only the eight text lines of this block.
  lines <- readLines(fp, n = 8L, warn = FALSE)
  field <- function(key, n) {
    hit <- grep(paste0("^", key, "[[:space:]]*="), lines, value = TRUE)
    if (length(hit) != 1L) return(rep(NA_real_, n))
    txt <- trimws(sub("#.*$", "", sub("^[^=]*=", "", hit)))
    out <- suppressWarnings(as.numeric(strsplit(txt, "[[:space:]]+")[[1L]]))
    if (length(out) == n) out else rep(NA_real_, n)
  }
  if (!identical(field("valid", 1L), 1)) return(diag(4))

  directions <- cbind(field("xras", 3L), field("yras", 3L), field("zras", 3L))
  centre <- field("cras", 3L)
  if (anyNA(directions) || anyNA(centre) ||
      max(abs(crossprod(directions) - diag(3))) > 1e-2) {
    warning("Ignoring a malformed FreeSurfer volume geometry; ",
            "'surf_to_world' is the identity.", call. = FALSE)
    return(diag(4))
  }
  tkr_directions <- cbind(c(-1, 0, 0), c(0, 0, -1), c(0, 1, 0))
  rbind(cbind(directions %*% t(tkr_directions), centre, deparse.level = 0),
        c(0, 0, 0, 1))
}

#' readAFNISurfaceHeader
#'
#' @param file_name the name of the AFNI 1D file
#' @noRd
#' @keywords internal
readAFNISurfaceHeader <- function(file_name) {
  first <- scan(file_name, what = "", nlines = 1L, comment.char = "#",
                quiet = TRUE)
  skip <- 0L
  while (!length(first)) {
    skip <- skip + 1L
    first <- scan(file_name, what = "", skip = skip, nlines = 1L,
                  comment.char = "#", quiet = TRUE)
    if (!length(first) && skip > 1e4) {
      stop("No data found in 1D dataset: ", file_name, call. = FALSE)
    }
  }
  if (length(first) < 2L) {
    stop("A 1D dataset needs a node-index column and at least one data ",
         "column: ", file_name, call. = FALSE)
  }
  cols <- scan(file_name, what = rep(list(double()), length(first)),
               multi.line = FALSE, comment.char = "#", quiet = TRUE)
  dmat <- do.call(cbind, cols)

  list(header_file=file_name, data_file=file_name,
       node_count=nrow(dmat), nels=ncol(dmat)-1,
       label=neuroim2::strip_extension(AFNI_SURFACE_DSET, basename(file_name)),
       data=dmat[, -1L, drop = FALSE],
       nodes=.check_node_column(dmat[, 1L], file_name))
}

#' Validate a zero-based node-index column
#' @noRd
#' @keywords internal
.check_node_column <- function(nodes, file_name) {
  if (anyNA(nodes) || any(nodes < 0) || any(nodes != floor(nodes)) ||
      anyDuplicated(nodes)) {
    stop("Node indices must be unique, non-negative whole numbers: ",
         file_name, call. = FALSE)
  }
  as.vector(nodes)
}


#' Parse the contents of a NIML start tag into label and attributes
#'
#' @param el Text between `<` and `>`. Attribute values may be bare, or quoted
#'   and contain spaces.
#' @return List with label and attr components
#' @noRd
#' @keywords internal
.parse_niml_element <- function(el) {
  el <- trimws(gsub("[[:space:]]+", " ", el))
  label <- sub("^([^ />]+).*$", "\\1", el)
  if (!nzchar(label)) {
    return(list(label = NULL, attr = NULL))
  }
  rest <- substring(el, nchar(label) + 1L)
  pattern <- "([^ =\"'<>]+) ?= ?(\"[^\"]*\"|'[^']*'|[^ \"'>]+)"
  pairs <- regmatches(rest, gregexpr(pattern, rest))[[1L]]
  if (!length(pairs)) {
    return(list(label = label, attr = NULL))
  }
  keys <- trimws(sub("=.*$", "", pairs))
  vals <- gsub("^[\"']|[\"']$", "", trimws(sub("^[^=]*=", "", pairs)))
  list(label = label, attr = stats::setNames(as.list(vals), keys))
}

#' Expand a NIML `ni_type` such as "int,2*float" to one type per value
#' @noRd
#' @keywords internal
.niml_types <- function(ni_type) {
  parts <- strsplit(gsub("[[:space:]]", "", ni_type), ",", fixed = TRUE)[[1L]]
  counted <- grepl("^[0-9]+\\*", parts)
  times <- rep(1L, length(parts))
  times[counted] <- as.integer(sub("\\*.*$", "", parts[counted]))
  types <- rep(sub("^[0-9]+\\*", "", parts), times)
  unknown <- setdiff(types, names(.niml_type_bytes))
  if (length(unknown) || !length(types)) {
    stop("Unsupported NIML ni_type '", ni_type, "'. Supported types are ",
         paste(names(.niml_type_bytes), collapse = ", "), ".", call. = FALSE)
  }
  types
}

#' @noRd
.niml_type_bytes <- c(byte = 1L, short = 2L, int = 4L, float = 4L, double = 8L)

#' Decode the body of a numeric NIML element
#'
#' @param bytes Raw vector holding the whole file
#' @param start Offset of the first body byte
#' @param attr Attribute list of the element
#' @return List with `data` (rows are nodes), `types` and `end`, the offset
#'   after the last byte used
#' @noRd
#' @keywords internal
.read_niml_data <- function(bytes, start, attr) {
  if (is.null(attr$ni_type) || is.null(attr$ni_dimen) ||
      !grepl("^[0-9]+$", attr$ni_dimen)) {
    stop("NIML data element needs 'ni_type' and a one-dimensional ",
         "'ni_dimen'.", call. = FALSE)
  }
  types <- .niml_types(attr$ni_type)
  n <- as.integer(attr$ni_dimen)
  form <- if (is.null(attr$ni_form)) "text" else attr$ni_form

  if (form == "text") {
    close_tag <- grepRaw("<", bytes, offset = start, fixed = TRUE)
    end <- if (length(close_tag)) close_tag else length(bytes) + 1L
    txt <- rawToChar(bytes[seq_len(end - start) + start - 1L])
    vals <- scan(text = txt, what = double(), quiet = TRUE)
    if (length(vals) != n * length(types)) {
      stop("NIML text element has ", length(vals), " values; expected ",
           n * length(types), ".", call. = FALSE)
    }
    return(list(data = matrix(vals, n, length(types), byrow = TRUE),
                types = types, end = end))
  }

  endian <- switch(form, binary.lsbfirst = "little", binary.msbfirst = "big",
                   stop("Unsupported NIML ni_form '", form, "'. Supported ",
                        "forms are text, binary.lsbfirst and ",
                        "binary.msbfirst.", call. = FALSE))
  width <- .niml_type_bytes[types]
  end <- start + n * sum(width)
  if (end > length(bytes) + 1) {
    stop("NIML file ends before its binary data does.", call. = FALSE)
  }
  # Each record holds one node's values, in 'types' order.
  records <- matrix(bytes[seq_len(end - start) + start - 1L], nrow = sum(width))
  first <- cumsum(c(1L, width))
  data <- matrix(0, n, length(types))
  for (j in seq_along(types)) {
    data[, j] <- readBin(
      as.vector(records[seq(first[j], length.out = width[j]), ]),
      what = if (types[j] %in% c("float", "double")) "double" else "integer",
      n = n, size = width[[j]], signed = types[j] != "byte", endian = endian
    )
  }
  list(data = data, types = types, end = end)
}

#' Read the numeric dataset elements of a NIML file
#'
#' @param fname File path to NIML file
#' @return List of SPARSE_DATA and INDEX_LIST elements, each with label, attr,
#'   data and types components
#' @noRd
#' @keywords internal
.parse_niml_file <- function(fname) {
  bytes <- readBin(fname, "raw", n = file.info(fname)$size)
  out <- list()
  pos <- 1L
  while (pos <= length(bytes)) {
    open <- grepRaw("<", bytes, offset = pos, fixed = TRUE)
    if (!length(open)) break
    # The tag ends at the first '>' outside a quoted attribute value.
    tag <- grepRaw("^<([^>\"']|\"[^\"]*\"|'[^']*')*>",
                   bytes[open:min(length(bytes), open + 65535L)], value = TRUE)
    if (!length(tag)) {
      stop("Malformed NIML element in ", fname, call. = FALSE)
    }
    pos <- open + length(tag)
    text <- rawToChar(tag[-c(1L, length(tag))])
    if (grepl("^[/?!]", text)) next

    el <- .parse_niml_element(text)
    if (el$label %in% c("SPARSE_DATA", "INDEX_LIST")) {
      body <- .read_niml_data(bytes, pos, el$attr)
      out[[length(out) + 1L]] <- c(el, body[c("data", "types")])
      pos <- body$end
    } else if (!identical(el$attr$ni_form, "ni_group") && !grepl("/$", text)) {
      # Skip the body of any other element; it may contain '<'.
      close_tag <- paste0("</", el$label, ">")
      at <- grepRaw(close_tag, bytes, offset = pos, fixed = TRUE)
      if (length(at)) pos <- at + nchar(close_tag)
    }
  }
  out
}

#' readNIMLSurfaceHeader
#'
#' @param file_name the name of the NIML file
#' @noRd
#' @keywords internal
readNIMLSurfaceHeader <- function(file_name) {
  elements <- .parse_niml_file(file_name)
  labels <- vapply(elements, "[[", character(1), "label")
  sparse <- elements[labels == "SPARSE_DATA"]
  index <- elements[labels == "INDEX_LIST"]
  if (!length(sparse)) {
    stop("NIML file has no SPARSE_DATA element: ", file_name, call. = FALSE)
  }
  if (length(index) > 1L) {
    stop("NIML file has more than one INDEX_LIST element: ", file_name,
         call. = FALSE)
  }
  if (length(unique(vapply(sparse, function(x) nrow(x$data), integer(1)))) > 1L) {
    stop("NIML SPARSE_DATA elements differ in length: ", file_name,
         call. = FALSE)
  }
  dmat <- do.call(cbind, lapply(sparse, "[[", "data"))

  if (length(index)) {
    idat <- index[[1L]]$data[, 1L]
  } else {
    first <- dmat[, 1L]
    if (ncol(dmat) > 1L && !anyNA(first) && all(first >= 0) &&
        all(first == floor(first)) && !anyDuplicated(first)) {
      warning("readNIMLSurfaceHeader: assuming index is first column of data matrix")
      idat <- first
      dmat <- dmat[, -1L, drop = FALSE]
    } else {
      idat <- seq_len(nrow(dmat)) - 1L
    }
  }
  if (length(idat) != nrow(dmat)) {
    stop("NIML INDEX_LIST and SPARSE_DATA differ in length: ", file_name,
         call. = FALSE)
  }

  list(header_file=file_name, data_file=file_name,
       node_count=nrow(dmat), nels=ncol(dmat),
       label=neuroim2::strip_extension(NIML_SURFACE_DSET, basename(file_name)),
       data=dmat, nodes=.check_node_column(idat, file_name))
}



#' Write Surface Data to File
#'
#' This function writes surface data from a NeuroSurface or NeuroSurfaceVector object to a .1D.dset file.
#'
#' @param surf An object of class \code{NeuroSurface} or \code{NeuroSurfaceVector} containing the surface data to be written.
#' @param outstem A character string specifying the base name for the output file (without extension).
#' @param hemi A character string specifying the hemisphere ("lh" for left, "rh" for right). Default is an empty string.
#'
#' @details
#' The function writes the surface data to a .1D.dset file, which is a tabular data format.
#' The output file contains node indices in the first column, followed by data values in subsequent columns.
#' The file name is constructed by combining \code{outstem}, \code{hemi} (if provided), and the extension ".1D.dset".
#' For NeuroSurfaceVector objects, all columns of data are written. For NeuroSurface objects, only the single data vector is written.
#' Only the vertices listed in \code{indices(surf)} are written, one row each.
#' The data is written without row names, column names, or quotes.
#'
#' @return
#' This function does not return a value. It writes the data to a .1D.dset file as a side effect.
#'
#' @examples
#' \donttest{
#' sg <- example_surface_geometry()
#' nv <- nrow(vertices(sg))
#' ns <- NeuroSurface(geometry = sg, indices = seq_len(nv), data = rnorm(nv))
#' write_surf_data(ns, file.path(tempdir(), "output_data"), "lh")
#' }
#'
#' @importFrom assertthat assert_that
#' @export
write_surf_data <- function(surf, outstem, hemi="") {
  assert_that(inherits(surf, "NeuroSurface") || inherits(surf, "NeuroSurfaceVector"))

  marker <- if (hemi == "") {
    ""
  } else {
    paste0("_", hemi)
  }
  fname <- paste0(outstem, marker, ".1D.dset")

  dat <- if (inherits(surf, "NeuroSurfaceVector")) {
    # Rows of 'data' are vertices, so select the ones that hold data.
    as.matrix(surf@data[surf@indices, , drop = FALSE])
  } else {
    matrix(surf@data, ncol = 1L)
  }
  # Integer nodes keep 100000 from being written as 1e+05.
  out <- data.frame(surf@indices - 1L, dat)
  readr::write_delim(out, fname, delim = " ", col_names = FALSE,
                     progress = FALSE)
  invisible(NULL)
}


#' Read Surface Data from a File
#'
#' @description
#' This function reads surface data from a file in one of the supported formats.
#'
#' @param surface_name the name of the file containing the surface geometry.
#' @param surface_data_name the name of the file containing the values to be mapped to the surface (optional).
#' @param colind the columns/samples to load (optional), only if \code{surface_data_name} is not \code{NULL}
#' @param nodeind the subset of node indices to load
#'
#' @return an instance of the class:
#'  \code{\linkS4class{SurfaceGeometry}}
#'  or \code{\linkS4class{NeuroSurface}}
#'  or \code{\linkS4class{NeuroSurfaceVector}}
#'
#' @details
#' The function supports reading surface data from various formats including:
#' \itemize{
#'   \item Freesurfer ASCII (.asc)
#'   \item Freesurfer binary
#'   \item GIFTI (.gii)
#'   \item AFNI 1D dataset (.1D.dset)
#'   \item NIML Surface Dataset (.niml.dset), as text or as little- or
#'     big-endian binary
#' }
#'
#' The format is determined automatically from the file extension. A file with
#' none of these extensions, such as \code{lh.white}, is read as a FreeSurfer
#' binary triangle surface.
#'
#' FreeSurfer binary surfaces keep the coordinates stored in the file, which are
#' relative to the centre of the source volume. When the file records that
#' volume's geometry, the transform to scanner RAS is stored in
#' \code{\link{surf_to_world}}, and \code{\link{vol_to_surf}} applies it.
#' Otherwise the transform is the identity.
#'
#' When data are loaded, \code{indices()} of the result lists every vertex
#' present in the data file, including vertices whose value is zero or missing.
#' In a \code{NeuroSurfaceVector}, the rows of vertices absent from the file
#' are zero.
#'
#' @examples
#' \donttest{
#' # Find the path to the example surface file in the package
#' surf_file <- system.file("extdata", "std.8_lh.smoothwm.asc", package = "neurosurf")
#'
#' # Check if the file exists
#' if (file.exists(surf_file)) {
#'   # Read the surface geometry (returns SurfaceGeometry for geometry-only files)
#'   surf <- read_surf(surf_file)
#'
#'   # Display basic information about the surface
#'   print(surf)
#'
#'   # Get vertex coordinates
#'   head(coords(surf))
#' }
#' }
#' @export
read_surf  <- function(surface_name, surface_data_name=NULL, colind=NULL, nodeind=NULL) {
  if (is.null(surface_data_name)) {
    surf_source <- SurfaceGeometrySource(surface_name)
    load_data(surf_source)
  } else {
    src <- NeuroSurfaceSource(surface_name, surface_data_name, colind, nodeind)
    load_data(src)
  }
}

#' load surface data and link to \code{\linkS4class{SurfaceGeometry}}
#'
#' @param geometry a \code{\linkS4class{SurfaceGeometry}} instance
#' @param surface_data_name the name of the file containing the values to be mapped to the surface.
#' @param colind the subset column indices of surface dataset to load (optional)
#' @param nodeind the subset node indices of surface dataset to include (optional)
#' @return an instance of the class \code{\linkS4class{NeuroSurface}} or \code{\linkS4class{NeuroSurfaceVector}}
#' @examples
#' \donttest{
#' # Load geometry and surface data file
#' # geom <- read_surf_geometry("lh.white")
#' # surf_data <- read_surf_data(geom, "lh.thickness.1D.dset")
#' }
#'
#' @export
read_surf_data  <- function(geometry, surface_data_name, colind=NULL, nodeind=NULL) {
  src <- NeuroSurfaceSource(geometry, surface_data_name, colind, nodeind)
  load_data(src)
}


#' Read Surface Data Sequence
#'
#' Load one or more surface datasets for both left and right hemispheres.
#'
#' @param leftGeometry a \code{\linkS4class{SurfaceGeometry}} instance for the left hemisphere
#' @param rightGeometry a \code{\linkS4class{SurfaceGeometry}} instance for the right hemisphere
#' @param leftDataNames a \code{character} vector indicating names of left-hemisphere surface data files to be mapped to geometry.
#' @param rightDataNames a \code{character} vector indicating names of right-hemisphere surface data files to be mapped to geometry.
#' @return A \code{\linkS4class{BilatNeuroSurfaceVector}} whose columns are the
#'   columns of the data files, in the order given. A vertex that is present in
#'   only some of a hemisphere's files is \code{NA} in the columns of the others.
#' @importFrom assertthat assert_that
#' @export
read_surf_data_seq <- function(leftGeometry, rightGeometry, leftDataNames, rightDataNames) {
  assert_that(length(leftDataNames) == length(rightDataNames))
  assert_that(length(leftDataNames) > 0)

  load_hemisphere <- function(geometry, data_names) {
    if (is.character(geometry)) {
      geometry <- read_surf_geometry(geometry)
    }
    assert_that(is_surface_like(geometry))
    parts <- lapply(data_names, function(name) {
      load_data(NeuroSurfaceSource(geometry, name, NULL))
    })
    support <- sort(unique(unlist(lapply(parts, indices))))
    columns <- lapply(parts, function(part) {
      vals <- if (is(part, "NeuroSurfaceVector")) {
        as.matrix(part)
      } else {
        x <- matrix(0, .surface_vertex_count(geometry), 1L)
        x[indices(part), 1L] <- part@data
        x
      }
      vals[setdiff(support, indices(part)), ] <- NA_real_
      vals
    })
    NeuroSurfaceVector(geometry, support, do.call(cbind, columns))
  }

  new("BilatNeuroSurfaceVector",
      left = load_hemisphere(leftGeometry, leftDataNames),
      right = load_hemisphere(rightGeometry, rightDataNames))
}


#' read_meta_info
#'
#' @param x the file descriptor object
#' @param file_name the name of the file containing meta information.
#' @return A metadata information object describing the surface file structure
#' @export
#' @rdname read_meta_info-methods
#' @importMethodsFrom neuroim2 read_meta_info
setMethod(f="read_meta_info",signature=signature(x= "AFNISurfaceFileDescriptor"),
          def=function(x, file_name) {
            .read_meta_info(x, file_name, readAFNISurfaceHeader, NIMLSurfaceDataMetaInfo)
          })

#' @rdname read_meta_info-methods
#' @export
setMethod(f="read_meta_info",signature=signature(x= "NIMLSurfaceFileDescriptor"),
          def=function(x, file_name) {
            .read_meta_info(x, file_name, readNIMLSurfaceHeader, NIMLSurfaceDataMetaInfo)
          })


#' @rdname read_meta_info-methods
#' @export
setMethod(f="read_meta_info",signature=signature(x= "FreesurferAsciiSurfaceFileDescriptor"),
          def=function(x, file_name) {
            .read_meta_info(x, file_name, readFreesurferAsciiHeader, FreesurferSurfaceGeometryMetaInfo)
          })


#' @rdname read_meta_info-methods
#' @export
setMethod(f="read_meta_info",signature=signature(x= "FreesurferBinarySurfaceFileDescriptor"),
          def=function(x, file_name) {
            # Binary surfaces have no fixed extension (lh.white, lh.pial, ...),
            # so the file name cannot be matched against the descriptor.
            if (!file.exists(file_name)) {
              stop("Surface file not found: ", file_name, call. = FALSE)
            }
            FreesurferSurfaceGeometryMetaInfo(x, readFreesurferBinaryHeader(file_name))
          })

#' @rdname read_meta_info-methods
#' @export
setMethod(f="read_meta_info",signature=signature(x= "GIFTISurfaceFileDescriptor"),
          def=function(x, file_name) {
            # Plain and gzipped GIFTI share this descriptor class.
            reader <- if (identical(x@header_extension, "gii.gz")) {
              readGIFTIGZHeader
            } else {
              readGIFTIHeader
            }
            .read_meta_info(x, file_name, reader, GIFTISurfaceGeometryMetaInfo)
          })



#' load_data
#' @rdname load_data-methods
#' @export
setMethod(f="load_data", signature=c("NeuroSurfaceVectorSource"),
          def=function(x) {

            nvert <- .surface_vertex_count(x@geometry)
            reader <- data_reader(x@data_meta_info,0)

            ## the node indices of the data file -- this could be a subset of the nodes in the surface geometry.
            nodes <- neuroim2::read_columns(reader, as.integer(0)) + 1
            .check_nodes_in_geometry(nodes, nvert)

            keep <- which(nodes %in% x@nodeind)
            keep <- keep[order(nodes[keep])]
            valid_nodes <- as.integer(nodes[keep])

            mat <- neuroim2::read_columns(reader, as.integer(x@colind))
            mat <- unname(mat[keep, , drop = FALSE])

            ## Rows of the result are vertices, whatever the order of the file.
            mat <- if (length(valid_nodes) / nvert < .5) {
              Matrix::sparseMatrix(i = rep(valid_nodes, ncol(mat)),
                                   j = rep(seq_len(ncol(mat)), each = nrow(mat)),
                                   x = as.numeric(mat),
                                   dims = c(nvert, ncol(mat)))
            } else {
              m <- matrix(0, nvert, ncol(mat))
              m[valid_nodes, ] <- mat
              Matrix::Matrix(m)
            }

            new("NeuroSurfaceVector", geometry=x@geometry,
                indices=valid_nodes, data=mat)
          })


#' @noRd
#' @keywords internal
.check_nodes_in_geometry <- function(nodes, vertex_count) {
  if (length(nodes) && max(nodes) > vertex_count) {
    stop("Data file refers to node ", max(nodes) - 1L, " (zero-based), but the ",
         "geometry has only ", vertex_count, " vertices.", call. = FALSE)
  }
}


#' @export
#' @rdname load_data-methods
setMethod(f="load_data", signature=c("NeuroSurfaceSource"),
          def=function(x) {
            geometry <- x@geometry
            reader <- data_reader(x@data_meta_info,as.integer(0))
            nodes <- neuroim2::read_columns(reader,as.integer(0)) + 1
            .check_nodes_in_geometry(nodes, .surface_vertex_count(geometry))

            keep <- nodes %in% x@nodeind
            nodes <- nodes[keep]

            vals <- neuroim2::read_columns(reader, as.integer(x@colind))[,1]
            # Pass only the read indices and their corresponding data values
            NeuroSurface(geometry=geometry, indices = nodes, data = vals[keep])
          })




#' @export
#' @rdname load_data-methods
setMethod(f="load_data", signature=c("FreesurferSurfaceGeometryMetaInfo"),
          def=function(x) {
            loadFSSurface(x)
          })

#' @export
#' @rdname load_data-methods
setMethod(f="load_data", signature=c("GIFTISurfaceGeometryMetaInfo"),
          def=function(x) {
            loadGIFTISurface(x)
          })

#' Load GIFTI surface geometry
#'
#' Loads a GIFTI (\code{.surf.gii}) surface into a
#' \code{\linkS4class{SurfaceGeometry}}. The usual public entry point for
#' reading a surface from disk is \code{\link{read_surf_geometry}} /
#' \code{\link{read_surf}}; this function is the GIFTI-specific loader it
#' dispatches to. For convenience it also accepts a file path directly, in
#' which case the header is read internally.
#'
#' @param meta_info either a \code{GIFTISurfaceGeometryMetaInfo} instance, or a
#'   length-one character path to a \code{.surf.gii} / \code{.gii} file.
#' @details requires rgl library
#' @return a class of type \code{SurfaceGeometry}
#'
#' @examples
#' \donttest{
#' # Either pass a path directly ...
#' # geom <- loadGIFTISurface("lh.midthickness.surf.gii")
#' # ... or go through the meta-info object:
#' # meta <- read_meta_info(neurosurf:::GIFTI_SURFACE_DSET, "lh.midthickness.surf.gii")
#' # geom <- loadGIFTISurface(meta)
#' }
#'
#' @export
loadGIFTISurface <- function(meta_info) {
  if (!requireNamespace("rgl", quietly = TRUE)) {
    stop("Pkg rgl needed for this function to work. Please install it.",
         call. = FALSE)
  }

  # Convenience: accept a file path and read the header for the caller, so that
  # loadGIFTISurface("file.gii") works as users intuitively expect.
  if (is.character(meta_info)) {
    if (length(meta_info) != 1L) {
      stop("loadGIFTISurface() accepts a single file path, not a vector.",
           call. = FALSE)
    }
    if (!file.exists(meta_info)) {
      stop("GIFTI surface file not found: ", meta_info, call. = FALSE)
    }
    descriptor <- findSurfaceDescriptor(meta_info)
    if (!is(descriptor, "GIFTISurfaceFileDescriptor")) {
      stop("Not a GIFTI surface file (expected .gii / .gii.gz): ", meta_info,
           call. = FALSE)
    }
    meta_info <- read_meta_info(descriptor, meta_info)
  }

  # The info slot contains the gifti object from readgii()
  gii <- meta_info@info

  # Extract vertices (pointset) and faces (triangle) from gifti data
  vertices <- gii$data$pointset
  faces <- gii$data$triangle

  # Build graph from mesh
  graph <- meshToGraph(vertices, faces)

  # Create mesh - note that GIFTI faces are 0-indexed, need to add 1
  mesh <- rgl::tmesh3d(as.vector(t(vertices)), as.vector(t(faces)) + 1, homogeneous = FALSE)

  # Extract surf_to_world transform from GIFTI CoordinateSystemTransformMatrix if present
  # The transform is typically stored in data_info for the pointset data array
  surf_to_world <- .extract_gifti_transform(gii)

  new("SurfaceGeometry", mesh = mesh, graph = graph, hemi = meta_info@hemi,
      label = meta_info@label, surf_to_world = surf_to_world)
}


#' Recursively locate a 4x4 numeric affine matrix within a nested structure
#'
#' @param x an object that may be (or contain) a 4x4 numeric matrix
#' @return a 4x4 numeric matrix, or \code{NULL} if none is found
#' @noRd
#' @keywords internal
.find_4x4 <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.matrix(x) && is.numeric(x) && nrow(x) == 4L && ncol(x) == 4L) {
    return(x)
  }
  # A data.frame holding a 4x4 grid of numbers (some gifti versions parse this way)
  if (is.data.frame(x) && nrow(x) == 4L && ncol(x) == 4L &&
      all(vapply(x, is.numeric, logical(1)))) {
    m <- tryCatch(data.matrix(x), error = function(e) NULL)
    if (!is.null(m) && is.numeric(m) && nrow(m) == 4L && ncol(m) == 4L) {
      return(m)
    }
    return(NULL)
  }
  # Sixteen row-major values: a vector, or the 1x16 matrix gifti returns when
  # the file stores the affine on a single line.
  if (is.numeric(x) && length(x) == 16L && (!is.matrix(x) || 1L %in% dim(x))) {
    return(matrix(as.vector(x), nrow = 4L, ncol = 4L, byrow = TRUE))
  }
  if (is.list(x)) {
    for (el in x) {
      m <- .find_4x4(el)
      if (!is.null(m)) {
        return(m)
      }
    }
  }
  NULL
}

#' Extract coordinate transform from GIFTI object
#'
#' Pulls the surface-to-world affine (the GIFTI
#' \code{CoordinateSystemTransformMatrix} attached to the POINTSET data array)
#' out of the object returned by \code{gifti::readgii()}. With
#' \code{gifti} 0.8 or later the parsed transforms live in \code{gii$parsed_transformations}
#' (one entry per data array), while \code{gii$data_info} is a
#' \code{data.frame} of per-array attributes rather than a list carrying the
#' transform. Older layouts that stored \code{$trans_mat} per data array are
#' still handled. Returns the 4x4 identity when no usable transform is present.
#'
#' @param gii gifti object returned by gifti::readgii()
#' @return 4x4 affine transformation matrix (identity if not found)
#' @noRd
#' @keywords internal
.extract_gifti_transform <- function(gii) {
  # Default to identity
  xform <- diag(4)

  # Identify which data array is the POINTSET so we prefer its transform.
  # In current gifti, data_info is a data.frame with one row per data array.
  pointset_idx <- NULL
  di <- gii$data_info
  if (is.data.frame(di)) {
    if (!is.null(di$name)) {
      hit <- which(tolower(as.character(di$name)) == "pointset")
      if (length(hit) > 0) pointset_idx <- hit[1]
    }
    if (is.null(pointset_idx) && !is.null(di$Intent)) {
      hit <- grep("POINTSET", as.character(di$Intent), ignore.case = TRUE)
      if (length(hit) > 0) pointset_idx <- hit[1]
    }
  }

  # Each field is a list with one (possibly nested / possibly empty) entry per
  # data array. Search the POINTSET entry in both representations before
  # considering a transform attached to another data array.
  fields <- list(gii$parsed_transformations, gii$transformations)
  for (field in fields) {
    if (is.null(field)) next
    if (!is.null(pointset_idx) && is.list(field) &&
        pointset_idx <= length(field)) {
      m <- .find_4x4(field[[pointset_idx]])
      if (!is.null(m)) {
        return(m)
      }
    }

  }

  # If the POINTSET carries no usable transform, prefer the parsed
  # representation and then fall back to the raw transformations field.
  for (field in fields) {
    if (is.null(field)) next
    m <- .find_4x4(field)
    if (!is.null(m)) {
      return(m)
    }
  }

  # Legacy fallback: older code paths (and some test fixtures) stored the
  # transform in a list-shaped data_info as $trans_mat per data array. Guard
  # against the modern data.frame shape, where `$` would misbehave.
  if (is.list(di) && !is.data.frame(di)) {
    # Prefer a POINTSET-labelled entry, then any entry with a valid matrix.
    for (info in di) {
      if (is.list(info) && !is.null(info$intent) && !is.null(info$trans_mat) &&
          grepl("POINTSET", as.character(info$intent), ignore.case = TRUE)) {
        m <- .find_4x4(info$trans_mat)
        if (!is.null(m)) {
          return(m)
        }
      }
    }
    for (info in di) {
      if (is.list(info) && !is.null(info$trans_mat)) {
        m <- .find_4x4(info$trans_mat)
        if (!is.null(m)) {
          return(m)
        }
      }
    }
  }

  xform
}




#' load Freesurfer ascii surface
#'
#' @param meta_info instance of type \code{FreesurferSurfaceGeometryMetaInfo}
#' @param surf_to_world Optional 4x4 affine transformation matrix from surface (tkr-RAS)
#'   coordinates to world (scanner RAS) coordinates. If \code{NULL} (the default),
#'   a binary surface uses the volume geometry recorded in the file, when it has
#'   one, and any other surface uses the identity. ASCII surfaces do not record
#'   it; their transform can be computed from the source volume (see
#'   \code{mri_info --vox2ras-tkr} and \code{--vox2ras}).
#' @details requires rgl library
#' @return a class of type \code{SurfaceGeometry}
#'
#' @examples
#' \donttest{
#' # Requires FreeSurfer surface file
#' # meta <- read_meta_info(FreesurferAsciiSurfaceFileDescriptor(), "lh.pial.asc")
#' # geom <- loadFSSurface(meta)
#' }
#'
#' @importFrom plyr rbind.fill.matrix
#' @export
loadFSSurface <- function(meta_info, surf_to_world = NULL) {
  if (!requireNamespace("rgl", quietly = TRUE)) {
    stop("Pkg rgl needed for this function to work. Please install it.",
         call. = FALSE)
  }

  if (!is.null(surf_to_world) &&
      (!is.matrix(surf_to_world) || !identical(dim(surf_to_world), c(4L, 4L)))) {
    stop("surf_to_world must be a 4x4 matrix.")
  }

  if (meta_info@file_descriptor@file_format == "Freesurfer_BINARY") {
    bdat <- readFreesurferBinaryGeometry(meta_info@data_file)
    graph <- meshToGraph(bdat$coords, bdat$faces)
    mesh <- rgl::tmesh3d(as.vector(t(bdat$coords)), as.vector(t(bdat$faces))+1, homogeneous=FALSE)
    new("SurfaceGeometry", mesh = mesh, graph = graph, hemi = meta_info@hemi,
        label = meta_info@label,
        surf_to_world = surf_to_world %||% bdat$surf_to_world)

  } else {

    meshname <- meta_info@header_file
    message("loading ", meshname)
    adat <- readFreesurferAsciiGeometry(meshname)
    vertices <- adat$vertices
    nodes <- adat$nodes

    graph <- meshToGraph(vertices, nodes)

    if (meta_info@hemi == "unknown") {
      if (mean(vertices[,1]) < 0) {
        meta_info@hemi <- "lh"
      } else if (mean(vertices[,1]) > 0) {
        meta_info@hemi <- "rh"
      }
    }

    mesh <- rgl::tmesh3d(as.vector(t(vertices)), as.vector(t(nodes))+1, homogeneous=FALSE)
    new("SurfaceGeometry", mesh = mesh, graph = graph, hemi = meta_info@hemi,
        label = meta_info@label, surf_to_world = surf_to_world %||% diag(4))
  }
}




#' @noRd
#' @keywords internal
.read_meta_info <- function(desc, file_name, readFunc, constructor) {
  hfile <- neuroim2::header_file(desc, file_name)
  header <- readFunc(hfile)
  header$file_name <- hfile
  constructor(desc, header)
}


#' Create a Column Reader for Surface Data
#'
#' @description
#' Creates a column reader object for accessing surface data.
#'
#' @param x A SurfaceGeometryMetaInfo object
#' @return A \code{ColumnReader} object for accessing surface data columns
#' @rdname data_reader-methods
#' @export
#' @importClassesFrom neuroim2 ColumnReader
setMethod(f="data_reader", signature=signature("SurfaceGeometryMetaInfo"),
          def=function(x) {
            if (!all(c("data", "node_indices") %in% slotNames(x))) {
              stop("data_reader requires 'data' and 'node_indices' slots",
                   call. = FALSE)
            }
            reader <- function(i) {
              if (length(i) == 1 && i == 0) {
                x@node_indices
              } else {
                x@data[, i, drop = FALSE]
              }
            }

            neuroim2::ColumnReader(nrow = as.integer(nrow(x@data)),
                                   ncol = as.integer(ncol(x@data)),
                                   reader = reader)
          })


#' @rdname data_reader-methods
#' @export
setMethod(f="data_reader", signature=signature("NIMLSurfaceDataMetaInfo"),
          def=function(x) {
            reader <- function(i) {
              if (length(i) == 1 && i == 0) {
                x@node_indices
              } else {
                x@data[,i,drop=FALSE]
              }
            }

            neuroim2::ColumnReader(nrow=as.integer(nrow(x@data)), ncol=as.integer(ncol(x@data)), reader=reader)
            #new("ColumnReader", nrow=as.integer(nrow(x@data)), ncol=as.integer(ncol(x@data)), reader=reader)
          })



#' @noRd
findSurfaceDescriptor <- function(file_name) {
  if (neuroim2::file_matches(NIML_SURFACE_DSET, file_name)) NIML_SURFACE_DSET
  else if (neuroim2::file_matches(FREESURFER_ASCII_SURFACE_DSET, file_name)) FREESURFER_ASCII_SURFACE_DSET
  else if (neuroim2::file_matches(AFNI_SURFACE_DSET, file_name)) AFNI_SURFACE_DSET
  else if (neuroim2::file_matches(GIFTI_SURFACE_DSET, file_name)) GIFTI_SURFACE_DSET
  else if (neuroim2::file_matches(GIFTI_GZ_SURFACE_DSET, file_name)) GIFTI_GZ_SURFACE_DSET
  else FREESURFER_BINARY_SURFACE_DSET
}

#' @noRd
GIFTI_SURFACE_DSET <- new("GIFTISurfaceFileDescriptor",
                         file_format="GIFTI",
                         header_encoding="raw",
                         header_extension="gii",
                         data_encoding="gii",
                         data_extension="gii")
#' @noRd
GIFTI_GZ_SURFACE_DSET <- new("GIFTISurfaceFileDescriptor",
                          file_format="GIFTI",
                          header_encoding="raw",
                          header_extension="gii.gz",
                          data_encoding="gii.gz",
                          data_extension="gii.gz")

#' @noRd
NIML_SURFACE_DSET <- new("NIMLSurfaceFileDescriptor",
                         file_format="NIML",
                         header_encoding="raw",
                         header_extension="niml.dset",
                         data_encoding="raw",
                         data_extension="niml.dset")

#' @noRd
AFNI_SURFACE_DSET <- new("AFNISurfaceFileDescriptor",
                         file_format="1D",
                         header_encoding="raw",
                         header_extension="1D.dset",
                         data_encoding="raw",
                         data_extension="1D.dset")

#' @noRd
FREESURFER_ASCII_SURFACE_DSET <- new("FreesurferAsciiSurfaceFileDescriptor",
                                     file_format="Freesurfer_ASCII",
                                     header_encoding="text",
                                     header_extension="asc",
                                     data_encoding="raw",
                                     data_extension="asc")

#' @noRd
FREESURFER_BINARY_SURFACE_DSET <- new("FreesurferBinarySurfaceFileDescriptor",
                                     file_format="Freesurfer_BINARY",
                                     header_encoding="raw",
                                     header_extension=".",
                                     #header_extension=c("orig", "pial", "inflated", "sphere", "sphere.reg", "white", "smoothwm", "thickness", "volume"),
                                     data_encoding="raw",
                                     data_extension=".")
                                     #data_extension=c("orig", "pial", "inflated", "sphere", "sphere.reg", "white", "smoothwm", "thickness", "volume"))



#' Constructor for \code{\linkS4class{SurfaceGeometryMetaInfo}} class
#' @param descriptor the file descriptor
#' @param header a \code{list} containing header information
#' @noRd
#' @keywords internal
FreesurferSurfaceGeometryMetaInfo <- function(descriptor, header) {
  stopifnot(is.numeric(header$vertices))
  stopifnot(is.numeric(header$faces))

  new("FreesurferSurfaceGeometryMetaInfo",
      header_file=header$header_file,
      data_file=header$data_file,
      file_descriptor=descriptor,
      vertices=as.integer(header$vertices),
      faces=as.integer(header$faces),
      label=as.character(header$label),
      hemi=header$hemi,
      embed_dimension=as.integer(header$embed_dimension))
}


#' Constructor for \code{\linkS4class{SurfaceDataMetaInfo}} class
#' @param descriptor the file descriptor
#' @param header a \code{list} containing header information
#' @noRd
#' @keywords internal
SurfaceDataMetaInfo <- function(descriptor, header) {
  stopifnot(is.numeric(header$nodes))

  node_count <- if (!is.null(header$node_count)) {
    header$node_count
  } else if (length(header$nodes) == 1L) {
    header$nodes
  } else {
    length(header$nodes)
  }

  new("SurfaceDataMetaInfo",
      header_file=header$header_file,
      data_file=header$data_file,
      file_descriptor=descriptor,
      node_count=as.integer(node_count),
      nels=as.integer(header$nels),
      label=as.character(header$label))
}

#' Constructor for \code{\linkS4class{NIMLSurfaceDataMetaInfo}} class
#' @param descriptor the file descriptor
#' @param header a \code{list} containing header information
#' @noRd
#' @keywords internal
NIMLSurfaceDataMetaInfo <- function(descriptor, header) {
  stopifnot(is.numeric(header$nodes))

  new("NIMLSurfaceDataMetaInfo",
      header_file=header$header_file,
      data_file=header$data_file,
      file_descriptor=descriptor,
      node_count=as.integer(header$node_count),
      nels=as.integer(header$nels),
      label=as.character(header$label),
      data=header$data,
      node_indices=as.integer(header$nodes))
}

#' Create a \code{NIMLSurfaceDataMetaInfo} instance from an AFNI header
#'
#' @param descriptor the file descriptor
#' @param header a \code{list} containing header information
#' @noRd
#' @keywords internal
AFNISurfaceDataMetaInfo <- function(descriptor, header) {
  stopifnot(is.numeric(header$nodes))

  new("NIMLSurfaceDataMetaInfo",
      header_file=header$header_file,
      data_file=header$data_file,
      file_descriptor=descriptor,
      node_count=as.integer(header$node_count),
      nels=as.integer(header$nels),
      label=as.character(header$label),
      data=header$data,
      node_indices=as.integer(header$nodes))
}

#' Constructor for \code{GIFTISurfaceGeometryMetaInfo} class
#' @param descriptor the file descriptor
#' @param header a \code{list} containing header information
#' @noRd
#' @keywords internal
GIFTISurfaceGeometryMetaInfo <- function(descriptor, header) {
  id0 <- which(header$info$data_info$name == "pointset")
  id1 <- which(header$info$data_info$name == "triangle")
  assertthat::assert_that(length(id0) > 0, msg="gifti surface file must have pointset")
  assertthat::assert_that(length(id1) > 0, msg="gifti surface file must have triangles")

  # Determine hemisphere from file name. Handle both FreeSurfer-style
  # (lh./rh.) and BIDS/TemplateFlow-style (hemi-L/hemi-R) naming.
  bn <- basename(header$header_file)
  hemi <- "unknown"
  if (grepl("\\.lh\\.|_lh[._]|^lh\\.|hemi-L(?![a-zA-Z])|hemi-lh", bn, perl = TRUE)) {
    hemi <- "lh"
  } else if (grepl("\\.rh\\.|_rh[._]|^rh\\.|hemi-R(?![a-zA-Z])|hemi-rh", bn, perl = TRUE)) {
    hemi <- "rh"
  }

  # GIFTI can record the cortical side on the file or its pointset array.
  key <- "AnatomicalStructurePrimary"
  file_meta <- header$info$file_meta
  point_meta <- header$info$data_meta[[id0[1L]]]
  structures <- c(file_meta[names(file_meta) == key],
                  point_meta[point_meta[, "names"] == key, "vals"])
  sides <- c(hemi, c("lh", "rh")[match(structures, c("CortexLeft", "CortexRight"))])
  known <- unique(sides[!is.na(sides) & sides != "unknown"])
  if (length(known) > 1L) {
    stop("GIFTI surface has conflicting hemisphere information: ", bn,
         call. = FALSE)
  }
  if (length(known)) hemi <- known[[1L]]

  new("GIFTISurfaceGeometryMetaInfo",
      header_file=header$header_file,
      data_file=header$data_file,
      file_descriptor=descriptor,
      vertices=as.integer(header$info$data_info$Dim0[id0]),
      faces=as.integer(header$info$data_info$Dim0[id1]),
      embed_dimension=3L,
      label=as.character(header$label),
      hemi=hemi,
      info=header$info)
}

#' Constructor for \code{GIFTISurfaceDataMetaInfo} class
#' @param descriptor the file descriptor
#' @param header a \code{list} containing header information
#' @noRd
#' @keywords internal
GIFTISurfaceDataMetaInfo <- function(descriptor, header) {
  #stopifnot(is.numeric(header$nodes))
  #browser()
  id0 <- which(header$info$data_info$name == "pointset")
  id1 <- which(header$info$data_info$name == "triangle")
  assertthat::assert_that(length(id0) > 0, msg="gifti surface file must have pointset")
  assertthat::assert_that(length(id1) > 0, msg="gifti surface file must have triangles")
  new("GIFTISurfaceDataMetaInfo",
      header_file=header$header_file,
      data_file=header$data_file,
      file_descriptor=descriptor,
      node_count=as.integer(header$info$data_info$Dim0[id0]),
      nels=1L,
      label=as.character(header$label),
      info=header$info)
}

#' show
#' @param object A SurfaceGeometryMetaInfo object
#' @rdname show-methods
#' @export
setMethod(f="show", signature=signature("SurfaceGeometryMetaInfo"),
          def=function(object) {
            cat("an instance of class",  class(object), "\n\n")
            cat("number of vertices:", "\t", object@vertices, "\n")
            cat("number of faces:", "\t", object@faces, "\n")
            cat("label:", "\t", object@label, "\n")
            cat("hemisphere:", "\t", object@hemi, "\n")
            cat("embed dimension:", "\t", object@embed_dimension, "\n")
          })

#' @rdname show-methods
#' @export
setMethod(f="show", signature=signature("SurfaceDataMetaInfo"),
          def=function(object) {
            cat("an instance of class",  class(object), "\n\n")
            cat("node_count:", "\t", object@node_count, "\n")
            cat("nels:", "\t", object@nels, "\n")
            cat("label:", "\t", object@label, "\n")
          })
