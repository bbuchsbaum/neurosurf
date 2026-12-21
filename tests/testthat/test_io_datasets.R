# Files are written byte by byte here, so expected values do not depend on the
# package's own writers.

io_dir <- function() {
  dir <- tempfile("neurosurf-io-")
  dir.create(dir)
  dir
}

# A strip of `n` vertices: triangles (1,2,3), (2,3,4), ...
strip_surface <- function(n = 10L, hemi = "lh") {
  id <- seq_len(n) - 1L
  verts <- cbind(id %/% 2, id %% 2, id * 0.25)
  SurfaceGeometry(verts, cbind(0:(n - 3L), 1:(n - 2L), 2:(n - 1L)), hemi)
}

write_1d <- function(tab, path) {
  write.table(tab, path, row.names = FALSE, col.names = FALSE)
  path
}

write_fs_binary <- function(path, verts, faces0, footer = raw()) {
  con <- file(path, "wb")
  on.exit(close(con))
  writeBin(as.raw(c(255, 255, 254)), con)
  writeBin(charToRaw("created by test\n\n"), con)
  writeBin(as.integer(c(nrow(verts), nrow(faces0))), con, size = 4, endian = "big")
  writeBin(as.vector(t(verts)), con, size = 4, endian = "big")
  writeBin(as.integer(t(faces0)), con, size = 4, endian = "big")
  writeBin(footer, con)
  path
}

fs_footer <- function(xras, yras, zras, cras, valid = 1L, real_ras = 0L) {
  int <- function(x) writeBin(as.integer(x), raw(), size = 4, endian = "big")
  row <- function(key, x) sprintf("%s = %s\n", key, paste(sprintf("%.10f", x), collapse = " "))
  c(int(2L), int(real_ras), int(20L), charToRaw(paste0(
    "valid = ", valid, "  # volume info valid\n",
    "filename = orig.mgz\nvolume = 256 240 200\n",
    "voxelsize = 1.0000 1.0000 1.2000\n",
    row("xras  ", xras), row("yras  ", yras), row("zras  ", zras),
    row("cras  ", cras)
  )), int(c(32L, 0L, 4L)), as.raw(c(0x47, 0xa5, 0xf4, 0xa7)))
}

test_that("FreeSurfer binary surfaces read under every standard name", {
  dir <- io_dir()
  geom <- strip_surface()
  for (name in c("lh.white", "lh.pial", "lh.inflated", "lh.orig", "lh.smoothwm",
                 "rh.sphere", "rh.sphere.reg", "sub-01.rh.white")) {
    path <- write_fs_binary(file.path(dir, name), coords(geom), faces(geom) - 1L)
    got <- read_surf_geometry(path)
    expect_equal(coords(got), coords(geom), tolerance = 1e-6)
    expect_equal(faces(got), faces(geom))
    expect_identical(got@hemi, if (grepl("rh", name)) "rh" else "lh")
    expect_identical(got@label, name)
    expect_equal(surf_to_world(got), diag(4))
  }
})

test_that("files that are not surfaces are rejected clearly", {
  path <- file.path(io_dir(), "lh.thickness")
  writeBin(as.raw(c(255, 255, 255, rep(0, 40))), path)
  expect_error(read_surf_geometry(path), "Not a supported surface file")
  expect_error(read_surf_data(strip_surface(), "missing.1D.dset"), "not found")
})

test_that("the FreeSurfer volume geometry becomes surf_to_world", {
  dir <- io_dir()
  geom <- strip_surface()
  # An oblique, sagittally acquired volume.
  a <- 0.2
  tilt <- rbind(c(1, 0, 0), c(0, cos(a), -sin(a)), c(0, sin(a), cos(a)))
  dirs <- tilt %*% cbind(c(-1, 0, 0), c(0, 0, -1), c(0, 1, 0))
  centre <- c(3, -14, 21.5)
  footer <- fs_footer(dirs[, 1], dirs[, 2], dirs[, 3], centre)
  got <- read_surf_geometry(
    write_fs_binary(file.path(dir, "lh.white"), coords(geom), faces(geom) - 1L, footer)
  )

  # Truth from the two voxel-to-world matrices FreeSurfer defines.
  size <- diag(c(1, 1, 1.2))
  half <- c(256, 240, 200) / 2
  affine <- function(d, c0) {
    rbind(cbind(d %*% size, c0 - d %*% size %*% half), c(0, 0, 0, 1))
  }
  tkr <- cbind(c(-1, 0, 0), c(0, 0, -1), c(0, 1, 0))
  truth <- affine(dirs, centre) %*% solve(affine(tkr, c(0, 0, 0)))
  expect_equal(surf_to_world(got), truth, tolerance = 1e-7)
  # The stored coordinates themselves are not moved.
  expect_equal(coords(got), coords(geom), tolerance = 1e-6)

  read_with <- function(...) {
    surf_to_world(read_surf_geometry(write_fs_binary(
      file.path(dir, "lh.pial"), coords(geom), faces(geom) - 1L,
      fs_footer(dirs[, 1], dirs[, 2], dirs[, 3], centre, ...)
    )))
  }
  expect_equal(read_with(valid = 0L), diag(4))
  expect_equal(read_with(real_ras = 1L), diag(4))

  bad <- write_fs_binary(file.path(dir, "lh.orig"), coords(geom), faces(geom) - 1L,
                         fs_footer(c(0, 0, 0), dirs[, 2], dirs[, 3], centre))
  expect_warning(got <- read_surf_geometry(bad), "malformed")
  expect_equal(surf_to_world(got), diag(4))
})

test_that("FreeSurfer ASCII geometry keeps its first vertex and padded header", {
  path <- file.path(io_dir(), "lh.tri.asc")
  writeLines(c("#!ascii version of lh.tri", "  3   1", "1.5 2 3 0", "4 5 6 0",
               "7 8 10 0", "0 1 2 0"), path)
  want <- rbind(c(1.5, 2, 3), c(4, 5, 6), c(7, 8, 10))
  expect_equal(readFreesurferAsciiGeometry(path)$vertices, want)
  got <- suppressMessages(read_surf_geometry(path))
  expect_equal(coords(got), want)
  expect_equal(faces(got), matrix(1:3, 1))

  writeLines(c("#!ascii", "3 1", "1 2 3 0", "4 5 6 0"), path)
  expect_error(suppressMessages(read_surf_geometry(path)), "header declares")
})

test_that("multi-column data land on the vertices named in the file", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  truth <- cbind(1:10, -(1:10))

  # Complete but permuted
  perm <- c(7, 2, 10, 1, 5, 9, 3, 8, 4, 6)
  got <- read_surf_data(geom, write_1d(cbind(perm - 1, truth[perm, ]),
                                       file.path(dir, "perm.1D.dset")))
  expect_equal(as.matrix(got), truth, ignore_attr = TRUE)
  expect_identical(indices(got), 1:10)

  # Partial and permuted, below and above half coverage
  for (ids in list(c(9, 2, 4), c(9, 2, 4, 1, 10, 6, 3))) {
    got <- read_surf_data(geom, write_1d(cbind(ids - 1, truth[ids, ]),
                                         file.path(dir, "part.1D.dset")))
    want <- matrix(0, 10, 2)
    want[ids, ] <- truth[ids, ]
    expect_equal(as.matrix(got), want, ignore_attr = TRUE)
    expect_identical(indices(got), as.integer(sort(ids)))
  }

  # Column and node selection
  full <- file.path(dir, "perm.1D.dset")
  got <- read_surf_data(geom, full, colind = c(2, 1), nodeind = c(8, 3))
  want <- matrix(0, 10, 2)
  want[c(3, 8), ] <- truth[c(3, 8), 2:1]
  expect_equal(as.matrix(got), want, ignore_attr = TRUE)
})

test_that("zero and missing values are data", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  vals <- cbind(c(0, NA, 3:10), c(0, NA, NA, 14:20))
  got <- read_surf_data(geom, write_1d(cbind(0:9, vals), file.path(dir, "z.1D.dset")))
  expect_identical(indices(got), 1:10)
  expect_equal(as.matrix(got), vals, ignore_attr = TRUE)

  ids <- c(2, 1, 3)
  got <- read_surf_data(geom, write_1d(cbind(ids - 1, vals[ids, ]),
                                       file.path(dir, "zs.1D.dset")))
  expect_identical(indices(got), 1:3)
  expect_equal(as.matrix(got)[1:3, ], vals[1:3, ], ignore_attr = TRUE)
})

test_that("1D datasets are validated", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  path <- file.path(dir, "x.1D.dset")
  writeLines(c("# <AFNI_dataset", "#  ni_type = 2*float >", "3 1.5 2", "0 2.5 4"), path)
  got <- read_surf_data(geom, path)
  expect_equal(as.matrix(got)[c(1, 4), ], rbind(c(2.5, 4), c(1.5, 2)), ignore_attr = TRUE)

  expect_error(read_surf_data(geom, write_1d(cbind(1:3), path)), "at least one data")
  expect_error(read_surf_data(geom, write_1d(cbind(c(0.5, 1), 1), path)), "whole numbers")
  expect_error(read_surf_data(geom, write_1d(cbind(8:12, 1), path)), "only 10 vertices")
  expect_error(read_surf_data(geom, write_1d(cbind(8:12, 1, 2), path)), "only 10 vertices")
})

test_that("write_surf_data writes one row per vertex that holds data", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  mat <- matrix(0, 10, 2)
  mat[c(3, 5, 10), ] <- cbind(c(1 / 3, NA, 5), c(10, 0, 1e-12))
  vec <- NeuroSurfaceVector(geom, c(10, 3, 5), mat)
  write_surf_data(vec, file.path(dir, "v"), "lh")
  path <- file.path(dir, "v_lh.1D.dset")
  tab <- unname(as.matrix(read.table(path)))
  expect_equal(tab, cbind(c(9, 2, 4), mat[c(10, 3, 5), ]),
               tolerance = 1e-14)
  back <- read_surf_data(geom, path)
  expect_identical(indices(back), c(3L, 5L, 10L))
  expect_equal(as.matrix(back), mat, ignore_attr = TRUE, tolerance = 1e-14)

  scalar <- NeuroSurface(geom, c(9, 1, 4), c(2.5, 0, NA))
  write_surf_data(scalar, file.path(dir, "s"))
  back <- read_surf_data(geom, file.path(dir, "s.1D.dset"))
  expect_identical(indices(back), c(9L, 1L, 4L))
  expect_equal(back@data, c(2.5, 0, NA))
})

test_that("node 100000 is written in full", {
  n <- 100002L
  geom <- strip_surface(n)
  stem <- file.path(io_dir(), "big")
  write_surf_data(NeuroSurface(geom, c(n - 1L, n), c(1, 2)), stem)
  expect_identical(sub(" .*", "", readLines(paste0(stem, ".1D.dset"))),
                   c("100000", "100001"))
})

test_that("read_surf_data_seq combines files by vertex", {
  dir <- io_dir()
  lh <- strip_surface(10L, "lh")
  rh <- strip_surface(10L, "rh")
  one <- write_1d(cbind(9:0, 10:1), file.path(dir, "one.1D.dset"))
  two <- write_1d(cbind(c(4, 2), c(50, 30)), file.path(dir, "two.1D.dset"))

  got <- withVisible(read_surf_data_seq(lh, rh, c(one, two), c(one, one)))
  expect_true(got$visible)
  expect_s4_class(got$value, "BilatNeuroSurfaceVector")
  left_truth <- cbind(1:10, NA_real_)
  left_truth[c(3, 5), 2] <- c(30, 50)
  expect_equal(as.matrix(left(got$value)), left_truth, ignore_attr = TRUE)
  expect_equal(as.matrix(right(got$value)), cbind(1:10, 1:10), ignore_attr = TRUE)
})

test_that("read_surf_data accepts a SurfaceSet", {
  geom <- strip_surface(10L)
  set <- surface_set(a = geom, b = geom)
  path <- write_1d(cbind(9:0, 10:1), file.path(io_dir(), "x.1D.dset"))
  got <- read_surf_data(set, path)
  expect_equal(as.vector(series(got, 1:10)), 1:10)
  expect_error(NeuroSurfaceSource(list(), path, nodeind = 1), "SurfaceGeometry or SurfaceSet")
})

# NIML ------------------------------------------------------------------------

niml_file <- function(path, ..., group = 'dset_type="Node_Bucket" self_idcode="a > b"') {
  parts <- lapply(list(...), function(x) if (is.character(x)) charToRaw(x) else x)
  bytes <- c(charToRaw(sprintf('<AFNI_dataset %s ni_form="ni_group" >\n', group)),
             unlist(parts), charToRaw("</AFNI_dataset>\n"))
  writeBin(bytes, path)
  path
}

niml_element <- function(label, type, n, form, body) {
  form <- if (is.null(form)) "" else sprintf(' ni_form="%s"', form)
  body <- if (is.character(body)) charToRaw(body) else body
  c(charToRaw(sprintf('<%s\n  data_type="x y"\n  ni_type="%s"\n  ni_dimen="%d"%s >',
                      label, type, n, form)),
    body, charToRaw(sprintf("</%s>\n", label)))
}

niml_ids <- c(6L, 0L, 9L, 3L)
# Values that are exact in single precision.
niml_vals <- cbind(c(1.5, -2, 0, 60), c(7, 8.25, -9, 10))
niml_truth <- function(vals = niml_vals, ids = niml_ids) {
  out <- matrix(0, 10, ncol(vals))
  out[ids + 1L, ] <- vals
  out
}

test_that("binary NIML reads in both byte orders and both precisions", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  path <- file.path(dir, "x.niml.dset")
  for (form in c("binary.lsbfirst", "binary.msbfirst")) {
    endian <- if (form == "binary.lsbfirst") "little" else "big"
    for (type in c("float", "double")) {
      size <- if (type == "float") 4 else 8
      niml_file(
        path,
        niml_element("INDEX_LIST", "int", 4, form,
                     writeBin(niml_ids, raw(), size = 4, endian = endian)),
        niml_element("SPARSE_DATA", paste0("2*", type), 4, form,
                     writeBin(as.vector(t(niml_vals)), raw(), size = size,
                              endian = endian))
      )
      expect_equal(as.matrix(read_surf_data(geom, path)), niml_truth(),
                   ignore_attr = TRUE, info = paste(form, type))
    }
  }
})

test_that("binary NIML records may mix types", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  record <- function(i) {
    c(writeBin(c(5L, 200L, -3L, 4L)[i], raw(), size = 4, endian = "little"),
      writeBin(niml_vals[i, ], raw(), size = 4, endian = "little"),
      as.raw(c(0, 127, 128, 255)[i]),
      writeBin(c(-300L, 1L, 2L, 300L)[i], raw(), size = 2, endian = "little"))
  }
  path <- niml_file(
    file.path(dir, "x.niml.dset"),
    niml_element("INDEX_LIST", "int", 4, "binary.lsbfirst",
                 writeBin(niml_ids, raw(), size = 4, endian = "little")),
    niml_element("SPARSE_DATA", "int,2*float,byte,short", 4, "binary.lsbfirst",
                 unlist(lapply(1:4, record)))
  )
  want <- cbind(c(5, 200, -3, 4), niml_vals, c(0, 127, 128, 255), c(-300, 1, 2, 300))
  expect_equal(as.matrix(read_surf_data(geom, path)), niml_truth(want), ignore_attr = TRUE)
})

test_that("text NIML reads any line layout", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  path <- file.path(dir, "x.niml.dset")
  rows <- paste(niml_vals[, 1], niml_vals[, 2])
  for (body in list(paste0("\n", paste(rows, collapse = "\n"), "\n"),
                    paste0("\n", paste(as.vector(t(niml_vals)), collapse = "\n"), "\n"),
                    paste(rows, collapse = "  "))) {
    niml_file(path,
              niml_element("INDEX_LIST", "int", 4, NULL, "\n6\n0\n9\n3\n"),
              niml_element("SPARSE_DATA", "2*float", 4, NULL, body))
    expect_equal(as.matrix(read_surf_data(geom, path)), niml_truth(), ignore_attr = TRUE)
  }
})

test_that("NIML data may be split across elements, with attributes between", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  path <- niml_file(
    file.path(dir, "x.niml.dset"),
    niml_element("SPARSE_DATA", "float", 4, NULL, "\n1.5\n-2\n0\n60\n"),
    '<AFNI_atr atr_name="COLMS_LABS" ni_type="String" ni_dimen="1" >\n "a<b>;c" </AFNI_atr>\n',
    niml_element("INDEX_LIST", "int", 4, NULL, "\n6 0 9 3\n"),
    niml_element("SPARSE_DATA", "float", 4, "binary.lsbfirst",
                 writeBin(niml_vals[, 2], raw(), size = 4, endian = "little"))
  )
  expect_equal(as.matrix(read_surf_data(geom, path)), niml_truth(), ignore_attr = TRUE)
})

test_that("NIML without INDEX_LIST uses a node column or the file order", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  path <- file.path(dir, "x.niml.dset")
  niml_file(path, niml_element("SPARSE_DATA", "2*float", 3, NULL, "4 1.5 0 2.5 7 3.5"))
  expect_warning(got <- read_surf_data(geom, path), "first column")
  expect_identical(indices(got), c(5L, 1L, 8L))
  expect_equal(got@data, c(1.5, 2.5, 3.5))

  niml_file(path, niml_element("SPARSE_DATA", "float", 10, NULL, paste(10:1, collapse = " ")))
  got <- expect_silent(read_surf_data(geom, path))
  expect_identical(indices(got), 1:10)
  expect_equal(got@data, 10:1)
})

test_that("unsupported or damaged NIML files fail clearly", {
  dir <- io_dir()
  geom <- strip_surface(10L)
  path <- file.path(dir, "x.niml.dset")
  data_file <- function(...) niml_file(path, niml_element("SPARSE_DATA", ...))
  expect_error(read_surf_data(geom, data_file("complex", 2, NULL, "1 2 3 4")), "ni_type 'complex'")
  expect_error(read_surf_data(geom, data_file("float", 2, "base64.lsbfirst", "AAAA")), "ni_form")
  expect_error(read_surf_data(geom, data_file("2*float", 4, NULL, "1 2 3")), "expected 8")
  expect_error(read_surf_data(geom, data_file("float", 400, "binary.lsbfirst", raw(8))),
               "ends before")
  expect_error(read_surf_data(geom, niml_file(path, "\n")), "no SPARSE_DATA")
})

test_that("a GIFTI transform on one line is not lost", {
  xml <- readLines(test_path("fixtures", "lh.transform.surf.gii"))
  text <- paste(xml, collapse = "\n")
  one_line <- sub("<MatrixData>[^<]*</MatrixData>",
                  "<MatrixData>1 0 0 10 0 2 0 -20 0 0 3 30 0 0 0 1</MatrixData>", text)
  path <- file.path(io_dir(), "lh.line.surf.gii")
  writeLines(one_line, path)
  expect_equal(surf_to_world(read_surf_geometry(path)),
               rbind(c(1, 0, 0, 10), c(0, 2, 0, -20), c(0, 0, 3, 30), c(0, 0, 0, 1)))
})
