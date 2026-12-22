# Analytic checks of sampling, reusable samplers and surface smoothing.

flat_sheet <- function(z = 0, xform = diag(4)) {
  grid <- as.matrix(expand.grid(x = 3:7, y = 3:7))
  id <- function(i, j) (j - 1L) * 5L + i - 1L
  quads <- expand.grid(i = 1:4, j = 1:4)
  faces <- rbind(cbind(id(quads$i, quads$j), id(quads$i + 1L, quads$j), id(quads$i, quads$j + 1L)),
                 cbind(id(quads$i + 1L, quads$j), id(quads$i + 1L, quads$j + 1L), id(quads$i, quads$j + 1L)))
  SurfaceGeometry(unname(cbind(grid, z)), faces, "lh", surf_to_world = xform)
}

field_volume <- function(f, dims = c(12L, 12L, 14L), space = neuroim2::NeuroSpace(dims)) {
  template <- neuroim2::NeuroVol(array(0, dims), space)
  xyz <- neuroim2::index_to_coord(template, seq_len(prod(dims)))
  neuroim2::NeuroVol(array(f(xyz), dims), space)
}
height <- function(xyz) 100 + xyz[, 3]
tilted <- function(xyz) 100 + xyz[, 1] - 2 * xyz[, 2] + 3 * xyz[, 3]

test_that("a single depth sample sits at the ribbon midpoint", {
  vol <- field_volume(height)
  wm <- flat_sheet(3)
  pial <- flat_sheet(7)
  for (sampling in c("normal_line", "thickness")) {
    got <- vol_to_surf(wm, pial, vol, interpolation = "linear",
                       sampling = sampling, n_samples = 1)
    expect_equal(got@data, rep(105, 25), info = sampling)
  }
  expect_error(vol_to_surf(wm, pial, vol, sampling = "thickness", n_samples = 0),
               "positive whole number")
})

test_that("'closest' uses distance from the midpoint, not sample order", {
  vol <- field_volume(height)
  got <- vol_to_surf(flat_sheet(3), flat_sheet(7), vol, interpolation = "linear",
                     sampling = "thickness", depth = c(0.5, 0.75, 1), aggregate = "closest")
  expect_equal(got@data, rep(105, 25))
})

test_that("each surface is moved by its own transform", {
  vol <- field_volume(tilted)
  shift <- diag(4)
  shift[1:3, 4] <- c(1, -1, 2)
  # The same world position, stored in two coordinate frames.
  moved <- SurfaceGeometry(coords(flat_sheet(7)) - rep(shift[1:3, 4], each = 25),
                           faces(flat_sheet(7)) - 1L, "lh", surf_to_world = shift)
  mid <- (coords(flat_sheet(3)) + coords(flat_sheet(7))) / 2
  back <- diag(4)
  back[1:3, 4] <- c(-2, 1, 1)
  white <- SurfaceGeometry(coords(flat_sheet(3)) - rep(back[1:3, 4], each = 25),
                           faces(flat_sheet(3)) - 1L, "lh", surf_to_world = back)
  got <- vol_to_surf(white, moved, vol, interpolation = "linear")
  expect_equal(got@data, tilted(mid))

  both <- expect_silent(vol_to_surf(moved, moved, vol, interpolation = "linear"))
  expect_equal(both@data, tilted(coords(flat_sheet(7))))
  triangle <- SurfaceGeometry(diag(3), matrix(0:2, 1), "lh")
  expect_error(vol_to_surf(flat_sheet(3), triangle, vol), "same number of vertices")
})

test_that("trilinear sampling is exact on an oblique grid", {
  a <- 0.4
  rot <- rbind(c(cos(a), -sin(a), 0), c(sin(a), cos(a), 0), c(0, 0, 1))
  affine <- rbind(cbind(rot %*% diag(c(-1.1, 0.9, 1.3)), c(14, -6, -1)), c(0, 0, 0, 1))
  dims <- c(30L, 30L, 14L)
  space <- neuroim2::NeuroSpace(dims, spacing = c(1.1, 0.9, 1.3), trans = affine)
  vol <- field_volume(tilted, dims, space)
  got <- vol_to_surf(flat_sheet(4), flat_sheet(5), vol, interpolation = "linear", fill = NA)
  # neuroim2 maps coordinates to the grid in single precision.
  expect_equal(got@data, tilted(coords(flat_sheet(4.5))), tolerance = 1e-6)
})

test_that("a sampler rejects a volume on another grid", {
  vol <- field_volume(height)
  sampler <- surface_sampler(flat_sheet(3), flat_sheet(7), vol)
  expect_equal(apply_surface_sampler(sampler, vol)@data,
               vol_to_surf(flat_sheet(3), flat_sheet(7), vol)@data)
  smaller <- field_volume(height, c(6L, 6L, 6L))
  expect_error(apply_surface_sampler(sampler, smaller), "same dimensions")
  shifted <- field_volume(height, space = neuroim2::NeuroSpace(c(12L, 12L, 14L), origin = c(1, 0, 0)))
  expect_error(vol_to_surf(sampler = sampler, vol = shifted), "voxel-to-world")
  frames <- neuroim2::NeuroVec(array(1, c(12, 12, 14, 2)), neuroim2::NeuroSpace(c(12, 12, 14, 2)))
  expect_error(apply_surface_sampler(sampler, frames), "3D volume")
})

test_that("a sampler skips missing voxels", {
  vol <- field_volume(function(xyz) rep(4, nrow(xyz)))
  sampler <- surface_sampler(flat_sheet(3), flat_sheet(7), vol, knn = 6)
  vals <- array(4, c(12, 12, 14))
  vals[4, 4, ] <- NA
  holes <- neuroim2::NeuroVol(vals, neuroim2::NeuroSpace(c(12L, 12L, 14L)))
  for (fun in c("avg", "nn", "mode")) {
    expect_equal(apply_surface_sampler(sampler, holes, fun = fun)@data, rep(4, 25), info = fun)
  }
  vals[] <- NA
  vals[1] <- 1
  empty <- neuroim2::NeuroVol(vals, neuroim2::NeuroSpace(c(12L, 12L, 14L)))
  expect_equal(apply_surface_sampler(sampler, empty, fill = -1)@data, rep(-1, 25))
})

test_that("a sampler honours surface_smooth_fwhm, frame after frame", {
  set.seed(2)
  dims <- c(12L, 12L, 14L)
  sheet <- flat_sheet(5)
  frame <- function() neuroim2::NeuroVol(array(rnorm(prod(dims)), dims), neuroim2::NeuroSpace(dims))
  sampler <- surface_sampler(sheet, sheet, frame())
  for (fwhm in c(2, 2, 3)) {
    vol <- frame()
    direct <- vol_to_surf(sheet, sheet, vol, surface_smooth_fwhm = fwhm)
    expect_equal(vol_to_surf(sampler = sampler, vol = vol, surface_smooth_fwhm = fwhm)@data,
                 direct@data)
    expect_false(isTRUE(all.equal(direct@data, vol_to_surf(sheet, sheet, vol)@data)))
  }
})

test_that("sampler_to_triplets reproduces the sampler", {
  set.seed(3)
  dims <- c(12L, 12L, 14L)
  vol <- neuroim2::NeuroVol(array(rnorm(prod(dims)), dims), neuroim2::NeuroSpace(dims))
  sampler <- surface_sampler(flat_sheet(3), flat_sheet(7), vol, sampling = "thickness",
                             n_samples = 3, knn = 4, dthresh = 1.2)
  tri <- sampler_to_triplets(sampler, sigma = 1, min_weight = 0)
  weights <- Matrix::sparseMatrix(i = tri$i, j = tri$j, x = tri$x, dims = tri$dims)
  expect_equal(as.vector(weights %*% vol[tri$voxel_indices]),
               apply_surface_sampler(sampler, vol, sigma = 1)@data)
  expect_false(anyDuplicated(cbind(tri$i, tri$j)) > 0)
})

# Smoothing -------------------------------------------------------------------

sphere_mesh <- function(subdivision, radius = 100, jitter = 0) {
  mesh <- Rvcg::vcgSphere(subdivision)
  xyz <- t(mesh$vb[1:3, ])
  if (jitter > 0) xyz <- xyz + rnorm(length(xyz), sd = jitter / radius)
  list(xyz = radius * xyz / sqrt(rowSums(xyz^2)), faces = t(mesh$it), radius = radius)
}

mesh_edges <- function(faces) {
  e <- rbind(faces[, 1:2], faces[, 2:3], faces[, c(1, 3)])
  unique(cbind(pmin(e[, 1], e[, 2]), pmax(e[, 1], e[, 2])))
}

edge_length <- function(m) {
  e <- mesh_edges(m$faces)
  sqrt(mean(rowSums((m$xyz[e[, 1], ] - m$xyz[e[, 2], ])^2)))
}

# FWHM of the kernel that turned white noise into `z`, from its edge gradient.
noise_fwhm <- function(z, m) {
  e <- mesh_edges(m$faces)
  rho <- 1 - mean((z[e[, 1]] - z[e[, 2]])^2) / (2 * var(z))
  edge_length(m) * sqrt(-2 * log(2) / log(rho))
}

vertex_area <- function(m) {
  a <- m$xyz[m$faces[, 2], ] - m$xyz[m$faces[, 1], ]
  b <- m$xyz[m$faces[, 3], ] - m$xyz[m$faces[, 1], ]
  area <- sqrt(rowSums(a^2) * rowSums(b^2) - rowSums(a * b)^2) / 2
  as.vector(rowsum(rep(area / 3, 3), as.vector(m$faces)))
}

# FWHM from the second moment of geodesic distance around a point source.
impulse_fwhm <- function(at, m, fwhm) {
  x <- numeric(nrow(m$xyz))
  x[at] <- 1
  h <- .ns_surface_smooth_mm(x, m$xyz, m$faces, fwhm) * vertex_area(m)
  cosine <- pmax(-1, pmin(1, as.vector(m$xyz %*% m$xyz[at, ]) / m$radius^2))
  sqrt(sum(h * (m$radius * acos(cosine))^2) / sum(h) / 2) * sqrt(8 * log(2))
}

test_that("surface smoothing delivers the requested FWHM", {
  set.seed(11)
  for (m in list(sphere_mesh(5), sphere_mesh(5, jitter = 0.5))) {
    noise <- rnorm(nrow(m$xyz))
    # From two edge lengths (7.6 mm) upwards
    for (fwhm in c(2 * edge_length(m), 12, 20)) {
      smoothed <- .ns_surface_smooth_mm(noise, m$xyz, m$faces, fwhm)
      expect_lt(abs(noise_fwhm(smoothed, m) / fwhm - 1), 0.1)
      points <- vapply(c(1, 57, 5000), impulse_fwhm, numeric(1), m = m, fwhm = fwhm)
      expect_true(all(abs(points / fwhm - 1) < 0.05))
    }
  }
})

test_that("an impulse spreads as a Gaussian", {
  m <- sphere_mesh(5)
  x <- numeric(nrow(m$xyz))
  x[100] <- 1
  h <- .ns_surface_smooth_mm(x, m$xyz, m$faces, 20)
  d <- m$radius * acos(pmax(-1, pmin(1, as.vector(m$xyz %*% m$xyz[100, ]) / m$radius^2)))
  near <- d < 15
  # Half maximum is reached at half the FWHM.
  profile <- lm(log(h[near]) ~ I(d[near]^2))
  half_width <- sqrt(-log(2) / coef(profile)[[2]])
  expect_lt(abs(2 * half_width / 20 - 1), 0.05)
  expect_true(all(h >= 0))
})

test_that("smoothing preserves constants, range and total", {
  m <- sphere_mesh(4)
  set.seed(5)
  n <- nrow(m$xyz)
  expect_equal(.ns_surface_smooth_mm(rep(3.7, n), m$xyz, m$faces, 25), rep(3.7, n))
  spikes <- as.numeric(runif(n) < 0.02)
  out <- .ns_surface_smooth_mm(spikes, m$xyz, m$faces, 20)
  expect_gte(min(out), 0)
  expect_lte(max(out), 1)
  area <- vertex_area(m)
  expect_equal(sum(out * area), sum(spikes * area), tolerance = 1e-3)
})

test_that("missing vertices neither leak nor receive values", {
  m <- sphere_mesh(4)
  hole <- m$xyz[, 3] > 60
  field <- ifelse(hole, NA, 2)
  out <- .ns_surface_smooth_mm(field, m$xyz, m$faces, 30)
  expect_true(all(is.na(out[hole])))
  expect_equal(out[!hole], rep(2, sum(!hole)))

  # A band of missing vertices insulates one side from the other.
  band <- abs(m$xyz[, 3]) < 15
  sides <- ifelse(band, NaN, sign(m$xyz[, 3]))
  out <- .ns_surface_smooth_mm(sides, m$xyz, m$faces, 40)
  expect_equal(out[!band], sides[!band])
})

test_that("vertices filled by vol_to_surf do not enter the smoothing", {
  vol <- field_volume(function(xyz) ifelse(xyz[, 1] < 5, NA, 8))
  sheet <- flat_sheet(5)
  got <- vol_to_surf(sheet, sheet, vol, interpolation = "nearest",
                     surface_smooth_fwhm = 4, fill = 0)
  expect_equal(got@data, ifelse(coords(sheet)[, 1] < 5, 0, 8))
})

test_that("the FWHM holds on meshes with obtuse triangles", {
  n <- 61L
  grid <- as.matrix(expand.grid(x = seq_len(n), y = seq_len(n)))
  id <- function(i, j) (j - 1L) * n + i
  q <- expand.grid(i = seq_len(n - 1L), j = seq_len(n - 1L))
  faces <- rbind(cbind(id(q$i, q$j), id(q$i + 1L, q$j), id(q$i, q$j + 1L)),
                 cbind(id(q$i + 1L, q$j), id(q$i + 1L, q$j + 1L), id(q$i, q$j + 1L)))
  # Shear away from the diagonal so that every triangle is obtuse.
  xyz <- cbind(grid[, 1] - 0.8 * grid[, 2], grid[, 2], 0)
  centre <- id(31L, 31L)
  impulse <- numeric(n * n)
  impulse[centre] <- 1
  h <- .ns_surface_smooth_mm(impulse, xyz, faces, 8)
  for (axis in 1:2) {
    variance <- sum(h * (xyz[, axis] - xyz[centre, axis])^2) / sum(h)
    expect_lt(abs(sqrt(8 * log(2) * variance) / 8 - 1), 0.05)
  }
})

test_that("a transform on only one surface is an error", {
  shift <- diag(4)
  shift[1, 4] <- 1
  vol <- field_volume(height)
  expect_error(vol_to_surf(flat_sheet(3, shift), flat_sheet(7), vol), "same transform on both")
  expect_error(vol_to_surf(flat_sheet(3), flat_sheet(7, shift), vol), "same transform on both")
})
