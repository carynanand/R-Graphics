#!/usr/bin/env Rscript
# ---------------------------------------------------------------------------
# Abstract "pumpkin" region art in base R (no packages required).
#
# Same technique as the watermelon script: scatter shapes over a canvas, give
# every pixel a signature of which shapes contain it, treat each unique
# signature as one region, fill regions with random shades, then draw borders
# where neighbouring pixels belong to different regions.
#
# Palette logic: the background regions are ORANGE / RED / YELLOW. Every time
# you cross into or out of a "flip" shape (ellipses, polygons) the palette
# swaps to PURPLE, so purple blobs appear where those shapes overlap.
# Change `seed` for a completely different piece.
# ---------------------------------------------------------------------------

seed <- 7
n    <- 900                 # image resolution (n x n pixels)
out  <- "pumpkin_art.png"
set.seed(seed)

# ---- palettes & line colour ------------------------------------------------
oranges <- c("#FF7A0F", "#FF8A4C", "#FFA020", "#FF5A0A", "#E85A2A",
             "#D84C08", "#FF3418", "#C22610", "#FFC24A", "#FFAA5A", "#E67C4A")
purples <- c("#8A0AB4", "#7A38E0", "#C84AF8", "#701A78", "#6A22F0")
line_col <- "#A050B8"

# ---- coordinate grids (row 1 = top of image) -------------------------------
xs <- seq(0, 1, length.out = n)
ys <- seq(1, 0, length.out = n)
X  <- matrix(rep(xs, each  = n), n, n)
Y  <- matrix(rep(ys, times = n), n, n)

# ---- shape constructors: each returns a logical n x n matrix ---------------
half_plane <- function(theta, offset)            # line at angle theta (radians)
  (-sin(theta) * X + cos(theta) * Y) > offset

vline <- function(x0) X > x0                     # exactly vertical line

ellipse <- function(cx, cy, a, b, theta) {
  dx <- X - cx; dy <- Y - cy
  u  <-  dx * cos(theta) + dy * sin(theta)
  v  <- -dx * sin(theta) + dy * cos(theta)
  (u / a)^2 + (v / b)^2 < 1
}

polygon_mask <- function(vx, vy) {               # vectorised ray casting
  px <- as.vector(X); py <- as.vector(Y)
  inside <- rep(FALSE, length(px))
  j <- length(vx)
  for (i in seq_along(vx)) {
    cond <- ((vy[i] > py) != (vy[j] > py)) &
            (px < (vx[j] - vx[i]) * (py - vy[i]) / (vy[j] - vy[i]) + vx[i])
    inside <- xor(inside, cond)
    j <- i
  }
  matrix(inside, n, n)
}

# ---- build the shape list --------------------------------------------------
shapes <- list()          # each element: list(mask = <matrix>, flip = TRUE/FALSE)
add <- function(mask, flip) shapes[[length(shapes) + 1]] <<- list(mask = mask, flip = flip)

# 1) two vertical lines, like the pillars in the original (neutral)
add(vline(0.655 + rnorm(1, 0, 0.01)), FALSE)
add(vline(0.868 + rnorm(1, 0, 0.01)), FALSE)

# 2) gently rising lines (about 12 degrees), running left -> right (neutral)
for (k in 1:4)
  add(half_plane(12 * pi / 180 + rnorm(1, 0, 0.05), runif(1, -0.3, 0.7)), FALSE)

# 3) steep diagonals falling to the right (neutral)
for (k in 1:4)
  add(half_plane(-(50 + rnorm(1, 0, 12)) * pi / 180, runif(1, -0.6, 0.4)), FALSE)

# 4) big, roughly upright ellipses that flip the palette to purple
for (k in 1:3)
  add(ellipse(runif(1, 0.15, 0.85), runif(1, 0.25, 0.85),
              runif(1, 0.15, 0.30), runif(1, 0.25, 0.42),
              runif(1, -0.7, 0.7)), TRUE)

# 5) neutral ellipses that only carve up the background
for (k in 1:2)
  add(ellipse(runif(1), runif(1), runif(1, 0.15, 0.35), runif(1, 0.2, 0.4),
              runif(1, 0, pi)), FALSE)

# 6) a pointed polygon (like the "roof" near the top of the original)
add(polygon_mask(c(0.05, 0.53, 0.66, 0.60, 0.20),
                 c(0.88, 0.85, 0.70, 0.45, 0.55)), TRUE)

# ---- label regions by combined shape signature -----------------------------
id     <- matrix(0L, n, n)
parity <- matrix(0L, n, n)
for (s in shapes) {
  id <- id * 2L + s$mask                                   # append one bit
  id <- matrix(match(id, unique(as.vector(id))), n, n)     # re-index to stay small
  if (s$flip) parity <- xor(parity, s$mask) * 1L
}

# ---- colour every region ---------------------------------------------------
nreg    <- max(id)
first   <- match(seq_len(nreg), as.vector(id))             # a pixel from each region
reg_par <- as.vector(parity)[first]
reg_col <- ifelse(reg_par == 1L,
                  sample(purples, nreg, replace = TRUE),
                  sample(oranges, nreg, replace = TRUE))
img <- matrix(reg_col[id], n, n)

# ---- draw region borders ---------------------------------------------------
edge <- matrix(FALSE, n, n)
edge[, -n] <- edge[, -n] | (id[, -n] != id[, -1])          # horizontal neighbour
edge[-n, ] <- edge[-n, ] | (id[-n, ] != id[-1, ])          # vertical neighbour
thick <- edge                                              # thicken by 1 pixel
thick[-1, ] <- thick[-1, ] | edge[-n, ]
thick[, -1] <- thick[, -1] | edge[, -n]
img[thick]  <- line_col

# ---- save ------------------------------------------------------------------
png(out, width = n, height = n)
par(mar = c(0, 0, 0, 0))
plot.new()
rasterImage(img, 0, 0, 1, 1, interpolate = FALSE)
dev.off()
cat("Saved", out, "\n")
