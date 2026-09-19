
seed   <- 42
n      <- 900                # image resolution (n x n pixels)
out    <- "orange_purple_abst.png"
set.seed(seed)

# palettes & line colour
oranges <- c("#FF9900", "#FF3300", "#CC3300", "#FF6633",
            "#FF0000", "#FF3333", "#FF9933")
purples  <- c("#9900CC", "#330066", "#660066", "#990066", "#9933CC")
line_col <- "#330099"

#coordinate grids (row 1 = top of image) 
xs <- seq(0, 1, length.out = n)
ys <- seq(1, 0, length.out = n)
X  <- matrix(rep(xs, each  = n), n, n)
Y  <- matrix(rep(ys, times = n), n, n)

# ---- shape constructors: each returns a logical n x n matrix ---------------
half_plane <- function(theta, offset)            # line at angle theta (radians)
  (-sin(theta) * X + cos(theta) * Y) > offset

ellipse <- function(cx, cy, a, b, theta) {
  dx <- X - cx; dy <- Y - cy
  u  <-  dx * cos(theta) + dy * sin(theta)
  v  <- -dx * sin(theta) + dy * cos(theta)
  (u / a)^2 + (v / b)^2 < 1
}

wavy <- function(base, amp, freq, phase)         # region above a sine curve
  Y > base + amp * sin(freq * X + phase)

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

# 1) long diagonal lines running bottom-left -> top-right (neutral)
base_angle <- 27 * pi / 180
for (k in 1:9)
  add(half_plane(base_angle + rnorm(1, 0, 0.06), runif(1, -0.45, 0.65)), FALSE)

# 2) a few lines at other angles (neutral)
for (k in 1:3)
  add(half_plane(runif(1, -1.4, 1.4), runif(1, 0.1, 0.6)), FALSE)

# 3) big neutral circles / ellipses that only carve up the background
for (k in 1:3)
  add(ellipse(runif(1), runif(1), runif(1, 0.2, 0.4), runif(1, 0.2, 0.4),
              runif(1, 0, pi)), FALSE)

# 4) pink-flipping ellipses (elongated, tilted)
for (k in 1:5)
  add(ellipse(runif(1, 0.05, 0.95), runif(1, 0.05, 0.95),
              runif(1, 0.12, 0.30), runif(1, 0.05, 0.13),
              runif(1, -0.6, 0.6)), TRUE)

# 5) wavy curves (neutral)
for (k in 1:2)
  add(wavy(runif(1, 0.2, 0.8), runif(1, 0.03, 0.08),
           runif(1, 4, 9), runif(1, 0, 2 * pi)), FALSE)

# 6) polygons: one long thin sliver + a couple of chunky ones (flip colour)
add(polygon_mask(c(0.09, 0.95, 1.00, 0.35),
                 c(0.26, 0.30, 0.36, 0.22)), TRUE)          # sliver
for (k in 1:2) {
  cx <- runif(1, 0.2, 0.8); cy <- runif(1, 0.2, 0.8)
  m  <- sample(4:6, 1)
  ang <- sort(runif(m, 0, 2 * pi))
  r   <- runif(m, 0.10, 0.25)
  add(polygon_mask(cx + r * cos(ang), cy + r * sin(ang)), TRUE)
}

# ---- label regions by combined shape signature -----------------------------
id     <- matrix(0L, n, n)
parity <- matrix(0L, n, n)
for (s in shapes) {
  id <- id * 2L + s$mask                       # append one bit
  id <- matrix(match(id, unique(as.vector(id))), n, n)   # re-index to stay small
  if (s$flip) parity <- xor(parity, s$mask) * 1L
}

# ---- colour every region ---------------------------------------------------
nreg    <- max(id)
first   <- match(seq_len(nreg), as.vector(id))          # a pixel from each region
reg_par <- as.vector(parity)[first]
reg_col <- ifelse(reg_par == 1L,
                  sample(oranges,  nreg, replace = TRUE),
                  sample(purples, nreg, replace = TRUE))
img <- matrix(reg_col[id], n, n)

# ---- draw region borders ---------------------------------------------------
edge <- matrix(FALSE, n, n)
edge[, -n] <- edge[, -n] | (id[, -n] != id[, -1])       # horizontal neighbour
edge[-n, ] <- edge[-n, ] | (id[-n, ] != id[-1, ])       # vertical neighbour
thick <- edge                                           # thicken by 1 pixel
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

