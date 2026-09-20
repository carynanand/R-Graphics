seed <- 42
n <- 1200
out <- "abst_green_pink"
set.seed(seed)

greens <- c("#2EEA66", "#45E0AA", "#2FA57F", "#22785A", "#13593A", "#143C32", "#28B04F", "#1B5A44" )
pinks
line_col

#coordinates to define canvas
xs <- seq(0, 1, length.out = n)
xy <- seq(1, 0, length.out = n)
X <- matrix(rep(xs, each=n), n, n)
Y <- matrix(rep(ys, times=n), n, n)

#creating shape elements
halfplane <- funtion(theta, offset)
  (-sin(theta)) * X + cos(theta) * Y) > offset
ellipse <- function(cx, cy, a, b, theta) {
  dx <- X-cx; dy <- Y-cy
  u <- dx*cos(theta) + dy*sin(theta)
  v <- dx*sin(theta) + dy*cos(theta)
  (u/a)^2 + (v/b)^2 < 1
  }

waves <- function(base, amp, freq, phase)
  Y > base + amp * sin(freq*X+pahse)

polygon
