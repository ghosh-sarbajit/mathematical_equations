# Animated complex-plane Christmas tree (domain coloring), R version of
# complex_tree.py. Writes the GIF with caTools::write.gif, like
# ../mandelbrot/mandelbrot.R.
#
#   f_N(z) = prod_{n=0}^{N} (z - r^n a)(z + r^n conj(a)) / (z - r^n p)^2
#
# Hue shows arg f(z), the bright/dark bands show log|f(z)|. The zeros
# r^n a and -r^n conj(a) form the two edges of the tree (tip at z = 0);
# the double poles r^n p run down the trunk line.
#
# Like Mandelbrot.gif, each frame multiplies in one more factor
# n = 0, 1, ..., N, 1 s per N value: 41 frames = 41 s per loop.
#
# write.gif takes an array of palette indices (0..255) and one palette, so:
#   * indices 0..239: the plot, 30 hues x 8 brightness levels;
#   * index 240: the dark background;
#   * indices 241..255: 15 shades of the cream text color, for the axes,
#     equation and parameters, which are drawn with R graphics into a
#     grayscale mask and pasted onto each frame.
#
# Needs caTools and png. Run from this folder: Rscript complex_tree.R
# Writes complex_tree_R.gif and complex_tree_R.png.

library(caTools)
library(png)

# --- Tunable parameters ---
N <- 40
r <- 0.93               # how fast the factors shrink toward the tip at z = 0
a <- complex(real = 1.6, imaginary = -3.6)   # lower-right corner of the tree
p <- complex(real = 0, imaginary = -3.9)     # double poles on the trunk line
XLIM <- c(-2.5, 2.5)
YLIM <- c(-5.4, 0.85)

# --- Animation settings (write.gif uses one delay, in 1/100 s) ---
DELAY_CS <- 100         # 1 s per frame
HOLD_FRAMES <- 1        # how many frames the finished tree is shown

# --- Canvas layout (pixels) ---
CW <- 650
CH <- 965
PANEL_FRAC <- 2.2 / (7.45 + 2.2)   # bottom share of the canvas for the panel
PANEL_PX <- CH * PANEL_FRAC

# Hue key (a color wheel) in the panel's left corner, in canvas pixels
WHEEL_CX <- 75
WHEEL_CY <- round(CH - PANEL_PX + 75)
WHEEL_R_OUT <- 50
WHEEL_R_IN <- 25

# panel coordinates (0..1 across, 0..1 up) of a canvas pixel
px_x <- function(px) px / CW
px_y <- function(py) (CH - py) / PANEL_PX

# --- Palette ---
N_HUE <- 30
N_VAL <- 8
N_TEXT <- 15
BG_RGB <- c(11, 13, 12) / 255
TEXT_RGB <- c(245, 236, 215) / 255
plot_cols <- as.vector(t(outer(
  (0:(N_HUE - 1)) / N_HUE,
  0.35 + 0.65 * (0:(N_VAL - 1)) / (N_VAL - 1),
  function(h, v) hsv(h, 0.85, v))))             # index = hue * N_VAL + val
text_cols <- sapply((1:N_TEXT) / N_TEXT, function(t) {
  m <- BG_RGB + t * (TEXT_RGB - BG_RGB)
  rgb(m[1], m[2], m[3])
})
PALETTE <- c(plot_cols, rgb(BG_RGB[1], BG_RGB[2], BG_RGB[3]), text_cols)
BG_IDX <- N_HUE * N_VAL                         # 240
TEXT_IDX0 <- BG_IDX                              # 241..255 = shades 1..15

cfmt <- function(z) {
  # format a complex number as e.g. 1.60 - 3.60i
  re <- Re(z); im <- Im(z)
  if (abs(re) < 5e-3) return(sprintf("%.2fi", im))
  sprintf("%.2f %s %.2fi", re, if (im < 0) "-" else "+", abs(im))
}

# Draw the text layer (axes, labels, equation, numbers) in white on black.
# Gray levels in it become shades of the cream text color.
draw_overlay <- function(file, n, rn, last) {
  png(file, width = CW, height = CH, res = 100, bg = "black", type = "cairo")
  layout(matrix(1:2, ncol = 1), heights = c(1 - PANEL_FRAC, PANEL_FRAC))
  DIM <- "gray66"

  par(mar = c(4, 5, 1, 2), fg = DIM, col.axis = DIM)
  plot(NA, xlim = XLIM, ylim = YLIM, xaxs = "i", yaxs = "i",
       xlab = "", ylab = "", axes = FALSE)
  axis(1, at = -2:2, cex.axis = 0.9)
  axis(2, at = -5:0, labels = c(paste0(-5:-1, "i"), "0"), las = 1,
       cex.axis = 0.9)
  box(col = DIM)
  mtext("Re z", side = 1, line = 2.5, col = "white")
  mtext("Im z", side = 2, line = 3.5, col = "white")
  if (last) {
    text(0, -4.95, "Merry Christmas", col = "white", cex = 2.2,
         family = "serif")
  }
  # where the plot region sits on the canvas, in pixels
  box_px <- c(grconvertX(XLIM, "user", "device"),
              grconvertY(YLIM, "user", "device"))

  par(mar = c(0, 0, 0, 0))
  plot(NA, xlim = c(0, 1), ylim = c(0, 1), axes = FALSE, xlab = "",
       ylab = "", xaxs = "i", yaxs = "i")   # no padding: 0..1 = panel edges
  # labels around the hue wheel (the wheel itself is drawn in color later)
  lab <- function(dx, dy, s, adj) {
    text(px_x(WHEEL_CX + dx), px_y(WHEEL_CY - dy), s, col = DIM,
         cex = 0.75, adj = adj)
  }
  lab(WHEEL_R_OUT + 5, 0, "0", c(0, 0.5))
  lab(0, WHEEL_R_OUT + 4, expression(pi / 2), c(0.5, 0))
  lab(-WHEEL_R_OUT - 5, 0, expression(pi), c(1, 0.5))
  lab(0, -WHEEL_R_OUT - 4, expression(3 * pi / 2), c(0.5, 1))
  lab(0, 0, expression(theta), c(0.5, 0.5))
  text(px_x(WHEEL_CX), px_y(WHEEL_CY + WHEEL_R_OUT + 32), col = DIM,
       cex = 0.75, expression(paste("hue = ", theta, " = arg f(z)")))

  text(0.58, 0.76, col = "white", cex = 1.6,
       expression(f[N](z) == prod(
         frac((z - r^n * a) * (z + r^n * bar(a)), (z - r^n * p)^2),
         n == 0, N)))
  text(0.58, 0.47, col = DIM, cex = 1.0, family = "mono", font = 2,
       sprintf("a = %s     p = %s     r = %s", cfmt(a), cfmt(p), r))
  text(0.58, 0.28, col = "white", cex = 1.0, family = "mono", font = 2,
       sprintf("N = %2d of %d      r^N = %.3f", n, N, rn))
  text(0.58, 0.11, col = DIM, cex = 0.8, family = "mono", font = 2,
       sprintf("newest zeros: %s, %s    double pole: %s",
               cfmt(rn * a), cfmt(-rn * Conj(a)), cfmt(rn * p)))
  dev.off()
  box_px
}

tmp <- tempfile("tree_overlay_")
dir.create(tmp)
on.exit(unlink(tmp, recursive = TRUE))

# Plot region in canvas pixels (rows from the top, columns from the left)
bx <- draw_overlay(file.path(tmp, "probe.png"), 0, 1, FALSE)
cols <- round(bx[1]):(round(bx[2]) - 1)
rows <- round(bx[4]):(round(bx[3]) - 1)
W <- length(cols)
H <- length(rows)

# --- Grid matching the plot region ---
xs <- seq(XLIM[1], XLIM[2], length.out = W)
ys <- seq(YLIM[2], YLIM[1], length.out = H)      # top row first
Z <- outer(ys, xs, function(y, x) complex(real = x, imaginary = y))

set.seed(1)
dither <- matrix(runif(W * H) - 0.5, H, W)       # breaks up hue bands

color_index <- function(phase, log_abs) {
  hue <- (phase / (2 * pi)) %% 1
  rings <- 0.5 + 0.5 * cos(2 * pi * (0.35 * log_abs))
  value <- rings^0.6                              # 0..1, as in the .py
  h <- floor(hue * N_HUE + dither) %% N_HUE
  v <- pmin(pmax(round(value * (N_VAL - 1) + dither), 0), N_VAL - 1)
  h * N_VAL + v
}

# hue wheel pixels: same hue bins as the plot, at full brightness
wg <- expand.grid(row = seq_len(CH), col = seq_len(CW))
wd <- with(wg, sqrt((col - WHEEL_CX)^2 + (row - WHEEL_CY)^2))
on_ring <- wd >= WHEEL_R_IN & wd <= WHEEL_R_OUT
wheel_px <- as.matrix(wg[on_ring, c("row", "col")])
wheel_theta <- with(wg[on_ring, ], atan2(WHEEL_CY - row, col - WHEEL_CX))
wheel_idx <- (floor(((wheel_theta / (2 * pi)) %% 1) * N_HUE) %% N_HUE) *
  N_VAL + (N_VAL - 1)

n_frames <- N + HOLD_FRAMES
frames <- array(BG_IDX, c(CH, CW, n_frames))

phase <- matrix(0, H, W)
log_abs <- matrix(0, H, W)
for (k in 0:N) {
  rn <- r^k
  num1 <- Z - rn * a
  num2 <- Z + rn * Conj(a)
  den <- Z - rn * p
  phase <- phase + Arg(num1) + Arg(num2) - 2 * Arg(den)
  log_abs <- log_abs + log(Mod(num1) + 1e-12) + log(Mod(num2) + 1e-12) -
    2 * log(Mod(den) + 1e-12)

  canvas <- matrix(BG_IDX, CH, CW)
  canvas[rows, cols] <- color_index(phase, log_abs)
  canvas[wheel_px] <- wheel_idx

  ov_file <- file.path(tmp, sprintf("overlay_%03d.png", k))
  draw_overlay(ov_file, k, rn, last = (k == N))
  ov <- readPNG(ov_file)
  ov <- if (length(dim(ov)) == 3) ov[, , 1] else ov  # gray level 0..1
  shade <- round(ov * N_TEXT)
  canvas[shade > 0] <- TEXT_IDX0 + shade[shade > 0]

  frames[, , k + 1] <- canvas
  cat(sprintf("frame %d/%d\n", k + 1, N + 1))
}
for (j in seq_len(HOLD_FRAMES - 1)) frames[, , N + 1 + j] <- frames[, , N + 1]

write.gif(frames, "complex_tree_R.gif", col = PALETTE, scale = "never",
          delay = DELAY_CS)
# final frame as a PNG
pal <- col2rgb(PALETTE) / 255
last <- frames[, , N + 1] + 1
writePNG(array(c(pal[1, last], pal[2, last], pal[3, last]), c(CH, CW, 3)),
         "complex_tree_R.png")
cat("wrote complex_tree_R.gif and complex_tree_R.png\n")
