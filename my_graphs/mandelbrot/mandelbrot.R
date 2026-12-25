# Mandelbrot set, built up one iteration per frame.
#
#   z_{k+1} = z_k^2 + c,   z_0 = 0
#
# Each pixel c is colored by exp(-|z_k|): points whose orbit escapes go to
# 0 quickly, points in the set stay well above 0. The GIF shows k = 1..20.
#
# The GIF is written with caTools::write.gif, which takes an array of
# palette indices (0..255) and one palette:
#   * indices 0..239: the jet-like color scale for exp(-|z_k|) in 0..1;
#   * index 240: the dark background;
#   * indices 241..255: 15 shades of the text color, for the axes, the
#     color bar labels and the panel text, drawn with R graphics into a
#     grayscale mask and pasted onto each frame.
#
# Needs caTools and png. Run from this folder: Rscript mandelbrot.R

library(caTools)
library(png)

jet.colors <-
    colorRampPalette(
        c("green", "pink", "#007FFF", "cyan", "#7FFF7F",
          "white", "#FF7F00", "red", "#7F0000"))

dx <- 1500 # define width
dy <- 1400 # define height
RE <- c(-2.2, 1.0)
IM <- c(-1.2, 1.2)
K <- 20    # iterations = frames

# --- Canvas layout (pixels) ---
LEFT <- 170; TOP <- 90; AXIS_PX <- 110; PANEL_PX <- 170
BAR_GAP <- 40; BAR_W <- 45; BAR_LABELS <- 130
CW <- LEFT + dx + BAR_GAP + BAR_W + BAR_LABELS
CH <- TOP + dy + AXIS_PX + PANEL_PX
plot_cols <- (LEFT + 1):(LEFT + dx)
plot_rows <- (TOP + 1):(TOP + dy)
bar_cols <- (LEFT + dx + BAR_GAP + 1):(LEFT + dx + BAR_GAP + BAR_W)

# --- Palette ---
N_SCALE <- 240
N_TEXT <- 15
BG_RGB <- c(11, 13, 12) / 255
TEXT_RGB <- c(245, 236, 215) / 255
text_cols <- sapply((1:N_TEXT) / N_TEXT, function(t) {
  m <- BG_RGB + t * (TEXT_RGB - BG_RGB)
  rgb(m[1], m[2], m[3])
})
PALETTE <- c(jet.colors(N_SCALE), rgb(BG_RGB[1], BG_RGB[2], BG_RGB[3]),
             text_cols)
BG_IDX <- N_SCALE
to_index <- function(v) round(pmin(pmax(v, 0), 1) * (N_SCALE - 1))

# --- The grid: rows from Im = 1.2 (top) down to -1.2 ---
C <- complex(
  real = rep(seq(RE[1], RE[2], length.out = dx), each = dy),
  imag = rep(seq(IM[2], IM[1], length.out = dy), times = dx)
)
C <- matrix(C, dy, dx)

# Text layer (axes, color bar labels, panel) in white on black
draw_overlay <- function(file, k) {
  png(file, width = CW, height = CH, res = 150, bg = "black",
      type = "cairo")
  DIM <- "gray66"
  frac_x <- function(px) px / CW
  frac_y <- function(py) 1 - py / CH            # py counted from the top

  # plot region: complex axes
  par(plt = c(frac_x(LEFT), frac_x(LEFT + dx),
              frac_y(TOP + dy), frac_y(TOP)), fg = DIM, col.axis = DIM)
  plot(NA, xlim = RE, ylim = IM, xaxs = "i", yaxs = "i", axes = FALSE,
       xlab = "", ylab = "")
  axis(1, at = seq(-2, 1, 0.5))
  axis(2, at = seq(-1, 1, 0.5),
       labels = c("-1i", "-0.5i", "0", "0.5i", "1i"), las = 1)
  box(col = DIM)
  mtext("Re c", side = 1, line = 3, col = "white", cex = 1.2)
  mtext("Im c", side = 2, line = 4, col = "white", cex = 1.2)

  # color bar: what each color means
  par(plt = c(frac_x(min(bar_cols) - 1), frac_x(max(bar_cols)),
              frac_y(TOP + dy), frac_y(TOP)), new = TRUE)
  plot(NA, xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i",
       axes = FALSE, xlab = "", ylab = "")
  axis(4, at = seq(0, 1, 0.2), las = 1)
  box(col = DIM)
  mtext(expression(e^{-group("|", z[k], "|")}), side = 3, line = 0.8,
        col = "white", cex = 1.2)

  # panel: the iteration and the current k
  par(plt = c(0, 1, 0, frac_y(CH - PANEL_PX)), new = TRUE)
  plot(NA, xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i",
       axes = FALSE, xlab = "", ylab = "")
  text(0.45, 0.68, col = "white", cex = 1.7,
       expression(z[k + 1] == z[k]^2 + c * "," ~~~ z[0] == 0))
  text(0.45, 0.28, col = "white", cex = 1.2, family = "mono", font = 2,
       sprintf("k = %2d of %d", k, K))
  dev.off()
}

tmp <- tempfile("mandelbrot_overlay_")
dir.create(tmp)
on.exit(unlink(tmp, recursive = TRUE))

frames <- array(BG_IDX, c(CH, CW, K))
bar <- matrix(rep(to_index(seq(1, 0, length.out = dy)), times = BAR_W),
              dy, BAR_W)                         # 1 at the top, 0 at the bottom

Z <- 0

# loop with 20 iterations
for (k in 1:K) {

  # the central difference equation
  Z <- Z^2 + C

  # capture the results; escaped orbits overflow to NaN, which means 0
  v <- exp(-abs(Z))
  v[!is.finite(v)] <- 0

  canvas <- matrix(BG_IDX, CH, CW)
  canvas[plot_rows, plot_cols] <- to_index(v)
  canvas[plot_rows, bar_cols] <- bar

  ov_file <- file.path(tmp, sprintf("overlay_%02d.png", k))
  draw_overlay(ov_file, k)
  ov <- readPNG(ov_file)
  ov <- if (length(dim(ov)) == 3) ov[, , 1] else ov
  shade <- round(ov * N_TEXT)
  canvas[shade > 0] <- N_SCALE + shade[shade > 0]

  frames[, , k] <- canvas
  cat(sprintf("frame %d/%d\n", k, K))
}

write.gif(
    frames,
    "Mandelbrot.gif",
    col = PALETTE,
    scale = "never",
    delay = 100
)
