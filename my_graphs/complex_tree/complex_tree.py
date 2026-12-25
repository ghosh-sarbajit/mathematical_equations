"""Animated domain-coloring "Christmas tree".

f(z) = prod_{n=0}^{N-1} (z - r^n a)(z + r^n conj(a)) / (z - r^n p)^2

Like Mandelbrot.gif (one frame per iteration), each frame here adds one more
factor of the product, so the tree grows branch by branch from the top down.
Writes complex_tree.gif (animation) and complex_tree.png (final frame).
"""

import io

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import hsv_to_rgb
from PIL import Image

# --- Grid ---
W, H = 640, 800
x = np.linspace(-2.5, 2.5, W)
y = np.linspace(-1.5, 4.5, H)
X, Y = np.meshgrid(x, y[::-1])
Z = X + 1j * Y

# --- Tunable parameters ---
N = 80                # number of factor pairs (= number of growth steps)
r = 0.88
a = 0.85 + 0.35j      # zero offset (controls branch spread/tilt)
p = 0.0 + 0.18j       # pole along the central spine

# --- Animation settings ---
FRAME_MS = 90         # milliseconds per growth frame
HOLD_MS = 3000        # how long the finished tree stays on screen
STEP = 1              # add this many factors per frame
GROW_FRAMES = 40      # after ~40 steps r^k < 0.01 and frames stop changing,
                      # so only draw k <= GROW_FRAMES (plus the final k = N)


def colorize(phase, log_abs):
    """Hue from arg f(z), brightness bands from log|f(z)|."""
    hue = (phase / (2.0 * np.pi)) % 1.0
    rings = 0.5 + 0.5 * np.cos(2.0 * np.pi * (0.35 * log_abs))
    value = np.clip(0.35 + 0.65 * (rings ** 0.6), 0.0, 1.0)
    saturation = np.full_like(hue, 0.85)
    return hsv_to_rgb(np.stack([hue, saturation, value], axis=-1))


def render(rgb, title):
    fig, ax = plt.subplots(figsize=(6, 7.5), dpi=100)
    fig.patch.set_facecolor("#0b0d0c")
    ax.imshow(rgb, extent=[x.min(), x.max(), y.min(), y.max()])
    ax.axis("off")
    ax.text(0.0, -1.15, title, color="#f5ecd7", fontsize=22,
            ha="center", va="center", family="serif")
    buf = io.BytesIO()
    fig.savefig(buf, format="png", facecolor=fig.get_facecolor(),
                bbox_inches="tight")
    plt.close(fig)
    buf.seek(0)
    return Image.open(buf).convert("RGB")


# Accumulate phase and log-modulus separately to avoid float overflow
phase = np.zeros_like(X)
log_abs = np.zeros_like(X)

frames, durations = [], []
rn = 1.0
for k in range(1, N + 1):
    num1 = Z - rn * a
    num2 = Z + rn * np.conj(a)
    den = Z - rn * p
    phase += np.angle(num1) + np.angle(num2) - 2.0 * np.angle(den)
    log_abs += (np.log(np.abs(num1) + 1e-12)
                + np.log(np.abs(num2) + 1e-12)
                - 2.0 * np.log(np.abs(den) + 1e-12))
    rn *= r

    if (k <= GROW_FRAMES and k % STEP == 0) or k == N:
        title = "Merry Christmas" if k == N else " "
        frames.append(render(colorize(phase, log_abs), title))
        durations.append(HOLD_MS if k == N else FRAME_MS)
        print(f"frame {len(frames)} (k = {k}/{N})")

frames[-1].save("complex_tree.png")

# Each frame gets its own 256-color palette (a shared one causes banding)
# (Pillow only dithers when given a palette, so build it first.)
gif_frames = [
    f.quantize(palette=f.quantize(colors=256, method=Image.Quantize.MEDIANCUT),
               dither=Image.Dither.FLOYDSTEINBERG)
    for f in frames
]
gif_frames[0].save("complex_tree.gif", save_all=True,
                   append_images=gif_frames[1:], duration=durations,
                   loop=0, optimize=True, disposal=1)
print("wrote complex_tree.gif and complex_tree.png")
