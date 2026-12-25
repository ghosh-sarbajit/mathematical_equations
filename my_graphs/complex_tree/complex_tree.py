"""Animated complex-plane Christmas tree (domain coloring of one function).

    f_N(z) = prod_{n=0}^{N} (z - r^n a)(z + r^n conj(a)) / (z - r^n p)^2

The zeros r^n a and -r^n conj(a) lie on two rays from the origin that are
mirror images across the imaginary axis. With a in the lower half-plane
they form a "Lambda" whose tip, at z = 0, is the top of the tree, and whose
outermost zeros (n = 0) are its lower corners. The double poles r^n p lie
on the imaginary axis (the trunk line). Hue shows arg f(z) and the
bright/dark bands show log|f(z)|.

Like Mandelbrot.gif (one frame per iteration), each frame multiplies in
the next factor n = 0, 1, ..., N, so the tree grows from its base up to
the tip. Writes complex_tree.gif (animation) and complex_tree.png.
With --frames-dir DIR it instead saves full-color frames as DIR/frame_NNN.png
(used by make_video.py for the MP4) and skips the GIF.
"""

import argparse
import io
import os

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import hsv_to_rgb
from PIL import Image

# --- Grid (the tree spans y = Im(a) .. 0; the space below holds the text) ---
W, H = 640, 800
x = np.linspace(-2.5, 2.5, W)
y = np.linspace(-5.4, 0.85, H)
X, Y = np.meshgrid(x, y[::-1])
Z = X + 1j * Y

# --- Tunable parameters ---
N = 40
r = 0.93              # how fast the factors shrink toward the tip at z = 0
a = 1.6 - 3.6j        # lower-right corner of the tree (Re = half-width)
p = 0.0 - 3.9j        # double poles on the trunk line, just below the base

# --- Animation settings ---
# 1 s per N value: N = 0..40 is 41 frames = 41 s per loop
FRAME_MS = 1000       # milliseconds per growth frame
HOLD_MS = 1000        # how long the finished tree (N = 40) stays on screen


def colorize(phase, log_abs):
    """Hue from arg f(z), brightness bands from log|f(z)|."""
    hue = (phase / (2.0 * np.pi)) % 1.0
    rings = 0.5 + 0.5 * np.cos(2.0 * np.pi * (0.35 * log_abs))
    value = np.clip(0.35 + 0.65 * (rings ** 0.6), 0.0, 1.0)
    saturation = np.full_like(hue, 0.85)
    return hsv_to_rgb(np.stack([hue, saturation, value], axis=-1))


def cfmt(z):
    """Format a complex number as e.g. 1.60 - 3.60i."""
    sign = "-" if z.imag < 0 else "+"
    if abs(z.real) < 5e-3:
        return f"{'-' if z.imag < 0 else ''}{abs(z.imag):.2f}i"
    return f"{z.real:.2f} {sign} {abs(z.imag):.2f}i"


EQUATION = (r"$f_N(z)=\prod_{n=0}^{N}\,"
            r"\frac{(z-r^n a)\,(z+r^n\overline{a})}{(z-r^n p)^2}$")
FIXED = f"a = {cfmt(a)}     p = {cfmt(p)}     r = {r}"
TEXT = "#f5ecd7"
DIM = "#a8a294"

# Fixed layout (no bbox "tight"), so every frame has the same size
# inches: image size, margins for the axis labels, panel under it
IMG_W = 5.4
IMG_H = IMG_W * (y.max() - y.min()) / (x.max() - x.min())
LEFT, RIGHT, TOP, AXIS_LABELS, PANEL_H = 0.8, 0.3, 0.2, 0.6, 2.1
FIG_W = LEFT + IMG_W + RIGHT
FIG_H = TOP + IMG_H + AXIS_LABELS + PANEL_H


def color_wheel(size=241):
    """Key for the hue: angle theta = arg f(z) -> color, as in colorize()."""
    u = np.linspace(-1, 1, size)
    U, V = np.meshgrid(u, u[::-1])
    theta = np.arctan2(V, U)
    rad = np.hypot(U, V)
    rgb = hsv_to_rgb(np.stack([(theta / (2 * np.pi)) % 1.0,
                               np.full_like(theta, 0.85),
                               np.ones_like(theta)], axis=-1))
    alpha = ((rad > 0.5) & (rad <= 1.0)).astype(float)   # a ring
    return np.dstack([rgb, alpha])


WHEEL = color_wheel()
WHEEL_IN = 1.0           # wheel diameter, inches


def render(rgb, title, n, rn):
    fig = plt.figure(figsize=(FIG_W, FIG_H), dpi=100)
    fig.patch.set_facecolor("#0b0d0c")

    ax = fig.add_axes([LEFT / FIG_W, (PANEL_H + AXIS_LABELS) / FIG_H,
                       IMG_W / FIG_W, IMG_H / FIG_H])
    ax.imshow(rgb, extent=[x.min(), x.max(), y.min(), y.max()],
              aspect="auto")
    # complex-plane axes: Re z along the bottom, Im z along the left
    ax.set_xticks(np.arange(-2, 2.01, 1))
    yt = np.arange(-5, 0.01, 1)
    ax.set_yticks(yt, [f"{v:.0f}i" if v else "0" for v in yt])
    ax.set_xlabel("Re z", color=TEXT, fontsize=11, labelpad=4)
    ax.set_ylabel("Im z", color=TEXT, fontsize=11, labelpad=4)
    ax.tick_params(colors=DIM, labelsize=9)
    for side in ax.spines.values():
        side.set_color(DIM)
    ax.text(0.0, -4.95, title, color=TEXT, fontsize=22,
            ha="center", va="center", family="serif")

    # Panel under the image: equation, fixed parameters, current step
    pan = fig.add_axes([0, 0, 1, PANEL_H / FIG_H])
    pan.axis("off")
    pan.set_xlim(0, 1)
    pan.set_ylim(0, 1)
    # hue key: which color is which angle arg f(z)
    wx, wy = 0.25, PANEL_H - WHEEL_IN - 0.25                 # inches
    key = fig.add_axes([wx / FIG_W, wy / FIG_H,
                        WHEEL_IN / FIG_W, WHEEL_IN / FIG_H])
    key.imshow(WHEEL, extent=[-1, 1, -1, 1])
    key.set_xlim(-1.9, 1.9)
    key.set_ylim(-1.5, 1.5)
    key.axis("off")
    for ang, lab, ha, va in [(0, "0", "left", "center"),
                             (90, r"$\pi/2$", "center", "bottom"),
                             (180, r"$\pi$", "right", "center"),
                             (270, r"$3\pi/2$", "center", "top")]:
        c, s_ = np.cos(np.radians(ang)), np.sin(np.radians(ang))
        key.text(1.08 * c, 1.08 * s_, lab, color=DIM, fontsize=8,
                 ha=ha, va=va)
    key.text(0, 0, r"$\theta$", color=DIM, fontsize=9,
             ha="center", va="center")
    fig.text((wx + WHEEL_IN / 2) / FIG_W, (wy - 0.1) / FIG_H,
             r"hue = $\theta$ = arg f(z)", color=DIM, fontsize=8,
             ha="center", va="top")

    pan.text(0.58, 0.76, EQUATION, color=TEXT, fontsize=17,
             ha="center", va="center")
    pan.text(0.58, 0.47, FIXED, color=DIM, fontsize=11,
             ha="center", va="center", family="monospace")
    pan.text(0.58, 0.28, f"N = {n:2d} of {N}      r^N = {rn:.3f}",
             color=TEXT, fontsize=11, ha="center", va="center",
             family="monospace")
    pan.text(0.58, 0.11,
             f"newest zeros: {cfmt(rn * a)}, {cfmt(-rn * np.conj(a))}"
             f"    double pole: {cfmt(rn * p)}",
             color=DIM, fontsize=9, ha="center", va="center",
             family="monospace")

    buf = io.BytesIO()
    fig.savefig(buf, format="png", facecolor=fig.get_facecolor())
    plt.close(fig)
    buf.seek(0)
    return Image.open(buf).convert("RGB")


parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
parser.add_argument("--frames-dir", help="save full-color PNG frames here "
                    "instead of writing the GIF")
args = parser.parse_args()

# Accumulate phase and log-modulus separately to avoid float overflow
phase = np.zeros_like(X)
log_abs = np.zeros_like(X)

frames, durations = [], []
rn = 1.0
for k in range(N + 1):
    rk = rn                                   # r^k for this factor
    num1 = Z - rn * a
    num2 = Z + rn * np.conj(a)
    den = Z - rn * p
    rn *= r
    phase += np.angle(num1) + np.angle(num2) - 2.0 * np.angle(den)
    log_abs += (np.log(np.abs(num1) + 1e-12)
                + np.log(np.abs(num2) + 1e-12)
                - 2.0 * np.log(np.abs(den) + 1e-12))

    last = k == N
    frames.append(render(colorize(phase, log_abs),
                         "Merry Christmas" if last else " ", k, rk))
    durations.append(HOLD_MS if last else FRAME_MS)
    print(f"frame {k + 1}/{N + 1}")

if args.frames_dir:
    os.makedirs(args.frames_dir, exist_ok=True)
    for i, f in enumerate(frames):
        f.save(os.path.join(args.frames_dir, f"frame_{i:03d}.png"))
    print(f"wrote {len(frames)} frames to {args.frames_dir}")
    raise SystemExit

frames[-1].save("complex_tree.png")

# Each frame gets its own 256-color palette, dithered (a shared one bands).
# Pillow only dithers when given a palette, so build it first.
gif_frames = [
    f.quantize(palette=f.quantize(colors=256, method=Image.Quantize.MEDIANCUT),
               dither=Image.Dither.FLOYDSTEINBERG)
    for f in frames
]
gif_frames[0].save("complex_tree.gif", save_all=True,
                   append_images=gif_frames[1:], duration=durations,
                   loop=0, optimize=True, disposal=1)
print("wrote complex_tree.gif and complex_tree.png")
