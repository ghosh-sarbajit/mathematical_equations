# Complex-plane Christmas tree

![Complex-plane Christmas tree](complex_tree.gif)

A domain coloring (phase portrait) of one rational function:

$$f_N(z)=\prod_{n=0}^{N}\frac{(z-r^n a)(z+r^n\overline{a})}{(z-r^n p)^2}$$

with $a = 1.6 - 3.6i$, $p = -3.9i$, $r = 0.93$ and $N = 40$.

- **Colour** shows the argument $\theta = \arg f(z)$; the colour wheel under the plot is the key (red = 0, then round the wheel to $2\pi$). The dark rings are level curves of $|f(z)|$: neighbouring rings differ by a factor of about 17.5 in $|f|$.
- **The tree's two edges** are the zeros $r^n a$ and $-r^n\overline{a}$. They lie on two rays that meet at $z = 0$, the tip of the tree.
- **The trunk** comes from the double poles $r^n p$, which run down the imaginary axis.
- **The animation** multiplies in one factor per frame ($n = 0, 1, \dots, N$), so the tree grows from its base to its tip. Each value of N shows for 1 s, so one loop takes 41 s.

## With music

[`complex_tree.mp4`](complex_tree.mp4) is the same animation with the verse of *We Wish You a Merry Christmas* (a traditional carol). The verse plays 3 times: on a music box, then a piano, then a violin. All three are synthesized from sine waves in `make_video.py`; no recording is used.

## Files

| File | What it is |
|---|---|
| `complex_tree.py` | Python script: writes `complex_tree.gif` and `complex_tree.png` (the last frame) |
| `complex_tree.R` | R script, written with `caTools::write.gif` like the Mandelbrot GIF: writes `complex_tree_R.gif` and `complex_tree_R.png` |
| `make_video.py` | Synthesizes the music and writes `complex_tree.mp4` (needs ffmpeg) |
| `NOTES.md` | Parameters that were tried and did not give a tree, and other dead ends |

## Run

From this folder:

```bash
python complex_tree.py                            # GIF + PNG (numpy, matplotlib, Pillow)
Rscript complex_tree.R                            # R GIF + PNG (caTools, png)
FFMPEG=/path/to/ffmpeg python make_video.py       # MP4 (also scipy)
```
