# Complex tree: what was tried

The equation never changed:

$$f_N(z)=\prod_{n=0}^{N}\frac{(z-r^n a)(z+r^n\overline{a})}{(z-r^n p)^2}$$

Only the parameters and the plotting window were tuned.

## Parameters that did not give a tree

| a | p | r | N | Window (Im z) | What it looked like |
|---|---|---|---|---|---|
| 0.85 + 0.35i | 0.18i | 0.88 | 80 | −1.5 … 4.5 | A rainbow "flower" spiralling around the origin, with a red top half. No tree. |

Why it fails: the zeros r^n a and −r^n ā lie on two rays from the origin
that mirror each other across the imaginary axis. With a in the **upper**
half-plane (Im a > 0) and r = 0.88, they all crowd around z = 0, so there
is no outline. Also, with r = 0.88 the factors after n ≈ 40 sit within
0.01 of the origin (0.88^40 ≈ 0.006), so frames past that point look the
same.

## Candidates for the tree (a in the lower half-plane)

With Im a < 0 the zeros form a Λ whose tip is at z = 0 (the top of the
tree). All four of these draw a cone-shaped tree.

| Name | a | p | r | N | Result |
|---|---|---|---|---|---|
| A | 1.6 − 3.6i | −3.6i | 0.93 | 40 | Tree, but a busy background of rings around it. |
| B | 1.6 − 3.6i | −3.6i | 0.90 | 30 | Tree, but the points are sparse near the tip. |
| **C (used)** | **1.6 − 3.6i** | **−3.9i** | **0.93** | **40** | **Clean tree, calm background, fan-shaped trunk.** |
| D | 1.6 − 3.6i | −3.6i | 0.95 | 60 | Tree, but fine moiré stripes near the tip. |

What each parameter does:
- Re a = half-width of the tree's base; Im a = its height (tip at 0).
- p = where the double poles start. On the imaginary axis it gives the
  trunk line; slightly below the base (Im p < Im a) calms the background.
- r and N: how the points spread from the base to the tip. r^N ≈ 0.05
  (0.93^40) reaches the tip; smaller r bunches the points at the base;
  much larger N only adds fine stripes.

## Other things that did not work

- **Text at y = −1.3** (first tree layout): "Merry Christmas" sat on the
  trunk. Fixed by extending the window down to −5.4 and writing it at −4.95.
- **Placing zeros on a hand-drawn 3-tier outline** (my own zero/pole
  positions, not this equation): looked like a tiered tree, but it is a
  different function, so it was dropped. With 90 factors it also gave moiré.
- **Masks, snow and ornaments drawn on top**: dropped; the picture should
  come from the one equation only.

## GIF encoding

- Python, one palette shared by all frames: visible colour bands.
  Fixed by building a 256-colour palette per frame and dithering against
  it (Pillow only dithers when it is given a palette).
- R with `magick`: some blotchy colour patches. Replaced by
  `caTools::write.gif`, as in `mandelbrot.R`, with a fixed palette of
  30 hues × 8 brightness levels plus random dithering.
- `write.gif` has one delay for all frames. A longer hold on the finished
  tree is made by repeating the last frame (`HOLD_FRAMES` in the script).

## Timing

- First version: 90 s per loop (2 s per N plus a 10 s hold, the carol 3
  times in the MP4). Too long for a short song.
- Now: 1 s per N value, N = 0..40, so 41 s; the carol plays once.
