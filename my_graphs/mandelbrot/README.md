# Mandelbrot set

![Mandelbrot set, built up over 20 iterations](Mandelbrot.gif)

The Mandelbrot set is the set of complex numbers $c$ for which the iteration

$$z_{k+1} = z_k^2 + c, \qquad z_0 = 0$$

stays bounded.

- **Grid:** 1500 × 1400 points covering $-2.2 \le \operatorname{Re} c \le 1.0$ and $-1.2 \le \operatorname{Im} c \le 1.2$.
- **Frames:** one per iteration, $k = 1, \dots, 20$, each shown for 1 s.
- **Colour:** each point is coloured by $e^{-|z_k|}$. Points whose orbit escapes to infinity go to 0 quickly, and points in the set stay away from 0. So with every frame the set's outline gets sharper.

## Files

| File | What it is |
|---|---|
| `mandelbrot.R` | R script; writes the GIF with `caTools::write.gif` |
| `Mandelbrot.gif` | The animation (20 frames) |

## Run

From this folder:

```bash
Rscript mandelbrot.R      # needs caTools
```
