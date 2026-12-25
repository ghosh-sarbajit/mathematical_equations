# Spherical surface

An interactive 3D surface given in spherical coordinates, where the radius depends on both angles:

$$R(\theta, \varphi) = \theta\,\varphi, \qquad 0 \le \theta \le \pi,\quad 0 \le \varphi \le 2\pi$$

$$x = R\sin\theta\cos\varphi, \qquad y = R\sin\theta\sin\varphi, \qquad z = R\cos\theta$$

Because the radius grows with both angles (from 0 up to $2\pi^2 \approx 19.7$), the surface is not a sphere: it starts at the origin and spreads outward as $\theta$ and $\varphi$ increase.

- **Grid:** 200 values of $\theta$ × 400 values of $\varphi$.
- **Colour:** the radius $R$, on the viridis scale (dark purple = small $R$, yellow = large $R$).
- **Reference planes:** the three coordinate planes are drawn semi-transparent: $z = 0$ in red, $x = 0$ in green and $y = 0$ in blue.
- **Other radius fields:** two alternatives are left commented out in the script, $R = e^{-(\theta^2+\varphi^2)}$ and $R = e^{-(\theta+\varphi)}$.

## Files

| File | What it is |
|---|---|
| `spherical_plot.R` | R script; opens an interactive rgl window you can rotate and zoom |

No image is saved; the script only opens the window.

## Run

From this folder:

```bash
Rscript spherical_plot.R      # needs rgl and viridisLite, and a display
```

Running it from inside R (`source("spherical_plot.R")`) keeps the window open. With `Rscript` the window may close when the script ends.
