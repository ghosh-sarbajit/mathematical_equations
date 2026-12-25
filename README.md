# My own equations

## Complex-plane Christmas tree

![Complex-plane Christmas tree](my_graphs/complex_tree/complex_tree.gif)

A domain coloring (phase portrait) of one rational function:

$$f_N(z)=\prod_{n=0}^{N}\frac{(z-r^n a)(z+r^n\overline{a})}{(z-r^n p)^2}$$

with $a = 1.6 - 3.6i$, $p = -3.9i$, $r = 0.93$ and $N = 40$.

- **Colour** shows the argument of $f(z)$, and the dark rings are contour lines of $\log|f(z)|$.
- **The tree's two edges** are the zeros $r^n a$ and $-r^n\overline{a}$. They lie on two rays that meet at $z = 0$, the tip of the tree.
- **The trunk** comes from the double poles $r^n p$, which run down the imaginary axis.
- **The animation** multiplies in one factor per frame ($n = 0, 1, \dots, N$), so the tree grows from its base to its tip. Each value of N shows for 1 s, so one loop takes 41 s.

Code: [`complex_tree.py`](my_graphs/complex_tree/complex_tree.py) (Python) and [`complex_tree.R`](my_graphs/complex_tree/complex_tree.R) (R, written with `caTools::write.gif` like the Mandelbrot GIF). The R version's output is [`complex_tree_R.gif`](my_graphs/complex_tree/complex_tree_R.gif). [`NOTES.md`](my_graphs/complex_tree/NOTES.md) lists the parameters that were tried and did not give a tree.
