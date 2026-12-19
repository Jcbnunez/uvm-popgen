# Recitation 2 app: which questions pair with which tab

File: `recitation2_app.R` (needs only `shiny`; base R graphics). Students run it in RStudio with `shiny::runApp("recitation2_app.R")`.

Slider defaults are deliberately **not** the recitation values (s_jj = 0.20, h = 0.50, p0 = 0.10, N = 10,000). Students enter their own Question 1 results, so the app checks their work instead of handing it to them.

## Suggested flow

Pen and paper first for Questions 1 to 3 (fitness table, h, one generation of selection). Then open the app.

| Question | Tab | What students do in the app |
|---|---|---|
| Q3 (one generation) | 5. One generation | Enter their s_jj, h, p0 and check their hand-calculated genotype table, $\bar w$ and $\Delta p$. Use only as a check, after the hand calculation. |
| Q4a–b (rare, common, nearly fixed) | 2. Δp vs p | Predict where the peak of $\Delta p$ sits before looking. Read $\Delta p$ at 0.02, 0.5 and 0.98 off the curve. Tick "Show the three pieces" to see which piece (pq, bracket, $\bar w$) pulls the peak away from 0.5. |
| Q4c (slow–fast–slow) | 1. Trajectory | Sketch the S-curve first, then compare. Point to where pq is small. |
| Q5a–c (dominance, genetic hiding) | 1 and 2, with "Overlay h = 0, 0.5, 1" | Predict which h leaves the starting line fastest and which takes longest to finish. Then set p0 = 0.02 and look at the h = 0 curve near p = 1. |
| Q6c–d (odds multiplier) | 3. Odds | Predict the shape of the multiplier curve for h = 0 and h = 1, then check. Move h to find where the curve is flattest. Is the log-odds line straight? |
| Q7 (standing variation) | 3. Odds + 1. Trajectory | Read the multiplier at the start and near fixation off the right-hand odds plot, then check that the exact sweep time (tab 1) falls between their two formula answers. |
| Q8a–e (new mutation, N vs s) | 4. Sweep time (and "One new mutant copy") | Predict the percent change for 10× N and for 10× s, then move the sliders. The t-vs-N line is straight on a log axis: why? Compare the new-mutation line with the standing-variation line. |
| Briefing, point 4 | 4. Sweep time | Use "Save current curve" to put a small isolated orchard next to the valley-wide population. |

## New graphing and argumentation prompts the app makes possible

1. **Sketch, then check.** Before opening tab 2, sketch $\Delta p$ vs $p$ for h = 0, 0.5 and 1 on one set of axes. Where did your sketch go wrong?
2. **Recessive start.** Choose "One new mutant copy" and set h = 1. Why does the curve barely move? What would this mean for a recessive resistance mutation in a sprayed orchard?
3. **Same s, different h.** Save the h = 0 trajectory, then switch to h = 1. Which sweep is faster overall, and does the answer depend on whether you start at 1/2N or at 0.25?
4. **Is N or s the lever?** Spray managers can change s (dose, refuges) but not N. Use tab 4 to argue which management change buys more years.

## Fact-check notes on recitation2.md

Both flags were fixed in the project copy of recitation2.md (2026-12-19):

- **Q6d** now has a hint contrasting multiplicative fitness ($w_{ij}/w_{jj} = w_{ii}/w_{ij}$, constant odds multiplier) with additive fitness ($h = 0.5$), and asks whether they agree under weak and strong selection. Background: the multiplier is exactly constant at $h = (1-\sqrt{1-s_{jj}})/s_{jj}$, about 0.59 at $s_{jj} = 0.5$.
- **Q7** now tells students which $s$ to use (the multiplier at $p_0$), and a new part c recomputes $t$ with the multiplier near fixation ($w_{ii}/w_{ij}$) and asks why the true time lies between the two. This works because the multiplier changes monotonically with $p$.
