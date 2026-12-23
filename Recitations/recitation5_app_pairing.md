# Recitation 5 app: which questions pair with which tab

File: `recitation5_app.R` (needs only `shiny`; base R graphics). Students run it in RStudio with `shiny::runApp("recitation5_app.R")`.

Slider defaults are deliberately **not** the recitation values (s_ii = 0.20, s_jj = 0.50, q0 = 0.05). Students enter their own Question 1 results (s_ii, s_jj), so the app checks their work instead of handing it to them. The threshold (0.01) and 3 generations per year are given in the handout, so those defaults match it.

## Suggested flow

Pen and paper first for Question 1 (fitness table) and the algebra in 2a, 4e and 5b. Then open the app.

| Question | Tab | What students do in the app |
|---|---|---|
| Q2b–c (rare allele advantage) | 1. Allele fitness | Predict whether $w_i$ or $w_j$ is higher at q = 0.01 and 0.60, then move the "look at" slider. Why must the lines cross exactly at $q_{eq}$? |
| Q3a–c (graph Δp, equilibria, stability) | 2. Δp vs p | Plot their six points by hand first, then compare. Arrows show the direction of change; open circles are the fixation points, the filled dot the internal equilibrium. |
| Q3d (slow near p = 1) | 2, with "Show the three pieces" | Which piece is near zero at p = 1 even though the fitness difference is large? |
| Q4a, c, d, e (equilibrium) | 3. Equilibrium and load (left) | Plot five points of $q_{eq}$ vs $s_{ii}$ by hand, then check. Set the second curve to s_jj = 0.3. Text below shows what halving both costs does. |
| Q4b (survey, heterozygote excess) | 6. One generation | Set q0 near $q_{eq}$ and compare heterozygotes among survivors with Hardy-Weinberg. This is why the adult survey has too many $ij$ rats. |
| Q5a–b (mean fitness, load) | 3 (right) | Where is $\bar w$ highest? Read the load as the gap between 1 and $\bar w_{eq}$. |
| Q6a–d (λ, time, simulation) | 4. Approach to equilibrium | Enter their s values and q0 = 0.01, tick "Show the colleague's simulation table". The table points should sit on the blue curve. Compare the dashed λ prediction and both generation counts. |
| Q6e (why early generations are slow) | 4 (both panels) | The text reports how much of the gap generation 1 actually closes versus 1 − λ. Try q0 = 0.25. |
| Q7b (never reached exactly) | 4 (right panel) | The distance on a log scale keeps falling but never hits zero. |
| Q8a–d (weaker, stronger, no bait) | 5. Change the baiting program | Predict first, then switch. The lower plot shows every bait strength as a point ($q_{eq}$, λ). "Stop baiting" shows the slow, non-geometric loss of a recessive cost. |
| Q8e (alternating) | 5, "Alternate" | Only after students commit to a prediction in writing. |
| Briefing, points 3 and 5 | 4 and 5 | "Save current curve" puts two programs on one graph. |

## New graphing and argumentation prompts the app makes possible

1. **Sketch, then check.** Before opening tab 1, sketch $w_i$ and $w_j$ against $q$ on one set of axes. Argue why the crossing point has to be the equilibrium.
2. **Read λ off a graph.** In tab 4 (right), the exact curve becomes a straight line parallel to the dashed one. Where does it become straight, and why does it bend at the start? (Hint: what is $pq$ when $q_0 = 0.01$?)
3. **Over- or underestimate?** With the rat values, the formula underestimates badly from q0 = 0.01 but is close from q0 = 0.25 to 0.9. Now enter the lecture 13 sickle-cell values (s_ii = 0.2, s_jj = 0.8, q0 = 0.8, threshold 0.001), where the formula overestimates (30 vs 25). Which feature of the starting point decides the direction?
4. **No free lunch.** On the lower plot in tab 5, is there any bait strength that gives both low resistance and a fast approach? What does that mean for the cooperative?
5. **Stopping the bait.** With s_ii = 0, why does the λ formula predict nothing at all, while the exact curve still declines? Compare to the recessive sweep in recitation 2.
6. **Alternating programs.** Resistance is maintained even though half the years favor $i$. Which genotype has the highest fitness averaged over a bait year and a no-bait year? (Preview of lecture 15.)

## Fact-check notes on recitation5.md (for the TA)

Numbers check: $W$ = 5.6 / 8 / 3.2, $w$ = 0.7 / 1 / 0.4, $s_{ii} = 0.3$, $s_{jj} = 0.6$, $q_{eq} = 1/3$, $L = 0.2$, $\lambda = 0.75$, approximate $t = 12.1$ generations, exact iteration 22 generations, and the simulation table matches the exact recursion to 3 decimals (generation 30 is 0.332; it was misprinted as 0.333 until 2026-12-23, in both the handout and the app). Unbaited: $w$ = 1 / 1 / 0.4, a recessive cost.

Fixed in recitation5.md on 2026-12-19:

- **Q4b.** The survey was in Hardy-Weinberg proportions (270/270/60), but adults trapped after overdominant selection should show a heterozygote excess. The survey is now 600 adults: 239 $ii$, 329 $ij$, 32 $jj$ (survivors of one generation of selection from zygotes at q = 0.325). It gives q ≈ 0.33, with Hardy-Weinberg expecting about 271 / 264 / 64. Q4b now asks which genotype is over-represented and why.
- **Q4e and Q8c.** Doubling both costs gave $s_{jj}$ = 1.2, which is impossible. Q4e now says "multiply both by the same factor c" and checks by halving. The Q8c hint now says "halve both".
- **Q6e.** Added a note that lecture 13's sickle-cell example erred the other way (an overestimate), so the direction depends on the starting point.
- **Background.** It said $ij$ rats get "most of the protection." It now says they are protected and pay little or none of the vitamin K cost, which matches the tables.
- **Wording.** "Segregational load" is now "segregation load", as in lecture 12.

Fixed in recitation5.md on 2026-12-23:

- **Background.** Warfarin is now "the first anticoagulant rat poison", with resistance first reported in Scotland in 1958. The vitamin K cost is described as belonging to "the strain modeled here", because not every resistant strain pays it. In the app, $s_{jj}$ is that cost, and setting $s_{jj}$ low shows a strain with a small one.
- **Closing box.** At equilibrium the average cost per **allele copy** is equal ($p\,s_{ii} = q\,s_{jj}$), not the number of rats lost. Tab 1 shows this as the point where the two lines cross.
- **Briefing 6.** The example now asks whether bait itself harms $ij$ or $jj$ rats.
