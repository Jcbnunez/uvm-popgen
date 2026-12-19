# Recitation 6 app: which questions pair with which tab

File: `recitation6_app.R` (needs only `shiny`; base R graphics). Students run it in RStudio with `shiny::runApp("recitation6_app.R")`.

Slider defaults are deliberately **not** the recitation values (den A N = 50, den B N = 12, reference N = 1,000, p0 = 0.30, H0 = 0.60, μ = 1e-4, generation time 10 years). Students enter the den sizes, H values and μ from the recitation themselves.

## Suggested flow

Pen and paper first: the slip-drawing activity (Q1) and the two-route argument for identity by descent (Q4a). Those carry the key insight, so they stay off the screen. Then open the app.

| Question | Tab | What students do in the app |
|---|---|---|
| Q1a–f (drift by hand) | 1. Drift simulator | After the class graph is drawn, set den A and den B to the activity sizes, 10 generations, about 15 dens. Does the app's picture look like the class graph? Then raise the number of dens to 500 and the generations until almost none are "still drifting", and compare the fixed fraction with p0. |
| Q2a–c (one-generation SD) | 2. Size of one step, left plot | Predict the shape of the SD curve and the B/A ratio before entering the den sizes. Check the hand-calculated SDs. |
| Q2d (weak selection vs drift) | 2. Size of one step, both plots | Set δ to the recitation's value. Compare one generation (left) with 20 generations (right). |
| Q3a, c (P_fix) | 1. Drift simulator, "One new mutant copy" | Predict how many of 500 dens will fix a new mutant in den A and den B. Run to absorption and count. |
| Q4b–c (H decay, half-life) | 3. Losing H | Enter H0, the den sizes and the generation time. Check the hand-plotted curves and half-lives (dots on the dotted line). |
| Q4d (estimate N) | 3. Losing H, "Add an observed data point" | Enter each den's observed H and t. Move N until the curve passes through the diamond, then compare with the N the app reports. |
| Q4e (why average 12 loci) | 3. Losing H, "Simulate single loci in den B" | Simulate 1 locus, then 12, then 50. How far can a single locus sit from the curve? |
| Q5a–b (drift or selection at Ch7) | 4. Drift or selection? | Choose the den, t and the observed p. Is the observed value in the bulk or the tail of 2,000 neutral dens? |
| Q5d (Var vs H) | 4. Drift or selection?, right plot | Sketch first, then compare. The two curves always sum to p0q0. |
| Q6a (gain vs loss) | 5. Mutation-drift balance, left plot | Choose "Reference" and enter μ. Find the crossing. |
| Q6b–d ($\hat H$ vs 4Nμ) | 5, right plot | Locate all three populations on the curve. Toggle the log scale: where is the curve steep? |
| Q6e (recovery time) | 5, "How long would recovery take?" | Choose den B, start at today's H, target the 1950s H. Compare "mutation only" with "mutation and drift". |
| Briefing, point 5 | 1 and 3 | Use den sizes as a stand-in for "raise N" options: how much does doubling N slow the loss of H? |

## New graphing and argumentation prompts the app makes possible

1. **Sketch, then check.** Before pressing "Run new dens", sketch what 20 dens of N = 8 look like after 20 generations. How many did you expect to be fixed or lost?
2. **Does doubling N double the protection?** In tab 3, find the N that keeps H above half its starting value for 100 years at the recitation's generation time. Argue whether head-starting (more survivors) or a tunnel (merging dens) gets there faster.
3. **One locus lies, many loci agree.** In tab 3, simulate 1 locus three times. Would you have estimated the same N each time? Use this to argue for Q4e.
4. **When does selection win?** In tab 2, find the number of generations at which the selection line crosses each den's drift SD. Argue which den could ever show adaptation by weak selection. (Hint: lecture 19.)
5. **Mutation is not a rescue plan.** In tab 5, how many generations does mutation alone need to refill den B? Translate to years and compare with how long the species has been in Vermont since the last glaciation.

## Fact-check notes on recitation6.md (for the instructor)

Fixed in the project copy of recitation6.md on 2026-12-19:

1. **Notation line.** The typo ("corrected size, $N$") now names $N_e$, and the line says the breeding biology makes real dens drift faster than their head count, which lecture 18 and recitation 7 take up.
2. **Q1.** Students now draw $2N$ slips per generation (20 for the $2N=20$ groups). Q1e warns that many dens will still be drifting after 10 generations (mean time to absorption from p = 0.5 is about $4N\ln 2 \approx 2.8N$) and compares fixed vs lost only among dens that absorbed.
3. **Q2d.** Now compares selection with drift over 20 generations, not one. Over one generation drift looks stronger even at N = 2,000, but δ = 0.005 at p = 0.5 is a per-allele s of about 0.02, so $4Ns \approx 160$ in the reference population (selection wins) and about 0.6 at Slate Hollow (drift wins).
4. **Q4d.** Adds that real dens would give an estimate below the breeder count; here the numbers are idealized.
5. **Q6f.** The infinite-alleles model is now called an approximation for microsatellites, which mutate stepwise and recreate existing lengths. (Under the stepwise model $\hat H = 1 - 1/\sqrt{1+8N\mu}$, so H = 0.80 implies N ≈ 6,000 rather than 2,000. Not added to the recitation, to keep it algebra-light.)
6. **Q6e.** States that the gain is $2\mu(1-H)$, at most $2\mu$, and asks whether the estimate from the upper bound over- or underestimates the time (iterating mutation alone takes about 2.5 times longer).
7. **Notation.** $H_{eq}$ is now $\hat H$ throughout, matching lecture 18. The app labels were changed to match.

Everything else checks: the binomial mean and variance, $P_{fix} = p_0$ and $1/2N$ for a new mutant, the neutral substitution rate argument (rate = μ), the Q recursion and $H_t = H_0(1-1/2N)^t$, the half-life $2N\ln 2$, the N-estimation formula, $\text{Var}(p_t) = p_0q_0[1-(1-1/2N)^t]$, $\Delta H$ and $\hat H = 4N\mu/(1+4N\mu)$, and the reference-population arithmetic. The app's simulations reproduce the formulas (e.g. simulated SD of $p_5$ at N = 8 matches the formula to 3 decimals).
