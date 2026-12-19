# Recitation 4 app: which questions pair with which tab

File: `recitation4_app.R` (needs only `shiny`; base R graphics). Students run it in RStudio with `shiny::runApp("recitation4_app.R")`.

Slider defaults are deliberately **not** the recitation values (m = 0.03, t = 15, p0 = 0.80, pC = 0.20, s = 0.20, h = 0.25, haplotype counts 450/90/70/390, ρ = 0.03). Students type in their own numbers, so the app checks their work instead of handing it to them.

## Suggested flow

Pen and paper first for Q1a (rearranging to Δp = m(p_C − p_t)), Q4 (fitness table, s, h), Q5a (setting Δq = 0 to get $q^*=\sqrt{m/s}$), Q6a (showing $\bar w = 1-m$) and Q7 (haplotype frequencies, D, r²). These carry the key insights and are short. Then open the app.

| Question | Tab | What students do in the app |
|---|---|---|
| Q1b (graph $p_t$) | 1. Neutral gene flow | Sketch the three curves by hand first, then tick "Overlay m = 0.01, 0.05, 0.10" to check. Type the three brooks' observed values into the boxes to plot them at t. |
| Q1c–d, Q2a | 1. Neutral gene flow | Set m and t, read $p_t$ and $t_{1/2}$ to check hand answers. For Q2a, move m until the curve passes through the Sawmill point, then compare with the algebraic estimate. |
| Q3a–c | 2. F_ST (calculator) | Enter the frequencies, check H_S, H_T and F_ST. The bar chart shows the gap between H_S and H_T. |
| Q3d (low F_ST ≠ connectivity) | 2. F_ST (two brooks over time) | Predict first: two brooks that never swap fish, stocked at different rates. Does their F_ST go up, down, or both? |
| Q4 | none | Pen and paper. Students then enter their s and h in the sidebar for the rest of the session. |
| Q5b–c | 3. Migration-selection balance | The left plot shows "in" and "out" crossing at q*. The right plot compares α_j with a neutral allele under the same m. Enter the observed q at t = 10 to see that neither brook is at q* yet. |
| Q5c (enough time?) | 3. Migration-selection balance | Tick the neutral overlay. The grey curve is the ceiling from Q5c. Read how many generations the α_j curve needs to flatten. |
| Q5e (weak selection) | 3 and 4 | Compare the weak-selection q* (dashed) with the exact iteration (dotted / solid). |
| Q6a–b (load) | 3 | Read $\bar w$ and the load at equilibrium for m = 0.01, 0.05, 0.15. |
| Q6c–d (swamping, dominance) | 4. Swamping and dominance | Predict which h swamps first, then look. The load plot shows load ≈ m for h = 0 but ≈ 2m for h = 1/2. |
| Q7 | 5. LD and hitchhiking (table) | Check $y_k$, D both ways, r². D′ is shown too, as a link back to recitation 3. |
| Q8a–c | 5 (text box) | Check Δp_α, Δp_β, the ratio D/(p_α q_α), and the migration change. The box also gives the full two-locus answer, which matches the formula. |
| Q8d | 5 (plots) | Compare D in the full model with the recombination-only decay. Tick "Stop stocking" and "Turn off selection" to see which force keeps D up. |
| Q9a–c | 6. Genomic island | Set pre-stocking marker frequency 0.88 and t = 10 with their m, s, h. The orange curve (stocked vs hatchery) should match the table. |
| Q9d (Ledge vs Sawmill dips) | 6. Genomic island | The green curve (stocked vs unstocked) dips at α. Students argue why. |

## New graphing and argumentation prompts the app makes possible

1. **Fixed fraction, not fixed amount (tab 1).** Sketch $p_t$ for m = 0.05 when $p_0 - p_C$ is 0.6 and when it is 0.2. Do the two brooks reach their half-way points at the same time? Why?
2. **Strangers who look like siblings (tab 2, bottom).** Two brooks never exchange fish, yet their F_ST rises and then falls. Explain both halves of the curve. What would a manager wrongly conclude from a single sample at generation 30?
3. **Selection versus a neutral clock (tab 3).** With the neutral overlay on, explain in one sentence why the α_j curve flattens but the neutral curve does not. Then set h = 0 and h = 0.5 and argue which curve flattens sooner.
4. **The price of hiding (tab 4).** For h = 0, load ≈ m. For h = 1/2, load ≈ 2m. Argue why the recessive case is cheaper, using where α_j copies sit when q is low. Then argue why this same hiding also lets α_j reach a higher q*.
5. **Who keeps LD alive? (tab 5).** Hint: turn off stocking, then selection, one at a time, and watch D. Which force is the source of LD, and which slows its decay?
6. **Islands fade without drift (tab 6).** Drag t from 10 to 100. What happens to the island? Why does the drift-free model predict it is temporary, and what keeps it in real genomes?

## Fact-check notes on recitation4.md (for the instructor)

Equations in Q1, Q3, Q5a, Q6, Q7 and Q8 check out against standard theory. Three problems were found and **fixed in recitation4.md on 2026-12-19**:

1. **Q5b, observed α_j frequencies.** These were 0.19 and 0.42, which can't be reached in 10 generations from q = 0. They are now **0.09 (Birch Hollow)** and **0.30 (Sawmill)**, the exact-model values with s = 0.30, h = 0. Added Q5c, "Has there been enough time?", which uses the neutral ceiling 1 − (1 − m)^10. Old 5c and 5d are now 5d and 5e. The Q7 haplotype counts were rebuilt to match (604 / 96 / 10 / 290, from the two-locus model at ρ = 0.01 after 10 generations), so q_α = 0.30.
2. **Q9, F_ST profile direction.** The table is now **Sawmill vs hatchery**. All neutral markers start at 0.88 (allele i) before stocking, and the hatchery is fixed for j. The new values are SNP 3 0.43, SNP 4 0.40, and unlinked 0.38, from the two-locus model; α and β are left for students to calculate. Added Q9d, which asks why F_ST between Ledge and Sawmill *dips* at α. The sidebar box now says that, without drift, linkage only slows homogenization. Old 9d and 9e are now 9e and 9f.
3. **Q6d hint.** This now also asks where the last α_i copies sit when q is near 1, which explains the higher swamping threshold.

The briefing point 2 now also asks whether the brooks have had time to reach q*.

Notes kept for the key: exact swamping thresholds are m < s(1 − h)/(1 − hs) (0.30 for h = 0, 0.176 for h = 1/2, compared with the weak-selection s and s/2). For h > 2/3 the weak-selection curve bends back. Exact q* at m = 0.15 is about 0.655 (weak-selection 0.707). In Q2b, Birch Hollow's m estimate is about 60% of its stocking record, and Sawmill's is 50%.
