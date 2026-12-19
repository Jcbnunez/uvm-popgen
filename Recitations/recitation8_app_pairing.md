# Recitation 8 app: which questions pair with which tab

File: `recitation8_app.R` (needs only `shiny`; base R graphics). Students run it in RStudio with `shiny::runApp("recitation8_app.R")`.

Slider defaults are deliberately **not** the recitation values (for example 2N = 10 in the dice tab, t = 50 and ratio 0.75 in tab 2, N_e = 500 and 5 years per generation in tab 3, t = 300 and N_e = 2,000 in tab 5, and a made-up SFS with n = 8 in tab 6). Students type in the recitation's numbers and their own results, so the app checks their work instead of handing it to them.

Notation: as in the recitation, $c$ is the SFS class (copies carrying the derived allele $j$). The app writes the coalescence probability as $1/(2N_e)$ and never calls it $c$.

## Suggested flow

Pen and paper first for the dice activity (Q1a), the $N_e$ and $E[T_2]$ arithmetic (Q2), the waiting-time table (Q4a) and the one derivation (Q5, $kE[T_k]=4N_e/(k-1)$). Then open the app.

| Question | Tab | What students do in the app |
|---|---|---|
| Q1a–c (dice, $T_2$) | 1. Two lineages | Set N = 4. Trace 1 pair at a time to see the grid, then 100. Paste the class's $T_2$ values and tick "Plot the class data". Predict the mode and the mean before looking. Read "proportion of runs longer than 2N". |
| Q2 (depth) | 3. Waiting times, with n = 2 | Enter the Atlantic $N_e$ from Q2a and 6 years per generation. Mark 10,000 years as the event and compare with the depth of the tree. |
| Q3a–b (diversity loss) | 2. Losing diversity | Enter t = 33 and their observed ratio. The red dot gives the $N_e$ the canal would need. Compare exact and exponential curves. |
| Q3c (tiny founders) | 2, "Add a tiny founding generation" | Set N_f = 5. How far does one founding generation move the curve? Then ask how small N_e must stay afterwards. |
| Q4a–c (waiting times, MRCA) | 3. Waiting times | Check their table against the app's. The grey "ladder" is the expected tree to scale; the blue tree is one random genealogy. Press "Draw" several times and mark 10,000 years. |
| Q4d–e (MRCA vs n) | 3, right panel | The curve is the graph they were asked to draw. |
| Q5a (which stage) | 4. Branches, left panel | The k = 2 bar against all the others together. Change n and watch the balance tip. |
| Q5b ($a_n$ vs $1-1/n$) | 4, right panel | This is the graph they were asked to draw. |
| Q5c–d ($E[S]$, $\theta_W$) | 4, text and calculator | Enter the Atlantic $N_e$ and $8\times10^{-6}$. Check $E[S]$ for n = 10 and 100, and $\theta_W$ for both populations. "Simulate 500 genealogies" shows how widely S varies around $E[S]$ at one locus. |
| Q6a (pair curve) | 5. Pipes, left panel | Set curve N_e to 1,000 and 5,000 and the marks to 33 and 1,700. |
| Q6b (draw the pipes) | 5, gene tree | Simulate each hypothesis and page through loci. Orange branches are inside the Champlain pipe. |
| Q6c–e (missing or new, clustering, small canal N_e) | 5, results table | Simulate 20 loci (then 200) under each hypothesis and save one for side-by-side comparison. Compare "Champlain allele not seen in the Atlantic sample" with "Mutations that arose inside the Champlain pipe". For Q6e, set t = 33 and Champlain N_e to their Q3 value. |
| Q7a (three trees) | 6, "Example trees" | Pick each history, press "New example tree" several times. Terminal branches are orange. |
| Q7b–c (SFS, sign of $\pi-\theta_W$) | 6. Site frequency spectrum | Type in both spectra with n = 10. The table gives S, singleton share, $\pi$, $\theta_W$ and the sign. Tick "Overlay this history's expected SFS" and switch histories to see which one Champlain resembles. |
| Q7d–e | 6 with "Simulated in tab 5" | The SFS that each pipe model actually produces. |

## New graphing and argumentation prompts the app makes possible

1. **Same depth, different trees.** In tab 3, press "Draw a random genealogy" ten times with n = 8. Sketch the range of $T_{MRCA}$ you see. How confident could you be about the age of the MRCA from one locus? (Hint: compare with Q1c.)
2. **Do more fish help?** In tab 4, set n = 10, then n = 100. Which bar in the left panel changes and which does not? Use this to argue whether to spend money on more fish or more loci.
3. **Predict the table.** Before pressing "Simulate loci" in tab 5, write down the number of loci (out of 20) where you expect Champlain copies to cluster under each hypothesis. Then simulate three times. How much does the count vary from run to run, and is 4 of 20 surprising under either?
4. **A small canal population.** In tab 5, set t = 33 and Champlain $N_e$ to the value from Q3b. Does the canal hypothesis now produce clustering and lost diversity? What is the remaining argument against it? (Hint: compare that $N_e$ with the spawner counts.)
5. **Missing, or new?** In tab 5, simulate the canal hypothesis with $N_e$ = 5,000. Compare "Champlain allele not seen in the Atlantic sample" with "Mutations that arose inside the Champlain pipe". Why are they so different? What would happen to the first number with 1,000 Atlantic copies instead of 10?

## Fact-check notes on recitation8.md (for the instructor)

All arithmetic checks against the data table: $N_e^{Atl}\approx97{,}500$, canal needs $N_e\approx25$, $E[T_{MRCA}]=3{,}500$ generations for n = 8, $\pi$ sums of 62.2 and 32.3 follow exactly from the two SFS rows, $\theta_W$ = 70.7 and 28.3, and the signs of $\pi-\theta_W$ are right. The formulas match lectures 20 and 21 and standard theory (Hartl & Clark; Wakeley 2009).

**Fixed in the project copy of recitation8.md (2026-12-19).** Simulations with the recitation's parameters (tab 5, 1,000 loci, 10 + 10 copies) were used to set the new numbers:

| Scenario | Loci with Champlain allele not in the Atlantic sample | All 10 Champlain copies cluster | $\pi_C/\pi_A$ | Champlain-born mutations per 20 loci |
|---|---|---|---|---|
| Canal, $N_e$ = 5,000, t = 33 | 79% | 0% | 1.0 | about 0 |
| Canal, $N_e$ = 25, t = 33 | 43% | 9% | 0.53 | about 0 |
| Native, $N_e$ = 1,000, t = 1,700 | 43% | 19% | 0.44 | about 1.3 |

1. **Q6c rewritten ("missing, or new?").** The old version read "an allele not seen in the 10-copy Atlantic sample" as a mutation born in Champlain, which made the old value (16 of 20) favor the canal. Q6c now asks students to bound Champlain-born mutations under both hypotheses (at most about 0.05 for the canal and 2.7 for native across 20 loci), see that neither explains the data, and explain the alleles as Atlantic alleles the small sample missed. The data row is now **9 of 20** (matches native and small-canal simulations). The summary box, Q7e and briefing point 3 were updated to match.
2. **Clustering row now 4 of 20** (was 7 of 20), matching the native simulation (19%). Q6d now points out that (a) gives the probability for **two** copies, and asks whether all ten merging is more or less likely.
3. **Canal $N_e$.** Q6a now also asks for the probability at $N_e\approx25$ (0.48), and a new Q6e asks whether clustering alone rules out a tiny canal population and what the remaining argument is (census counts vs $N_e\approx25$).
4. **Notation.** The Notation paragraph now says that $c$ in Question 7 is the SFS class, not the coalescence probability of lecture 20.

**App note.** The gene-tree plots in tabs 5 and 6 default to a log time axis, which makes recent (terminal) branches look long. Tell students to switch to "Linear" before judging branch lengths in Q7a.
