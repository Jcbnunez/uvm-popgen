# Recitation 7 app: which questions pair with which tab

File: `recitation7_app.R` (needs only `shiny`; base R graphics). Students run it in RStudio with `shiny::runApp("recitation7_app.R")`.

Slider defaults are deliberately **not** the recitation values ($N_f = 40$, $N_m = 6$, 30 displaying males; $N_e$ series 500 … 20; $H_0 = 0.70$; $N_e = 100$, $s = 0.02$; alleles $hs = -0.002, -0.02, -0.1$). Students enter their own numbers, so the app checks their work instead of handing it to them.

## Suggested flow

**Derivation (pen and paper, about 10 minutes).** Only one: Q1c, combining $\frac{1}{4N_m} + \frac{1}{4N_f}$ into $\frac{4N_fN_m}{N_f+N_m}$, with the "8 gene copies from 4 fathers" argument. This is the key insight of Part A. Everything else uses the formulas as tools. Q1a, Q2a and Q3a are quick hand calculations before opening the app.

| Question | Tab | What students do in the app |
|---|---|---|
| Q1a–b | 1. Who breeds? | Enter $N_f = 32$, $N_m = 4$, 28 displaying males. Check the hand values. Sketch $N_e$ vs $N_m$ first, then compare with the curve and the $4N_f$ ceiling. |
| Q1c | 1 (bar chart) | Predict what share of $1/N_e$ comes from males when $N_m = 4$, then check. Slide $N_m$ until the two bars match. Where is that? |
| Q1d | 1 | Move the orange "displaying" point. Does it change $N_e$? Only the mating-male slider moves $N_e$. |
| Q1e | 1, "contribute unequally" | Predict higher or lower, then raise the hen CV. Press "Redraw" a few times. |
| Q2a–d | 2. Memory of a bottleneck | Type in the 1970–89 series. Check both means. Set the range to 6–10 and read the share of total loss. |
| Q2e | 2, "Add one more generation" | Predict the new harmonic mean with $N_e = 5000$ before ticking the box. |
| Q3a | 3. Loss of heterozygosity (left) | $H_0 = 0.60$, observed 0.48, census 60. Which line goes through the diamond? |
| Q3 (new) | 3, "Simulate 20 loci" | Single loci scatter widely around the expected line. Why can one locus not test the model, but 10 averaged microsatellites can? |
| Q4a–c | 4. R vs S | Plot $R(S)$ by hand first, then compare. Use the log-scale box for $S < 0$. |
| Q4d | 4 and 5 | Keep $s$ and $h$ fixed and change only $N_e$. |
| Q5a–b | 5. Same allele, different populations | Enter $hs = -0.001, -0.01, -0.05$ and $N_e = 5000$ and 14. Check the $|S| = 1$ crossings and the table. |
| Q5c, Q7c | 7. Many small effects | Run small vs large several times. See the note below. |
| Q6a–c | 4 with "exact diffusion" box, and 6 | Compute $S$ and $R$ by hand. Then simulate in tab 6 (it allows $N_e$ up to 200; use 14 for Illinois). |
| Q7a | 3 (right panel) | H now 0.48, plans $N_e = 14$ and 60, 10 generations. |
| Q7b | 4 or 5 | Re-enter $N_e = 60$. |

## New graphing and argumentation prompts the app makes possible

1. **Test Kimura (tab 6).** Pick $N_e = 50$, $hs$ so that $S = 2$. Predict how many of 5000 new mutations fix. Run it. Then set $S = -2$ and repeat. Is a deleterious mutation with $S = -2$ ever fixed?
2. **Where does the drift come from? (tab 1).** With $N_f = 32$, what $N_m$ would double $N_e$ from its 1990 value? Is that more or fewer males than are already displaying? Argue what management could achieve it.
3. **The harmonic mean is fair (tab 2).** Make two series with the same arithmetic mean, one steady and one with a crash. Which loses more $H$? Graph both on the same axes by hand.
4. **Purging vs drifting (tab 7).** Start harmful recessive-ish alleles ($h = 0.1$) at $p = 0.2$. Why does the large population's fitness *rise* while the small one's falls, even though both start with the same alleles? (Hint: at what $N_e$ is $|S| = 1$ for these alleles?)
5. **Recessive is not invisible (tab 4, h = 0).** The approximation says $R = 1$ for $h = 0$. Tick "exact" and try $N_e = 14$ vs 5000. Argue why the large population eventually "sees" a recessive allele.

## Fact-check notes on recitation7.md (for the instructor)

All numbers check: $N_e = 14.2$ (vs 59.7); arithmetic mean 110.8, harmonic mean 22.6 (24.9 with the 5000 generation); generations 6–10 hold 90% of $\sum 1/2N_{e,t}$; predicted $H_{1990} = 0.480$ from the harmonic mean (0.479 generation by generation, 0.573 arithmetic, 0.552 census); Q5a $S = -200, -16, -0.56$ ($R \approx 0, 1.8\times10^{-6}, 0.75$); Q6a Kansas $R = 800/400$, Illinois $R = 2.5/1.7$; Q7a $H = 0.334$ vs 0.441; Q7b $S = -2.4$, $R = 0.24$. $R = S/(1-e^{-S})$ with $S = 4N_ehs$ is the standard Kimura result for a new mutation in the heterozygote approximation.

- **Fixed in recitation7.md (2026-12-19):**
  - Q4 now has a caution that $S=4N_ehs$ counts only heterozygote selection: accurate near $h=0.5$, rough otherwise, and not neutral at $h=0$.
  - Q6c gives the exact recessive values ($R\approx23$ Kansas, $1.4$ Illinois; tab 4, exact box). Q5d asks whether the allele stays hidden once $ii$ homozygotes appear.
  - Q5c now attributes the 10-generation hatching drop mainly to alleles already present in 1970, with a $4N_e$ fixation-time hint. Tab 7 shows this with no new mutation.
  - Q5a notes that $R$ is approximate at $h=0.25$ (exact 0.60 vs 0.75 for 1980s Illinois).
- **Q2c.** "Drift removes the fraction $1/2N_e$" is a fraction of the H *remaining* that generation, so summing the bars gives the share of total log-loss, not the share of the H lost. The difference is small here (89% of the H actually lost vs 90% of the summed bars). Fine to keep.
- **Notation.** In Q4 the neutral baseline is $1/2N$ (census), as flagged for lecture 19. The app assumes $N = N_e$ in the simulation and says so.
