# Recitation 3 app: which questions pair with which tab

File: `recitation3_app.R` (needs only `shiny`; base R graphics). Students run it in RStudio with `shiny::runApp("recitation3_app.R")`.

Slider defaults are deliberately **not** the recitation values (s_jj = 0.50, h = 0, μ = 5×10⁻⁶, ν = 5×10⁻⁸, N = 1,000,000, 20-year generations; different haplotype counts, recombination fractions and community frequencies). Students enter their own numbers, so the app checks their work instead of handing it to them. The sidebar switches between Part A inputs and a Part B note depending on the tab.

## Suggested flow

1. **Short derivation (pen and paper), Q3d.** Set removal equal to input: with h = 0, selection removes about $s_{jj}q^2$ per generation and mutation adds about $\mu$. Setting them equal gives $\hat q=\sqrt{\mu/s_{jj}}$ and $q^2=\mu$ when $s_{jj}=1$. This is the one derivation worth doing; the rest uses formulas as tools.
2. **Predict, then test** with the tabs below.
3. **Argue with hints** using the prompts at the end.

| Question | Tab | What students do in the app |
|---|---|---|
| Q1 (fitness, h) | sidebar | Enter their s_jj and h. Nothing is computed for them. |
| Q2 (mutation alone) | A1 | Set s_jj = 0. The text says there is no balance and q drifts toward μ/(μ+ν). Hand calculation stays on paper. |
| Q3a–c (balance, carriers, registry) | A1. Balance point | Predict where the green (mutation) and orange (selection) lines cross, then check. Compare carriers and affected births with the registry and survey. |
| Q3e (hidden alleles) | A3. Where are the alleles? | Predict the ratio of copies in carriers to copies in affected people before looking at the bar chart (log scale). |
| Q3f (Δ_s and Δ_μ cancel) | A1 text | Check their hand values of Δ_s q and Δ_μ q at q̂. |
| Q4a (80% survival) | A2. Treatment improves | Set survival to 0.8. Predict the new q̂ and the incidence factor, then check. |
| Q4b–c (perfect therapy) | A2, "perfect therapy" | Read the doubling time off the orange line and compare with q₀/μ. Note the years axis on top. |
| Q5a–e (D, D′, r², sensitivity, PPV) | B1. LD calculator | Use only as a check after the hand calculation. |
| Q5g (20 disease chromosomes) | B1 | Change the A_jB_i count to 1 and 3 (adjust A_jB_j to keep 20) and check their recalculated D′. |
| Q5f (D′ high, r² tiny) | B2. Why is r² so small? | Enter their p_Aj and D′. Move the marker frequency and find where r² peaks. Read the PPV ceiling. |
| Q6a–b (LD decay) | B3. Recombination clock | Sketch the three decay curves first, then check half-lives and (1−ρ)⁴⁰. |
| Q6c (allele age vs recurrent mutation) | B3 | (i) Check the "implied age" for D′ = 0.857. (ii) Tick recurrent mutation and enter their μ/q to compare the two explanations. |
| Q7a–e (stratification) | B4. Mixed ancestry | Predict the sign of D in the mixture, then check. Compare the three PPV bars. For Q7e, argue from "within each community D = 0". |
| Q7f (admixture) | B4, decay plot | Set ρ = 0.002 and compare with the unlinked curve. |

## New graphing and argumentation prompts the app makes possible

1. **Slopes tell the story (A1).** On the log-log plot the selection line has slope 2 when h = 0. Overlay h = 0.01 and 0.05. Why does the slope fall to 1 at low q, and why does even a tiny h pull q̂ down so much? *Hint: who does selection "see" when h > 0?*
2. **Sketch the approach (A2).** Before ticking the box, sketch q over 3,000 generations for survival 0.8 and for perfect therapy on the same axes. Which curve is a straight line and why? *Hint: with s = 0, Δq ≈ μ every generation.*
3. **The ceiling on r² (B2).** With D′ = 1, show that r² can only reach 1 when p_Bj = p_Aj. Argue why a common SNP can never be a good proxy for a rare disease allele in a population screen, even if it is perfectly linked.
4. **Which clock is faster? (B3).** Set turnover μ/q to their Part A value (μ = 10⁻⁶, q = 0.001 gives 0.001). For the 20 kb marker, compare ρ with μ/q. Argue which force erodes D′ more for close markers, and what this means for Q6c.
5. **Stratification that never fades (B4).** The decay plot assumes the communities interbreed. If they stay separate, does the clinic's LD ever decay? *Hint: within each community D = 0 every generation.*

## Fact-check notes on recitation3.md (for the instructor)

All the main numbers check against standard theory (q̂ = √(μ/s) = 0.001, 2pq ≈ 0.002, q² = μ, D′ = 0.857, r² = 0.0017, PPV = 0.003, mixed D = 0.002375, D′ = 0.50).

Flags fixed in recitation3.md on 2026-12-19:
- **Q3a** now names the recessive formula √(μ/s_jj) and gives μ/(h s_jj) for h > 0.
- **Q4b** now gives Δ_μ q = μp − νq and says why it is about μ.
- **Q5g (new)** asks how much D′ moves if one A_j chromosome is reassigned (about ±0.07: 0.93 and 0.79), since D′ rests on only 20 A_j chromosomes.
- **Q6a** now has a "where:" list and notes r² decays about twice as fast as D.
- **Q6b** frames the single origin as a working hypothesis.
- **Q6c** is split into (i) the age needed for recombination alone (about 770 generations, about 19,000 years), (ii) the turnover μ/q = 0.001 and mean copy age q/μ ≈ 1,000 generations under balance, and (iii) choosing between them.
- **Q7e** is split: (e) separate communities, where stratification LD never decays; (f) admixture followed by random mating, where D decays as (1−ρ)ᵗ. Briefing point 4 now names both.
