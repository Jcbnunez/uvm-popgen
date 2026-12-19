# Recitation 1 app: which questions pair with which tab

File: `recitation1_app.R` (needs only `shiny`; base R graphics). Students run it in RStudio with `shiny::runApp("recitation1_app.R")`.

The sidebar genotype counts default to made-up numbers (Year 0: 6/22/32, Year 5: 18/40/42), **not** the recitation data. Students type in the Data table themselves, after doing Questions 1 to 5 by hand, so the app checks their work instead of handing it to them.

## Suggested flow

Pen and paper first for Question 1 (counting alleles), Question 2b (SEs), Question 3a (CIs), Question 4b (z) and Question 5a to c (HW counts, $\chi^2$, $F$). The one derivation worth doing by hand is Question 1a. The Wahlund identity (tab 5) is the second key insight, and the app shows it numerically instead of deriving it.

| Question | Tab | What students do in the app |
|---|---|---|
| Q1b–c | Sidebar | Enter the Data counts. The sidebar shows $\hat p$, $2n$, $\Delta p$ and $\Delta p/t$ to check against their hand work. |
| Q2a (why binomial) | 1. Sampling error | Set the true $p$ and $n$, press "Catch 100 samples" a few times. The histogram of $\hat p$ is the binomial in action; about 95% land inside $p \pm 1.96\,SE$. |
| Q2b.2 (4× the fish) | 1. Sampling error | The orange dot on the SE vs $n$ curve shows that 4× the fish halves SE. Predict first. |
| Q2b.4 (p = 0.5 vs 0.05) | 1. Sampling error | SE vs $p$ peaks at 0.5. Tick "relative error" to see that SE/$p$ explodes for rare alleles (see flag below). |
| Q3a–c | 2. Compare the two years | Tick the shortcut (Q3b, point outside the other CI) and the lecture rule (Q3c, overlap). With the real data they disagree: both points fall outside, but the intervals overlap. |
| Q4b | 2. Compare the two years | z test and P-value. Then press "Run 2,000 'no change' studies": the fraction of null studies with a change at least as big is a P-value students can see, without probability theory. |
| Q4a | 3. How many fish? | Read $2n$ off the lecture-rule curve at their $p_0$ and $\Delta p$, and compare with the dotted lines (what was actually sampled). Tick the shortcut box to see how much using only the baseline $pq$ changes the answer. |
| Q5a–c | 4. Hardy-Weinberg and F | Observed vs expected bars, $\chi^2$, $H_{obs}$, $H_{exp}$, $F$. On the $H$ vs $p$ plot, both years sit below the 2pq curve; move the $F$ slider until the curve passes through each dot. |
| Q5f | 2. Compare the two years | Tick "Inflate the variance by (1 + F)" and set $F$ to their value. The CIs widen and z drops. |
| Q5d–e | 5. Pooling reaches | Give three reaches different $p$. Every reach sits on the 2pq curve, but the pooled sample falls below it. The text checks $H_{exp} - H_{obs} = 2\,\text{Var}(p)$. |
| Q6a | 6. Sampling error vs drift | Lines are true $p$ (drift), circles are estimates (sampling error). Tick "Genotype every fish": circles land on the lines, but the lines still wander. Raise $N$: lines flatten. |
| Q6b | 6. Sampling error vs drift | Add $s_{jj}$ and compare: selection moves every replicate river the same way, drift moves them in random directions. |

## New graphing and argumentation prompts the app makes possible

1. **Sketch, then check (tab 1).** Before opening the tab, sketch SE vs $n$ for $p = 0.5$. Where does adding fish stop buying much precision? Then sketch SE vs $p$. *Hint: SE has $pq$ under a square root.*
2. **Two checks, two answers (tab 2).** With the real data, the shortcut says "changed" and the lecture's overlap rule says "can't tell". Which check pretends Year 5 has no sampling error? Which agrees with the z test and the 'no change' simulation? *Hint: in the shortcut, one of the two estimates is treated as a fixed number.*
3. **A change without evolution (tab 5).** Keep each reach's $p$ fixed and change only how many fish come from each reach in Year 5. How big a $\Delta p$ can you produce? Write one sentence for the agency on why the sampling design matters as much as the sample size. *Hint: the recitation does not say the crew took the same number of fish per reach each year (Year 5 has twice as many fish).*
4. **Is the deficit from the spill? (tabs 4 and 5).** The deficit is present in both years. Use tab 5 to find a set of reach frequencies that reproduces $F \approx$ your Year 0 value. Is that plausible for minnows in reaches a few kilometres apart?
5. **Drift or not? (tab 6).** Set $N$ to a few thousand and $n$ = 50. Over 5 generations, which is bigger, drift or sampling error? What does this say about Question 6b's drift explanation for a river population? *Hint: compare the spread of the lines with the gap between circles and lines.*

## Fact-check notes on recitation1.md (for the instructor)

The numbers all check (p0 = 0.30, p5 = 0.41; CIs 0.210 to 0.390 and 0.342 to 0.478; z = 1.86, P ≈ 0.063; χ² = 5.56 and 4.60; F = 0.333 and 0.215). Fixed in recitation1.md on 2026-12-19:

- **Q3b/Q3c:** Q3b is now labelled a common shortcut, not the lecture rule. Q3c is now the lecture's non-overlap rule.
- **Q4a:** now uses the lecture's two-half-width rule, with each year's own $pq$. With the recitation data this gives 287 chromosomes (144 fish). The old baseline-only formula gave 267 (134).
- **Q4b:** fixed the typo ("is is") and the missing "which". Changed "most formal" to "standard", and noted that a 2×2 $\chi^2$ test gives $z^2$.
- **Q4c:** now notes that all three checks assume independent chromosomes, and points ahead to Q5f.
- **Q2b.4:** now also asks for the relative error $SE/\hat p$, which is larger for rare alleles.
- **Box on F:** heterozygote excess from heterozygote advantage now applies to adults after selection, not to zygotes.
- Analytical question 2 now names all three checks.

Not changed, but worth using: Year 5 sampled twice as many fish, and nothing says each reach contributed the same share both years. If reaches differ in $p$, a change in the mix alone shifts $\hat p$ (prompt 3 above).
