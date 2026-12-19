# Kill-Fish Cold Case!

## Background

For decades, a cold-water minnow has thrived in the clear, gravel-bedded reaches of the Winooski River. Downstream of a quiet bend sits an old, now retired, textile-and-pigment plant, *Winooski Wonky Works*, which held industrial effluent in lined settling ponds.

In Year 0, routine spring monitoring recorded a stable, healthy minnow population across **three riffle-and-pool reaches** below the facility. Shortly after the Year 0 survey, heavy spring snowmelt and an aging retaining berm led to a containment breach. By the Year 5 survey, water chemistry downstream showed elevated trace metals and altered dissolved oxygen. Adult minnows were still present, but visibly thinner in the most heavily impacted reach.

Your agency maintains a statewide biomonitoring archive that includes fin-clip DNA from the Year 0 baseline survey, collected before the breach. In Year 5 your field crew returned to the same three reaches and collected a new sample. In both years, fish from the three reaches were **pooled** into a single sample before genotyping.

Researchers genotyped both samples at a single biallelic candidate locus, $\alpha$. Biochemical assays suggest $\alpha$ encodes a transmembrane transport protein involved in ion balance and the oxidative stress response. This is plausible, but unproven, territory for differential survival when water quality shifts.

The agency has two questions.

1. **Did the population change?** Is the difference between Year 0 and Year 5 larger than sampling error alone would produce?
2. **If it changed, why?** Is the change evidence of evolution, and if so, which mechanisms could explain it?

**Notation.** At locus $\alpha$, allele $\alpha_i$ has frequency $p$ and allele $\alpha_j$ has frequency $q = 1 - p$. Genotype counts are $N_{ii}$, $N_{ij}$, and $N_{jj}$. The number of individuals sampled is $n$, so the number of chromosomes sampled is $2n$. Subscripts 0 and 5 refer to the survey year.

**Assumptions.** This minnow matures in about one year, so treat one year as one generation. Years 0 to 5 therefore span $t = 5$ generations.

---

## Data

| Genotype | Year 0 count | Year 5 count |
|---|---|---|
| $\alpha_i\alpha_i$ ($N_{ii}$) | 8 | 22 |
| $\alpha_i\alpha_j$ ($N_{ij}$) | 14 | 38 |
| $\alpha_j\alpha_j$ ($N_{jj}$) | 28 | 40 |
| **Total individuals ($n$)** | **50** | **100** |

---

# Part A: Estimating Allele Frequencies

## Question 1: From genotypes to alleles

a. Starting from the fact that each $\alpha_i\alpha_i$ individual carries two copies of $\alpha_i$ and each $\alpha_i\alpha_j$ individual carries one, show that the allele frequency estimate from counts is

$$
p = \frac{2N_{ii} + N_{ij}}{2n}
$$

where:

- $p$ = frequency of allele $\alpha_i$
- $N_{ii}$, $N_{ij}$ = counts of $\alpha_i\alpha_i$ and $\alpha_i\alpha_j$ individuals
- $n$ = number of individuals sampled, so $2n$ = number of chromosomes sampled

b. Calculate $p_0$, $q_0$, $p_5$, and $q_5$. Check that $p + q = 1$ in each year.

c. Calculate the observed change, $\Delta p = p_5 - p_0$, and the average change per generation, $\Delta p / t$.

---

# Part B: Is the Change Larger than Sampling Error?

>**Sampling error versus evolution.** Your samples are not the population. Even if the true allele frequency never changed, two samples drawn from the same population would give slightly different estimates. Before asking *why* $p$ changed, you must show that the change is larger than this sampling noise. A change that sampling error can explain is not biologically interesting (yet).

## Question 2: Why the binomial?

a. Each chromosome you sample either carries $\alpha_i$ (with probability $p$) or does not (with probability $q$). Explain why the number of $\alpha_i$ copies in a sample of $2n$ chromosomes follows a binomial distribution. Which assumption about how chromosomes are sampled does this require?

b.  The uncertainty in an allele frequency estimate is measured by its standard error:

$$SE(\hat p)=\sqrt{\frac{pq}{2n}}$$

where:

-   $p$, $q$ = estimated frequencies of $\alpha_i$ and $\alpha_j$
-   $n$ = number of individuals sampled, so $2n$ = number of chromosomes sampled

1.  Calculate $SE(\hat p_0)$ and $SE(\hat p_5)$. Which year's estimate is more precise, and why?
2.  Imagine the Year 0 crew had sampled 200 fish instead of 50, with the same $p_0$. Recalculate $SE(\hat p_0)$. By what factor did quadrupling the sampling effort reduce the error? What does this tell a manager planning a field budget?
3.  Compare your observed $\Delta p$ from Question 1c with the two SEs. Does the change look large or small relative to the sampling noise in each estimate?
4.  Without calculating, would $SE$ be larger for a locus with $p=0.5$ or with $p=0.05$, given the same $n$? Then compare $SE$ with $p$ itself: which locus has the larger *relative* error, $SE/\hat p$? Explain in a sentence what this means for monitoring rare alleles.

## Question 3: Confidence intervals

The 95% confidence interval for an allele frequency is

$$
CI = \hat p \pm \gamma\sqrt{\frac{\hat p\,\hat q}{2n}}
$$

where:

- $\gamma$ = critical value of the normal distribution ($\gamma = 1.96$ for 95%)
- $2n$ = number of chromosomes sampled

a. Calculate the 95% CI for $p_0$ and for $p_5$.

b. A common shortcut asks whether one year's estimate falls outside the other year's CI. Does $p_5$ fall outside the CI of $p_0$? Does $p_0$ fall outside the CI of $p_5$? (This shortcut is *not* the rule of thumb from lecture.)

c. Now apply the rule of thumb from lecture: do the two intervals overlap? Explain why "$p_5$ is outside the CI of $p_0$" and "the two CIs do not overlap" are different questions. Which one ignores the sampling error in Year 5?

## Question 4: Was the study big enough?

a. Using the sample-size rule from lecture (sample just enough that the two 95% CIs stop overlapping), the two half-widths stacked end to end must fit inside the change:

$$
\gamma\sqrt{\frac{p_0 q_0}{2n}} + \gamma\sqrt{\frac{p_5 q_5}{2n}} = \Delta p
$$

Solve for $2n$, where:

- $2n$ = number of chromosomes sampled **each** year (same effort both years)
- $p_0, q_0$ and $p_5, q_5$ = allele frequencies in Year 0 and Year 5 (use your estimates)
- $\gamma$ = 1.96 for 95% intervals
- $\Delta p$ = change you want to detect (use your answer from Question 1c)

How many chromosomes, and how many fish, would you need? Compare this to what was actually sampled in each year.

b. **A formal test.** The CI rules are only quick checks. The standard formal test is a two-sample test of proportions, which compares the two estimates directly (a $2 \times 2$ chi-square test gives the same answer, because $\chi^2 = z^2$):

$$
z = \frac{p_5 - p_0}{\sqrt{\bar p\,\bar q\left(\dfrac{1}{2n_0} + \dfrac{1}{2n_5}\right)}}
$$

where:

- $\bar p$ = pooled frequency of $\alpha_i$ across both samples (total $\alpha_i$ copies divided by total chromosomes), and $\bar q = 1 - \bar p$
- $2n_0$, $2n_5$ = chromosomes sampled in Year 0 and Year 5
- $\vert z \vert > 1.96$ means the difference is significant at the 5% level (two-sided)

Calculate $\bar p$ and $z$. Is the change significant at $\alpha = 0.05$? Approximately what is the P-value?

c. Compare your conclusions from Question 3b, Question 3c, and Question 4b. Do they agree? Which would you report to the agency, and why? (All three treat the $2n$ chromosomes as independent draws. Question 5f revisits that assumption.)

---

# Part C: Are the Samples in Hardy-Weinberg Equilibrium?

## Question 5: Testing the null model

a. Using $p_0$ and $p_5$, calculate the expected genotype **counts** under Hardy-Weinberg ($np^2$, $2npq$, $nq^2$) for each year.

b. Compare observed and expected counts with a chi-square test:

$$
\chi^2 = \sum_{\text{genotypes}} \frac{(O - E)^2}{E}
$$

where:

- $O$ = observed genotype count
- $E$ = expected genotype count under Hardy-Weinberg
- degrees of freedom = 3 genotypes $-$ 1 (counts sum to $n$) $-$ 1 (allele frequency estimated from the data) $= 1$
- the critical value at $\alpha = 0.05$ with 1 df is 3.84

Is either year out of Hardy-Weinberg equilibrium? (Note: one expected count in Year 0 is below 5. What does that imply about trusting the chi-square approximation?)

c. Calculate the observed heterozygosity $H_{obs} = N_{ij}/n$ and expected heterozygosity $H_{exp} = 2pq$ for each year. Then calculate

$$
F = 1 - \frac{H_{obs}}{H_{exp}}
$$

where:

- $F$ = proportional heterozygote deficit ($F > 0$ means fewer heterozygotes than expected; $F < 0$ means more)
- $H_{obs}$ = observed fraction of heterozygotes
- $H_{exp}$ = fraction expected under Hardy-Weinberg


>**The heterozygote deficit, $F$.** Hardy-Weinberg predicts how many heterozygotes a randomly mating population should have. $F$ measures how far the observed count falls short of that prediction:
>
>$$F = 1-\frac{H_{obs}}{H_{exp}}$$
>
>where:
>
>- $H_{obs} = N_{ij}/n$ = observed proportion of heterozygotes
>- $H_{exp} = 2pq$ = proportion expected under Hardy-Weinberg
>
>**Reading $F$:**
>
>- $F=0$: heterozygotes are at Hardy-Weinberg expectation.
>- $F>0$: too few heterozygotes.
>- $F<0$: too many heterozygotes, as with negative assortative mating, or among adults after selection that favors heterozygotes (heterozygote advantage acts after zygotes form, so it shows up in adults, not newborns).
>
>**Why might $F>0$?** Different processes leave the same signature:
>
>- *Inbreeding:* relatives mate, so offspring often inherit two copies of the same allele.
>- *Population structure (Wahlund effect):* pooling subpopulations that differ in $p$ creates an apparent deficit, even if each one is in Hardy-Weinberg equilibrium.
>- *Assortative mating:* like genotypes mate with like.
>- *Technical artifacts:* null alleles or allele dropout make heterozygotes look like homozygotes.
>
>**Key point.** $F$ tells you *that* genotypes are out of Hardy-Weinberg proportions, not *why*. The study design has to rule out explanations. Before blaming selection or inbreeding, ask how the sample was collected.
>
>**How biologists use $F$.**
>
>- *Conservation:* in small captive or fragmented populations, rising $F$ flags inbreeding, which exposes recessive deleterious alleles (inbreeding depression). Managers use it to choose breeding pairs and decide when to translocate individuals.
>- *Detecting hidden structure:* a deficit in a pooled sample is often the first hint that "one population" is really several. This is the bridge to $F_{ST}$ later in the course.
>- *Mating systems:* plant biologists use $F$ to estimate selfing rates. At equilibrium, $F = \frac{S}{2-S}$, where $S$ = selfing rate.
>- *Data quality:* labs check $F$ locus by locus. A single locus with a large deficit while others look normal usually points to a genotyping problem, not biology.



d. The heterozygote deficit is present **before** the spill as well as after. What does that tell you about whether the deficit was caused by the spill?

e. Recall that fish from three reaches were pooled. Suppose the reaches differ in allele frequency. Explain why pooling them produces fewer heterozygotes than $2pq$ predicts, even if every reach is in Hardy-Weinberg on its own. (This is called the **Wahlund effect**.) Name two other explanations for a heterozygote deficit.

f. Question 2a assumed that the two chromosomes inside one fish are independent draws. When $F > 0$ they are not. The variance of $\hat p$ then becomes $\text{Var}(\hat p) = pq(1+F)/2n$. Without recalculating, does this make the change in Question 4b *more* or *less* convincing?

---

# Part D: What Could Cause the Change?

## Question 6: Sampling error is not the same as drift

a. Sampling error and genetic drift are both "random", but they are different processes. In one sentence each, define them. Which one would disappear if you genotyped every fish in the river?

b. If the change is real (not sampling error), list the evolutionary forces from lecture that could change $p$ in five generations. For each, state one observation that would support it and one that would argue against it. Consider at least: natural selection, genetic drift, and migration (for example, fish moving in from upstream reaches that were not exposed).

c. A change in $p$ at a single locus could reflect selection on that locus, or a population-wide process (drift, bottleneck, migration) that changes every locus. Explain how genotyping many unlinked, presumably neutral loci in the same fish would help tell these apart.

---

## Analytical Questions (about 500 words)

*Write a briefing of about 500 words for the state environmental agency. Address each of the following, citing your numbers from Parts A to D.*

1. **What happened?** Summarize the allele frequency estimates, their uncertainty, and the change between Year 0 and Year 5.
2. **Could sampling error alone explain the result?** Explain why we model allele sampling as binomial, what your confidence intervals and formal test show, and why the CI shortcut, the lecture's overlap rule, and the formal test can disagree.
3. **Does the evidence support evolution?** Be precise about what "evolution" means here (a change in allele frequency in the population, not in the sample), and state your level of confidence.
4. **What evolutionary mechanisms could explain the change?** Discuss at least two, and explain why a heterozygote deficit present in *both* years points to population structure or sampling design rather than to the spill.
5. **What additional data would strengthen your conclusion?** Give at least three specific recommendations and say what each would resolve. Examples: genotyping each reach separately; larger samples (use your answer to Question 4a); many neutral loci; water-chemistry measurements per reach; survival or condition data by genotype; additional sampling years.
