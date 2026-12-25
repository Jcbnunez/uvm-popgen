# Solved Problems for Exam 2: Lectures 09 to 16

**BIOL 4260 Population Genetics**

These are 22 worked problems on linked selection, gene flow, migration-selection balance, and balancing selection. More than half cover lectures 14 to 16, because those lectures have no recitation. Every solution shows which formula to use, why, each step of the arithmetic, and what the answer means biologically.

**How to use this set.** Read the problem, cover the solution, and try it on paper first. Then compare your steps, not just your final number. All scenarios and numbers are illustrative.

**Contents**

- [Which tool do I need?](#which-tool-do-i-need)
- [Lecture 09: Linked selection](#lecture-09-linked-selection) (Problems 1 and 2)
- [Lecture 10: Gene flow and differentiation](#lecture-10-gene-flow-and-differentiation) (Problems 3 and 4)
- [Lecture 11: Migration-selection balance](#lecture-11-migration-selection-balance) (Problem 5)
- [Lecture 12: True overdominance](#lecture-12-true-overdominance) (Problem 6)
- [Lecture 13: Time to equilibrium](#lecture-13-time-to-equilibrium) (Problem 7)
- [Lecture 14: Balancing selection in space](#lecture-14-balancing-selection-in-space) (Problems 8 to 11)
- [Lecture 15: Balancing selection in time](#lecture-15-balancing-selection-in-time) (Problems 12 to 16)
- [Lectures 14 and 15: Space versus time](#lectures-14-and-15-space-versus-time) (Problem 17)
- [Lecture 16: Footprints of balancing selection](#lecture-16-footprints-of-balancing-selection) (Problems 18 to 21)
- [Putting it all together](#putting-it-all-together) (Problem 22)
- [Last check before the exam](#last-check-before-the-exam)

---

## Which tool do I need?

| The question asks for... | Use | Lecture |
|---|---|---|
| Change at a neutral locus linked to a selected one | $\Delta p_\beta = \dfrac{D}{p_\alpha q_\alpha}\,\Delta p_\alpha$ | 09 |
| Island frequency after $t$ generations of migration | $p_{I,t} - p_C = (1-m)^t\,(p_{I,0} - p_C)$ | 10 |
| How different populations are | $F_{ST} = \dfrac{H_T - H_S}{H_T}$ | 10 |
| Migration in, selection out | $\hat q = \sqrt{m/s}$ if $h = 0$, or $\hat q = 2m/s$ if $h = 1/2$ | 11 |
| Equilibrium when the heterozygote is fittest | $\hat p = \dfrac{s_{jj}}{s_{ii} + s_{jj}}$ | 12, 14, 16 |
| Fitness lost to segregation | $L = \dfrac{s_{ii}s_{jj}}{s_{ii} + s_{jj}}$ | 12 |
| Time to get close to equilibrium | $t \approx \dfrac{\ln(d_0/d_t)}{-\ln\lambda}$ | 13 |
| Several habitats, hard selection | Arithmetic mean of each genotype's fitness | 14 |
| Several habitats, soft selection (Levene) | $\sum_k \phi_k \dfrac{w_{ij\mid k}}{w_{jj\mid k}} \gt 1$ for rare $i$; swap $i$ and $j$ for rare $j$ | 14 |
| Environments that change through time | Geometric mean: $G_i \gt 1$ and $G_j \gt 1$ | 15 |
| Diversity near an old balanced site | $\pi/\pi_0 \approx 1 + \dfrac{1}{4N_e\rho}$ | 16 |

> **Three notation reminders.** (1) Lectures 12 and 13 write the equilibrium as $p_{eq}$, and lectures 14 and 16 write it as $\hat p$. They mean the same thing, and this set uses $\hat p$. (2) In lecture 11, $h$ is the dominance of the harmful allele $j$. In lecture 15, $h$ is the dominance of allele $i$. (3) $D$ is linkage disequilibrium in lecture 09 and Tajima's $D$ in lecture 16.

---

# Lecture 09: Linked selection

## Problem 1. The marker that went down

Mosquitoes are controlled with insecticide-treated bed nets. At locus $\alpha$, allele $\alpha_i$ gives resistance. It is dominant for fitness ($h = 0$), and $jj$ mosquitoes have $s_{jj} = 0.30$. Locus $\beta$ is a neutral SNP nearby. A sample of chromosomes gives:

| Haplotype | Frequency |
|---|---|
| $\alpha_i\beta_i$ | $y_1 = 0.05$ |
| $\alpha_i\beta_j$ | $y_2 = 0.15$ |
| $\alpha_j\beta_i$ | $y_3 = 0.55$ |
| $\alpha_j\beta_j$ | $y_4 = 0.25$ |

**a.** Calculate $p_\alpha$, $p_\beta$, and $D$.

**b.** Calculate $\Delta p_\alpha$ and $\Delta p_\beta$ for one generation of selection.

**c.** A student sees $\beta_i$ falling year after year and concludes that $\beta_i$ is harmful. Respond.

**d.** A computer iterates the full two-locus model until resistance is nearly fixed. Allele $\beta_i$ ends at 0.25, 0.30, or 0.40, depending on whether $\rho$ is 0, 0.01, or 0.05. Match each final frequency to its $\rho$, and explain where the value 0.25 comes from.

### Solution

**Part a. Add haplotypes, then compare with independence.**

*Why this step:* an allele's frequency is the sum of the haplotypes that carry it. $D$ is observed minus expected.

$$
p_\alpha = y_1 + y_2 = 0.20, \qquad p_\beta = y_1 + y_3 = 0.60
$$

where:
- $p_\alpha$ is the frequency of the resistance allele, so $q_\alpha = 0.80$.
- $p_\beta$ is the frequency of $\beta_i$.

$$
D = y_1 - p_\alpha p_\beta = 0.05 - (0.20)(0.60) = -0.07
$$

where:
- $p_\alpha p_\beta = 0.12$ is the frequency of $\alpha_i\beta_i$ expected if the loci were independent.

*Check:* $y_1y_4 - y_2y_3 = 0.0125 - 0.0825 = -0.07$. The negative sign says that resistance tends to travel with $\beta_j$, not with $\beta_i$.

**Part b. Move the selected locus first, then pass the change along.**

With $h = 0$, the bracket $\left[p_\alpha h + q_\alpha(1-h)\right]$ is just $q_\alpha = 0.80$:

$$
\Delta p_\alpha = \frac{p_\alpha q_\alpha\,s_{jj}\,q_\alpha}{1 - q_\alpha^2 s_{jj}} = \frac{(0.16)(0.30)(0.80)}{1 - (0.64)(0.30)} = \frac{0.0384}{0.808} = 0.048
$$

where:
- $p_\alpha q_\alpha = 0.16$ is the variation at the selected locus.
- the denominator is $\bar w$.

$$
\Delta p_\beta = \frac{D}{p_\alpha q_\alpha}\,\Delta p_\alpha = \frac{-0.07}{0.16}(0.0475) = -0.4375 \times 0.0475 = -0.021
$$

where:
- $-0.4375$ is how much more common $\beta_i$ is on $\alpha_i$ chromosomes than on $\alpha_j$ chromosomes: $0.05/0.20 - 0.55/0.80 = 0.25 - 0.6875$.
- $0.0475$ is $\Delta p_\alpha$ before rounding.

**Part c.** The student is reading selection from a change in frequency. $\beta_i$ has no effect on fitness. It falls because it sits mostly on susceptible chromosomes, and those are being replaced. A good test is to look at mosquitoes with the *same* genotype at $\alpha$: if $\beta_i$ is neutral, survival will not depend on the genotype at $\beta$. If $D$ were zero, $\Delta p_\beta$ would be zero too.

**Part d.** $\rho = 0$ gives 0.25, $\rho = 0.01$ gives 0.30, and $\rho = 0.05$ gives 0.40.

With no recombination, the final population descends only from the $\alpha_i$ chromosomes we started with. Among those, $\beta_i$ had a frequency of $y_1/p_\alpha = 0.05/0.20 = 0.25$, so that is where it ends. With more recombination, more copies of $\beta_i$ move onto resistant chromosomes before the sweep ends, so $\beta_i$ falls less from its starting value of 0.60.

**What it means.** Hitchhiking can push a neutral allele up *or* down. The sign of $D$ gives the direction, and recombination limits the distance.

> **Common mistake.** Dropping the sign of $D$. If you get a positive $\Delta p_\beta$ here, check which haplotypes are too common.

---

## Problem 2. Right or wrong?

Decide whether each statement is right or wrong, and defend your answer in two or three sentences.

**a.** "Recombination breaks up haplotypes, so it changes allele frequencies."

**b.** "This neutral SNP is in strong LD with an insecticide-resistance gene, so its frequency must be changing."

**c.** "Diversity is low in this region of low recombination, so there was a selective sweep here."

**d.** "A neutral allele hitchhiked from 40% to 80%. Now that the sweep is over, it will drift back to 40%, because it was never beneficial."

### Solution

**Part a. Wrong.** Recombination reshuffles alleles into new *combinations*. Each allele that enters meiosis still leaves it. So $y_1$ to $y_4$ change, while $p_\alpha$ and $p_\beta$ do not.

**Part b. Wrong.** LD only *transmits* a push. The push itself is selection at the linked gene. If nobody is spraying, $\Delta p_\alpha = 0$, and then $\Delta p_\beta = \left[D/(p_\alpha q_\alpha)\right] \times 0 = 0$.

**Part c. Not established.** Background selection also lowers diversity where recombination is low, because removing harmful mutations also removes the neutral variants linked to them. Long haplotypes, or a valley centered on one gene, would point toward a recent sweep.

**Part d. Wrong.** No force pulls a neutral allele back to its old frequency. After the sweep it stays near 80% and then wanders at random. It is as likely to drift up as down.

**What it means.** Hitchhiking needs both ingredients at once: selection on one locus, and LD to pass the change to the other.

---

# Lecture 10: Gene flow and differentiation

## Problem 3. Larvae from the big reef

A coral on a small reef has a heat-tolerance marker, allele $i$, at $p_I = 0.90$. A very large reef upstream has $p_C = 0.30$. Each generation, 4% of the small reef's breeding corals grew from larvae that drifted in from the large reef. Treat the marker as neutral.

**a.** Find $p_I$ in the next generation, and $\Delta p_I$.

**b.** Find $p_I$ after 25 generations.

**c.** How many generations until the small reef is within 0.05 of the large reef?

**d.** Suppose instead that the reefs were equal in size and exchanged 4% of their breeders in *both* directions. Where would each one be after 25 generations?

### Solution

**Part a. One generation.**

$$
\Delta p_I = m\,(p_C - p_I) = 0.04\,(0.30 - 0.90) = -0.024
$$

where:
- $m$ is the fraction of breeders that are new migrants.
- $p_C - p_I$ is the difference between migrants and residents.

So $p_I$ falls from 0.900 to 0.876.

**Part b. Follow the difference, not the frequency.**

*Why this step:* $p_I$ does not change by a constant amount or a constant factor, but the *difference* from the source shrinks by the same factor, $1 - m$, every generation.

$$
p_{I,25} = p_C + (1-m)^{25}(p_{I,0} - p_C) = 0.30 + (0.96)^{25}(0.60) = 0.30 + (0.360)(0.60) = 0.516
$$

where:
- $(0.96)^{25} = 0.360$ is the fraction of the original difference that remains.
- $0.60$ is the original difference.

**Part c. Solve for time.** The difference must shrink from 0.60 to 0.05:

$$
t = \frac{\ln(0.05/0.60)}{\ln(0.96)} = \frac{-2.485}{-0.0408} \approx 61 \text{ generations}
$$

where:
- $0.05/0.60$ is the fraction of the difference we allow to remain.

**Part d. Two-way migration.** Now both reefs move, and they meet at the average, $(0.90 + 0.30)/2 = 0.60$. The difference between them shrinks by $1 - 2m = 0.92$ each generation:

$$
0.60 \times (0.92)^{25} = 0.60 \times 0.124 = 0.075
$$

where:
- $0.075$ is the difference left between the reefs after 25 generations.

Each reef is half of that away from 0.60: the small reef is at $0.60 + 0.037 = 0.637$, and the other is at $0.60 - 0.037 = 0.563$.

**What it means.** With one-way migration, the source sets the endpoint. With two-way migration, the endpoint is a compromise. In both cases $m$ sets only the *speed*.

> **Common mistake.** Multiplying the frequency itself by $(1-m)^{25}$, which gives $0.90 \times 0.36 = 0.32$. Migration erodes the difference, not the allele.

---

## Problem 4. Two loci, one highway

Three equal-sized salamander populations are separated by a highway system. You genotype two loci.

| Locus | Pop. 1 | Pop. 2 | Pop. 3 |
|---|---|---|---|
| A ($p$) | 0.90 | 0.50 | 0.40 |
| B ($p$) | 0.15 | 0.10 | 0.05 |

**a.** Calculate $F_{ST}$ for each locus.

**b.** The average $F_{ST}$ across thousands of loci is 0.02. What does that suggest about locus A, and about the highway?

**c.** A student forgets the population labels, pools everyone, and finds that 39% of individuals are heterozygous at locus A. The student expected 48%. Explain the gap.

### Solution

**Part a. Average within, then pool.**

*Why this step:* $H_S$ asks how often two copies differ if both come from the same population. $H_T$ asks the same question for copies drawn from anywhere.

| | Locus A | Locus B |
|---|---|---|
| $2p_kq_k$ in each population | 0.180, 0.500, 0.480 | 0.255, 0.180, 0.095 |
| $H_S$ (their mean) | 0.387 | 0.177 |
| $\bar p$ | 0.60 | 0.10 |
| $H_T = 2\bar p\bar q$ | 0.480 | 0.180 |

$$
F_{ST} = \frac{H_T - H_S}{H_T}: \qquad \text{A: } \frac{0.480 - 0.387}{0.480} = 0.19, \qquad \text{B: } \frac{0.180 - 0.1767}{0.180} = 0.019
$$

where:
- $H_T - H_S$ is the variation that comes from differences among populations.
- $0.1767$ is $H_S$ for locus B before rounding.

By Wright's guidelines, A shows great differentiation and B shows little.

**Part b.** Locus B is typical of the genome. Locus A is about ten times more differentiated. Gene flow and drift affect all loci, so a single strong outlier suggests **local selection** at or near A. The genome-wide value of 0.02 suggests that the highway has *not* yet strongly isolated the populations. It does not prove that salamanders still cross. If the highway is new, there may have been too little time for differences to build up.

**Part c.** This is the **Wahlund effect**. The 48% is $H_T$, which would be right only if everyone mated at random as one population. Salamanders mate within their own population, so the true heterozygosity is the average within populations, $H_S = 0.39$.

**What it means.** $F_{ST}$ can be read as the heterozygote deficit caused by population structure: here 19% of the heterozygotes you would expect are missing.

> **Common mistake.** Averaging the three values of $2pq$ and calling the result $H_T$. That average is $H_S$. For $H_T$, average the *frequencies* first, then calculate $2\bar p\bar q$.

---

# Lecture 11: Migration-selection balance

## Problem 5. Pale lizards on white sand

Pale lizards (allele $i$) are camouflaged on an isolated field of white dunes. The surrounding desert is fixed for the dark allele $j$. On the dunes, $jj$ lizards have $s = 0.25$. Each generation, 3% of the breeding lizards on the dunes come from the desert. Use the weak-selection equations from lecture 11.

**a.** Find $\hat q$ on the dunes if $j$ is recessive, additive, or dominant.

**b.** A proposed wildlife corridor would raise $m$ to 0.08. Predict the outcome for each kind of dominance.

**c.** For the recessive case, what fitness cost does migration impose on the population, before and after the corridor?

**d.** A neutral locus also differs between the dunes and the desert. What happens to it over the long run?

### Solution

**Part a. Pick the formula from the dominance.**

*Why this step:* migration adds $j$ at the same rate in every case. Dominance decides how well selection can see $j$ and remove it.

| Dominance of $j$ | Formula | $\hat q$ with $m = 0.03$ |
|---|---|---|
| Recessive ($h = 0$) | $\sqrt{m/s} = \sqrt{0.12}$ | 0.35 |
| Additive ($h = 1/2$) | $2m/s = 2(0.12)$ | 0.24 |
| Dominant ($h = 1$) | $\dfrac{1 - \sqrt{1 - 4m/s}}{2} = \dfrac{1 - \sqrt{0.52}}{2}$ | 0.14 |

where:
- $m/s = 0.03/0.25 = 0.12$ in every row.

**Part b. Check the swamping threshold before calculating.**

| Dominance of $j$ | Threshold $m_{\text{crit}}$ | Is $0.08$ below it? | Outcome |
|---|---|---|---|
| Recessive | $s = 0.25$ | Yes | $\hat q = \sqrt{0.32} = 0.57$ |
| Additive | $s/2 = 0.125$ | Yes | $\hat q = 2(0.32) = 0.64$ |
| Dominant | $s/4 = 0.0625$ | **No** | Swamped: the pale allele is lost |

**Part c. Migration load.** For a recessive immigrant allele at equilibrium,

$$
L = s\,\hat q^2 = m
$$

where:
- $L$ is the drop in mean fitness caused by immigrant alleles.

The cost is 3% before the corridor and 8% after. It would be the same if selection were stronger, because stronger selection makes $j$ rarer by exactly enough to compensate.

**Part d.** With no selection to oppose migration, a neutral locus ends up at the desert frequency. Only loci under local selection, and for a while the loci linked to them, stay different. That contrast creates genomic islands of high $F_{ST}$.

**What it means.** Dominance has two opposite effects. A dominant harmful allele is kept rarest when migration is low, because selection sees every copy. It is also the first to swamp the population. Once $j$ is common, the last pale alleles sit in heterozygotes that look dark, so they get no benefit.

> **Common mistake.** Using "$s \gt m$, so local adaptation is safe" for every allele. Here $s = 0.25$ is three times larger than $m = 0.08$, and a dominant $j$ still takes over.

---

# Lecture 12: True overdominance

## Problem 6. Horns or long life?

In a sheep population, allele $i$ makes large horns, which win fights, but large-horned males die younger. Allele $j$ makes small horns. This example is inspired by a real gene in Soay sheep, but the numbers are invented.

| Genotype | Survival ($\mathcal{L}$) | Lambs per survivor ($\mathcal{M}$) |
|---|---|---|
| $ii$ | 0.60 | 3.0 |
| $ij$ | 0.75 | 3.2 |
| $jj$ | 0.80 | 1.5 |

**a.** Find the relative fitnesses, $s_{ii}$, and $s_{jj}$. What kind of selection is this?

**b.** Predict $\hat p$.

**c.** Find $\Delta p$ when $p = 0.20$. Does it point toward $\hat p$?

**d.** Calculate the segregation load.

**e.** A manager says: "Let's breed only $ij$ sheep, so that every lamb is $ij$." What fitness would the lambs have on average, and why does the plan fail?

### Solution

**Part a. Multiply, then divide by the heterozygote.**

| Genotype | $W = \mathcal{L}\mathcal{M}$ | $w = W/2.4$ | Cost |
|---|---|---|---|
| $ii$ | $0.60 \times 3.0 = 1.8$ | 0.75 | $s_{ii} = 0.25$ |
| $ij$ | $0.75 \times 3.2 = 2.4$ | 1 | |
| $jj$ | $0.80 \times 1.5 = 1.2$ | 0.50 | $s_{jj} = 0.50$ |

The heterozygote is fittest in this one environment, so this is **true overdominance**. Notice that $ij$ does not have the best survival. It wins on the *product* of survival and reproduction.

**Part b.**

$$
\hat p = \frac{s_{jj}}{s_{ii} + s_{jj}} = \frac{0.50}{0.75} = 0.667
$$

where:
- $\hat p$ is the equilibrium frequency of $i$. The numerator is the cost of the *other* homozygote.

**Part c.** With $p = 0.20$ and $q = 0.80$:

$$
\Delta p = \frac{pq\,(q\,s_{jj} - p\,s_{ii})}{1 - p^2 s_{ii} - q^2 s_{jj}} = \frac{0.16\,(0.40 - 0.05)}{1 - 0.01 - 0.32} = \frac{0.056}{0.67} = 0.084
$$

where:
- $q\,s_{jj} = 0.40$ is the push toward $i$.
- $p\,s_{ii} = 0.05$ is the push away from $i$.

It is positive, so $p$ rises toward 0.667.

**Part d.**

$$
L = \frac{s_{ii}\,s_{jj}}{s_{ii} + s_{jj}} = \frac{0.125}{0.75} = 0.167
$$

where:
- $L$ is the fitness lost at equilibrium because homozygotes keep being born. Mean fitness is $1 - 0.167 = 0.833$.

**Part e.** Two $ij$ parents have lambs in the ratio $1/4$ $ii$, $1/2$ $ij$, $1/4$ $jj$:

$$
\bar w = \tfrac{1}{4}(0.75) + \tfrac{1}{2}(1) + \tfrac{1}{4}(0.50) = 0.8125
$$

where:
- each weight is a Mendelian proportion.

Half of the lambs are homozygotes, so the plan fails. Mean fitness is even a little *lower* than at the natural equilibrium (0.833), because this plan makes too many of the costly $jj$ lambs.

**What it means.** The best genotype cannot breed true. The load is the price of keeping both alleles.

> **Common mistake.** Flipping the equilibrium. The allele with the *less* costly homozygote is the more common one. Here $jj$ suffers more, so $i$ must end up above 0.5.

---

# Lecture 13: Time to equilibrium

## Problem 7. Same destination, different speed

Two isolated populations have true overdominance at the same gene. Both start at $p_0 = 0.40$.

| Population | $s_{ii}$ | $s_{jj}$ |
|---|---|---|
| Harsh valley | 0.30 | 0.45 |
| Mild valley | 0.04 | 0.06 |

**a.** Find $\hat p$ in each valley.

**b.** Find the decay factor $\lambda$ in each valley, and say what it means.

**c.** Estimate the time to get within 0.01 of $\hat p$.

**d.** After 12 generations you sample both valleys. The mild valley is far from $\hat p$. Does that show that the overdominance model is wrong there?

### Solution

**Part a.** $\hat p = 0.45/0.75 = 0.60$ and $\hat p = 0.06/0.10 = 0.60$. They are the same, because only the *ratio* of the two costs matters.

**Part b.**

$$
\lambda = 1 - \frac{s_{ii}\,s_{jj}}{s_{ii} + s_{jj} - s_{ii}\,s_{jj}}
$$

where:
- $\lambda$ is the fraction of the distance to equilibrium that *remains* after one generation, when the population is near equilibrium.

$$
\text{Harsh: } 1 - \frac{0.135}{0.75 - 0.135} = 0.780, \qquad \text{Mild: } 1 - \frac{0.0024}{0.10 - 0.0024} = 0.975
$$

where:
- $0.135$ and $0.0024$ are the products $s_{ii}s_{jj}$.

The harsh valley closes about 22% of the gap per generation. The mild valley closes about 2.5%.

**Part c.** The distance must shrink from $d_0 = 0.20$ to $d_t = 0.01$, a factor of 20:

$$
t \approx \frac{\ln(d_0/d_t)}{-\ln\lambda}: \qquad \text{Harsh: } \frac{2.996}{0.248} \approx 12, \qquad \text{Mild: } \frac{2.996}{0.0249} \approx 120
$$

where:
- $\ln 20 = 2.996$ is the shrinkage needed.
- the denominators are the shrinkage per generation, using $\lambda$ before rounding.

Iterating the exact recursion gives 12 and 118 generations, so the approximation works very well here. We started fairly close to $\hat p$.

**Part d.** No. The model *predicts* that the mild valley needs about 120 generations. After 12, only about a quarter of the gap should have closed ($0.975^{12} \approx 0.74$ remains). A population can be far from equilibrium simply because it has not had enough time.

**What it means.** The *ratio* of the costs sets where the population goes. The *size* of the costs sets how fast it gets there.

> **Common mistake.** Reading $\lambda = 0.975$ as "97.5% of the way there." It is the fraction of the gap that is *left* after one generation, so a large $\lambda$ means a slow approach.

---

# Lecture 14: Balancing selection in space

## Problem 8. A wildflower on two soils

A wildflower grows on a mosaic of serpentine soil (toxic, low in calcium) and normal soil. Pollen and seeds travel far, so the whole landscape is one mating pool, and seeds land at random. One quarter of the landscape is serpentine. Every surviving plant contributes equally to the next generation, so patches where more plants survive contribute more.

| Soil | Fraction of landscape | $ii$ | $ij$ | $jj$ |
|---|---|---|---|---|
| Serpentine ($S$) | $\phi_S = 0.25$ | 1.00 | 0.90 | 0.40 |
| Normal ($N$) | $\phi_N = 0.75$ | 0.60 | 0.95 | 1.00 |

**a.** Is this true overdominance?

**b.** Is this hard or soft selection? Which kind of average does that call for?

**c.** Calculate the averaged fitness of each genotype, then $s_{ii}$, $s_{jj}$, and $\hat p$.

**d.** Suppose the landscape becomes half serpentine. Find the new $\hat p$.

### Solution

**Part a.** No. Look along each row: $ii$ is best on serpentine and $jj$ is best on normal soil. The heterozygote is never the best. It can only win *on average*, which would be **marginal** overdominance.

**Part b.** This is **hard selection**: a patch contributes in proportion to how many plants survive there. An allele's success is then its total number of survivors over the whole landscape, so we use the **arithmetic mean** of fitness, weighted by $\phi_k$.

**Part c. Average, rescale, then use the lecture 12 equilibrium.**

$$
\bar w_{ii} = \phi_S\,w_{ii\mid S} + \phi_N\,w_{ii\mid N}
$$

where:
- $\bar w_{ii}$ is the fitness of $ii$ averaged over the landscape.
- $w_{ii\mid S}$ and $w_{ii\mid N}$ are its fitnesses on serpentine and normal soil.
- $\phi_S$ and $\phi_N$ are the chances that a seed lands on each soil.

| Genotype | Averaged fitness | Divide by $\bar w_{ij} = 0.9375$ | Cost |
|---|---|---|---|
| $ii$ | $0.25(1.00) + 0.75(0.60) = 0.700$ | 0.747 | $s_{ii} = 0.253$ |
| $ij$ | $0.25(0.90) + 0.75(0.95) = 0.9375$ | 1 | |
| $jj$ | $0.25(0.40) + 0.75(1.00) = 0.850$ | 0.907 | $s_{jj} = 0.093$ |

*Why divide by the heterozygote:* the equilibrium formula assumes that the heterozygote has fitness 1.

$$
\hat p = \frac{s_{jj}}{s_{ii} + s_{jj}} = \frac{0.093}{0.253 + 0.093} = 0.27
$$

where:
- $\hat p$ is the equilibrium frequency of $i$, the serpentine specialist.

**Part d.** With $\phi_S = \phi_N = 0.5$, the averages are 0.800, 0.925, and 0.700. So $s_{ii} = 1 - 0.800/0.925 = 0.135$ and $s_{jj} = 1 - 0.700/0.925 = 0.243$:

$$
\hat p = \frac{0.243}{0.135 + 0.243} = 0.64
$$

where:
- $\hat p$ is the new equilibrium frequency of $i$.

**What it means.** No plant's fitness on either soil changed. Only the *map* changed, and $\hat p$ rose from 0.27 to 0.64. Equal areas do not give $\hat p = 0.5$ here, because the two soils do not select with equal strength.

> **Common mistake.** Skipping the averages and calculating an equilibrium inside one habitat. Within a single habitat there is no internal equilibrium: one homozygote is best, and its allele would fix.

---

## Problem 9. How much habitat can you lose?

The wildflower of Problem 8 is threatened by mining, which destroys serpentine soil. The figure shows $\hat p$ against the fraction of serpentine, $\phi_S$, under two models. One assumes hard selection. The other is Levene's soft selection, where each soil type supplies a fixed share of the breeding plants.

![Equilibrium frequency against the fraction of serpentine under two models](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam2_solved_problems_figures/solved_habitat_mix.png)

**a.** Which curve is soft selection? Justify your answer from the graph.

**b.** Read off the range of $\phi_S$ that keeps both alleles under each model.

**c.** Check the lower limit of each range by calculation.

**d.** Mining leaves only 6% of the landscape as serpentine. What happens to allele $i$ under each model?

### Solution

**Part a.** **B is soft selection.** Its curve stays strictly between 0 and 1 over a wider range of $\phi_S$. Under soft selection a rare habitat still supplies its fixed share of breeders, so the allele that excels there keeps a refuge.

**Part b.** A polymorphism exists where the curve is above 0 and below 1.

| Model | Lower limit | Upper limit |
|---|---|---|
| A, hard selection | about 0.09 | about 0.78 |
| B, soft selection | about 0.04 | about 0.85 |

**Part c. Ask when a rare $i$ can just barely increase.**

*Why this step:* the lower limit is where allele $i$ is about to be lost. A rare $i$ sits in heterozygotes, and almost everyone else is $jj$. So we compare $ij$ with $jj$.

*Hard selection:* compare the averages. Allele $i$ is kept when $\bar w_{ij} \gt \bar w_{jj}$:

$$
0.90\phi_S + 0.95(1 - \phi_S) \gt 0.40\phi_S + 1.00(1 - \phi_S) \quad\Longrightarrow\quad 0.55\phi_S \gt 0.05 \quad\Longrightarrow\quad \phi_S \gt 0.091
$$

where:
- the left side is $\bar w_{ij}$ and the right side is $\bar w_{jj}$.

*Soft selection:* take the ratio within each habitat first, and average after:

$$
\phi_S\,\frac{0.90}{0.40} + (1 - \phi_S)\,\frac{0.95}{1.00} \gt 1 \quad\Longrightarrow\quad 1.30\phi_S \gt 0.05 \quad\Longrightarrow\quad \phi_S \gt 0.038
$$

where:
- $0.90/0.40 = 2.25$ is how well a rare $i$ does on serpentine compared with the common $jj$ plants.
- $0.95/1.00$ is the same comparison on normal soil.

**Part d.** At $\phi_S = 0.06$:

- **Hard selection:** 0.06 is below 0.091. Allele $i$ is lost, even though some serpentine remains.
- **Soft selection:** 0.06 is above 0.038. Allele $i$ persists at a low frequency, about 0.06 on curve B.

**What it means.** The same map and the same fitnesses can give extinction or persistence of an allele. The answer depends on how the habitat fills with breeders. To predict it, an ecologist must learn whether plant density in each patch is limited by *space* (soft) or by *survival* (hard).

> **Common mistake.** Thinking that an allele is safe as long as some of its habitat remains. Under hard selection there is a threshold, and below it the allele is lost.

---

## Problem 10. Is the heterozygote advantage necessary?

Mosquito larvae develop in two kinds of water: shaded tree holes and sun-heated tires. Half of the eggs are laid in each. Adults from everywhere mate in shared swarms. Fitness is **additive** in both habitats.

| Habitat | $ii$ | $ij$ | $jj$ |
|---|---|---|---|
| Tires (hot) | 1.00 | 0.70 | 0.40 |
| Tree holes (cool) | 0.50 | 0.75 | 1.00 |

**a.** First assume that every surviving larva becomes a breeding adult. Which allele wins?

**b.** Now assume that food is limited, so that each habitat always yields the same fixed number of adults, whatever the larval deaths. Use the rare-allele test for both alleles.

**c.** Explain in words how the polymorphism in part b can exist when $ij$ is not the fittest genotype on average.

**d.** What field measurement would tell you which model to use?

### Solution

**Part a. Hard selection: arithmetic means.**

$$
\bar w_{ii} = \frac{1.00 + 0.50}{2} = 0.750, \qquad \bar w_{ij} = \frac{0.70 + 0.75}{2} = 0.725, \qquad \bar w_{jj} = \frac{0.40 + 1.00}{2} = 0.700
$$

where:
- each average uses equal weights, because $\phi = 0.5$ for both habitats.

The order is $ii \gt ij \gt jj$. That is plain directional selection, so **allele $i$ fixes**. This always happens with additive fitness: if $ij$ is halfway between the homozygotes in every habitat, it is halfway between them on average, and it can never be on top.

**Part b. Soft selection: test each allele when rare.**

*Why this step:* a polymorphism is **protected** if neither allele can be lost, which means that each one increases when it is rare.

$$
\text{Rare } i: \quad 0.5\,\frac{0.70}{0.40} + 0.5\,\frac{0.75}{1.00} = 0.875 + 0.375 = 1.25 \gt 1
$$

where:
- each ratio is $w_{ij}/w_{jj}$ in one habitat, because the common genotype is $jj$.

$$
\text{Rare } j: \quad 0.5\,\frac{0.70}{1.00} + 0.5\,\frac{0.75}{0.50} = 0.35 + 0.75 = 1.10 \gt 1
$$

where:
- each ratio is now $w_{ij}/w_{ii}$, because the common genotype is $ii$.

Both exceed 1, so **both alleles are kept**. (Iterating the model gives $\hat p = 0.67$.)

**Part c.** Under soft selection, larvae compete only with others in the *same* water. When $j$ is rare, the tree holes are full of poorly performing $ii$ larvae. An $ij$ larva there does 1.5 times better than its neighbors, and tree holes always supply half of the adults. So $j$ gains more there than it loses in the tires. When $i$ is rare, the tires play the same role for $i$. What matters is success relative to local competitors, not average fitness.

**Part d.** Measure how many adults emerge from each container as you vary the number or the survival of larvae. If output stays the same because food sets the limit, use soft selection. If output rises with survival, use hard selection.

**What it means.** An average heterozygote advantage is one way to keep both alleles in space. It is not the only one. A guaranteed share of breeders from each habitat can do it too.

> **Common mistake.** Putting the wrong genotype in the denominator. The denominator is the *common homozygote*: $jj$ when $i$ is rare, and $ii$ when $j$ is rare.

---

## Problem 11. From field data to mechanism

Mussel larvae drift in the plankton for weeks, then settle at two kinds of site: open coast (salty) and estuary (brackish). About 60% settle on the open coast. Researchers genotype new settlers and, a year later, adults.

| | $ii$ | $ij$ | $jj$ |
|---|---|---|---|
| Settlers, both sites (frequency) | 0.36 | 0.48 | 0.16 |
| Adults, open coast (count of 206) | 90 | 96 | 20 |
| Adults, estuary (count of 193) | 45 | 108 | 40 |

**a.** Estimate the relative fitness (survival) of each genotype at each site.

**b.** Settlers have the same genotype frequencies at both sites. Why is that observation so important?

**c.** Assume hard selection, and assume that the best genotype at each site survives equally well. Predict $\hat p$. Is the population at equilibrium now?

**d.** A colleague says: "Allele frequencies differ between coast and estuary adults, so these are two separate populations." Respond.

### Solution

**Part a. Compare after with before.**

*Why this step:* adults are the settlers after selection. Dividing the frequency after by the frequency before gives numbers proportional to fitness. Then divide by the largest one at each site.

| Site | Genotype | Adults | Adults / settlers | Relative fitness |
|---|---|---|---|---|
| Open coast | $ii$ | $90/206 = 0.437$ | 1.214 | 1.0 |
| | $ij$ | $96/206 = 0.466$ | 0.971 | 0.8 |
| | $jj$ | $20/206 = 0.097$ | 0.607 | 0.5 |
| Estuary | $ii$ | $45/193 = 0.233$ | 0.648 | 0.5 |
| | $ij$ | $108/193 = 0.560$ | 1.166 | 0.9 |
| | $jj$ | $40/193 = 0.207$ | 1.295 | 1.0 |

The coast favors $i$, the estuary favors $j$, and neither favors the heterozygote.

**Part b.** It shows two things. First, the larvae come from **one shared pool**, as Levene's model assumes. Second, the difference among adults arises *after* settlement, so it reflects selection. It does not come from larvae choosing a site by genotype.

**Part c.** Weight by $\phi_{\text{coast}} = 0.6$ and $\phi_{\text{estuary}} = 0.4$:

$$
\bar w_{ii} = 0.6(1.0) + 0.4(0.5) = 0.80, \qquad \bar w_{ij} = 0.6(0.8) + 0.4(0.9) = 0.84, \qquad \bar w_{jj} = 0.6(0.5) + 0.4(1.0) = 0.70
$$

where:
- the weights are the shares of larvae that settle at each site.

The heterozygote is on top, which is **marginal overdominance**. The costs are $s_{ii} = 1 - 0.80/0.84 = 0.048$ and $s_{jj} = 1 - 0.70/0.84 = 0.167$:

$$
\hat p = \frac{0.167}{0.048 + 0.167} = 0.78
$$

where:
- $\hat p$ is the predicted equilibrium frequency of $i$.

Among settlers today, $p = 0.36 + \tfrac{1}{2}(0.48) = 0.60$. So if the model is right, $i$ should still be increasing.

**Part d.** Adult frequencies do differ ($p = 0.67$ on the coast and $0.51$ in the estuary). But the settlers do not, so the larvae are thoroughly mixed. This is one population that is sorted by selection anew in every generation. A neutral locus would settle the question: it should show no difference between adults at the two sites.

**What it means.** Genotyping before *and* after selection, at *both* sites, separates three explanations that look alike in adults: selection after settlement, habitat choice, and separate populations.

> **Common mistake.** Mixing up space and structure. $F_{ST}$ between adult groups can be above zero even when everyone mates at random in a single pool.

---

# Lecture 15: Balancing selection in time

## Problem 12. Boom and bust

A desert plant lives for one year. Two rare alleles are spreading (or not) in different populations. The table shows the factor $g$ by which the frequency of each allele is multiplied each year while it is rare.

| Allele | Wet year | Dry year |
|---|---|---|
| Boom | 2.0 | 0.4 |
| Steady | 1.1 | 1.1 |

**a.** Wet and dry years are equally common. Compare the arithmetic and geometric mean growth of each allele.

**b.** Each allele starts at a frequency of 0.001. Where is it after 20 years, 10 wet and 10 dry?

**c.** Does it matter whether the 10 dry years come first, last, or alternate with wet ones?

**d.** What fraction of years must be wet for Boom to increase in the long run?

### Solution

**Part a. Two averages.**

*Why the geometric mean:* each year *multiplies* the frequency. The average that summarizes repeated multiplication is the geometric mean:

$$
G = g_W^{\,f_W}\; g_D^{\,f_D}
$$

where:
- $G$ is the long-run growth per year of a rare allele. It increases if $G \gt 1$.
- $g_W$ and $g_D$ are the growth factors in wet and dry years.
- $f_W$ and $f_D$ are the fractions of years that are wet and dry.

| Allele | Arithmetic mean | Geometric mean |
|---|---|---|
| Boom | $(2.0 + 0.4)/2 = 1.20$ | $\sqrt{2.0 \times 0.4} = \sqrt{0.8} = 0.89$ |
| Steady | $1.10$ | $1.10$ |

The arithmetic mean says that Boom is better. The geometric mean says that Boom is *disappearing*.

**Part b.**

$$
\text{Boom: } 0.001 \times (2.0)^{10}(0.4)^{10} = 0.001 \times (0.8)^{10} = 0.00011
$$

$$
\text{Steady: } 0.001 \times (1.1)^{20} = 0.0067
$$

where:
- $(0.8)^{10} = 0.107$ and $(1.1)^{20} = 6.7$ are the total growth over 20 years.

Boom has lost about 90% of its frequency. Steady has grown almost sevenfold.

**Part c.** No, as long as the allele stays rare. Multiplication gives the same product in any order. (In a real population, a long run of dry years at the start could bring the allele so close to zero that chance removes it.)

**Part d.** Boom breaks even when $G = 1$. Taking logs turns the product into a sum:

$$
f_W \ln(2.0) + (1 - f_W)\ln(0.4) = 0 \quad\Longrightarrow\quad f_W = \frac{0.916}{0.693 + 0.916} = 0.57
$$

where:
- $\ln(2.0) = 0.693$ and $\ln(0.4) = -0.916$ are the gains and losses on the log scale.

More than 57% of years must be wet.

**What it means.** A dry year (down to 40%) hurts Boom more than a wet year (up to 200%) helps it. Doubling is undone by a halving, and 0.4 is worse than a halving.

> **Common mistake.** Averaging the growth factors with the arithmetic mean. If one bad year can undo a good one, think in products.

---

## Problem 13. Copepods with summers and winters

A coastal copepod has 10 generations per year. Allele $i$ helps in summer heat and allele $j$ helps in winter cold. Every copepod experiences the same season. Using lecture 15's notation, $w_{ii} = 1 + s_t$, $w_{ij} = 1 + hs_t$, and $w_{jj} = 1$, with $h = 0.8$, $s_S = +0.5$ in summer, and $s_W = -0.6$ in winter.

**a.** Fill in the fitness table for both seasons.

**b.** In this bay, 7 of the 10 generations are summer-type. Is the polymorphism protected?

**c.** Check your answer by using the geometric mean fitness of each genotype.

**d.** What would the arithmetic means predict? Are they useful here?

### Solution

**Part a.**

| Genotype | Summer | Winter |
|---|---|---|
| $ii$ | $1 + 0.5 = 1.50$ | $1 - 0.6 = 0.40$ |
| $ij$ | $1 + 0.8(0.5) = 1.40$ | $1 + 0.8(-0.6) = 0.52$ |
| $jj$ | 1.00 | 1.00 |

**Part b. Two invasion tests.**

*Why this step:* a rare allele is almost always in a heterozygote. Its growth factor is the fitness of $ij$ divided by the fitness of the common homozygote.

| Rare allele | Compare | Summer $g_S$ | Winter $g_W$ |
|---|---|---|---|
| $i$ | $w_{ij}/w_{jj}$ | $1.40/1 = 1.40$ | $0.52/1 = 0.52$ |
| $j$ | $w_{ij}/w_{ii}$ | $1.40/1.50 = 0.933$ | $0.52/0.40 = 1.30$ |

$$
G_i = (1.40)^{0.7}(0.52)^{0.3} = 1.04, \qquad G_j = (0.933)^{0.7}(1.30)^{0.3} = 1.03
$$

where:
- $G_i$ and $G_j$ are the long-run growth of each allele when it is rare.
- the exponents are the fractions of generations that are summer and winter.

Both exceed 1, so neither allele can be lost. The polymorphism is **protected**.

**Part c.** The geometric mean fitness of a genotype is $\text{GM}(w) = w_S^{0.7}\,w_W^{0.3}$:

| Genotype | Calculation | Geometric mean |
|---|---|---|
| $ii$ | $(1.50)^{0.7}(0.40)^{0.3}$ | 1.009 |
| $ij$ | $(1.40)^{0.7}(0.52)^{0.3}$ | 1.040 |
| $jj$ | $(1.00)^{0.7}(1.00)^{0.3}$ | 1.000 |

The heterozygote has the highest value, although it is never the best genotype in any single season. This is **temporal marginal overdominance**. It gives the same answer as part b, because $G_i$ compares $ij$ with $jj$, and $G_j$ compares $ij$ with $ii$.

**Part d.** The arithmetic means are 1.17 for $ii$, 1.136 for $ij$, and 1.00 for $jj$. They would predict that $i$ fixes. That is wrong here, because everyone goes through winter together, and winter costs $ii$ 60% of its fitness.

**What it means.** Each margin is small (3 or 4% per generation), but over 10 generations a year it adds up: $1.04^{10} \approx 1.5$. A rare $i$ grows by about 50% per year.

> **Common mistake.** Testing only one allele. $G_i \gt 1$ alone tells you that $i$ can enter the population. It does not tell you that $j$ will stay.

---

## Problem 14. Longer summers

The figure shows the long-run growth of each allele when rare, for the copepods of Problem 13, against the fraction of generations that are summer-type.

![Long-run growth of each rare allele against the fraction of summer generations](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam2_solved_problems_figures/solved_invasion_lines.png)

**a.** Which line is $G_i$ and which is $G_j$?

**b.** Read off the range of $f_S$ that protects both alleles.

**c.** The bay now has 7 summer generations out of 10. Warming adds one more. What happens in the long run? What if there were one fewer summer generation instead?

**d.** Both alleles are still present 5 years after the warming. Does this contradict your answer to part c?

### Solution

**Part a.** **A is $G_i$.** Allele $i$ is favored in summer, so it does better as summers become more common, and its line rises. **B is $G_j$**, which falls as winters become rarer.

**Part b.** Both lines must be above 1. A crosses 1 at about 0.66, and B crosses it at about 0.79. The window is $0.66 \lt f_S \lt 0.79$.

You can check a limit by setting $G = 1$ and taking logs. For line A:

$$
f_S\ln(1.40) + (1 - f_S)\ln(0.52) = 0 \quad\Longrightarrow\quad f_S = \frac{0.654}{0.336 + 0.654} = 0.66
$$

where:
- $\ln(1.40) = 0.336$ is the gain of a rare $i$ in summer, and $\ln(0.52) = -0.654$ is its loss in winter.

**Part c.** Of the possible values 0.6, 0.7, and 0.8, only 0.7 falls inside the window.

- **Eight summer generations ($f_S = 0.8$):** $G_j$ is just below 1. Allele $j$ declines when rare, so $i$ takes over.
- **Six summer generations ($f_S = 0.6$):** $G_i$ is below 1. Allele $i$ is lost.

**Part d.** No. At $f_S = 0.8$, $G_j$ is only slightly below 1, so the loss of $j$ will be very slow. The window tells you *whether* an allele will be lost, not *how soon*.

**What it means.** One generation more or less of summer is enough to lose an allele. Temporal polymorphism in this simple model needs a fairly exact balance of seasons, so a change in climate can remove genetic variation without killing the population.

> **Common mistake.** Reading the crossing point of the two lines as the edge of the window. The lines cross near 0.69, where both alleles have *equal* growth when rare. The edges are where each line crosses $G = 1$.

---

## Problem 15. It all depends on the heterozygote

Field crickets have one generation per year. Hot and cool years are equally common. In three cricket species, the homozygotes at a heat-shock gene have the same fitnesses, but the heterozygotes differ.

| | Hot year | Cool year |
|---|---|---|
| $ii$ | 1.0 | 0.6 |
| $jj$ | 0.6 | 1.0 |
| $ij$, species P | 0.9 | 0.9 |
| $ij$, species Q | 0.8 | 0.8 |
| $ij$, species R | 0.7 | 0.7 |

**a.** Describe the dominance of the *favored* allele in each species.

**b.** Which species have a protected polymorphism?

**c.** Now let hot years have any frequency $f_H$. For species P and Q, find the range of $f_H$ that protects both alleles.

**d.** What happens in species R if $i$ starts common? If $i$ starts rare?

### Solution

**Part a.** The midpoint between the homozygotes is 0.8 in both kinds of year.

- **P (0.9):** the heterozygote is closer to the better homozygote in both kinds of year. Allele $i$ is partly dominant in hot years and $j$ in cool years. This is **beneficial reversal of dominance**.
- **Q (0.8):** exactly at the midpoint, so fitness is **additive**.
- **R (0.7):** the heterozygote is closer to the *worse* homozygote. The favored allele is always partly recessive.

**Part b. Compare geometric means.**

$$
\text{GM}(w_{ii}) = \text{GM}(w_{jj}) = \sqrt{1.0 \times 0.6} = 0.775
$$

where:
- the square root is the geometric mean of two equally common kinds of year.

A constant fitness has a geometric mean equal to itself, so the heterozygotes have 0.9, 0.8, and 0.7.

| Species | GM of $ij$ | $G_i = G_j$ | Protected? |
|---|---|---|---|
| P | 0.90 | $0.90/0.775 = 1.16$ | Yes, strongly |
| Q | 0.80 | $0.80/0.775 = 1.03$ | Yes, barely |
| R | 0.70 | $0.70/0.775 = 0.90$ | No |

where:
- $G_i = G_j$ here because the two homozygotes have the same geometric mean.

**Part c.** Rare $i$ needs $ij$ to beat $jj$, whose geometric mean is $0.6^{f_H}$, because it suffers only in hot years. For species P:

$$
0.9 \gt 0.6^{f_H} \quad\Longrightarrow\quad f_H \gt \frac{\ln 0.9}{\ln 0.6} = \frac{-0.105}{-0.511} = 0.21
$$

where:
- the inequality flips when we divide by $\ln 0.6$, which is negative.

By symmetry, rare $j$ needs at least 21% cool years, so the window for P is $0.21 \lt f_H \lt 0.79$. For species Q, the same steps give $\ln 0.8/\ln 0.6 = 0.44$, so the window is only $0.44 \lt f_H \lt 0.56$.

**Part d.** Both $G_i$ and $G_j$ are below 1, so *each allele declines when rare*. If $i$ starts common, $j$ is lost. If $i$ starts rare, $i$ is lost. The outcome depends on the starting frequency, and no polymorphism is protected.

**What it means.** Moving the heterozygote from 0.8 to 0.9 widens the window from about 13% of all possible climates to about 59%. This is why reversal of dominance is a leading idea for how seasonal polymorphisms persist in nature.

> **Common mistake.** Assuming that alternating selection keeps variation by itself. In species R, selection flips every other year on average, and variation is still lost.

---

## Problem 16. Two bays that both oscillate

The figure follows the heat allele $i$ in two bays with the copepods of Problem 13. One bay has 7 summer generations per year and the other has 6.

![Allele frequency through ten years in two bays](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam2_solved_problems_figures/solved_two_bays.png)

**a.** In both bays, $i$ rises every summer and falls every winter. In which bay is the polymorphism protected? Which pattern in the graph shows it?

**b.** Using only the dots, estimate how much a rare $i$ is multiplied by per *year* in Bay 2. Compare with $G_i$ at $f_S = 0.6$.

**c.** A team samples Bay 2 in spring and fall of year 0 only. They report: "The allele rises in summer and falls in winter, so seasonal selection maintains it." What is wrong?

**d.** Propose a sampling plan that would fix the problem.

### Solution

**Part a.** **Bay 1.** Compare dots with dots, at the same time each year. In Bay 1 they level off near 0.24, so summer gains and winter losses cancel over a full cycle. In Bay 2 each dot is lower than the last, and $i$ heads to zero. Bay 1 must be the one with 7 summer generations, inside the window from Problem 14.

**Part b.** Late in the series $i$ is rare. The dots at years 6, 7, and 8 are at about 0.12, 0.06, and 0.03:

$$
\frac{0.06}{0.12} \approx \frac{0.03}{0.06} \approx 0.5 \text{ per year}
$$

where:
- each ratio is the growth of $i$ over one full cycle of 10 generations.

The prediction per generation is $G_i = (1.40)^{0.6}(0.52)^{0.4} = 0.942$. Over 10 generations that is $0.942^{10} = 0.55$, close to the value read from the graph.

**Part c.** Oscillation shows that selection *changes direction*. It does not show that both alleles are *protected*. Bay 2 oscillates every year and still loses $i$. Within a single year, the seasonal swing can hide the slower long-term trend.

**Part d.** Sample at the **same season** in many years and test for a trend, and also estimate $G_i$ and $G_j$. Replicate bays would help, because drift is unlikely to produce the same swings in all of them. The strongest evidence would be an allele that rises, year over year, whenever it is rare.

**What it means.** "Fluctuating selection" and "balancing selection" are not the same thing. The first describes what happens within a year. The second is about where the allele ends up.

> **Common mistake.** Comparing a spring sample in one year with a fall sample in another. The difference would mix the seasonal swing with the long-term trend.

---

# Lectures 14 and 15: Space versus time

## Problem 17. One fitness table, three fates

Three beetle species carry the same polymorphism, with the same fitnesses under conditions A and B. In each species, the two conditions are equally common.

| | Condition A | Condition B |
|---|---|---|
| $ii$ | 2.00 | 0.30 |
| $ij$ | 1.60 | 0.55 |
| $jj$ | 1.00 | 1.00 |

- **Species 1:** A and B are two habitats. Larvae settle at random, and every survivor joins one mating pool.
- **Species 2:** A and B are two habitats. Each habitat always contributes half of the breeding adults to one mating pool.
- **Species 3:** A and B are two kinds of year. All beetles experience the same year.

**a.** For each species, name the model and the test you will use.

**b.** Predict the outcome in each species.

**c.** Explain in words why the three fates differ.

### Solution

**Part a. Decide how the fitnesses combine before you calculate.**

| Species | Model | Test |
|---|---|---|
| 1 | Space, hard selection | Arithmetic mean fitness of each genotype |
| 2 | Space, soft selection (Levene) | Average the *ratios* within habitats |
| 3 | Time | Geometric mean fitness of each genotype |

**Part b.**

*Species 1.*

| Genotype | Arithmetic mean |
|---|---|
| $ii$ | $(2.00 + 0.30)/2 = 1.15$ |
| $ij$ | $(1.60 + 0.55)/2 = 1.075$ |
| $jj$ | $1.00$ |

The order is $ii \gt ij \gt jj$, so **allele $i$ fixes**.

*Species 2.*

$$
\text{Rare } i: \; 0.5\,\frac{1.60}{1.00} + 0.5\,\frac{0.55}{1.00} = 1.075, \qquad \text{Rare } j: \; 0.5\,\frac{1.60}{2.00} + 0.5\,\frac{0.55}{0.30} = 1.32
$$

where:
- the denominators are the fitness of the common homozygote in each habitat.

Both exceed 1, so **both alleles are kept**.

*Species 3.*

| Genotype | Geometric mean |
|---|---|
| $ii$ | $\sqrt{2.00 \times 0.30} = 0.77$ |
| $ij$ | $\sqrt{1.60 \times 0.55} = 0.94$ |
| $jj$ | $\sqrt{1.00 \times 1.00} = 1.00$ |

The order is $jj \gt ij \gt ii$, so **allele $j$ fixes**.

**Part c.** The $ii$ genotype is a gambler: excellent in A and terrible in B.

- **In space with hard selection**, the bet is spread over many individuals at once. The big wins in A outnumber the losses in B, so the gambler comes out ahead.
- **In space with soft selection**, wins in A are capped, because A can fill only half of the breeding places. In B, the $j$ carriers easily beat the $ii$ beetles for the other half. Each allele has a home.
- **In time**, everyone faces B in the same year. The losses multiply through the whole population, and playing it safe ($jj$) wins.

**What it means.** A fitness table is not enough to predict evolution. You must also know *who* experiences each environment, and *when*.

One comparison always holds. For the same fitnesses and the same mix of conditions, any polymorphism protected in time would also be protected under Levene's soft selection, because an arithmetic mean of ratios is never smaller than their geometric mean. The reverse is not true, as species 2 and 3 show.

> **Common mistake.** Reaching for the arithmetic mean every time. Ask first: do different individuals face the environments *at the same time*, or does everyone face them *one after the other*?

---

# Lecture 16: Footprints of balancing selection

## Problem 18. How narrow is the peak?

A plant immune gene has carried two alleles at $\hat p = 0.5$ for millions of generations. The species has $N_e = 50{,}000$, the recombination rate is $10^{-8}$ per base pair per generation, and the background diversity is $\pi_0 = 0.004$.

**a.** Calculate $\pi/\pi_0$ and $\pi$ at 200 bp, 1 kb, and 10 kb from the selected site.

**b.** At what distance is diversity 50% above background?

**c.** In the same species, a new allele with per-allele $s = 0.05$ sweeps. At what distance is half of the diversity lost? (Use lecture 08.) Compare with part b.

**d.** A colleague scans the genome in 100-kb windows and reports no evidence of balancing selection. Respond.

### Solution

**Part a. Distance to $\rho$, then $\rho$ to diversity.**

*Why this step:* near the site, a chromosome with $i$ and one with $j$ share an ancestor only from long ago. Recombination lets linked neutral sites escape that deep history, so the excess diversity fades with distance.

$$
\frac{\pi}{\pi_0} \approx 1 + \frac{1}{4N_e\rho}
$$

where:
- $\pi/\pi_0$ is diversity relative to the background.
- $N_e$ is the effective population size.
- $\rho$ is the recombination fraction between the neutral site and the selected site: distance in base pairs $\times\, 10^{-8}$.

| Distance | $\rho$ | $4N_e\rho$ | $\pi/\pi_0$ | $\pi$ |
|---|---|---|---|---|
| 200 bp | $2 \times 10^{-6}$ | 0.4 | $1 + 2.5 = 3.5$ | 0.014 |
| 1 kb | $10^{-5}$ | 2 | $1 + 0.5 = 1.5$ | 0.006 |
| 10 kb | $10^{-4}$ | 20 | $1 + 0.05 = 1.05$ | 0.0042 |

**Part b.** From the table, 50% above background happens at **1 kb**.

**Part c.** The sweep lasts

$$
t_{\text{sweep}} \approx \frac{2\ln(2N)}{s} = \frac{2\ln(100{,}000)}{0.05} \approx 461 \text{ generations}
$$

where:
- $2N = 100{,}000$ is the number of gene copies, taking $N \approx N_e$.
- $s$ is the per-allele advantage.

Half of the diversity is lost where $\rho\,t_{\text{sweep}} = \ln 2$, so $\rho = 0.693/461 = 0.0015$, which is **150 kb**. The sweep's footprint is about 150 times wider than the peak in part b.

**Part d.** The windows are far too big. The peak is a few kilobases wide, so a 100-kb window is almost all background: averaged over it, diversity is only about 6% above normal. A window of 1 or 2 kb centered on the site would show two to four times the background. The colleague should repeat the scan with small windows, and should also look at Tajima's $D$ and haplotype structure.

**What it means.** A sweep is a recent event that recombination has not had time to erase, so its mark is wide. An old polymorphism has been exposed to recombination for ages, so only the closest sites still show it.

> **Common mistake.** Expecting a *larger* population to have a wider peak. More individuals means more recombination events in the history of the sample. With $N_e = 500{,}000$, the 50% point would be at only 100 bp.

---

## Problem 19. Peak, valley, or plain?

You measure nucleotide diversity around three genes, each in a different species. The dashed line is the average for related species. The curves are stylized.

![Diversity around three genes](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam2_solved_problems_figures/solved_peaks_and_valleys.png)

You also calculate Tajima's $D$ at each gene and across the genome.

| Gene | Tajima's $D$ at the gene | Average $D$ across the genome |
|---|---|---|
| X | $+2.1$ | $-0.1$ |
| Y | $-2.0$ | $0.0$ |
| Z | $+1.6$ | $+1.5$ |

**a.** Interpret each gene.

**b.** Genes X and Z both have a positive $D$. Why don't they have the same explanation?

**c.** Predict what the haplotypes near X and Y look like.

**d.** A fourth gene has one long haplotype at a frequency of 0.4, little variation on that haplotype, and normal variation on all other chromosomes. A classmate says, "One long haplotype means a sweep, so this can't be balancing selection." Respond.

### Solution

**Part a. Ask two questions each time: which direction, and is it local?**

- **X: long-term balancing selection.** Diversity has a sharp local peak, and $D$ is strongly positive only at the gene.
- **Y: a recent selective sweep.** Diversity has a wide valley, and $D$ is strongly negative only at the gene.
- **Z: demography.** Diversity is raised evenly, and $D$ at the gene matches the rest of the genome. Population structure or recent mixing of two populations would do this.

**Part b.** A positive $D$ says only that there are many variants at intermediate frequency. Balancing selection creates them **near one site**. Structure and admixture create them **everywhere**. The clue is the comparison with the genome: X stands out from its background ($+2.1$ against $-0.1$), and Z does not ($+1.6$ against $+1.5$).

A recent population decline can also make $D$ positive across the genome, but it lowers diversity over time, so it fits Z less well.

**Part c.**

- **Near X:** two (or more) common haplotype classes that differ from each other at many sites, with similar sequences inside each class.
- **Near Y:** one dominant haplotype, with a few rare variants added since the sweep.

**Part d.** The classmate is wrong to rule it out. A *young* balanced polymorphism rises from low frequency toward $\hat p$, so at first it looks just like a sweep that stopped partway. A peak in diversity takes roughly $N_e$ generations or more to build. An ongoing ordinary sweep would look the same today. Sampling over time could separate them: a sweep keeps rising, and a balanced allele levels off.

**What it means.** The footprint depends on the *age* of the selection as well as its *type*.

> **Common mistake.** Quoting a positive Tajima's $D$ as proof of balancing selection. Always ask what the rest of the genome looks like.

---

## Problem 20. Same number of variable sites, different history

Here are 12 sites near a gene in six chromosomes from each of two populations. In population 1, the first three chromosomes carry allele $i$ and the last three carry allele $j$ at the selected site, which is just outside the window.

```text
Population 1:                   Population 2:
i1  A C G T A C G G T A C A     A C G T A C G G T A C A
i2  A C G T A C G G T A C A     G C G T A C G G T A C A
i3  A C G T A C A G T A C A     A C A T A C G G T A C A
j1  A T G C A A G G G A T A     A C G T G C G G T A C G
j2  A T T C A A G G G A T A     A C G T A C A G T A C A
j3  A T G C A A G G G A T A     A C G T A C G T T C C A
```

**a.** Count the variable (segregating) sites, $S$, in each population.

**b.** For each variable site, count the copies of the rarer allele. How do the two populations differ?

**c.** Calculate the average number of differences between pairs of chromosomes in each population. For population 1, also compare pairs within and between allelic classes.

**d.** With $S = 7$ in six chromosomes, neutral theory expects an average of about 3.1 pairwise differences (lecture 21 shows how to get this number). What is the sign of Tajima's $D$ in each population, and what does it suggest?

### Solution

**Part a.** Both populations have $S = 7$.

- Population 1: sites 2, 3, 4, 6, 7, 9, and 11.
- Population 2: sites 1, 3, 5, 7, 8, 10, and 12.

**Part b. The site-frequency spectrum.**

| Copies of the rarer allele | Population 1 | Population 2 |
|---|---|---|
| 1 of 6 (rare) | 2 sites (3 and 7) | 7 sites |
| 3 of 6 (intermediate) | 5 sites (2, 4, 6, 9, 11) | 0 sites |

In population 1, most variants are at intermediate frequency, and these five separate the $i$ class from the $j$ class perfectly. In population 2, every variant is rare.

**Part c. Count differences site by site.**

*Why this shortcut works:* six chromosomes make 15 pairs. At a site with 1 rare copy, $1 \times 5 = 5$ pairs differ. At a site split 3 and 3, $3 \times 3 = 9$ pairs differ.

$$
\text{Population 1: } \frac{5(9) + 2(5)}{15} = \frac{55}{15} = 3.67, \qquad \text{Population 2: } \frac{7(5)}{15} = \frac{35}{15} = 2.33
$$

where:
- each numerator is the total number of differences over all 15 pairs.

Within population 1:

| Pairs | Number of pairs | Average differences |
|---|---|---|
| Within the $i$ class or within the $j$ class | 6 | 0.67 |
| Between classes | 9 | 5.67 |

**Part d.** Tajima's $D$ compares the observed pairwise differences with the number expected from $S$.

- **Population 1:** $3.67 \gt 3.1$, so $D$ is **positive**. Together with two divergent haplotype classes, this suggests balancing selection.
- **Population 2:** $2.33 \lt 3.1$, so $D$ is **negative**. All variants are rare and one haplotype is the clear ancestor of the rest. This is what a recent sweep leaves, and also what a population expansion leaves.

Six chromosomes and 12 sites are far too few for a real test. The point here is the logic.

**What it means.** Chromosomes within a class are close relatives. Chromosomes from different classes are distant ones. The five fixed differences are mutations that piled up on the deep branch between the classes while selection kept both alive.

> **Common mistake.** Thinking that $S$ measures the same thing as $\pi$. Both populations have seven variable sites, but the *frequencies* of the variants differ, and that is what Tajima's $D$ detects.

---

## Problem 21. A polymorphism older than its species

A lake fish and a river fish split 4 million years ago. Both species carry alleles $i$ and $j$ at an immune gene. In each species $N_e$ is about 25,000, and a generation takes 2 years. The two alleles differ at 1.2% of their silent sites, and silent sites mutate at $10^{-9}$ per site per year.

**a.** How long would a neutral polymorphism be expected to last? Compare that with the age of the species split.

**b.** Estimate the age of the split between alleles $i$ and $j$. Use $T = d/(2\mu)$, where $d$ is the fraction of sites that differ and $\mu$ is the mutation rate per site per year.

**c.** Which tree below shows a trans-species polymorphism? Which one would you expect at a typical neutral gene?

![Two gene trees for two alleles in two species](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam2_solved_problems_figures/solved_two_gene_trees.png)

**d.** Suppose someone proposes that the species recently hybridized and exchanged allele $i$. How would the gene tree differ?

### Solution

**Part a.** Neutral polymorphisms rarely last longer than about $4N_e$ generations:

$$
4N_e = 4(25{,}000) = 100{,}000 \text{ generations} = 200{,}000 \text{ years}
$$

where:
- we multiplied by 2 years per generation.

The split was 4 million years ago, which is **20 times longer**. Drift should have removed one allele or the other in each species long ago.

**Part b. A molecular clock.**

$$
T = \frac{d}{2\mu} = \frac{0.012}{2 \times 10^{-9}} = 6 \times 10^6 \text{ years}
$$

where:
- $d = 0.012$ is the fraction of silent sites that differ between $i$ and $j$.
- the 2 is there because mutations build up on *both* lineages since they separated.

The alleles are about 6 million years old, which is **older than the species themselves** (4 million years).

**Part c.** **Tree 2** shows a trans-species polymorphism. It groups sequences by *allele*: the lake fish's $i$ is closer to the river fish's $i$ than to its own species' $j$. The deepest split, at 6 million years, is between alleles, and it matches part b.

**Tree 1** is what a typical neutral gene looks like. Sequences group by *species*, because each species' copies share a recent common ancestor.

**Part d.** If allele $i$ had crossed between species recently, the two $i$ sequences would be nearly identical, and their branches would join *much more recently* than 4 million years ago. In tree 2 they join before the species split, just above the dashed line. That fits alleles inherited by both species from their common ancestor.

The alternative of the same mutation arising twice is also unlikely here. It would give a tree like tree 1, because the surrounding silent sites would still group by species.

**What it means.** Something has kept both alleles alive in both species, through about 2 million generations in each. For an immune gene, a rare-allele advantage against pathogens is a natural hypothesis. The tree shows *that* selection maintained the alleles, but not *which* kind of balancing selection did it.

> **Common mistake.** Seeing the same allele in two species and concluding right away that it is old and balanced. First check how deep the shared sequences join, to rule out recent gene flow and repeated mutation.

---

# Putting it all together

## Problem 22. Name the force

Each case below describes an allele that is at intermediate frequency or changing. For each one, name the most likely mechanism, support it with a number or a key piece of evidence, and predict what would happen under the change in the last column.

| Case | What you know | Change |
|---|---|---|
| **1** | On an island, a recessive allele $j$ is steady at 0.30. $jj$ birds have $s = 0.20$ there. The mainland is fixed for $j$, and $m = 0.018$. | Migration stops |
| **2** | In a fungus-infested field, $w_{ii} = 0.90$, $w_{ij} = 1$, $w_{jj} = 0.40$ in every plot and every year. Allele $j$ is steady at 0.14. | A fungicide makes $ii$ as fit as $ij$ |
| **3** | Moth eggs have the same genotype frequencies on oak and on birch. Adults that grew up on oak have more $i$, and those from birch have more $j$. All adults mate together. | All the birches die |
| **4** | An alga's allele $i$ rises in every wet year and falls in every dry year. Geometric mean fitnesses are 0.92 ($ii$), 0.97 ($ij$), and 0.90 ($jj$). | Every year becomes wet |
| **5** | A silent variant in a parasite rose from 0.30 to 0.70 while a drug-resistance allele on the same chromosome swept. | The variant is on a different chromosome, with no LD |

**a.** Complete the analysis for each case.

**b.** For which cases could you see a narrow peak of diversity around the locus, and what else would have to be true?

### Solution

**Part a.**

**Case 1: migration-selection balance.** Allele $j$ is harmful on the island but arrives constantly. The prediction matches the observation:

$$
\hat q = \sqrt{\frac{m}{s}} = \sqrt{\frac{0.018}{0.20}} = \sqrt{0.09} = 0.30
$$

where:
- $m$ is the migration rate, and $s$ is the selection coefficient against $jj$.

*If migration stops:* selection is unopposed and $j$ declines. The decline slows down as $j$ becomes rare, because a recessive allele hides in heterozygotes (lecture 05).

**Case 2: true overdominance.** The heterozygote is the fittest genotype in every plot and every year. With $s_{ii} = 0.10$ and $s_{jj} = 0.60$:

$$
\hat q = \frac{s_{ii}}{s_{ii} + s_{jj}} = \frac{0.10}{0.70} = 0.14
$$

where:
- $\hat q$ is the equilibrium frequency of $j$, set by the cost of the *opposite* homozygote.

*With the fungicide:* $s_{ii} = 0$, so the heterozygote no longer has an advantage. What remains is directional selection against a recessive harmful allele, and $j$ slowly declines.

**Case 3: spatially varying selection.** There is one pool of eggs and one mating pool, but the survivors differ between trees. This is Levene's life cycle. Whether both alleles are *protected* depends on the fitnesses, the habitat mix, and whether selection is hard or soft.

*If the birches die:* only oak remains, so selection becomes directional and $i$ fixes, as long as $ii$ is the fittest genotype on oak.

**Case 4: temporally varying selection.** The heterozygote has the highest geometric mean:

$$
G_i = \frac{0.97}{0.90} = 1.08, \qquad G_j = \frac{0.97}{0.92} = 1.05
$$

where:
- each $G$ is the geometric mean of $ij$ divided by that of the common homozygote.

Both exceed 1, so the polymorphism is protected.

*If every year is wet:* selection no longer changes direction. Allele $i$ is always favored, so it goes to fixation if $ii$ is the fittest genotype in wet years.

**Case 5: hitchhiking.** The variant is silent and changed only while a linked allele swept. Selection acted on its neighbor, and LD transmitted the change.

*With no LD:* $D = 0$, so $\Delta p_\beta = 0$, and the sweep would not move the variant.

**Part b.** Cases **2, 3, and 4** are balancing selection, and all three can leave the same footprint. The polymorphism would have to be *old*, because the peak takes roughly $N_e$ generations or more to build. A young one would look like a partial sweep.

The footprint would *not* tell you which of the three mechanisms is acting. For that you need fitness measured across habitats and years. Case 1 would show up as a peak of $F_{ST}$ between island and mainland instead. Case 5 would show the wide valley of a sweep.

**What it means.** An allele at intermediate frequency is a question, not an answer. Ask what each genotype experiences, where, and when. Then choose the model.

---

## Last check before the exam

Most lost points come from a short list of slips. Before you hand in an answer, ask:

1. **What is shrinking by a constant factor?** The difference from the source ($1-m$), the LD ($1-\rho$), or the distance to equilibrium ($\lambda$). It is never the allele frequency itself.
2. **Did I put the *opposite* homozygote's cost on top?** $\hat p$ has $s_{jj}$ in the numerator.
3. **Did I rescale so that the heterozygote has fitness 1** before using $s_{ii}$ and $s_{jj}$?
4. **How do the environments combine?** Space with hard selection: arithmetic mean. Space with soft selection: average the ratios. Time: geometric mean.
5. **Who is the common homozygote?** A rare allele is in heterozygotes, so compare $ij$ with the common homozygote.
6. **Did I test both alleles?** A protected polymorphism needs each one to increase when it is rare.
7. **Is the pattern local or genome-wide?** Local suggests selection. Genome-wide suggests demography.
8. **Is the footprint wide or narrow?** Wide and low suggests a recent sweep. Narrow and high suggests old balancing selection.
9. **Did I say what the number means?** A number without a sentence about biology is half an answer.
