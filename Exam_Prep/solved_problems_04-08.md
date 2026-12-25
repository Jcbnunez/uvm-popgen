# Solved Problems for Exam 1: Lectures 04 to 08

**BIOL 4260 Population Genetics**

These are 20 worked problems on selection, dominance, mutation-selection balance, linkage disequilibrium, and selective sweeps. Every solution shows which formula to use, why, each step of the arithmetic, and what the answer means biologically.

**How to use this set.** Read the problem, cover the solution, and try it on paper first. Then compare your steps, not just your final number. All scenarios and numbers are illustrative.

**Contents**

- [Which tool do I need?](#which-tool-do-i-need)
- [Lecture 04.0: Directional selection](#lecture-040-directional-selection) (Problems 1 and 2)
- [Lecture 04.1: The rate of selection](#lecture-041-the-rate-of-selection) (Problems 3 and 4)
- [Lecture 04.2: Odds and sweep time](#lecture-042-odds-and-sweep-time) (Problems 5 to 7)
- [Lecture 05: Dominance](#lecture-05-dominance) (Problems 8 to 10)
- [Lecture 06: Mutation-selection balance](#lecture-06-mutation-selection-balance) (Problems 11 to 13)
- [Lecture 07: LD and recombination](#lecture-07-ld-and-recombination) (Problems 14 to 16)
- [Lecture 08: Footprints of sweeps](#lecture-08-footprints-of-sweeps) (Problems 17 to 19)
- [Putting it all together](#putting-it-all-together) (Problem 20)
- [Last check before the exam](#last-check-before-the-exam)

---

## Which tool do I need?

| The question asks for... | Use | Lecture |
|---|---|---|
| Allele frequency next generation, from fitnesses | $p_{t+1} = \dfrac{p^2 w_{ii} + pq\,w_{ij}}{\bar w}$ | 04.0 |
| The size of the change in one generation | $\Delta p = \dfrac{pq\,s\left[ph + q(1-h)\right]}{\bar w}$ | 04.1, 05 |
| Many generations of selection | $O_t = O_0(1+s)^t$, with $O = p/q$ | 04.2 |
| Sweep time of a brand-new mutation | $t \approx \dfrac{2\ln(2N)}{s}$ | 04.2 |
| How visible an allele is in heterozygotes | $h = \dfrac{w_{ii} - w_{ij}}{w_{ii} - w_{jj}}$ | 05 |
| Decline of a recessive lethal | $\dfrac{1}{q_t} = \dfrac{1}{q_0} + t$ | 05 |
| Long-run frequency of a harmful allele | $\hat q = \sqrt{\mu/s_{jj}}$ if $h = 0$, or $\hat q \approx \mu/(h\,s_{jj})$ if partially dominant | 06 |
| Association between two loci | $D$, $D'$, $r^2$ | 07 |
| How long an association lasts | $D_t = D_0(1-\rho)^t$ | 07 |
| Diversity left near a sweep | $\pi/\pi_0 \approx 1 - e^{-\rho\,t_{\text{sweep}}}$ | 08 |

> **Two meanings of $s$.** In lectures 04.0, 04.1 and 05, $s$ (or $s_{jj}$) is the cost of being $jj$, which has **two** copies of the worse allele. In the odds formulas of lecture 04.2, $s$ is the advantage of **one** copy of $i$. With additive fitness and weak selection, the per-allele value is about half: $s \approx s_{jj}/2$. Always ask which one you were given.

---

# Lecture 04.0: Directional Selection

## Problem 1. Monkeyflowers on mine soil

A yellow monkeyflower population grows on copper-contaminated soil beside an old mine. Allele $i$ at a copper-tolerance locus helps seedlings survive. All survivors make the same number of seeds.

| Genotype | Survival ($\mathcal{L}$) | Seeds per survivor ($\mathcal{M}$) |
|---|---|---|
| $ii$ | 0.80 | 50 |
| $ij$ | 0.68 | 50 |
| $jj$ | 0.40 | 50 |

Among this year's zygotes, $p = 0.30$, and mating is random.

**a.** Find the absolute and relative fitness of each genotype.

**b.** Find the mean fitness $\bar w$ and the genotype frequencies after selection.

**c.** Find $p_{t+1}$ and $\Delta p$.

**d.** A drought halves the seed output of every genotype. What happens to $\Delta p$?

### Solution

**Part a. From life history to relative fitness.**

*Why this step:* selection equations compare genotypes, so we first need one fitness number per genotype. Absolute fitness is

$$
W = \mathcal{L}\mathcal{M}
$$

where:
- $W$ is the expected number of seeds per zygote of that genotype.
- $\mathcal{L}$ is the probability of surviving to reproduce.
- $\mathcal{M}$ is the number of seeds made by a survivor.

Relative fitness divides each $W$ by the largest one, here $W_{\max} = W_{ii} = 40$.

| Genotype | $W = \mathcal{L}\mathcal{M}$ | $w = W/W_{\max}$ |
|---|---|---|
| $ii$ | $0.80 \times 50 = 40$ | $40/40 = 1.00$ |
| $ij$ | $0.68 \times 50 = 34$ | $34/40 = 0.85$ |
| $jj$ | $0.40 \times 50 = 20$ | $20/40 = 0.50$ |

**Part b. Weight, add, rescale.**

*Why this step:* zygotes start in Hardy-Weinberg proportions, and selection then weights each genotype by its fitness. The weighted values no longer add to 1, so we divide by their total, the mean fitness:

$$
\bar w = p^2 w_{ii} + 2pq\,w_{ij} + q^2 w_{jj}
$$

where:
- $\bar w$ is the mean relative fitness of the population.
- $p^2$, $2pq$, $q^2$ are the genotype frequencies among zygotes.

| Genotype | Zygotes | Weighted by $w$ | After selection ($\div\,0.692$) |
|---|---|---|---|
| $ii$ | $0.30^2 = 0.09$ | $0.09 \times 1.00 = 0.090$ | $0.130$ |
| $ij$ | $2(0.30)(0.70) = 0.42$ | $0.42 \times 0.85 = 0.357$ | $0.516$ |
| $jj$ | $0.70^2 = 0.49$ | $0.49 \times 0.50 = 0.245$ | $0.354$ |
| **Total** | $1.00$ | $\bar w = 0.692$ | $1.000$ |

**Part c. Count alleles.**

*Why this step:* every $ii$ plant carries only $i$ alleles, and half of the alleles in $ij$ plants are $i$. So $p$ is all of $ii$ plus half of $ij$:

$$
p_{t+1} = \frac{p^2 w_{ii} + pq\,w_{ij}}{\bar w} = \frac{0.090 + 0.1785}{0.692} = 0.388
$$

where:
- $0.1785$ is half of the heterozygotes' weighted value, $0.357/2$.

$$
\Delta p = p_{t+1} - p = 0.388 - 0.300 = 0.088
$$

where:
- $\Delta p$ is the change in the frequency of $i$ in one generation.

**Part d. The drought.**

Every $W$ is cut in half: 20, 17, and 10. The relative fitnesses are still $20/20 = 1$, $17/20 = 0.85$, and $10/20 = 0.50$. Nothing in the equation changes, so $\Delta p$ is still $0.088$.

**What it means.** Tolerance rises by almost 9 percentage points in one generation, which is very fast because selection is strong ($jj$ loses half its fitness). The drought changes how many plants there are, but not which alleles they carry. Ecology sees $W$; evolution sees $w$.

> **Common mistake.** Forgetting to divide by $\bar w$. Without it you would get $p_{t+1} = 0.2685$, which says the *favored* allele went down. If a favored allele falls, look for a missing $\bar w$.

---

## Problem 2. Working backward from survivors

Biologists seed a predator-filled pond with 500 stickleback fry. Allele $i$ increases armor plating. They genotype all 500 fry, and months later genotype a random sample of 202 surviving adults.

| Genotype | Fry | Adults sampled |
|---|---|---|
| $ii$ | 80 | 40 |
| $ij$ | 240 | 108 |
| $jj$ | 180 | 54 |

**a.** Estimate the relative fitness (here, relative survival) of each genotype.

**b.** Estimate $s$ against $jj$.

**c.** How much did $p$ change?

**d.** Can you estimate each genotype's absolute survival from these data?

### Solution

**Part a. Compare after with before.**

*Why this step:* in Problem 1 we used $x' = x\,w/\bar w$ to go forward. Here we know $x$ and $x'$, so we rearrange it to go backward:

$$
\frac{x'}{x} = \frac{w}{\bar w}
$$

where:
- $x$ is a genotype's frequency before selection, and $x'$ is its frequency after.
- $\bar w$ is the same for all three genotypes, so the ratios $x'/x$ are in the same proportions as the fitnesses.

| Genotype | Before, $x$ | After, $x'$ | $x'/x$ | $w$ (divide by the largest) |
|---|---|---|---|---|
| $ii$ | $80/500 = 0.160$ | $40/202 = 0.198$ | 1.238 | $1.238/1.238 = 1.0$ |
| $ij$ | $240/500 = 0.480$ | $108/202 = 0.535$ | 1.114 | $1.114/1.238 = 0.9$ |
| $jj$ | $180/500 = 0.360$ | $54/202 = 0.267$ | 0.743 | $0.743/1.238 = 0.6$ |

**Part b. Selection coefficient.**

$$
s = 1 - w_{jj} = 1 - 0.6 = 0.4
$$

where:
- $s$ is the fitness lost by $jj$ compared with the best genotype.

**Part c. Change in allele frequency.**

$$
p_{\text{fry}} = 0.160 + \tfrac{1}{2}(0.480) = 0.400, \qquad p_{\text{adults}} = \frac{40 + 54}{202} = 0.465
$$

where:
- $54$ is half of the 108 heterozygous adults.

So $\Delta p = 0.465 - 0.400 = 0.065$.

**Part d. Absolute survival.**

No. The 202 adults are a *sample*, and we were never told how many adults survived in total. If 250 survived, or 400, the genotype *frequencies* would look the same. Frequencies tell you relative fitness only.

**What it means.** A $jj$ fry is 60% as likely to survive as an $ii$ fry. You can measure selection in the wild just by genotyping the same cohort before and after, even without following any individual.

> **Common mistake.** Reading fitness straight from the adult counts. Heterozygotes are the most common adults (108), but they are not the fittest. They were simply the most common fry. Always compare *after* with *before*.

---

# Lecture 04.1: The Rate of Selection

## Problem 3. Which population evolves fastest?

A cold-tolerance allele $i$ is favored in three lizard populations. Fitness is additive ($h = 1/2$) in all of them.

| Population | $p$ | $s$ |
|---|---|---|
| North | 0.05 | 0.10 |
| Middle | 0.50 | 0.02 |
| South | 1.00 | 0.50 |

**a.** Before calculating, predict which population evolves fastest.

**b.** Calculate $\Delta p$ for each one.

**c.** Explain the result using the two ingredients of selection.

### Solution

**Part a.** A tempting guess is South, because its $s$ is by far the largest. Let's test that.

**Part b.** With additive fitness, the bracket $\left[ph + q(1-h)\right]$ is always $1/2$, so

$$
\Delta p = \frac{\tfrac{1}{2}s\,pq}{\bar w}, \qquad \bar w = 1 - 2pq\,hs - q^2 s
$$

where:
- $pq$ is the amount of genetic variation.
- $\tfrac{1}{2}s$ is the average fitness advantage of one $i$ allele when $h = 1/2$.
- $\bar w$ is the mean fitness.

With $h = 1/2$, the mean fitness simplifies to $\bar w = 1 - qs$, because $pqs + q^2 s = qs(p + q) = qs$.

| Population | $pq$ | $\tfrac{1}{2}s$ | $\bar w = 1 - qs$ | $\Delta p$ |
|---|---|---|---|---|
| North | $0.05 \times 0.95 = 0.0475$ | 0.05 | $1 - 0.095 = 0.905$ | $0.0026$ |
| Middle | $0.50 \times 0.50 = 0.25$ | 0.01 | $1 - 0.010 = 0.990$ | $0.0025$ |
| South | $1.00 \times 0 = 0$ | 0.25 | $1 - 0 = 1$ | $0$ |

**Part c.** The speed of selection is variation times fitness difference.

- **South** has the strongest selection and no variation. Everyone is $ii$, so there is nothing to choose between.
- **North** has fairly strong selection and little variation.
- **Middle** has selection five times weaker than North, but about five times more variation. The two effects nearly cancel, so North and Middle evolve at almost the same speed.

**What it means.** You cannot judge how fast a population will adapt from the strength of selection alone. This is why losing genetic variation matters in conservation: a population like South can face intense selection and still be unable to respond at this locus.

> **Common mistake.** Reading $\Delta p = 0$ as "no selection." It can also mean "no variation," as here, or several forces cancelling out.

---

## Problem 4. Name that curve

The figure shows $\Delta p$ against $p$ for three genes. A favored allele $i$ has the same $s = 0.3$ at each gene. Only dominance differs: one favored allele is dominant ($h = 0$), one is additive ($h = 1/2$), and one is recessive ($h = 1$).

![Three unlabeled curves of delta p against p](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam1_solved_problems_figures/solved_mystery_delta_p.png)

**a.** Match curves A, B, and C to their dominance, and justify each match biologically.

**b.** Check your answer by calculating $\Delta p$ for the dominant and recessive cases at $p = 0.2$.

**c.** All three curves touch zero at both ends. Why?

### Solution

**Part a.** Look at the left side of the graph, where $i$ is rare. *Why there:* rare alleles are almost always in heterozygotes, so that is where dominance matters most.

- **C is dominant ($h = 0$).** It climbs steeply from the start, because heterozygotes already get the full benefit. It flattens on the right, because the last copies of $j$ hide in heterozygotes that are as fit as $ii$.
- **A is recessive ($h = 1$).** It is almost flat at the start, because heterozygotes get no benefit. It peaks late (near $p = 0.63$), once $ii$ homozygotes are common.
- **B is additive ($h = 1/2$).** It is nearly symmetric, with its peak near the middle (near $p = 0.46$).

**Part b.** Use the general equation with $p = 0.2$, $q = 0.8$, $pq = 0.16$:

$$
\Delta p = \frac{pq\,s\left[ph + q(1-h)\right]}{1 - 2pq\,hs - q^2 s}
$$

where:
- $s$ is the selection coefficient against $jj$.
- $h$ is the dominance coefficient of $j$: how much of the $jj$ cost a heterozygote pays.
- The denominator is $\bar w$.

For $h = 0$, the bracket is $q = 0.8$:

$$
\Delta p = \frac{(0.16)(0.3)(0.8)}{1 - 0 - (0.64)(0.3)} = \frac{0.0384}{0.808} = 0.048
$$

where:
- $0.64 = q^2$. Heterozygotes lose nothing, so the middle term of $\bar w$ is zero.

For $h = 1$, the bracket is $p = 0.2$:

$$
\Delta p = \frac{(0.16)(0.3)(0.2)}{1 - (0.32)(0.3) - (0.64)(0.3)} = \frac{0.0096}{0.712} = 0.013
$$

where:
- $0.32 = 2pq$. Heterozygotes now pay the full cost, so they lower $\bar w$ too.

At $p = 0.2$ curve C reads about 0.048 and curve A about 0.013, which confirms the match.

**Part c.** At $p = 0$ and $p = 1$ there is only one allele, so $pq = 0$ and $\Delta p = 0$ whatever the values of $s$ and $h$.

**What it means.** Dominance does not change *whether* $i$ wins, only *when* selection works best. A dominant allele is fast early and slow late. A recessive allele is slow early and fast late.

> **Common mistake.** Saying "selection is always fastest at $p = 0.5$ because $pq$ peaks there." That is only (approximately) true for additive fitness. The bracket also changes with $p$.

---

# Lecture 04.2: Odds and Sweep Time

## Problem 5. Herbicide resistance in a weed

Waterhemp is an annual weed with one generation per year. An herbicide-resistance allele $i$ is at $p_0 = 0.02$ in a field sprayed every year. Each copy of $i$ multiplies fitness by $1 + s$, with $s = 0.15$.

**a.** What are the starting odds of $i$, and what do they mean?

**b.** What is $p$ after 10 years?

**c.** How many years until $p = 0.50$? Until $p = 0.98$?

**d.** At year 10 a farmer says, "Resistance is still under 8%, so spraying is fine." Respond.

### Solution

**Part a. Convert to odds.**

*Why this step:* $\Delta p$ changes every generation, but selection multiplies the odds by the same factor each time. Odds turn a hard problem into compound interest.

$$
O_0 = \frac{p_0}{1 - p_0} = \frac{0.02}{0.98} = 0.0204
$$

where:
- $O_0$ is the starting odds of $i$: the number of $i$ copies for each $j$ copy. Here that is 1 resistant copy for every 49 susceptible copies.

**Part b. Grow the odds, then convert back.**

$$
O_{10} = O_0(1+s)^{10} = 0.0204 \times 1.15^{10} = 0.0204 \times 4.05 = 0.0826
$$

where:
- $(1+s)^{10}$ is the growth factor over 10 generations.

$$
p_{10} = \frac{O_{10}}{1 + O_{10}} = \frac{0.0826}{1.0826} = 0.076
$$

where:
- $p_{10}$ is the frequency of $i$ after 10 generations.

**Part c. Solve for time.**

*Why this step:* now we know the start and the end and want the number of multiplications in between, which is what logarithms count.

$$
t = \frac{\ln(O_1/O_0)}{\ln(1+s)}
$$

where:
- $O_1/O_0$ is the fold change in odds needed.
- $\ln(1+s)$ is the growth of the log odds per generation.

For $p_1 = 0.50$, the final odds are $O_1 = 1$, so the fold change is $1/0.0204 = 49$:

$$
t = \frac{\ln 49}{\ln 1.15} = \frac{3.892}{0.1398} = 27.8 \approx 28 \text{ years}
$$

where:
- $49$ is the fold change from odds of 1:49 to odds of 1:1.

For $p_1 = 0.98$, the final odds are $0.98/0.02 = 49$, so the fold change is $49 \times 49 = 2{,}401$:

$$
t = \frac{\ln 2{,}401}{\ln 1.15} = \frac{7.784}{0.1398} = 55.7 \approx 56 \text{ years}
$$

where:
- $2{,}401$ is the fold change from odds of 1:49 to odds of 49:1.

**Part d.** The farmer is reading the slow part of an S-shaped curve. The odds have already quadrupled in 10 years and will keep growing 15% per year. In about 18 more years resistance reaches 50%. A low frequency today does not mean selection is weak.

**What it means.** Going from 2% to 50% takes exactly as long as going from 50% to 98%, because both are a 49-fold change in odds. On the odds scale, selection never speeds up or slows down.

> **Common mistake.** Multiplying the *frequency* by $1.15$ each year. After 29 years that gives $0.02 \times 1.15^{29} = 1.15$, a frequency above 1, which is impossible. Only the odds compound.

---

## Problem 6. Estimating $s$ from a time series

A long-term study of field mustard finds that an early-flowering allele $i$ rose from $p = 0.10$ to $p = 0.30$ over 20 generations of repeated drought. Assume each copy of $i$ multiplies fitness by the same factor.

**a.** Estimate the per-allele advantage $s$.

**b.** Roughly what selection coefficient against $jj$ does this correspond to?

**c.** If the droughts continue, how many more generations until $p = 0.90$?

**d.** Give one other explanation for the rise, and say how you could test it.

### Solution

**Part a. Rearrange the odds equation for $s$.**

*Why this step:* we know the start, the end, and the time. The only unknown left in $O_t = O_0(1+s)^t$ is $s$.

First, the odds:

$$
O_0 = \frac{0.10}{0.90} = 0.111, \qquad O_{20} = \frac{0.30}{0.70} = 0.429
$$

where:
- $O_0$ and $O_{20}$ are the odds of $i$ at the start and after 20 generations.

The fold change is $0.4286/0.1111 = 3.857$. Now undo 20 multiplications by taking the 20th root:

$$
1 + s = \left(\frac{O_{20}}{O_0}\right)^{1/20} = 3.857^{1/20} = 1.070 \quad\Longrightarrow\quad s \approx 0.070
$$

where:
- $s$ is the fitness advantage of one copy of $i$.

**Part b.** A $jj$ plant is missing two copies of $i$, so

$$
s_{jj} \approx 2s \approx 0.14
$$

where:
- $s_{jj}$ is the selection coefficient against $jj$. The factor of 2 is an approximation that works when selection is weak.

**Part c.** Going from $p = 0.30$ (odds 0.429) to $p = 0.90$ (odds 9) is a fold change of $9/0.4286 = 21$:

$$
t = \frac{\ln 21}{\ln 1.0698} = \frac{3.045}{0.0675} \approx 45 \text{ generations}
$$

where:
- $1.0698$ is $1 + s$ before rounding.

**Part d.** Genetic drift, or gene flow from an early-flowering population, could also raise $p$. To test this, look at many neutral loci across the genome. Drift and gene flow affect all loci, so if $i$ changed far more than the neutral loci did, selection is the better explanation. Seeing the same rise in several independent populations would also support selection.

**What it means.** A 7% advantage per copy sounds small, but it tripled the frequency of the allele in 20 generations. Notice that the calculation *assumes* selection caused the change. The formula gives you an $s$ whether or not selection was really acting.

> **Common mistake.** Calculating $(0.30 - 0.10)/20 = 0.01$ and calling it $s$. That is the average $\Delta p$ per generation, not a selection coefficient.

---

## Problem 7. A new mutation, and a trap

A new mutation for thicker shells arises as a single copy in a population of $N = 20{,}000$ diploid marine snails. Crab predation favors it. Fitness is additive, and $jj$ snails have $s_{jj} = 0.04$.

**a.** About how long will the mutation take to sweep, assuming it is not lost by chance?

**b.** A classmate gets 530 generations. What did they do wrong?

**c.** Compare two other species, each with a new additive mutation. In which one does the sweep finish first?

| Species | $N$ | Per-allele $s$ |
|---|---|---|
| Rare snail | 5,000 | 0.05 |
| Abundant snail | 5,000,000 | 0.08 |

### Solution

**Part a. Convert $s$ first, then use the rule of thumb.**

*Why this step:* the sweep formula wants the advantage of **one** copy of $i$, but we were given the cost of being $jj$. For additive fitness, $s \approx s_{jj}/2 = 0.02$.

$$
t \approx \frac{2\ln(2N)}{s} = \frac{2\ln(40{,}000)}{0.02} = \frac{2(10.60)}{0.02} \approx 1{,}060 \text{ generations}
$$

where:
- $2N = 40{,}000$ is the number of gene copies in the population.
- $s = 0.02$ is the per-allele advantage.

**Part b.** They plugged in $s_{jj} = 0.04$ directly: $2(10.60)/0.04 = 530$. Doubling $s$ halves the time, so this trap always makes the sweep look twice as fast as it is.

**Part c.**

$$
t_{\text{rare}} \approx \frac{2\ln(10^4)}{0.05} = \frac{2(9.21)}{0.05} \approx 368, \qquad t_{\text{abundant}} \approx \frac{2\ln(10^7)}{0.08} = \frac{2(16.12)}{0.08} \approx 403
$$

where:
- $10^4$ and $10^7$ are the values of $2N$ for the two species.

The rare snail finishes slightly sooner, even though its selection is weaker. In the abundant snail the allele has a longer way to go, from 1 copy in 10 million instead of 1 in 10 thousand.

**What it means.** A population 1,000 times larger needs only 1.75 times more log distance ($16.12/9.21$), because compound growth covers distance quickly. Here that was just enough to offset selection that is 1.6 times stronger.

One caution: this compares sweeps that have already started. A large population produces new mutations more often, so it may *begin* adapting sooner.

> **Common mistake.** Concluding that population size matters as much as selection. It took a 1,000-fold difference in $N$ to offset a 1.6-fold difference in $s$.

---

# Lecture 05: Dominance

## Problem 8. Same coat color, different dominance

In pocket mice, allele $i$ gives dark fur and allele $j$ gives pale fur. Both $ii$ and $ij$ mice look equally dark. Researchers measure absolute fitness on two dark lava flows.

| Genotype | Coat | $W$, Lava flow 1 | $W$, Lava flow 2 |
|---|---|---|---|
| $ii$ | dark | 8.0 | 5.0 |
| $ij$ | dark | 7.6 | 4.1 |
| $jj$ | pale | 6.0 | 4.0 |

**a.** Calculate $s_{jj}$ and $h$ for each lava flow, and describe the dominance of $i$ for fitness.

**b.** Dark fur is dominant in both places. Why isn't $h$ zero?

**c.** Allele $i$ first appears at $p = 0.01$ on each flow. Calculate $\Delta p$. On which flow does it spread faster, and is the reason $s_{jj}$ or $h$?

### Solution

**Part a. Rescale, then locate the heterozygote.**

*Why this step:* $h$ asks how far down the heterozygote falls on the way from $ii$ to $jj$, so we need all three fitnesses on the same scale.

$$
s_{jj} = 1 - w_{jj}, \qquad h = \frac{w_{ii} - w_{ij}}{w_{ii} - w_{jj}}
$$

where:
- $s_{jj}$ is the fitness cost of being $jj$.
- $h$ is the fraction of that cost paid by the heterozygote.

| | $w_{ii}$ | $w_{ij}$ | $w_{jj}$ | $s_{jj}$ | $h$ |
|---|---|---|---|---|---|
| Flow 1 | 1 | $7.6/8 = 0.95$ | $6/8 = 0.75$ | 0.25 | $0.05/0.25 = 0.2$ |
| Flow 2 | 1 | $4.1/5 = 0.82$ | $4/5 = 0.80$ | 0.20 | $0.18/0.20 = 0.9$ |

On flow 1, heterozygotes pay only 20% of the cost, so $i$ is **partially dominant** for fitness. On flow 2 they pay 90% of it, so $i$ is **partially recessive**.

**Part b.** Dominance for *coat color* and dominance for *fitness* are different things. Fitness adds up everything a genotype affects, not just fur. For example, if the gene also affected metabolism or disease resistance, heterozygotes could look exactly like $ii$ and still survive or reproduce less well. And because fitness depends on the environment, $h$ can differ between places.

**Part c. Selection on a rare allele.**

$$
\Delta p = \frac{pq\,s_{jj}\left[ph + q(1-h)\right]}{1 - 2pq\,h\,s_{jj} - q^2 s_{jj}}
$$

where:
- $pq = 0.01 \times 0.99 = 0.0099$ on both flows.
- $q(1-h)$ dominates the bracket, because $q \approx 1$ and $p$ is tiny.

| | Bracket $ph + q(1-h)$ | $\bar w$ | $\Delta p$ |
|---|---|---|---|
| Flow 1 | $0.002 + 0.792 = 0.794$ | 0.754 | $\dfrac{0.0099 \times 0.25 \times 0.794}{0.754} = 0.0026$ |
| Flow 2 | $0.009 + 0.099 = 0.108$ | 0.800 | $\dfrac{0.0099 \times 0.20 \times 0.108}{0.800} = 0.00027$ |

Allele $i$ spreads about **10 times faster** on flow 1. The two values of $s_{jj}$ differ by a factor of only 1.25, but the brackets differ by a factor of about 7. The main reason is $h$.

**What it means.** While an allele is rare, nearly every copy is in a heterozygote, so the heterozygote's fitness sets the pace. Two populations with nearly the same $s_{jj}$ can adapt at very different speeds.

> **Common mistake.** Reading dominance from what the animals look like. In this course, $h$ always comes from fitness.

---

## Problem 9. Reading two trajectories

Two island populations of a wildflower are switched to the same new pollinator. In each, a favored allele $i$ starts at $p_0 = 0.05$ with $s_{jj} = 0.15$. In one population $i$ is dominant. In the other it is recessive.

![Two unlabeled trajectories of a favored allele](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam1_solved_problems_figures//solved_mystery_trajectories.png)

**a.** Which population has the dominant allele?

**b.** At $p = 0.05$, what fraction of all $i$ copies are in heterozygotes? Use this to explain the start of both curves.

**c.** A biologist samples both islands at generation 40 and concludes that selection is acting only in Population 1. Evaluate this conclusion.

**d.** The curves cross at about generation 145. Why does the early leader fall behind?

### Solution

**Part a.** Population 1. It rises immediately and then crawls toward fixation, the signature of a **dominant** favored allele. Population 2 stays flat for a long time and then shoots up, the signature of a **recessive** one.

**Part b. Where are the copies?**

*Why this step:* selection acts on genotypes, so we need to know which genotypes carry the $i$ copies. Heterozygotes have frequency $2pq$, and half of their alleles are $i$, so they hold $pq$ of the $i$ copies out of a total of $p$:

$$
\text{fraction of } i \text{ copies in heterozygotes} = \frac{pq}{p} = q = 0.95
$$

where:
- $pq$ is the frequency of $i$ copies found in $ij$ plants.
- $p$ is the frequency of all $i$ copies.

So 95% of the copies are in $ij$ plants. If $i$ is dominant, those plants have the full advantage and selection acts on every copy. If $i$ is recessive, those plants have no advantage, and selection acts on only the 5% of copies in $ii$ plants.

**Part c.** The conclusion is wrong. At generation 40 the dominant allele has reached about 0.72, while the recessive one has only gone from 0.05 to about 0.07. Sampling error could easily hide a change that small. But selection is just as strong in Population 2 ($s_{jj} = 0.15$ in both). "No visible change" is not the same as "no selection."

**Part d.** Late in the sweep the situation flips: now $j$ is the rare allele, and its copies are mostly in heterozygotes.

- In **Population 1**, $ij$ plants are as fit as $ii$. The remaining $j$ copies are hidden, so $p$ creeps from 0.94 at the crossing to only 0.96 by generation 200.
- In **Population 2**, $ij$ plants are as unfit as $jj$. Every remaining $j$ copy is exposed and quickly removed, so $i$ goes essentially to fixation.

**What it means.** The rare allele is always the one living in heterozygotes. Ask what heterozygotes experience and you can predict both ends of any trajectory.

> **Common mistake.** Thinking "dominant" means "will take over completely and fastest." A dominant favored allele is the fastest to become *common*, but the slowest to become *fixed*.

---

## Problem 10. A hidden lethal allele in a dog breed

A dog breed carries a fully recessive lethal allele $j$: $jj$ puppies die before breeding, and $ij$ dogs are completely healthy. The current frequency is $q_0 = 0.10$. Assume random mating.

**a.** What fraction of puppies are affected, and what fraction are carriers?

**b.** With natural selection alone, how many generations until $q = 0.01$?

**c.** What fraction of $j$ copies are in healthy carriers at $q = 0.10$? At $q = 0.01$? Use this to explain why removal slows down.

**d.** A DNA test now identifies carriers. What would happen if breeders used only $ii$ dogs, and why is this so much faster? What might it cost?

### Solution

**Part a. Hardy-Weinberg among newborn puppies.**

$$
q^2 = 0.10^2 = 0.01, \qquad 2pq = 2(0.90)(0.10) = 0.18
$$

where:
- $q^2$ is the frequency of affected ($jj$) puppies: 1 in 100.
- $2pq$ is the frequency of carriers ($ij$): 18 in 100.

There are 18 healthy carriers for every affected puppy.

**Part b. Use the recessive lethal shortcut.**

*Why this formula:* it applies only when $s_{jj} = 1$ and $h = 0$, which is exactly this case.

$$
\frac{1}{q_t} = \frac{1}{q_0} + t \quad\Longrightarrow\quad t = \frac{1}{q_t} - \frac{1}{q_0} = \frac{1}{0.01} - \frac{1}{0.10} = 100 - 10 = 90 \text{ generations}
$$

where:
- $q_0$ is the starting frequency, and $q_t$ is the frequency after $t$ generations.

**Part c.** By the same logic as Problem 9, the fraction of $j$ copies in heterozygotes is $pq/q = p$.

- At $q = 0.10$: $p = 0.90$, so 90% of $j$ copies are in healthy carriers.
- At $q = 0.01$: $p = 0.99$, so 99% are.

Selection can only remove copies in $jj$ puppies. As $j$ gets rarer, a smaller share of its copies is exposed, so removal slows down.

**Part d.** If only $ii$ dogs breed, no $j$ allele is passed on, and $q$ falls to 0 in **one generation**. The test lets breeders "see" the 90% of copies that natural selection cannot.

The cost is that about 18% of the breed's healthy dogs would be excluded from breeding at once. That shrinks the breeding population and removes variation at the rest of the genome, which can increase inbreeding and bring out *other* recessive alleles. A common compromise is to breed carriers only to $ii$ dogs. That produces no affected puppies and keeps more variation.

**What it means.** The strongest possible selection against $jj$ ($s_{jj} = 1$) is still weak against the *allele*, because the allele is hidden in heterozygotes.

> **Common mistake.** Assuming a lethal allele must disappear quickly. Lethality describes what happens to $jj$ individuals, not to $j$ copies.

---

# Lecture 06: Mutation-Selection Balance

## Problem 11. How weak is mutation?

In a wildflower, the functional pigment allele $i$ mutates to a white-flower allele $j$ at rate $\mu = 4 \times 10^{-6}$ per generation. Back mutation happens at rate $\nu = 1 \times 10^{-6}$. Currently $p = 0.90$.

**a.** If mutation were the only force, what would the equilibrium frequency of $i$ be?

**b.** How much does mutation change $p$ this generation?

**c.** Suppose bees prefer colored flowers, giving $s = 0.01$ against $jj$ with additive fitness. Compare the change due to selection with the change due to mutation.

### Solution

**Part a. Mutation equilibrium.**

$$
\hat p = \frac{\nu}{\mu + \nu} = \frac{1 \times 10^{-6}}{4 \times 10^{-6} + 1 \times 10^{-6}} = \frac{1}{5} = 0.20
$$

where:
- $\hat p$ is the equilibrium frequency of $i$ under mutation alone.
- $\mu$ is the forward rate ($i \rightarrow j$), and $\nu$ is the back rate ($j \rightarrow i$).

*Sense check:* mutation away from $i$ is four times more common than mutation toward it, so $j$ ends up four times more common than $i$ (0.80 against 0.20).

**Part b. One generation of mutation.**

*Why this step:* some $i$ copies are lost to forward mutation, and some are gained from back mutation. The change is gains minus losses:

$$
\Delta p_{\text{mutation}} = \nu q - \mu p = (1 \times 10^{-6})(0.10) - (4 \times 10^{-6})(0.90) = -3.5 \times 10^{-6}
$$

where:
- $\nu q$ is the share of gene copies that mutate from $j$ to $i$.
- $\mu p$ is the share that mutate from $i$ to $j$.

**Part c. One generation of weak selection.** With $h = 1/2$ and $\bar w = 1 - qs = 0.999$:

$$
\Delta p_{\text{selection}} = \frac{\tfrac{1}{2}s\,pq}{\bar w} = \frac{(0.005)(0.09)}{0.999} = 4.5 \times 10^{-4}
$$

where:
- $pq = 0.90 \times 0.10 = 0.09$ is the genetic variation.
- $\tfrac{1}{2}s = 0.005$ is the average advantage of an $i$ allele.

Selection is about $(4.5 \times 10^{-4}) / (3.5 \times 10^{-6}) \approx 130$ times stronger than mutation here, and in the opposite direction. The frequency of $i$ goes up.

**What it means.** Mutation is pulling $p$ toward 0.20, but it takes on the order of $1/(\mu+\nu) = 200{,}000$ generations to get there. Even a 1% fitness difference overwhelms it. Mutation matters because it *supplies* variation, not because it moves common alleles.

> **Common mistake.** Concluding that mutation never matters. When $j$ is rare, selection against it becomes very weak too, and then the two can balance. That is the next problem.

---

## Problem 12. Albino seedlings

In a maize relative, loss-of-function mutations in a chlorophyll gene produce allele $j$. Seedlings that are $jj$ are white and die ($s_{jj} = 1$). The mutation rate to $j$ is $\mu = 2.5 \times 10^{-5}$ per generation.

**a.** If $j$ is fully recessive, find $\hat q$, the frequency of albino seedlings, and the frequency of carriers.

**b.** Now suppose carriers grow slightly less well, with $h = 0.02$. Find the new $\hat q$ and compare.

**c.** Calculate the mutation load in both cases. Why is the load larger in the case where the allele is rarer?

### Solution

**Part a. Fully recessive, so use the square root.**

*Why this formula:* with $h = 0$, selection sees only $jj$ plants, so it removes $s_{jj}q^2$ per generation. Setting that equal to the input $\mu$ and solving for $q$ gives a square root.

$$
\hat q = \sqrt{\frac{\mu}{s_{jj}}} = \sqrt{\frac{2.5 \times 10^{-5}}{1}} = 0.005
$$

where:
- $\hat q$ is the equilibrium frequency of the harmful allele.
- $\mu$ is the mutation rate to $j$.
- $s_{jj}$ is the selection coefficient against $jj$.

Then:

- Albino seedlings: $\hat q^2 = 0.005^2 = 2.5 \times 10^{-5}$, or 1 in 40,000.
- Carriers: $2\hat p\hat q = 2(0.995)(0.005) = 0.00995$, or about 1 in 100.

Carriers are about 400 times more common than albinos.

**Part b. Partly expressed in carriers, so no square root.**

*Why the formula changes:* selection now acts on heterozygotes, where almost all copies are. It removes about $h\,s_{jj}\,q$ per generation, with $q$ instead of $q^2$.

$$
\hat q \approx \frac{\mu}{h\,s_{jj}} = \frac{2.5 \times 10^{-5}}{0.02 \times 1} = 0.00125
$$

where:
- $h\,s_{jj} = 0.02$ is the fitness cost to a carrier.

*Check the approximation:* it needs $h\,s_{jj}$ to be much larger than $\hat q\,s_{jj}$. Here $0.02$ is 16 times larger than $0.00125$, so it is fine.

A cost to carriers of just 2% makes the allele **4 times rarer** ($0.005/0.00125$) and albino seedlings about 16 times rarer.

**Part c. Mutation load.**

$$
L = 1 - \bar w \approx \begin{cases} \mu = 2.5 \times 10^{-5} & \text{fully recessive} \cr 2\mu = 5.0 \times 10^{-5} & \text{partially dominant} \end{cases}
$$

where:
- $L$ is the drop in mean fitness caused by the harmful allele at equilibrium.

The load depends on how many copies each selective death removes. When $j$ is recessive, each death is a $jj$ seedling and removes **two** copies of $j$. When $j$ is partially dominant, almost every death is a carrier and removes only **one**. Mutation supplies the same number of copies in both cases, so removing them one at a time takes twice as many deaths.

**What it means.** A small effect in carriers matters more to the allele's fate than a lethal effect in homozygotes, because carriers are where the copies are.

> **Common mistake.** Using the square root when $h \gt 0$. Check $h$ first. If heterozygotes pay a cost much larger than $\hat q\,s_{jj}$, use $\mu/(h\,s_{jj})$.

---

## Problem 13. One tap, two drains

Two genes in the same species receive harmful, fully recessive mutations at the same rate, $\mu = 9 \times 10^{-6}$. The figure shows what mutation adds and what selection removes each generation.

![Mutation input against selection output for two genes](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam1_solved_problems_figures//solved_two_drains.png)

**a.** Read $\hat q$ for each gene from the graph. Which gene has the more harmful allele?

**b.** Use your answer to calculate $s_{jj}$ for each gene.

**c.** Both genes are currently at $q = 0.02$. Which way will $q$ move at each one?

**d.** In an island population of 60 lizards, an unrelated fully recessive allele with $s_{jj} = 0.4$ is found at $q = 0.03$. Its mutation rate is about $10^{-6}$. Is mutation-selection balance a good explanation?

### Solution

**Part a. Equilibrium is where input equals output.**

The dashed line (tap) crosses the Gene 1 curve at $\hat q = 0.01$ and the Gene 2 curve at $\hat q = 0.03$. Gene 1 has the more harmful allele: its removal curve is steeper, so selection balances mutation while the allele is still rare.

**Part b.** Rearrange $\hat q = \sqrt{\mu/s_{jj}}$ by squaring both sides:

$$
s_{jj} = \frac{\mu}{\hat q^2}
$$

where:
- $\hat q$ is the equilibrium read from the graph.
- $\mu$ is the mutation rate.

$$
\text{Gene 1: } \frac{9 \times 10^{-6}}{0.01^2} = 0.09, \qquad \text{Gene 2: } \frac{9 \times 10^{-6}}{0.03^2} = 0.01
$$

where:
- the two values are $s_{jj}$ for each gene. Selection is 9 times stronger at Gene 1, but $\hat q$ is only 3 times lower, because of the square root.

**Part c.** At $q = 0.02$, compare each curve with the dashed line at $9 \times 10^{-6}$.

- **Gene 1:** selection removes $0.09 \times 0.02^2 = 36 \times 10^{-6}$, more than mutation adds. So $q$ **falls** toward 0.01.
- **Gene 2:** selection removes $0.01 \times 0.02^2 = 4 \times 10^{-6}$, less than mutation adds. So $q$ **rises** toward 0.03.

Both move toward their own equilibrium, which is what makes each equilibrium stable.

**Part d. Compare prediction with observation.**

$$
\hat q = \sqrt{\frac{10^{-6}}{0.4}} = 0.0016
$$

where:
- $\hat q$ is the frequency expected if only mutation and selection were acting.

The observed 0.03 is about 19 times higher. To maintain $q = 0.03$ by mutation alone, the mutation rate would have to be $\mu = s_{jj}q^2 = 0.4 \times 0.03^2 = 3.6 \times 10^{-4}$, hundreds of times higher than its real value. So mutation-selection balance is a poor explanation.

Better candidates:

- **Drift or a founder effect.** In 60 lizards there are 120 gene copies, so $q = 0.03$ is only about 4 copies. A few lucky copies among the founders would be enough. This is the most likely explanation in such a small population.
- **Heterozygote advantage,** if carriers have some benefit.
- **A recent change in the environment,** if the allele used to be less harmful.

**What it means.** The balance equation is useful even when it fails. A large mismatch tells you that another force is involved.

> **Common mistake.** Deciding that a common harmful allele "must not be very harmful." Always check whether the population is large enough, and old enough, to be near equilibrium.

---

# Lecture 07: LD and Recombination

## Problem 14. Measuring LD in butterflies

Two loci affect wing pattern in a butterfly: locus $\alpha$ (band color) and locus $\beta$ (spot size). Researchers phase 200 chromosomes.

| Haplotype | Count |
|---|---|
| $\alpha_i\beta_i$ | 110 |
| $\alpha_i\beta_j$ | 10 |
| $\alpha_j\beta_i$ | 30 |
| $\alpha_j\beta_j$ | 50 |

**a.** Calculate the haplotype and allele frequencies.

**b.** Calculate $D$ in two ways.

**c.** Calculate $D'$ and $r^2$.

**d.** Someone swaps the names of the alleles at locus $\beta$, so $\beta_i$ becomes $\beta_j$ and the other way around. What happens to $D$ and $r^2$?

### Solution

**Part a. Count, then add.**

Divide each count by 200:

$$
y_1 = 0.55, \qquad y_2 = 0.05, \qquad y_3 = 0.15, \qquad y_4 = 0.25
$$

where:
- $y_1$, $y_2$, $y_3$, $y_4$ are the frequencies of $\alpha_i\beta_i$, $\alpha_i\beta_j$, $\alpha_j\beta_i$, $\alpha_j\beta_j$.

*Why this step:* an allele's frequency is the sum of all haplotypes that carry it.

$$
p_\alpha = y_1 + y_2 = 0.60, \qquad p_\beta = y_1 + y_3 = 0.70
$$

where:
- $p_\alpha$ is the frequency of $\alpha_i$, so $q_\alpha = 0.40$.
- $p_\beta$ is the frequency of $\beta_i$, so $q_\beta = 0.30$.

**Part b. Observed minus expected.**

$$
D = y_1 - p_\alpha p_\beta = 0.55 - (0.60)(0.70) = 0.55 - 0.42 = 0.13
$$

where:
- $p_\alpha p_\beta = 0.42$ is the frequency of $\alpha_i\beta_i$ we would expect if the loci were independent.

Check with all four haplotypes:

$$
D = y_1 y_4 - y_2 y_3 = (0.55)(0.25) - (0.05)(0.15) = 0.1375 - 0.0075 = 0.13
$$

where:
- $y_1 y_4$ is the product of the coupling haplotypes.
- $y_2 y_3$ is the product of the repulsion haplotypes.

The two agree. $D$ is positive, so $\alpha_i$ tends to travel with $\beta_i$.

**Part c. Put $D$ on a scale.**

*Why this step:* 0.13 means little until we know how large $D$ *could* be with these allele frequencies. Because $D \gt 0$,

$$
D_{\max} = \min(p_\alpha q_\beta,\; q_\alpha p_\beta) = \min(0.18,\; 0.28) = 0.18
$$

where:
- $D_{\max}$ is the largest $D$ possible with these allele frequencies.

$$
D' = \frac{D}{D_{\max}} = \frac{0.13}{0.18} = 0.72
$$

where:
- $D'$ is the fraction of the maximum possible association.

$$
r^2 = \frac{D^2}{p_\alpha q_\alpha p_\beta q_\beta} = \frac{0.0169}{(0.60)(0.40)(0.70)(0.30)} = \frac{0.0169}{0.0504} = 0.34
$$

where:
- $r^2$ is the squared correlation between the alleles at the two loci.

**Part d. Relabeling.** The haplotype that used to be $\alpha_i\beta_j$ is now called $\alpha_i\beta_i$, so $y_1 = 0.05$, and $p_\beta = 0.30$:

$$
D = 0.05 - (0.60)(0.30) = -0.13
$$

where:
- the minus sign means that $\alpha_i$ now tends to travel with the allele *called* $\beta_j$.

The size of $D$ is the same and only the sign flips. $r^2$ does not change, because $D$ is squared.

**What it means.** LD is 72% of the maximum possible, and band color statistically explains about a third of the variation in spot size alleles. For example, 70% of all chromosomes carry $\beta_i$, but among chromosomes with $\alpha_i$ it is $0.55/0.60 = 0.92$, or 92%. Knowing one locus improves your guess about the other, but does not make it certain.

> **Common mistake.** Treating the sign of $D$ as "good" or "bad," or as a sign of selection. It depends only on which alleles you chose to call $i$.

---

## Problem 15. Dating a mutation with two clocks

A shell-color mutation in a land snail arose on a single chromosome, so it started in complete LD with its neighbors ($D' = 1$). Assume its frequency and those of the markers have stayed roughly constant, so that $D'$ decays at the same rate as $D$. Today, researchers measure two markers.

| Marker | Recombination fraction $\rho$ | $D'$ today |
|---|---|---|
| Marker 1 | 0.01 | 0.55 |
| Marker 2 | 0.04 | 0.09 |

**a.** Estimate the age of the mutation from each marker.

**b.** Do the two clocks agree? Why does this matter?

**c.** What is the half-life of LD for each marker?

**d.** Which kind of marker would you use to date a mutation about 2,000 generations old: $\rho = 0.0005$ or $\rho = 0.04$?

### Solution

**Part a. Run the decay equation backward.**

*Why this step:* recombination removes a fixed fraction $\rho$ of the LD each generation. If we know how much is left, we can count the generations.

$$
D_t = D_0(1-\rho)^t \quad\Longrightarrow\quad t = \frac{\ln f}{\ln(1-\rho)}
$$

where:
- $f = D_t/D_0$ is the fraction of LD remaining. The starting $D'$ is 1, so $f$ is simply today's $D'$.
- $\rho$ is the recombination fraction between the mutation and the marker.
- $t$ is the number of generations.

$$
\text{Marker 1: } t = \frac{\ln 0.55}{\ln 0.99} = \frac{-0.598}{-0.01005} \approx 59, \qquad \text{Marker 2: } t = \frac{\ln 0.09}{\ln 0.96} = \frac{-2.408}{-0.0408} \approx 59
$$

where:
- both answers are in generations.

**Part b.** Yes, both give about 59 generations. This matters because each estimate relies on assumptions: a single origin, random mating, and no other force creating LD. If, for example, the mutation had arisen several times or populations had recently mixed, two markers with different recombination rates would often disagree. Agreement does not prove the assumptions, but it supports them.

**Part c. Half-life.** Set $f = 0.5$:

$$
t_{1/2} \approx \frac{0.693}{\rho}: \qquad \text{Marker 1: } \frac{0.693}{0.01} \approx 69, \qquad \text{Marker 2: } \frac{0.693}{0.04} \approx 17
$$

where:
- $t_{1/2}$ is the number of generations for LD to fall by half.

*Sense check:* 59 generations is a bit less than one half-life for Marker 1, so slightly more than half of its LD should remain (0.55, correct). It is about 3.4 half-lives for Marker 2, so about $0.5^{3.4} \approx 0.09$ should remain (correct).

**Part d.** Use $\rho = 0.0005$. After 2,000 generations it retains $(1-0.0005)^{2000} \approx 0.37$ of its LD, which is easy to measure. With $\rho = 0.04$, the remaining LD would be $0.96^{2000}$, which is zero for any practical purpose.

**What it means.** Each marker is a clock running at a different speed. Loose markers time recent events, and tight markers time old ones.

> **Common mistake.** Dropping the minus sign or using $\ln(\rho)$ instead of $\ln(1-\rho)$. Both logs are negative here, so $t$ must come out positive.

---

## Problem 16. Right or wrong?

Decide whether each statement is right or wrong, and defend your answer in two or three sentences.

**a.** "These two SNPs are on the same chromosome, 500 base pairs apart, so they must be in LD."

**b.** "These two genes are on different chromosomes and in strong LD, so there must be a genotyping error."

**c.** "$D = 0$ between these loci, so there is no recombination between them."

**d.** "This SNP has the strongest association with height in our GWAS, so it is the variant that affects height."

### Solution

**Part a. Wrong.** This confuses **physical linkage**, a property of chromosomes, with **LD**, a property of populations. Close loci lose LD slowly, so they are *often* in LD. But given enough generations, recombination brings even close neighbors to linkage equilibrium. They need not have been strongly associated in the first place either, for example if the two mutations are at very different frequencies.

**Part b. Wrong.** LD between chromosomes can be real. Recent mixing of two populations with different allele frequencies creates LD between *any* loci that differ between them, even unlinked ones. It would be short-lived, because with $\rho = 0.5$ the LD halves every generation once mating is random. So strong LD here suggests the mixing is very recent or still going on.

**Part c. Wrong, and nearly backward.** $D = 0$ means that the alleles are combined at random, which is what recombination eventually *produces*. If there were no recombination, any LD that arose would not be broken down. $D$ measures an association at one moment. It is not a measurement of $\rho$.

**Part d. Not established.** The SNP may simply be in high LD with the true causal variant, a "tag" for its neighborhood. The GWAS points to a region. Finding the causal variant takes further work, such as testing the other variants in the region, using a population with shorter LD blocks, or doing functional experiments.

**What it means.** Most mistakes about LD come from treating it as a fixed fact about the chromosome. It is a historical record: it depends on what happened to the population and how long ago.

---

# Lecture 08: Footprints of Sweeps

## Problem 17. How wide is the valley?

A beneficial additive mutation (per-allele $s = 0.05$) sweeps from a single copy in a population of $N = 50{,}000$ fish. The recombination rate is 1 cM per Mb, which means $\rho = 10^{-8}$ per base pair.

**a.** How long does the sweep take?

**b.** What fraction of the original diversity remains 10 kb, 50 kb, and 500 kb from the selected site?

**c.** At what distance does half of the diversity remain?

**d.** The same sweep happens in a region where recombination is five times lower. What fraction of diversity remains at 500 kb? Explain why.

### Solution

**Part a. Sweep time.** The $s$ given is already per allele, so no conversion is needed:

$$
t_{\text{sweep}} \approx \frac{2\ln(2N)}{s} = \frac{2\ln(100{,}000)}{0.05} = \frac{2(11.51)}{0.05} \approx 461 \text{ generations}
$$

where:
- $2N = 100{,}000$ is the number of gene copies.
- $s$ is the per-allele advantage.

**Part b. Distance to $\rho$, then $\rho$ to diversity.**

*Why this step:* a neutral site keeps its variation only if recombination separates it from the beneficial allele during the sweep. The farther away it is, the more chances it has.

$$
\frac{\pi}{\pi_0} \approx 1 - e^{-\rho\,t_{\text{sweep}}}
$$

where:
- $\pi/\pi_0$ is the fraction of the original nucleotide diversity that remains.
- $\rho$ is the recombination fraction between the neutral site and the selected site: distance in base pairs $\times\, 10^{-8}$.
- $e^{-\rho\,t_{\text{sweep}}}$ is roughly the chance of *not* recombining during the sweep.

| Distance | $\rho$ | $\rho\,t_{\text{sweep}}$ | $\pi/\pi_0$ |
|---|---|---|---|
| 10 kb | 0.0001 | 0.046 | 0.045 |
| 50 kb | 0.0005 | 0.230 | 0.21 |
| 500 kb | 0.005 | 2.303 | 0.90 |

**Part c. Set the remaining diversity to one half.** Then $e^{-\rho\,t_{\text{sweep}}} = 0.5$, so $\rho\,t_{\text{sweep}} = \ln 2 = 0.693$:

$$
\rho = \frac{0.693}{461} = 0.0015 \quad\Longrightarrow\quad \text{distance} = \frac{0.0015}{10^{-8}} = 150{,}000 \text{ bp} = 150 \text{ kb}
$$

where:
- $\rho$ is the recombination fraction at which half of the diversity survives.

**Part d.** Now $\rho$ at 500 kb is $0.005/5 = 0.001$:

$$
\frac{\pi}{\pi_0} \approx 1 - e^{-(0.001)(461)} = 1 - e^{-0.461} = 0.37
$$

where:
- $0.001$ is the recombination fraction at 500 kb in the low-recombination region.

Diversity at 500 kb drops from 90% to 37%. The sweep lasted just as long, but there were five times fewer crossovers per base pair, so more of the chromosome was dragged along. The whole valley is five times wider.

**What it means.** The valley's width records a race between selection and recombination. It means you cannot read the strength of selection from the width alone: a wide valley may reflect strong selection or a region with little recombination.

> **Common mistake.** Getting the formula upside down. At the selected site $\rho = 0$, so $1 - e^0 = 0$: *no* diversity remains. If your formula gives 1 at the selected site, you calculated the diversity lost.

---

## Problem 18. Three genome scans

You measure nucleotide diversity around a gene for pesticide detoxification in three beetle populations. All three have the same recombination rate and population size history except where the data suggest otherwise. The dashed line is the average for the species. The curves are stylized.

![Diversity along the chromosome in three populations](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam1_solved_problems_figures//solved_three_scans.png)

You also check the rest of the genome. Populations A and B are near the dashed line everywhere else. Population C is at the same low level on every chromosome.

**a.** Interpret each population.

**b.** Compare selection in A and B.

**c.** What other footprint would you look for to support your interpretation of A and B?

**d.** Below are six chromosomes sampled near the gene before spraying began, and six sampled from each of two other populations, D and E, after resistance swept. (The selected site itself is just outside this window. All chromosomes in D and E now carry the resistance allele.) Which sweep was hard and which was soft?

```text
Before spraying:         Population D:            Population E:
A C G T T G C A C A      A C G T T G C A C A      A C G T T G C A C A
G C A T T A C A C A      A C G T T G C A C A      A C G T T G C A C A
A T G T C G C G C A      A C G T T G C A C A      A C G T T G C A C A
G C G T T G T A C A      A C G T T G C A C A      G C A T T A C A C A
A C A T C G C A C A      A C G T T G C A C A      G C A T T A C A C A
A T G T T A C G C A      A C G T T G C A C G      G C A T T A C A C A
```

### Solution

**Part a.** *The key question is whether the loss of diversity is local or genome-wide.* Selection at one gene affects its neighborhood. Demography affects every chromosome.

- **A and B: recent selective sweeps.** Diversity falls to almost zero at the gene and recovers with distance, while the rest of the genome is normal.
- **C: most likely a population bottleneck.** Diversity is low everywhere and there is no valley centered on the gene.

**Part b.** The valley in B is much wider. With the same recombination rate and population size, a wider valley means a **faster sweep**, and so stronger selection: there was less time for recombination to rescue nearby variation.

**Part c.** Any of these, as long as it appears *around the gene* and not across the genome:

- **Long shared haplotypes** among carriers of the resistance allele.
- **Elevated LD** near the gene.
- **A distorted site frequency spectrum:** too many rare variants (new mutations on the swept background), plus some derived variants at high frequency.

**Part d. Measure the diversity.** *Why this step:* a hard sweep leaves one haplotype and a soft sweep leaves several, so diversity should differ. Count the differences between every pair of chromosomes. Six chromosomes make $6 \times 5/2 = 15$ pairs, and each has 10 sites:

$$
\pi = \frac{\text{total differences over all pairs}}{(\text{number of pairs}) \times (\text{number of sites})}
$$

where:
- $\pi$ is the average proportion of sites that differ between two sequences.

| Sample | Total differences | $\pi$ | Common haplotypes |
|---|---|---|---|
| Before | 53 | $53/150 = 0.353$ | None, all six differ |
| Population D | 5 | $5/150 = 0.033$ | One |
| Population E | 27 | $27/150 = 0.180$ | Two |

- **D is a hard sweep.** A single haplotype took over, and diversity fell by about 90%. The one difference (a final G on the last chromosome, giving 5 pairs with 1 difference each) is absent from the pre-spray sample. It looks like a new mutation that arose after the sweep, the kind that creates an excess of rare variants.
- **E is a soft sweep.** Resistance rose on two different haplotypes, and both match chromosomes in the pre-spray sample. The haplotypes differ at 3 sites, and $3 \times 3 = 9$ pairs compare one with the other, giving $9 \times 3 = 27$ differences. About half of the diversity survived.

**What it means.** In E, resistance was either already present on more than one background or arose more than once. The population adapted just as completely as D did, but a scan that looks only for deep valleys could miss it.

> **Common mistake.** Calling any region of low diversity a sweep. Always compare with the rest of the genome first.

---

## Problem 19. The fading footprint

Two sweeps occurred in a species with $N_e = 100{,}000$: one ended 100 generations ago, and one ended 3,000 generations ago. You examine LD between markers that are $\rho = 0.001$ apart in each region.

**a.** What fraction of the LD created by each sweep remains today?

**b.** Would you expect the diversity valley to be visible in each case?

**c.** A colleague scans the genome using only a long-haplotype method and reports that "adaptation in this species has mostly been recent." Critique this.

### Solution

**Part a. LD decay after the sweep.**

$$
\frac{D_t}{D_0} = (1 - \rho)^t
$$

where:
- $D_t/D_0$ is the fraction of the LD remaining $t$ generations after the sweep ended.
- $\rho$ is the recombination fraction between the markers.

$$
\text{Recent: } 0.999^{100} = 0.90, \qquad \text{Older: } 0.999^{3000} = 0.05
$$

where:
- the exponents are the numbers of generations since each sweep ended.

The recent sweep keeps 90% of its LD. The older one has only 5% left.

**Part b.** Yes, in both. *Why:* the valley is refilled by new **mutations**, not by recombination, and that takes on the order of $N_e$ generations. Here that is about 100,000 generations. Even the older sweep has used up only 3% of that time ($3{,}000/100{,}000$).

| Footprint | What erases it | Time scale | 100 generations ago | 3,000 generations ago |
|---|---|---|---|---|
| Long haplotypes, high LD | Recombination | $\sim 1/\rho = 1{,}000$ generations | Clear | Mostly gone |
| Diversity valley | New mutation | $\sim N_e = 100{,}000$ generations | Clear | Still clear |

**Part c.** The conclusion comes from the method, not from the biology. Long haplotypes last for only a short time, so the method can *only* detect recent sweeps. Older sweeps would be missing from the results even if they were common. The colleague should add a method based on diversity or the site frequency spectrum, which looks further back in time.

**What it means.** Different footprints are clocks with different ranges. A diversity valley *with* long haplotypes points to a recent sweep. A valley *without* them points to an older one.

> **Common mistake.** Treating the absence of a signal as evidence that nothing happened. First ask whether the signal would still be visible.

---

# Putting It All Together

## Problem 20. High-altitude deer mice

Deer mice that colonized a high mountain carry allele $i$ of a hemoglobin gene, which binds oxygen better in thin air. The population is $N = 100{,}000$, and $\rho = 10^{-8}$ per base pair. Field measurements at high altitude give:

| Genotype | $W$ |
|---|---|
| $ii$ | 10.0 |
| $ij$ | 9.7 |
| $jj$ | 9.4 |

**a.** (Lectures 04.0, 05) Find $s_{jj}$ and $h$.

**b.** (Lecture 04.1) Find $\Delta p$ when $p = 0.01$.

**c.** (Lecture 04.2) How long does $i$ take to go from $p = 0.01$ to $p = 0.99$? How long would it take starting from a single new copy?

**d.** (Lecture 08) If $i$ swept from a new mutation, how far from the gene is half of the diversity lost?

**e.** (Lectures 07, 08) You find *no* valley of diversity at this gene, although $i$ is now at 99% and has risen quickly. Give an explanation consistent with adaptation.

**f.** (Lecture 06) Why is $j$ unlikely to disappear completely, even at high altitude?

### Solution

**Part a.** Divide by $W_{\max} = 10$: $w_{ii} = 1$, $w_{ij} = 0.97$, $w_{jj} = 0.94$.

$$
s_{jj} = 1 - 0.94 = 0.06, \qquad h = \frac{1 - 0.97}{1 - 0.94} = \frac{0.03}{0.06} = 0.5
$$

where:
- $s_{jj}$ is the cost of being $jj$.
- $h = 0.5$ means the heterozygote is exactly halfway, so fitness is additive.

**Part b.** With $h = 1/2$, use the additive form, with $pq = 0.0099$ and $\bar w = 1 - qs_{jj} = 1 - 0.0594 = 0.9406$:

$$
\Delta p = \frac{\tfrac{1}{2}s_{jj}\,pq}{\bar w} = \frac{(0.03)(0.0099)}{0.9406} = 0.00032
$$

where:
- $\tfrac{1}{2}s_{jj} = 0.03$ is the average advantage of an $i$ allele.

The change is tiny in absolute terms, but it is about 3% *of the allele's current frequency* ($0.00032/0.01$). That steady proportional growth is what the odds method captures.

**Part c.** *Convert first:* the per-allele advantage is $s \approx s_{jj}/2 = 0.03$.

From standing variation, the odds go from $1/99$ to $99$, a fold change of $99 \times 99 = 9{,}801$:

$$
t = \frac{\ln 9{,}801}{\ln 1.03} = \frac{9.190}{0.02956} \approx 311 \text{ generations}
$$

where:
- $9{,}801$ is the fold change in odds.

From a single new copy:

$$
t \approx \frac{2\ln(2N)}{s} = \frac{2\ln(200{,}000)}{0.03} = \frac{2(12.21)}{0.03} \approx 814 \text{ generations}
$$

where:
- $2N = 200{,}000$ is the number of gene copies.

The new mutation needs more than twice as long, and it first has to survive being lost by chance.

**Part d.** Half of the diversity is lost where $\rho\,t_{\text{sweep}} = \ln 2$:

$$
\rho = \frac{0.693}{814} = 0.00085 \quad\Longrightarrow\quad \text{distance} = \frac{0.00085}{10^{-8}} \approx 85 \text{ kb}
$$

where:
- $\rho$ is the recombination fraction at which half of the diversity remains.

**Part e.** A **soft sweep from standing variation.** If $i$ was already present in the population before the mice colonized the mountain, recombination had time to place it on many haplotypes. When selection began, all of those haplotypes rose together, so little diversity was lost. This also fits part c: starting from standing variation is much faster.

You could test it by checking whether $i$ is present in low-altitude populations and whether it sits on several haplotypes there.

**Part f.** Mutation keeps producing new copies of $j$, and selection removes them. They settle at a balance. Because fitness is additive ($h = 0.5$), carriers pay a cost, so with a typical per-gene rate such as $\mu = 10^{-6}$:

$$
\hat q \approx \frac{\mu}{h\,s_{jj}} = \frac{10^{-6}}{0.03} \approx 3 \times 10^{-5}
$$

where:
- $\hat q$ is the equilibrium frequency of $j$ at high altitude.
- $h\,s_{jj} = 0.03$ is the cost to a carrier.

That is very rare, but not zero. Gene flow from low altitude, where $j$ may not be harmful, could keep it much more common (lectures 10 and 11).

**What it means.** These lectures tell one story. Fitness differences set $s$ and $h$. Those set how fast an allele moves and how long a sweep lasts. The length of the sweep, together with recombination, sets the footprint we find in the genome. And mutation keeps supplying the variation that starts it all again.

---

## Last check before the exam

Most lost points come from a short list of slips. Before you hand in an answer, ask:

1. **Did I divide by $\bar w$?** A favored allele should never go down.
2. **Which $s$ is this?** Cost of $jj$, or advantage per copy? For additive fitness, per copy is about half.
3. **Am I compounding odds or frequencies?** Only odds multiply by $1+s$.
4. **Is the harmful allele fully recessive?** If yes, use the square root. If carriers pay a cost, use $\mu/(h\,s_{jj})$.
5. **Where are the copies of the rare allele?** Almost always in heterozygotes. That one idea explains Problems 4, 8, 9, 10, and 12.
6. **Did I choose $D_{\max}$ using the sign of $D$?**
7. **Is the pattern local or genome-wide?** Local suggests selection. Genome-wide suggests demography.
8. **Did I say what the number means?** A number without a sentence about biology is half an answer.
