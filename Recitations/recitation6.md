# Snakes on a Ledge: Genetic Drift in Vermont's Last Timber Rattlesnakes

## Background

The timber rattlesnake (*Crotalus horridus*) once denned on rocky, south-facing ledges throughout the Champlain Valley. For more than a century people killed them on sight, and towns paid bounties for them, so dens were raided every spring as the snakes emerged. Today only a handful of dens survive in the region, and the species is listed as endangered in Vermont.

Timber rattlesnakes are slow to do anything. Females first breed at roughly 7 to 10 years old and then give birth only every 3 to 4 years. Snakes return to the same den every winter, and a few large males father most of the litters. Two surviving den complexes in this exercise are separated by a highway built in **1962**, and no snake has been recorded crossing it.

- **Bald Ledge**: about 40 breeding adults.
- **Slate Hollow**: about 8 breeding adults.

The regional **Rattlesnake Recovery Team** has genotyped both dens and wants to know three things.

1. **How much genetic variation have the dens lost, and why?** Nobody has shot a snake in decades. So why is variation still declining?
2. **Can the dens recover on their own?** Will new mutations eventually replace what was lost?
3. **What should we do?** Options include protecting the dens and waiting for numbers to grow, head-starting newborns, building a tunnel under the highway, or moving snakes between dens.

**Notation.** At a neutral microsatellite or SNP locus, allele $i$ has frequency $p$ and allele $j$ has frequency $q=1-p$. Genotypes are $ii$, $ij$, and $jj$. $H$ is heterozygosity, the probability that two randomly drawn gene copies differ. $N$ is the number of breeding adults, so each generation samples $2N$ gene copies. Treat each den as an ideal Wright-Fisher population of size $N$. (The breeding biology above, with a few males fathering most litters and females breeding only every 3 to 4 years, means real dens drift faster than their head count suggests. Lecture 18 replaces $N$ with the effective size $N_e$ to correct for this, and recitation 7 takes it up. For now, ignore it.)

**Assumptions.** The loci are neutral (no selection). There is no migration between dens since 1962. Mutation matters only in Question 6. Generation time is about **12 years**, so the highway has isolated the dens for roughly **5 generations**. All numbers are illustrative.

---

## Data and Parameters

### Microsatellite heterozygosity (averaged over 12 loci)

| Sample | Years | $H$ |
|---|---|---|
| Museum specimens, both dens (before the highway) | 1950s | 0.70 |
| Bald Ledge | 2020s | 0.66 |
| Slate Hollow | 2020s | 0.51 |
| Large, continuous population in the Appalachians (reference) | 2020s | 0.80 |

Microsatellite mutation rate: $\mu \approx 5\times10^{-4}$ per locus per generation.

### Locus Ch7, frequency of allele $i$

| | 1950s | 2020s |
|---|---|---|
| Bald Ledge | 0.50 | 0.56 |
| Slate Hollow | 0.50 | 0.19 |

---

# Part A: Drift Is Sampling Error

## Question 1: Drift by hand

Work in groups. Each group is a tiny den of snakes.

- Put **10 slips** of paper in a cup, 5 marked $i$ and 5 marked $j$. This is a den of $N=5$ snakes, or $2N=10$ gene copies, with $p_0=0.5$.
- Draw a slip, record it, and **put it back**. Do this $2N$ times (10 draws for $2N=10$, 20 draws for $2N=20$). The recorded slips are the next generation's gene copies.
- Refill the cup so that it matches the new generation, and repeat for 10 generations or until one allele is gone.
- Half the groups use $2N=10$. The other half use $2N=20$ (10 $i$ and 10 $j$).

a. **Graph it.** Plot $p_t$ (y-axis, 0 to 1) against generation (x-axis, 0 to 10). Put every group's trajectory from the class on one graph, using one color for $2N=10$ and another for $2N=20$.

b. No snake in your den was any fitter than another. So why did $p$ change?

c. At generation 5, which set of trajectories is more spread out? Connect this to the lecture's claim that drift is stronger in small populations.

d. Calculate the class average of $p$ at generations 0, 5, and 10. Does it change much? What does this tell you about the **direction** of drift?

e. Many dens, especially the $2N=20$ ones, will still be drifting after 10 generations. Among the dens that **did** reach $p=0$ or $p=1$, what fraction fixed allele $i$, and what fraction lost it? Compare this with the lecture's result that $P_{\text{fix}}=p_0$.

f. Once a den hits $p=0$ or $p=1$, can it ever leave? What would have to be added to the model for it to leave?

## Question 2: How big is one generation of drift?

From lecture 17, the binomial sampling of $2N$ gene copies gives:

$$
E[p_{t+1}]=p_t
\qquad
\text{Var}(p_{t+1})=\frac{p_t(1-p_t)}{2N}
$$

where:

- $E[p_{t+1}]$ = expected frequency of $i$ next generation (drift has no preferred direction)
- $\text{Var}(p_{t+1})$ = variance of next generation's frequency around $p_t$
- $p_t(1-p_t)$ = how much variation there is to sample from
- $2N$ = number of gene copies sampled each generation

The square root of the variance, the standard deviation (SD), is the size of a typical one-generation change caused by drift.

a. **Graph it.** For $N=8$ (Slate Hollow) and $N=40$ (Bald Ledge), calculate the SD at $p=0, 0.1, 0.3, 0.5, 0.7, 0.9, 1$. Plot SD (y-axis) against $p$ (x-axis), one curve per den.

b. At what $p$ is drift strongest? Why is it zero at $p=0$ and $p=1$?

c. Raising $N$ from 8 to 40 is a 5-fold increase. By how much does the SD shrink? (Hint: the SD involves a square root.)

d. **Argue it.** Suppose a variant at $p=0.5$ is favored by weak selection that would raise its frequency by about 0.005 per generation. Compare this with the one-generation drift SD in each den and in the reference population ($N\approx2000$). Then think over **20 generations**: selection adds about 0.005 every generation, so its total effect grows in a straight line, while the drift SD after $t$ generations is $\sqrt{\text{Var}(p_t)}$ (Question 5), which grows much more slowly and levels off. In which population would you expect selection to be visible over 20 generations, and in which would chance hide it? (Lecture 19 makes this comparison precise.)

## Question 3: Which copy wins?

a. A new neutral mutation arises in one snake at Slate Hollow ($N=8$). What is its starting frequency, and what is its probability of eventually fixing? Repeat for Bald Ledge ($N=40$).

b. **Argue it.** Why does the fixation probability of a neutral allele equal its current frequency? (Hint: far enough in the future, every gene copy at this locus descends from **one** of today's $2N$ copies. If all copies are equally fit, what is the chance that the lucky ancestor is one of the $i$ copies?)

c. At Slate Hollow, the frequency of a neutral allele today is 0.19. What is the chance that it ends up fixed?

d. **Argue it.** Small dens produce **fewer** new mutations each generation (about $2N\mu$), but each one has a **higher** chance of fixing ($1/2N$). Multiply the two. What does this tell you about how fast neutral substitutions accumulate in small versus large populations? (This is the core of the neutral theory of molecular evolution.)

---

# Part B: Losing Heterozygosity

## Question 4: The decay of $H$

In lecture we tracked $Q$, the probability that two gene copies are identical by descent, and found

$$
Q_{t+1}=\frac{1}{2N}+\left(1-\frac{1}{2N}\right)Q_t
$$

where:

- $Q_t$ = probability that two randomly chosen gene copies in generation $t$ are identical by descent
- $\frac{1}{2N}$ = probability that two copies in the offspring generation were copied from the **same** parental copy
- $1-\frac{1}{2N}$ = probability that they came from **different** parental copies

a. In two or three sentences, without algebra, explain both routes to identity. Why does the first route make $Q$ grow every generation, even with no selection?

Since $H=1-Q$, this becomes

$$
H_t=H_0\left(1-\frac{1}{2N}\right)^t
$$

where:

- $H_0$ = heterozygosity at the start
- $H_t$ = heterozygosity after $t$ generations
- $\frac{1}{2N}$ = fraction of the remaining heterozygosity lost each generation

b. **Graph it.** Starting from $H_0=0.70$, calculate $H_t$ at $t=0, 5, 10, 20, 40$ generations for $N=8$, $N=40$, and $N=2000$. Plot all three curves on one graph, with generations on the x-axis. Add a second x-axis in years.

c. A useful approximation is $H_t\approx H_0e^{-t/2N}$, which gives a **half-life** for heterozygosity of

$$
t_{1/2}\approx 2N\ln 2\approx 1.39\,N
$$

where:

- $t_{1/2}$ = generations until half of the current heterozygosity is gone

Calculate $t_{1/2}$ in generations and in years for each den. Is the loss of variation at Slate Hollow a problem for the next century or for the next millennium?

d. **Estimate $N$ from the data.** Both dens started at $H_0=0.70$ in the 1950s, about 5 generations ago. Find the $N$ that makes $H_5$ match each den's observed $H$. You can solve

$$
N=\frac{1}{2\left[1-\left(H_t/H_0\right)^{1/t}\right]}
$$

where:

- $H_t/H_0$ = fraction of heterozygosity remaining after $t$ generations
- $(H_t/H_0)^{1/t}$ = fraction remaining per generation

or try values of $N$ until $H_5$ matches. Do your estimates agree with the number of breeding adults the team counted? (In a real den, with the breeding biology described in the Background, expect the estimate to come out **smaller** than the count. Here the numbers are idealized.)

e. **Argue it.** The recursion predicts the **average** loss of heterozygosity. At a single locus in a single den, $H$ can bounce up or down from one generation to the next. Why did the team average over 12 loci before estimating $N$? (Hint: think back to Question 1. Is one group's trajectory a good estimate of what the class did on average?)

## Question 5: Drift or selection?

At locus Ch7, the frequency of allele $i$ was 0.50 in both dens in the 1950s. Today it is 0.56 at Bald Ledge and 0.19 at Slate Hollow.

A useful tool for drift accumulated over $t$ generations is

$$
\text{Var}(p_t)=p_0q_0\left[1-\left(1-\frac{1}{2N}\right)^t\right]
$$

where:

- $\text{Var}(p_t)$ = variance in allele frequency among replicate populations after $t$ generations
- $p_0q_0$ = the starting variation
- the term in brackets = fraction of heterozygosity lost so far (Question 4), so variance **among** dens grows exactly as variation **within** dens is lost

a. Calculate the SD of $p_5$ for $N=8$ and $N=40$, starting from $p_0=0.5$.

b. A student argues: "Allele $i$ dropped from 0.50 to 0.19 at Slate Hollow. A change that big must be selection." Use your SD to argue for or against this claim.

c. **Argue it.** The other 11 loci also show large changes at Slate Hollow, but in random directions. Why does that pattern point to drift rather than selection? (Hint: recitation 4's genomic islands. Does drift act on one locus or the whole genome?)

d. **Graph it.** Sketch $\text{Var}(p_t)$ and $H_t$ on the same time axis for $N=8$. Explain in one sentence why one rises as the other falls.

---

# Part C: Can Mutation Refill the Tank?

## Question 6: Mutation-drift balance

From lecture 18:

$$
\Delta H=-\frac{H}{2N}+2\mu(1-H)
$$

where:

- $-\frac{H}{2N}$ = heterozygosity removed by drift each generation
- $2\mu(1-H)$ = heterozygosity created by mutation each generation (either of two identical copies can mutate)
- $\mu$ = mutation rate per locus per generation

a. **Graph it.** For the reference population ($N=2000$, $\mu=5\times10^{-4}$), plot the **loss** term $H/2N$ and the **gain** term $2\mu(1-H)$ against $H$ from 0 to 1, as two lines on one graph. Where do they cross? Explain why the population moves toward the crossing from either side.

b. At equilibrium,

$$
\hat H=\frac{4N\mu}{1+4N\mu}
$$

where:

- $\hat H$ = heterozygosity at mutation-drift balance
- $4N\mu$ = the population mutation parameter, often written $\theta$: the balance between mutation input and drift loss

**Graph it.** Plot $\hat H$ against $4N\mu$ for $4N\mu=0.01, 0.1, 0.5, 1, 2, 5, 10, 100$. Use a log scale on the x-axis. Where on the curve is $\hat H$ most sensitive to changes in $N$? Where is it insensitive?

c. Assume the reference population is at equilibrium with $H=0.80$. Rearrange to find $4N\mu$, then estimate its $N$.

d. Calculate $\hat H$ for Slate Hollow ($N\approx8$) and Bald Ledge ($N\approx40$). Is mutation going to rescue either den?

e. **Argue it.** Even with **no** drift at all, mutation adds $2\mu(1-H)$ to $H$ per generation, which is **at most** $2\mu\approx0.001$ (and only about half that at $H=0.51$). Using the upper bound of 0.001, roughly how many generations, and years, would it take mutation alone to raise Slate Hollow from 0.51 back to 0.70? Is your answer an overestimate or an underestimate of the true time? What does this imply about how lost variation is regained in practice?

f. **Argue it.** This model (the infinite-alleles model) assumes every mutation creates a brand-new allele. For microsatellites it is only an approximation: they mutate by gaining or losing one repeat, so a new mutation often recreates a length that already exists, and the true $\hat H$ for a given $N$ is somewhat lower. A SNP usually has only two alleles. What is the largest $H=2pq$ a two-allele locus can reach? Why can't the equation above be used unchanged for a single two-allele SNP?

> **Drift never stops, even when the killing does.** The bounties ended decades ago, yet Slate Hollow keeps losing heterozygosity. Every generation, the next generation's genes are a small sample of the current one, and a small sample loses alleles by chance. Drift has no preferred direction, but it is relentless: each generation it removes the fraction $1/2N$ of the heterozygosity that remains, and every neutral allele is eventually fixed or lost. Mutation pushes back, but at microsatellite rates it would take thousands of years to rebuild what a small den loses in a few generations, and in a den of 8 breeders the balance point is almost no variation at all. Once a den is small and isolated, the only fast way to restore variation is to bring new gene copies in. That is the logic behind genetic rescue, the approach that restored heterozygosity in Florida panthers. It can need repeating: on Isle Royale, the benefit of a single immigrant wolf in 1997 faded within a few generations.

---

## Analytical Questions (about 500 words)

*Write a briefing of about 500 words for the **Rattlesnake Recovery Team**. The team is choosing between protecting the dens and waiting for numbers to grow, head-starting newborns to boost survival, building a tunnel under the highway, and translocating snakes from Bald Ledge into Slate Hollow. Address each of the following, citing your numbers.*

1. **Why is variation still being lost?** Explain genetic drift in plain language, and why it is stronger at Slate Hollow than at Bald Ledge.
2. **Is the loss consistent with drift alone?** Report your estimates of $N$ from heterozygosity, and explain why the shift at locus Ch7 does not require selection.
3. **How fast?** Report the half-life of heterozygosity at each den in generations and years.
4. **Can the dens recover on their own?** Use mutation-drift balance to report $\hat H$ for each den and the reference population, and explain over what time scale mutation could restore lost variation.
5. **What should the team do?** Compare the four options. Which ones slow the loss of variation by raising $N$, and which ones add new gene copies? Note any risks of translocation (for example, moving disease, or moving snakes adapted to other dens).
6. **What additional data would you collect?** Give at least three suggestions and say what each would tell you. (Examples: count breeding adults every year; re-sample $H$ every generation to check the drift prediction; genotype both dens at many more loci to compare divergence across the genome; radio-track snakes near the highway to confirm that none cross; screen candidate translocated snakes for disease.)
