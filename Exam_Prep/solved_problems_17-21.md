# Solved Problems for Exam 3: Lectures 17 to 21

**BIOL 4260 Population Genetics**

These are 24 worked problems on genetic drift, effective population size, selection versus drift, the coalescent, and demographic history. Half of them cover lecture 21, because its tools for linkage disequilibrium, PSMC, ancestry tracts, and identity by descent have no recitation. Every solution shows which formula to use, why, each step of the arithmetic, and what the answer means biologically.

**How to use this set.** Read the problem, cover the solution, and try it on paper first. Then compare your steps, not just your final number. All scenarios and numbers are illustrative.

**Contents**

- [Which tool do I need?](#which-tool-do-i-need)
- [Lecture 17: Genetic drift](#lecture-17-genetic-drift) (Problems 1 and 2)
- [Lecture 18: Mutation-drift balance and effective size](#lecture-18-mutation-drift-balance-and-effective-size) (Problems 3 to 5)
- [Lecture 19: Selection versus drift](#lecture-19-selection-versus-drift) (Problems 6 to 8)
- [Lecture 20: The coalescent](#lecture-20-the-coalescent) (Problems 9 to 11)
- [Lecture 21: Size changes and the coalescent clock](#lecture-21-size-changes-and-the-coalescent-clock) (Problems 12 and 13)
- [Lecture 21: The shape of variation](#lecture-21-the-shape-of-variation) (Problems 14 and 15)
- [Lecture 21: Linkage disequilibrium](#lecture-21-linkage-disequilibrium) (Problems 16 and 17)
- [Lecture 21: One genome and PSMC](#lecture-21-one-genome-and-psmc) (Problems 18 and 19)
- [Lecture 21: Admixture and ancestry tracts](#lecture-21-admixture-and-ancestry-tracts) (Problems 20 and 21)
- [Lecture 21: Identity by descent and caveats](#lecture-21-identity-by-descent-and-caveats) (Problems 22 and 23)
- [Putting it all together](#putting-it-all-together) (Problem 24)
- [Last check before the exam](#last-check-before-the-exam)

---

## Which tool do I need?

| The question asks for... | Use | Lecture |
|---|---|---|
| Size of one generation of drift | $\text{SD} = \sqrt{pq/2N}$ | 17 |
| Heterozygosity kept after $t$ generations | $H_t/H_0 = (1 - 1/2N_e)^t$ | 17, 18, 21 |
| Fate of a neutral allele | $P_{\text{fix}} = p$, or $1/2N$ for a new mutation | 17 |
| Diversity at mutation-drift balance | $\hat H = \dfrac{4N_e\mu}{1 + 4N_e\mu}$ | 18, 20 |
| $N_e$ with unequal family sizes | $N_e \approx \dfrac{4N}{V_k + 2}$ | 18 |
| $N_e$ with few breeders of one sex | $N_e = \dfrac{4N_fN_m}{N_f + N_m}$ | 18 |
| $N_e$ when size changes through time | Harmonic mean | 18 |
| Does selection or drift decide? | $S = 4N_ehs$ and $R = \dfrac{S}{1 - e^{-S}}$ | 19 |
| Time for two copies to coalesce | $E[T_2] = 2N_e$ | 20 |
| Time spent with $k$ lineages | $E[T_k] = \dfrac{4N_e}{k(k-1)}$ | 20 |
| Size from a coalescence rate | $N_e(t) \approx \dfrac{1}{2c(t)}$ | 21 |
| Excess or lack of rare variants | Sign of $\pi - \theta_W$ (the sign of $D_T$) | 21 |
| Size from LD, and the time it refers to | $E[r^2] \approx \dfrac{1}{1 + 4N_e\rho}$, about $\dfrac{1}{2\rho}$ generations ago | 21 |
| Age of a stretch of one genome | Heterozygous sites per bp $= 2\mu T$ | 21 |
| Time since admixture | Mean tract $\approx \dfrac{100}{(1-m)\,t}$ cM | 21 |
| Time to a shared ancestor | Mean IBD segment $\approx \dfrac{50}{t}$ cM | 21 |

> **Four notation reminders.** (1) $k$ is the number of offspring in lecture 18 and the number of lineages in lecture 20. (2) $c$ is the probability of coalescence in lecture 20. In the site frequency spectrum of lecture 21, $c$ counts the sampled copies that carry the derived allele. (3) $D_T$ is Tajima's $D$, and plain $D$ is linkage disequilibrium. (4) $\mu$ can be per locus or per base pair. Check which one before you calculate.

---

# Lecture 17: Genetic drift

## Problem 1. One hundred beetle jars

You start 100 jars of flour beetles. Every jar has $N = 16$ adults in every generation, and every jar starts with a neutral allele $i$ at $p = 0.25$. You count the allele at three different times. The panels below are **not** in order.

![Distribution of allele frequency among 100 populations at three times](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam3_solved_problems_figures/solved_replicate_drift.png)

**a.** Calculate the standard deviation of $p$ among jars after one generation.

**b.** Put the three panels in order of time. Which pattern did you use?

**c.** The average of $p$ across the 100 jars is 0.25 in panel X, 0.27 in panel Y, and 0.24 in panel Z. Why does it barely change?

**d.** The panels were made at generations 2, 15, and 80. Predict the average heterozygosity across jars at each time.

**e.** If you wait forever, how many jars should fix $i$? Compare with panel Y.

### Solution

**Part a. Sampling variance with $2N$ copies.**

$$
\text{SD} = \sqrt{\frac{pq}{2N}} = \sqrt{\frac{(0.25)(0.75)}{32}} = 0.077
$$

where:
- $pq$ is the variation available to sample.
- $2N = 32$ is the number of gene copies drawn each generation.

**Part b.** The order is **Z, X, Y**. Drift spreads the jars apart, and jars pile up at the edges (lost and fixed), which they cannot leave. Panel Z has 1 finished jar, X has 31, and Y has 90.

**Part c.** Drift has no direction: the expected change in $p$ is zero, so gains and losses cancel *across* jars. The small wobble around 0.25 is chance, because 100 jars is a finite number of jars.

**Part d. Decay of expected heterozygosity.** Start with $H_0 = 2pq = 0.375$:

$$
H_t = H_0\left(1 - \frac{1}{2N}\right)^t = 0.375\left(\frac{31}{32}\right)^t
$$

where:
- $H_t$ is the expected heterozygosity in generation $t$, averaged over many jars.
- $1/2N = 1/32$ is the fraction lost each generation.

| Generation | $(31/32)^t$ | $H_t$ |
|---|---|---|
| 2 | 0.938 | 0.352 |
| 15 | 0.621 | 0.233 |
| 80 | 0.079 | 0.030 |

**Part e.** $P_{\text{fix}} = p = 0.25$, so about **25 of 100 jars**. By generation 80, 23 jars have fixed $i$ and 67 have lost it. The 10 unfinished jars will add a few more to each side.

**What it means.** Two things happen at once. *Within* jars, variation disappears. *Among* jars, differences grow. The average frequency hides both.

> **Common mistake.** Concluding from the steady average that "nothing evolved." Look at the spread: by generation 80, almost every jar has only one allele.

---

## Problem 2. Right or wrong?

Decide whether each statement is right or wrong, and defend your answer in two or three sentences.

**a.** "Heterozygosity at this locus rose from 0.32 to 0.42 in one generation in an isolated pond. Drift only removes heterozygosity, so something else must be acting."

**b.** "Two copies of allele $i$ have the same DNA sequence, so they are identical by descent."

**c.** "A neutral allele at 90% is safe."

**d.** "A population of 50,000 is too large to drift."

### Solution

**Part a. Wrong.** The formula $H_{t+1} = H_t(1 - 1/2N)$ describes the *expected* heterozygosity, averaged over many loci or many populations. At one locus, drift can push $p$ from 0.20 to 0.30, which raises $2pq$ from 0.32 to 0.42.

**Part b. Not established.** Having the same sequence is identity by *state*. Identity by *descent* also requires a shared ancestral copy with no mutation since. The same mutation may have arisen twice.

**Part c. Wrong.** It is likely to fix, but its chance of eventual loss is $1 - 0.90 = 0.10$. One neutral allele in ten at this frequency disappears, unless new copies arrive.

**Part d. Wrong.** It drifts *slowly*. It loses $1/2N = 1/100{,}000$ of its heterozygosity per generation. Over 100,000 generations it keeps only about $e^{-1} = 0.37$ (37%) of what it started with, if no mutation replaces it.

**What it means.** Population size sets the *speed* of drift. It never turns drift off.

---

# Lecture 18: Mutation-drift balance and effective size

## Problem 3. Two markers, one crash

A vole population has a long-term $N_e = 5{,}000$. You study two kinds of neutral markers, and you use the infinite-alleles model for both.

| Marker | Mutation rate $\mu$ (per generation) |
|---|---|
| Microsatellite locus | $2 \times 10^{-4}$ |
| Single nucleotide site | $1 \times 10^{-8}$ |

**a.** Calculate the equilibrium heterozygosity $\hat H$ of each marker.

**b.** A flood reduces the population to $N_e = 25$ for 10 generations. What fraction of its heterozygosity does each marker keep?

**c.** The population returns at once to $N_e = 5{,}000$. For the microsatellites, calculate $\Delta H$ in the first generation after recovery.

**d.** Estimate how long each marker takes to recover *half* of what it lost.

**e.** A second vole species has 100 times more individuals, but its microsatellites also have $H = 0.80$ and the same $\mu$. What do you conclude?

### Solution

**Part a. Find $4N_e\mu$ first.**

| Marker | $4N_e\mu$ | $\hat H = \dfrac{4N_e\mu}{1 + 4N_e\mu}$ |
|---|---|---|
| Microsatellite | $4(5{,}000)(2 \times 10^{-4}) = 4$ | $4/5 = 0.80$ |
| Nucleotide site | $4(5{,}000)(10^{-8}) = 0.0002$ | 0.0002 |

The same animals look very diverse with one marker and almost uniform with the other. Only $\mu$ differs.

**Part b. Drift does not care about $\mu$.**

$$
\left(1 - \frac{1}{2(25)}\right)^{10} = (0.98)^{10} = 0.82
$$

where:
- $1/2(25) = 0.02$ is the fraction lost per generation during the crash.

Both markers keep about 82%. New mutations add almost nothing in 10 generations. The microsatellites drop to $0.80 \times 0.817 = 0.654$.

**Part c. Loss plus gain.**

$$
\Delta H \approx -\frac{H}{2N_e} + 2\mu(1 - H) = -\frac{0.654}{10{,}000} + (4 \times 10^{-4})(0.346) = -0.000065 + 0.000138 = +0.000073
$$

where:
- the first term is what drift removes now that $N_e$ is large again.
- the second term is what mutation adds: a pair of identical copies becomes different if either copy mutates.

It is positive but tiny, because $H$ is below its equilibrium of 0.80.

**Part d. The gap closes by a constant fraction.**

*Why this step:* $H$ approaches $\hat H$ at a rate of about $2\mu + 1/2N_e$ per generation, so the time to close half the gap is $\ln 2$ divided by that rate.

| Marker | $2\mu + 1/2N_e$ | Half-recovery time |
|---|---|---|
| Microsatellite | $4 \times 10^{-4} + 1 \times 10^{-4} = 5 \times 10^{-4}$ | $0.693/(5 \times 10^{-4}) \approx 1{,}400$ generations |
| Nucleotide site | $2 \times 10^{-8} + 1 \times 10^{-4} \approx 10^{-4}$ | $0.693/10^{-4} \approx 6{,}900$ generations |

where:
- $0.693 = \ln 2$.

**Part e.** $H$ depends on the product $4N_e\mu$. The same $H$ and the same $\mu$ mean the same **$N_e$**, about 5,000. The extra individuals are not reflected in long-term drift. Past crashes or very unequal reproduction could explain this.

**What it means.** Ten generations removed variation that takes thousands of generations to rebuild. Fast-mutating markers recover sooner, so two marker types can tell different stories about the same crash.

> **Common mistake.** Expecting the fast-mutating marker to lose less during the crash. Mutation matters over thousands of generations, not over ten.

---

## Problem 4. The breeding program ledger

A zoo network keeps $N = 20$ breeding cranes at constant size. Here is how many surviving offspring each bird has left:

| Offspring, $k$ | 0 | 1 | 2 | 3 | 5 | 8 | 9 |
|---|---|---|---|---|---|---|---|
| Number of birds | 9 | 3 | 2 | 2 | 2 | 1 | 1 |

**a.** Check that the mean of $k$ is 2, and calculate $V_k$.

**b.** Calculate $N_e$.

**c.** The managers limit the two most successful birds to 4 offspring each, and give one offspring to each of the nine birds that had none. Find the new $V_k$ and $N_e$.

**d.** What is the largest $N_e$ that management could reach with these 20 birds? Compare the heterozygosity kept after 5 generations under the original plan and this ideal plan.

### Solution

**Part a. Variance is the mean of the squares minus the square of the mean.**

The total number of offspring is $0 + 3 + 4 + 6 + 10 + 8 + 9 = 40$, so $\bar k = 40/20 = 2$. The sum of $k^2$ is $0 + 3 + 8 + 18 + 50 + 64 + 81 = 224$:

$$
V_k = \frac{224}{20} - 2^2 = 11.2 - 4 = 7.2
$$

where:
- $224/20$ is the average of $k^2$ over all 20 birds, *including* the nine that left no offspring.

**Part b. Wright's formula.**

$$
N_e \approx \frac{4N}{V_k + 2} = \frac{80}{9.2} = 8.7
$$

where:
- $N = 20$ is the number of adults.
- $V_k + 2$ equals 4 when reproduction is random, which gives $N_e = N$.

Twenty birds drift like fewer than nine.

**Part c.** The new counts are 12 birds with 1 offspring, and 2 birds each with 2, 3, 4, and 5. The total is still 40. The sum of squares is $12 + 8 + 18 + 32 + 50 = 120$, so $V_k = 6 - 4 = 2$ and

$$
N_e \approx \frac{80}{4} = 20
$$

where:
- $V_k = 2$ is the value expected under random reproduction.

A change in who breeds more than doubled $N_e$. No birds were added.

**Part d.** If every bird leaves exactly 2 offspring, $V_k = 0$ and $N_e \approx 80/2 = 40$, twice the census size.

| Plan | $N_e$ | Kept after 5 generations, $(1 - 1/2N_e)^5$ |
|---|---|---|
| Original | 8.7 | 0.74 |
| Equal families | 40 | 0.94 |

**What it means.** When space is limited, equal family sizes are the cheapest way to protect variation. The birds that leave *no* offspring matter as much as the stars, because their gene copies are gone.

> **Common mistake.** Leaving out the birds with $k = 0$. Without them, both the mean and the variance are wrong, and $N_e$ looks far too large.

---

## Problem 5. Hot sand, few males

In sea turtles, warm sand produces females. One rookery has 300 breeding females and only 15 breeding males.

**a.** Calculate $N_e$ from the sex ratio.

**b.** Managers can afford one plan. Plan 1 shades some nests and adds 15 breeding males. Plan 2 protects nests and adds 300 breeding females. Which plan raises $N_e$ more?

**c.** Check part a with Wright's formula, using $V_k = \dfrac{N^2}{N_fN_m} - 2$.

**d.** In one extreme generation only 2 males breed. Find the long-term $N_e$ over four generations: three like part a, and one with 2 males. How much of the total drift came from the bad generation?

### Solution

**Part a.**

$$
N_e = \frac{4N_fN_m}{N_f + N_m} = \frac{4(300)(15)}{315} = 57
$$

where:
- $N_f = 300$ and $N_m = 15$ are the breeding females and males.

This is close to four times the rarer sex, $4 \times 15 = 60$.

**Part b.**

| Plan | $N_f$ | $N_m$ | $N_e$ |
|---|---|---|---|
| Now | 300 | 15 | 57 |
| 1: add 15 males | 300 | 30 | $36{,}000/330 = 109$ |
| 2: add 300 females | 600 | 15 | $36{,}000/615 = 59$ |

**Plan 1.** Fifteen males nearly double $N_e$. Three hundred females barely move it.

**Part c.** With $N = 315$, $V_k = 315^2/4{,}500 - 2 = 20.05$. Then $N_e = 4(315)/(20.05 + 2) = 57$, which matches.

**Part d. Use the harmonic mean.** The bad generation has $N_e = 4(300)(2)/302 = 7.9$:

$$
N_e = \frac{T}{\sum_t 1/N_t} = \frac{4}{3(1/57.1) + 1/7.95} = \frac{4}{0.0525 + 0.1258} = 22
$$

where:
- $T = 4$ is the number of generations.
- each $1/N_t$ is proportional to the drift in that generation.

The arithmetic mean would be 45, twice too high. The bad generation contributed $0.1258/0.1783 = 0.71$, or 71%, of the drift.

**What it means.** The rarer sex is the bottleneck within a generation, and the worst generation is the bottleneck across time. Both rules come from the same fact: drift adds up as $1/N_e$.

> **Common mistake.** Judging a plan by how many animals it adds. For drift, ask which *kind* of breeder is scarce.

---

# Lecture 19: Selection versus drift

> **Reminder.** As in lecture 19, $i$ is the *new* allele, $jj$ has fitness 1, and $h$ is the dominance of $i$.

## Problem 6. Three mutations in an oyster bed

An oyster population has $N = 20{,}000$ breeding-age adults. A few adults leave most of the offspring, so $N_e = 2{,}000$. Three new mutations appear, one copy each.

| Mutation | $hs$ |
|---|---|
| 1 | $+0.005$ |
| 2 | $-0.0001$ |
| 3 | $-0.002$ |

**a.** Calculate $S$ and $R$ for each one.

**b.** Calculate the probability that each one fixes.

**c.** Which of the three are effectively neutral?

**d.** A student says, "Mutation 1 has $S = 40$, so selection is in charge and it will spread." Respond.

### Solution

**Part a. Use $N_e$ in $S$.**

$$
S = 4N_ehs, \qquad R = \frac{S}{1 - e^{-S}}
$$

where:
- $S$ is the strength of selection on heterozygotes compared with drift.
- $R$ is the fixation probability relative to a neutral mutation.

| Mutation | $S$ | $R$ |
|---|---|---|
| 1 | $4(2{,}000)(0.005) = 40$ | 40 |
| 2 | $4(2{,}000)(-0.0001) = -0.8$ | $0.8/(e^{0.8} - 1) = 0.65$ |
| 3 | $4(2{,}000)(-0.002) = -16$ | $16/(e^{16} - 1) = 1.8 \times 10^{-6}$ |

**Part b. Use $N$ in the starting frequency.**

*Why this step:* a new mutation is one copy among all $2N$ copies, so the neutral value is $1/2N = 1/40{,}000 = 2.5 \times 10^{-5}$. Then $P_{\text{fix}} = R/2N$.

| Mutation | $P_{\text{fix}}$ |
|---|---|
| 1 | $40 \times 2.5 \times 10^{-5} = 0.001$ |
| 2 | $0.65 \times 2.5 \times 10^{-5} = 1.6 \times 10^{-5}$ |
| 3 | $1.8 \times 10^{-6} \times 2.5 \times 10^{-5} = 4.5 \times 10^{-11}$ |

*Check:* for a strongly favored mutation, $P_{\text{fix}} \approx 2hs\,(N_e/N) = 0.01 \times 0.1 = 0.001$.

**Part c.** Only **mutation 2**, because $\lvert S\rvert = 0.8$ is below 1. It is harmful, yet it fixes about two-thirds as often as a neutral mutation.

**Part d.** $S = 40$ says that it is 40 times *more likely* to fix than a neutral mutation. It still fails 999 times out of 1,000. While it is rare, chance decides whether its few carriers leave offspring. If $N_e$ equaled $N$, its chance would be ten times higher, $2hs = 0.01$.

**What it means.** Selection "winning" is a statement about odds, not a promise. In species where few adults reproduce, even good mutations are wasted.

> **Common mistake.** Mixing up the two sizes. $N$ sets where the mutation *starts*. $N_e$ sets how hard drift *pushes*.

---

## Problem 7. Reading the nearly neutral zone

The figure shows three harmful mutations, A, B, and C, in populations of different $N_e$.

![Relative fixation probability of three harmful mutations against effective size](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam3_solved_problems_figures/solved_three_harmful_mutations.png)

**a.** At $S = -1$, $R = 0.58$. Use this to estimate $hs$ for each mutation from the graph.

**b.** A whale has $N_e = 1{,}000$ and a vole has $N_e = 50{,}000$. Read $R$ for each mutation in each species.

**c.** Suppose one third of all harmful protein-changing mutations are of each type. On average, how fast do harmful mutations fix in each species, compared with neutral ones?

**d.** Selection favors healthy whales just as strongly as healthy voles. Why does the whale genome end up with more fixed harmful changes?

### Solution

**Part a. Find where each curve crosses 0.58.**

$$
\lvert S\rvert = 4N_e\lvert hs\rvert = 1 \quad\Longrightarrow\quad \lvert hs\rvert = \frac{1}{4N_e}
$$

where:
- $N_e$ is the size at which the curve passes through $R = 0.58$.

| Mutation | $N_e$ at $R = 0.58$ | $hs$ |
|---|---|---|
| A | about 25 | $-1/100 = -0.01$ |
| B | about 250 | $-1/1{,}000 = -0.001$ |
| C | about 2,500 | $-1/10{,}000 = -0.0001$ |

**Part b.**

| Mutation | Whale, $N_e = 1{,}000$ | Vole, $N_e = 50{,}000$ |
|---|---|---|
| A | 0 | 0 |
| B | about 0.07 | 0 |
| C | about 0.81 | 0 |

(The zeros are not exact, but they are far too small to read.)

**Part c. $R$ is also a relative rate.**

*Why this step:* each generation brings $2N\mu$ new copies, and each fixes with probability $R/2N$. The product is $\mu R$. Neutral mutations fix at rate $\mu$, so $R$ compares the two rates directly.

$$
\text{Whale: } \frac{0 + 0.07 + 0.81}{3} = 0.29, \qquad \text{Vole: } \approx 0
$$

where:
- each average gives equal weight to the three types.

In the whale, harmful changes accumulate at about 30% of the neutral rate. Nearly all of them are type C.

**Part d.** The *selection* is the same. The *noise* is different. In the whale, a cost of 0.0001 is smaller than the chance fluctuations of drift, so selection cannot see it. In the vole, the same cost adds up reliably.

**What it means.** This is Ohta's nearly neutral theory. The mutations that separate species of different size are not the very bad ones, which are removed everywhere. They are the slightly bad ones.

> **Common mistake.** Saying that small populations "have weaker selection." The fitness costs are identical. Drift is stronger.

---

## Problem 8. Why are resistance alleles so often dominant?

A weed population has $N = N_e = 10{,}000$. Herbicide gives any resistance mutation an advantage of $s = 0.02$ in $ii$ plants.

**a.** Find $P_{\text{fix}}$ for a new mutation that is dominant, additive, or recessive. For the recessive case, use $P_{\text{fix}} \approx \sqrt{2s/(\pi N)}$, where $\pi = 3.14$.

**b.** On average, how many times must each kind of mutation arise before one fixes?

**c.** Repeat the dominant and recessive cases for a small field with $N = N_e = 100$. Compare each with a neutral mutation.

**d.** A survey finds that most new resistance alleles are dominant. A student concludes that mutation usually *produces* dominant alleles. Respond.

### Solution

**Part a. Ask what the heterozygote shows to selection.**

| Dominance | Tool | $P_{\text{fix}}$ |
|---|---|---|
| Dominant ($h = 1$) | $2hs$ | 0.04 |
| Additive ($h = 1/2$) | $2hs$ | 0.02 |
| Recessive ($h = 0$) | $\sqrt{0.04/31{,}416}$ | 0.0011 |

where:
- $31{,}416 = \pi N$ is the bottom of the fraction in the recessive formula.

**Part b.** On average it takes $1/P_{\text{fix}}$ tries: **25** for dominant, **50** for additive, and about **890** for recessive.

**Part c.** For $N_e = 100$ and $h = 1$, $S = 4(100)(0.02) = 8$, so $R = 8.0$.

| Population | Neutral, $1/2N$ | Dominant | Recessive |
|---|---|---|---|
| $N = 10{,}000$ | 0.00005 | 0.04 (800 times neutral) | 0.0011 (23 times neutral) |
| $N = 100$ | 0.005 | 0.040 (8 times neutral) | 0.011 (2.3 times neutral) |

In the small field, the recessive mutation is close to neutral. Notice also that its *own* chance of fixing is ten times higher there than in the large population. With only 200 copies, drift can carry it to a frequency where $ii$ plants appear.

**Part d.** The survey sees only the *survivors*. If mutation made equal numbers of both kinds, dominant ones would still fix $0.04/0.0011 \approx 35$ times more often. This filter is **Haldane's sieve**. The survey tells us about fixation, not about mutation.

**What it means.** A new allele is judged by its heterozygote. A recessive benefit stays hidden until drift makes homozygotes possible.

> **Common mistake.** Putting $h = 0$ into $R = S/(1 - e^{-S})$ and concluding that a recessive beneficial mutation is exactly neutral. That formula ignores the $ii$ homozygotes, so it does not apply here.

---

# Lecture 20: The coalescent

## Problem 9. Two copies from a cave

Two gene copies are sampled from a cave salamander population with $N_e = 2{,}000$. The gene is 1,000 bp long, and $\mu = 2.5 \times 10^{-8}$ per base pair per generation.

**a.** What is the probability that the copies coalesce in the previous generation? What is $E[T_2]$?

**b.** What is the probability that they are still separate after 800 generations? After 4,000?

**c.** How far back do *half* of all pairs coalesce? Why is this not equal to $E[T_2]$?

**d.** Find the probability that the two copies have different sequences.

**e.** The two copies turn out to be identical. Does that show that they share a recent ancestor?

### Solution

**Part a.**

$$
c = \frac{1}{2N_e} = \frac{1}{4{,}000} = 0.00025, \qquad E[T_2] = \frac{1}{c} = 2N_e = 4{,}000 \text{ generations}
$$

where:
- $c$ is the chance that both copies pick the same parent copy.
- $E[T_2]$ is the expected number of generations until they do.

**Part b. Avoid merging, again and again.**

$$
P(\text{still separate}) = \left(1 - \frac{1}{2N_e}\right)^t \approx e^{-t/2N_e}
$$

where:
- $t$ is the number of generations back.

For $t = 800$ this is $e^{-0.2} = 0.82$. For $t = 4{,}000$ it is $e^{-1} = 0.37$.

**Part c.** Set $e^{-t/4000} = 0.5$, so $t = 4{,}000 \ln 2 = 2{,}770$ generations. This is *less* than the mean, because a few pairs take a very long time and pull the average up. At the mean itself, 63% of pairs have already merged.

**Part d. A race between mutation and coalescence.**

*Why this step:* the copies differ if a mutation hits either lineage before they merge. Convert $\mu$ to the whole gene first: $1{,}000 \times 2.5 \times 10^{-8} = 2.5 \times 10^{-5}$.

$$
H = \frac{2\mu}{2\mu + 1/2N_e} = \frac{0.00005}{0.00005 + 0.00025} = \frac{1}{6} = 0.17
$$

where:
- $2\mu = 0.00005$ is the chance that either copy mutates in one generation.
- $1/2N_e = 0.00025$ is the chance that they coalesce.

*Check:* $\theta = 4N_e\mu = 0.2$, and $\theta/(1 + \theta) = 0.2/1.2 = 0.17$.

**Part e.** No. In this population, 83% of *all* pairs are identical at this gene. Identical pairs do merge a little sooner on average, but only a little: about $1/(0.00005 + 0.00025) = 3{,}300$ generations, compared with 4,000 for all pairs. The gene is short, so mutations are rare on it. It cannot tell a recent ancestor from an old one.

**What it means.** Sequence identity is weak evidence about time unless you have many sites. This is why lecture 21 looks at long stretches of the genome.

> **Common mistake.** Mixing units. With $\mu$ per base pair, you get differences per base pair. To ask about the whole gene, multiply by its length first.

---

## Problem 10. Read the tree

This is the true genealogy of five gene copies from a population with $N_e = 500$. Each diamond is a mutation, and each mutation hits a different site.

![A genealogy of five gene copies with six mutations](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam3_solved_problems_figures/solved_read_the_tree.png)

**a.** How many lineages are there 200 generations ago? 400? 1,000?

**b.** Which copies carry each mutation? Sort the mutations by derived count $c$.

**c.** How many differences are there between A and B? Between A and C? Between A and D?

**d.** The mergers happened 80, 300, 550, and 2,050 generations ago. Find the time spent with 5, 4, 3, and 2 lineages, and compare with the expected values.

**e.** At another locus in the same five copies, the MRCA lived only 700 generations ago. Did the population size change?

### Solution

**Part a. Draw a horizontal line and count the branches it crosses.** At 200 generations there are **4** (AB, C, D, E). At 400 there are **3** (AB, C, DE). At 1,000 there are **2** (ABC, DE).

**Part b. A mutation is inherited by every tip below it.**

| Mutation | Carried by | Derived count $c$ |
|---|---|---|
| m5 | C | 1 |
| m6 | D | 1 |
| m1 | A, B | 2 |
| m4 | D, E | 2 |
| m2, m3 | A, B, C | 3 |

So the site frequency spectrum is $\xi_1 = 2$, $\xi_2 = 2$, $\xi_3 = 2$, $\xi_4 = 0$.

**Part c. Count the mutations on the path between two tips.**

- A and B: **0**. No mutation fell in the 80 generations since they split.
- A and C: **2** (m1 and m5).
- A and D: **5** (m1, m2, m3, m4, m6).

**Part d.**

$$
E[T_k] = \frac{4N_e}{k(k-1)} = \frac{2{,}000}{k(k-1)}
$$

where:
- $k$ is the number of lineages during that stage.

| Stage | Observed | Expected |
|---|---|---|
| $k = 5$ | 80 | 100 |
| $k = 4$ | $300 - 80 = 220$ | 167 |
| $k = 3$ | $550 - 300 = 250$ | 333 |
| $k = 2$ | $2{,}050 - 550 = 1{,}500$ | 1,000 |
| Total ($T_{MRCA}$) | 2,050 | $2{,}000(1 - 1/5) = 1{,}600$ |

The last pair took almost three quarters of the whole depth. That is typical: two lineages make only one pair, so they wait longest.

**Part e.** Probably not. With recombination between them, different loci have different genealogies, and waiting times vary a lot around their mean. A tree of 700 and one of 2,050 are both ordinary when 1,600 is expected. Only an average over *many* loci speaks about population size.

**What it means.** We never see this picture in real life. We see only the six variable sites. Everything in lecture 21 is an attempt to recover the tree from them.

> **Common mistake.** Reading m2 as "old, so it must be in everyone." Age and frequency are related, but what matters is *where on the tree* the mutation fell. D and E never inherited it.

---

## Problem 11. Right or wrong?

An elk herd has 100 breeding males and 100 breeding females in every generation, with random mating within the herd.

**a.** "All Y chromosomes in the herd trace back to one male about 200 generations ago, but a typical autosomal gene traces back about 800. So the herd must have started with one male."

**b.** "If the mutation rate were twice as high, the genealogies would be twice as deep."

**c.** "At one gene, the MRCA is five times younger than average. That proves selection."

**d.** "Hunting cut the herd to half this year, so its genetic diversity has dropped by half."

### Solution

**Part a. Wrong.** Compare the numbers of gene copies. Autosomal genes have $2N_e = 400$ copies, so a large sample has $E[T_{MRCA}] \approx 4N_e = 800$ generations, which is twice the number of copies. Y chromosomes have only 100 copies, one per male, so they coalesce about four times faster:

$$
E[T_{MRCA}] \approx 2 \times 100 = 200 \text{ generations}
$$

where:
- 100 is the number of Y chromosomes that can be parents each generation.

The Y ancestor lived among about 99 other males. Their Y lineages ended by chance.

**Part b. Wrong.** For neutral mutations, the genealogy depends on who reproduces, which is set by $N_e$. Mutations are added to the tree afterward. Doubling $\mu$ doubles the *differences* between copies, not the depth of the tree.

**Part c. Not established.** Coalescence times vary widely among neutral genes. A recent sweep would make a tree shallow, but so would luck. You would need to compare the gene with the distribution across the whole genome.

**Part d. Wrong.** What doubles is the *rate* of loss, from $1/400$ to $1/200$ per generation. Expected heterozygosity after one generation at the new size is still $1 - 1/200 = 0.995$ (99.5%) of what it was.

**What it means.** $N_e$ is a speed limit. It controls how fast lineages merge and how fast diversity is lost, but the results take many generations to appear.

---

# Lecture 21: Size changes and the coalescent clock

## Problem 12. Finches on a new island

A storm carries 8 finches (16 gene copies) from a very large mainland population to an empty island.

**a.** What fraction of the mainland heterozygosity is expected after this founding generation?

**b.** Find the probability that an allele at mainland frequency 0.4, 0.05, or 0.005 is carried by at least one founder.

**c.** The mainland has 1,000 rare neutral variants, each at a frequency near 0.005. About how many reach the island? What is the lowest frequency they can have there?

**d.** One of the variants that arrives causes a recessive disease. Compare the frequency of affected birds on the mainland and on the island. Assume random mating.

**e.** In history 1 the finches multiply at once to thousands. In history 2 they stay at $N_e = 8$ for 10 generations. Compare the heterozygosity kept.

### Solution

**Part a.**

$$
\frac{H_1}{H_0} = 1 - \frac{1}{2N_f} = 1 - \frac{1}{16} = 0.94
$$

where:
- $N_f = 8$ is the number of founders, so $2N_f = 16$ is the number of founding gene copies.

**Part b. An allele is lost only if all 16 copies miss it.**

$$
P(\text{allele kept}) = 1 - (1 - p)^{2N_f}
$$

where:
- $p$ is the frequency on the mainland.
- $(1-p)^{2N_f}$ is the chance that every founding copy is some other allele.

| Mainland frequency | $P(\text{kept})$ |
|---|---|
| 0.4 | $1 - 0.6^{16} = 0.9997$ |
| 0.05 | $1 - 0.95^{16} = 0.56$ |
| 0.005 | $1 - 0.995^{16} = 0.077$ |

**Part c.** About $1{,}000 \times 0.077 = 77$ variants arrive, and more than 900 are lost. The survivors cannot be rarer than one copy in 16, which is $1/16 = 0.0625$. They are now at least **12 times more common** than on the mainland.

**Part d.** Affected birds are homozygotes, at frequency $q^2$. On the mainland that is $0.005^2 = 0.000025$, or 1 in 40,000. On the island it is $0.0625^2 = 0.0039$, or 1 in 256. The disease is about 156 times more common.

**Part e.** History 1 keeps about 94%. History 2 keeps

$$
\left(1 - \frac{1}{16}\right)^{10} = 0.52
$$

where:
- 10 is the number of generations at $N_e = 8$, counting the founding generation.

**What it means.** A brief founder event barely lowers heterozygosity, but it removes most rare alleles and enriches the lucky few. For heterozygosity, the *duration* of the small phase matters as much as its size. If you suspect a brief founder event, count rare alleles.

> **Common mistake.** Reporting "94% of the variation survived." That is true of heterozygosity. More than 90% of the *rare variants* are gone.

---

## Problem 13. A do-it-yourself PSMC

Imagine that you know, for 10,000 independent places in one toad genome, when the toad's two gene copies coalesced. You sort them by time, in windows of 200 generations.

| Window (generations ago) | Pairs still separate at the start | Pairs that coalesce in the window |
|---|---|---|
| 0 to 200 | 10,000 | 50 |
| 200 to 400 | 9,950 | 50 |
| 400 to 600 | 9,900 | 1,795 |
| 600 to 800 | 8,105 | 200 |
| 800 to 1,000 | 7,905 | 195 |

**a.** For each window, estimate the coalescence rate per generation, $c(t)$, and then $N_e(t)$.

**b.** Describe the history of this population, starting in the past.

**c.** What fraction of heterozygosity was lost in the 400 to 600 window? How do you know without another formula?

**d.** Why would the most recent window be the hardest one to estimate from a real genome?

**e.** A student divides 195 by 10,000 for the last window. What is wrong with that?

### Solution

**Part a. Rate, then size.**

*Why this step:* the chance of merging per generation is $c = 1/2N_e$. If we can count how often pairs merge, we can turn the formula around.

$$
c(t) \approx \frac{\text{pairs that coalesce}}{\text{pairs still separate} \times 200}, \qquad N_e(t) \approx \frac{1}{2c(t)}
$$

where:
- $c(t)$ is the chance per generation that a pair that is still separate merges.
- 200 is the length of the window in generations.

| Window | $c(t)$ | $N_e(t)$ |
|---|---|---|
| 0 to 200 | $50/(10{,}000 \times 200) = 2.5 \times 10^{-5}$ | 20,000 |
| 200 to 400 | $50/(9{,}950 \times 200) = 2.5 \times 10^{-5}$ | 20,000 |
| 400 to 600 | $1{,}795/(9{,}900 \times 200) = 9.1 \times 10^{-4}$ | 550 |
| 600 to 800 | $200/(8{,}105 \times 200) = 1.2 \times 10^{-4}$ | 4,050 |
| 800 to 1,000 | $195/(7{,}905 \times 200) = 1.2 \times 10^{-4}$ | 4,050 |

(The data were made with sizes of 20,000, 500, and 4,000. The estimate of 550 is a bit high because the simple formula ignores that the pool of separate pairs shrinks *during* the window.)

**Part b.** The population was at about 4,000. Between 600 and 400 generations ago it crashed to about 500. Then it grew to about 20,000 and has stayed large.

**Part c.** Of the pairs that entered the window, $1{,}795/9{,}900 = 0.18$, or 18%, merged there. The heterozygosity lost to drift in those 200 generations is also **18%**. Two copies that merge can no longer differ, so these are the same event seen backward and forward.

**Part d.** The recent population is large, so almost nothing merges: only 50 of 10,000 places. A real genome also hides the times. We must infer them from heterozygous sites, and a young stretch has almost none.

**Part e.** The rate must be measured among pairs that are *still able* to merge. By then, about 2,100 pairs have already merged and are out of the race.

**What it means.** A pile-up of coalescence marks a small population. A gap marks a large one. PSMC uses this same logic, but it has to infer the coalescence times first.

> **Common mistake.** Reading the last column as population size. More mergers means a *smaller* population.

---

# Lecture 21: The shape of variation

## Problem 14. Two snails, same number of variable sites

You sequence $n = 6$ gene copies from each of two snail populations. Each sample has $S = 80$ segregating sites.

| Derived count $c$ | 1 | 2 | 3 | 4 | 5 |
|---|---|---|---|---|---|
| Hill snails, $\xi_c$ | 54 | 12 | 6 | 5 | 3 |
| Pond snails, $\xi_c$ | 20 | 16 | 16 | 16 | 12 |

**a.** Calculate $\theta_W$. Why is it the same for both populations?

**b.** Calculate $\pi$ for each population.

**c.** Give the sign of $D_T$ for each population. Compare the proportion of singletons with the constant-size expectation.

**d.** Suggest a demographic history for each one.

**e.** You discover that your outgroup sequence is unreliable, so you no longer know which allele is ancestral. Build the folded spectrum for the hill snails. Which of your answers must change?

### Solution

**Part a. Watterson's estimator uses only $S$ and $n$.**

$$
a_6 = 1 + \frac12 + \frac13 + \frac14 + \frac15 = 2.283, \qquad \theta_W = \frac{S}{a_6} = \frac{80}{2.283} = 35.0
$$

where:
- $S = 80$ is the number of segregating sites.
- $a_6$ corrects for sample size, because larger samples find more sites.

Both samples have the same $S$ and the same $n$, so they have the same $\theta_W$. It ignores frequencies.

**Part b. Weight each class by the pairs it separates.**

*Why this step:* a site with derived count $c$ makes a difference in $c(6-c)$ of the 15 pairs. The weights are 5, 8, 9, 8, and 5.

$$
\pi_{\text{hill}} = \frac{5(54) + 8(12) + 9(6) + 8(5) + 5(3)}{15} = \frac{475}{15} = 31.7
$$

$$
\pi_{\text{pond}} = \frac{5(20) + 8(16) + 9(16) + 8(16) + 5(12)}{15} = \frac{560}{15} = 37.3
$$

where:
- 15 is the number of pairs among 6 copies, $6 \times 5/2$.

**Part c. The sign comes from $\pi - \theta_W$.** The expected share of singletons is $1/a_6 = 0.44$.

| Population | $\pi - \theta_W$ | Sign of $D_T$ | Share of singletons |
|---|---|---|---|
| Hill | $31.7 - 35.0 = -3.3$ | Negative | $54/80 = 0.68$, an excess |
| Pond | $37.3 - 35.0 = +2.3$ | Positive | $20/80 = 0.25$, a deficit |

**Part d.** *Hill snails:* a recent **expansion** fits. Long terminal branches collect singletons. *Pond snails:* a recent **bottleneck** fits. Hidden population structure would fit too. If the sites all come from one region, selection is also possible, so check the pattern across the genome.

With only six copies, these are hints. The full $D_T$ values are about $-0.6$ and $+0.4$, which are well within what chance can produce at constant size.

**Part e. Count the rarer allele instead.** Classes 1 and 5 merge, and so do 2 and 4:

| Minor allele count | 1 | 2 | 3 |
|---|---|---|---|
| Hill snails | $54 + 3 = 57$ | $12 + 5 = 17$ | 6 |

**Nothing important changes.** $S$ is the same. $\pi$ is the same, because $c$ and $6 - c$ have the same weight. So $\theta_W$ and the sign of $D_T$ stand. You lose only the ability to tell rare derived alleles from nearly fixed ones.

**What it means.** $\theta_W$ asks *how many* variable sites there are. $\pi$ asks *how common* the variants are. Demography pulls the two apart.

> **Common mistake.** Saying that the two populations are equally diverse because $S$ is equal. Two pond copies differ at 37 sites on average, and two hill copies at 32.

---

## Problem 15. How long does a genome remember a crash?

A marmot population had $N_e = 10{,}000$. It crashed to $N_e = 100$ for 150 generations and then returned to 10,000. The curves show the expected values for a sample of 10 copies, at different times after the crash ended.

![Diversity and the ratio of pi to Watterson's theta after a bottleneck](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam3_solved_problems_figures/solved_bottleneck_clock.png)

**a.** Check by calculation the value of $\pi$ just after the crash, relative to its value before.

**b.** Team 1 samples 50 generations after the crash. Team 2 samples 8,000 generations after it. What sign of $D_T$ does each team expect?

**c.** Explain in words why the sign flips.

**d.** Team 3 samples 2,200 generations after the crash, finds $D_T \approx 0$, and reports, "This population has always had a constant size." What other evidence in the figure argues against this?

**e.** Which signal lasts longer, the lack of rare variants or the low diversity?

### Solution

**Part a.**

$$
\left(1 - \frac{1}{2(100)}\right)^{150} \approx e^{-150/200} = 0.47
$$

where:
- 100 is the effective size during the crash, and 150 is its length in generations.

The graph shows about 0.48. The small extra comes from mutations that arose during and after the crash.

**Part b.** $D_T$ has the sign of $\pi - \theta_W$, so ask whether $\pi/\theta_W$ is above or below 1.

- **Team 1:** about 1.14, so $D_T$ is **positive**.
- **Team 2:** about 0.95, so $D_T$ is **negative**, though only slightly.

**Part c.** *Just after the crash:* rare variants were lost, and most lineages merged during the crash. The few lineages that passed through it carry old variants, now at intermediate frequency. $\pi$ is high compared with $S$.

*Later:* new mutations appear. Every new mutation starts rare, so rare variants return first. They add fully to $S$ and very little to $\pi$, so the ratio falls below 1. *Much later:* the new variants have had time to drift to all frequencies, and the ratio returns to 1.

**Part d.** At 2,200 generations the ratio is crossing 1 on its way down, so $D_T \approx 0$ is a coincidence of timing. **Diversity** is still only a bit more than half of its old value. With a related population for comparison, the team would see that $\pi$ is too low. A PSMC curve would also show a pile-up of coalescence at the time of the crash.

**Part e.** The low diversity. The lack of rare variants is gone after about 2,000 generations, but $\pi$ needs several tens of thousands of generations, on the order of $2N_e$ to $4N_e$, to recover.

**What it means.** A bottleneck does not have one signature. It has a *sequence* of signatures. $D_T$ near zero is consistent with a constant size, but it does not prove it.

> **Common mistake.** Memorizing "bottleneck means positive $D_T$." That holds only for a *recent* bottleneck.

---

# Lecture 21: Linkage disequilibrium

## Problem 16. Three distances, three times

You measure average $r^2$ between pairs of neutral loci in a tortoise population. The values are already corrected for sample size. One generation takes 25 years.

| Recombination fraction $\rho$ | $r^2$ |
|---|---|
| 0.05 | 0.111 |
| 0.005 | 0.077 |
| 0.0005 | 0.111 |

**a.** Estimate $N_e$ from each distance.

**b.** About how long ago does each estimate apply, in generations and in years?

**c.** The first and last rows have the same $r^2$. Why don't they give the same $N_e$?

**d.** Describe the population's history in one sentence.

**e.** A student forgets the sample-size correction. The sample had 20 gene copies, which adds about $1/20$ to every $r^2$. What $N_e$ does the student get from the first row?

### Solution

**Part a. Turn Sved's formula around.**

$$
E[r^2] \approx \frac{1}{1 + 4N_e\rho} \quad\Longrightarrow\quad N_e \approx \frac{1/r^2 - 1}{4\rho}
$$

where:
- $r^2$ is the squared correlation between alleles at the two loci.
- $\rho$ is the recombination fraction between them.

**Part b. The distance sets the time, about $1/(2\rho)$ generations.**

| $\rho$ | $1/r^2 - 1$ | $N_e$ | Generations ago | Years ago |
|---|---|---|---|---|
| 0.05 | 8 | $8/0.2 = 40$ | 10 | 250 |
| 0.005 | 12 | $12/0.02 = 600$ | 100 | 2,500 |
| 0.0005 | 8 | $8/0.002 = 4{,}000$ | 1,000 | 25,000 |

where:
- $1/r^2 - 1$ equals $4N_e\rho$.

**Part c.** LD is a balance between drift, which builds it, and recombination, which breaks it. At $\rho = 0.05$, recombination is 100 times faster than at $\rho = 0.0005$. To keep the *same* LD against 100 times more recombination, drift must be 100 times stronger, so $N_e$ must be 100 times smaller.

**Part d.** The population has declined steadily, from about 4,000 at 25,000 years ago to about 40 in the last few centuries.

**Part e.** The student uses $r^2 = 0.111 + 0.05 = 0.161$:

$$
N_e \approx \frac{1/0.161 - 1}{0.2} = \frac{5.2}{0.2} = 26
$$

where:
- $0.2 = 4\rho$ for the first row.

That is a third too low, so the decline looks worse than it was. The error matters most where the true $r^2$ is small.

**What it means.** One LD scan is a stack of population-size estimates. Pairs of loci far apart report on the recent past, and pairs close together report on the distant past.

> **Common mistake.** Comparing $r^2$ between distances as if it measured $N_e$ directly. Always include $\rho$.

---

## Problem 17. Crossing curves

The figure shows expected $r^2$ against distance for two deer populations, P and Q. Use 1 cM as $\rho = 0.01$.

![Expected LD against distance for two populations with different histories](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam3_solved_problems_figures/solved_ld_two_histories.png)

**a.** Which population was smaller in the recent past? Which one was smaller in the distant past? Use the curves, not a calculation.

**b.** Estimate $N_e$ for Q at 5 cM and for P at 0.1 cM. About when does each estimate apply?

**c.** Match each population to its history. History 1: 10,000 until 15 generations ago, then 40. History 2: 400 until 60 generations ago, then 20,000.

**d.** You have genotypes only at markers 0.02 cM apart. What wrong conclusion might you reach about which population needs protection?

**e.** A hunter reports a crash in Q "three years ago," with a generation time of 3 years. Could this figure confirm it?

### Solution

**Part a.** Read the right side for the recent past and the left side for the distant past.

- **Recent:** at 5 to 10 cM, Q has clear LD and P has almost none. **Q was smaller recently.**
- **Distant:** at 0.01 to 0.1 cM, P has more LD. **P was smaller long ago.**

**Part b.**

*Q at 5 cM:* $\rho = 0.05$ and $r^2 \approx 0.10$, so

$$
N_e \approx \frac{1/0.10 - 1}{4(0.05)} = \frac{9}{0.2} = 45, \qquad t \approx \frac{1}{2(0.05)} = 10 \text{ generations ago}
$$

where:
- $r^2 \approx 0.10$ is read from the dashed curve.
- $t$ is the approximate age of the information.

*P at 0.1 cM:* $\rho = 0.001$ and $r^2 \approx 0.34$, so $N_e \approx (1/0.34 - 1)/0.004 = 490$, about 500 generations ago.

**Part c.** **Q is history 1** and **P is history 2**. The estimates of 45 and 490 are close to the true values of 40 and 400. They are not exact, because each distance blends information from a range of times.

**Part d.** At 0.02 cM, P has far more LD, so it looks like the small, threatened population. But that LD is left over from long ago. Today P is large. Q is the one in trouble, and only the *long-distance* LD shows it.

**Part e.** Hardly. Three years is one generation. Even loosely linked loci, near $\rho = 0.2$, report on 2 to 3 generations ago. One generation of small size adds little LD. The report would need census data.

**What it means.** High LD means that the population was small *at the time that this distance remembers*.

> **Common mistake.** Calling one population "the one with more LD." The answer here depends on the distance.

---

# Lecture 21: One genome and PSMC

## Problem 18. Three tapirs, three genomes

You sequence one tapir from each of three forests. The bars show heterozygous sites in 100-kb windows along the same 20 Mb of one chromosome. Take $\mu = 1 \times 10^{-8}$ per base pair per generation, and 1 cM as 1 Mb.

![Heterozygous sites along 20 megabases in three genomes](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam3_solved_problems_figures/solved_three_genomes.png)

**a.** Genome 1 averages 100 heterozygous sites per window. Estimate the average TMRCA of its two copies, and $N_e$.

**b.** Do the same for genome 3, which averages 10 per window.

**c.** Genome 2 averages about 104 per window outside two empty stretches of 5.9 Mb and 2.6 Mb. What created the empty stretches? Estimate roughly how long ago the two copies shared an ancestor there.

**d.** Averaged over all 20 Mb, genome 2 has 60 sites per window. A colleague uses only this number and concludes that forest 2 has always had 60% of the $N_e$ of forest 1. Respond.

**e.** Which tapir would benefit most, in its offspring, from mating with an unrelated tapir from its *own* forest?

### Solution

**Part a. Heterozygous sites are a clock.**

$$
\text{sites per bp} = 2\mu T \quad\Longrightarrow\quad T = \frac{100/100{,}000}{2 \times 10^{-8}} = \frac{0.001}{2 \times 10^{-8}} = 50{,}000 \text{ generations}
$$

where:
- $T$ is the TMRCA of the two copies, averaged over the windows.
- the 2 is there because mutations build up on both copies.

Since $E[T_2] = 2N_e$, $N_e \approx 25{,}000$.

**Part b.** Ten times fewer sites means $T = 5{,}000$ generations and $N_e \approx 2{,}500$.

**Part c.** The two copies there are nearly identical over millions of base pairs. They descend from the *same recent ancestral chromosome*: the parents were related. These are IBD segments *within* one individual, so we can use the IBD clock:

$$
E[\text{length}] \approx \frac{50}{t}\text{ cM} \quad\Longrightarrow\quad t \approx \frac{50}{5.9} \approx 8 \quad\text{and}\quad t \approx \frac{50}{2.6} \approx 19 \text{ generations}
$$

where:
- $t$ is the number of generations back to the shared ancestor.
- 5.9 and 2.6 are the lengths in cM.

Two segments give only a rough answer: an ancestor somewhere around 10 to 20 generations ago.

**Part d.** The average hides two very different parts. Outside the runs, genome 2 is as diverse as genome 1, so forest 2 had a *large* long-term $N_e$. The loss is recent and concentrated in the runs. A population with 60% of the size for a long time would show about 60 sites *spread over the whole chromosome*, with no long empty stretches.

**Part e.** **Genome 2.** Its runs come from recent shared ancestors. An unrelated mate from the same forest probably carries different copies there, so the offspring would be heterozygous again, and recessive harmful alleles in the runs would be hidden. For genome 3, low diversity is a property of the whole forest. Any mate from there would be genetically similar.

**What it means.** The *amount* of heterozygosity tells you about long-term size. Its *arrangement* tells you about recent history.

> **Common mistake.** Thinking that an empty stretch has a low mutation rate. A stretch is empty because its two copies are so young that mutations have not had time to appear.

---

## Problem 19. Foxes on both sides of the water

The stylized curves below show PSMC results from one island fox and one mainland fox. The analysis assumed $\mu = 1 \times 10^{-8}$ per base pair per generation and 2 years per generation.

![Inferred effective size through time for island and mainland foxes](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam3_solved_problems_figures/solved_psmc_foxes.png)

**a.** When was the island lineage smallest, and what was its $N_e$ then?

**b.** A new study shows that $\mu$ is really $5 \times 10^{-9}$. How do the date and the $N_e$ in part a change?

**c.** Instead, suppose $\mu$ was right but the generation time is 1 year. What changes?

**d.** The island was cut off by rising seas about 11,000 years ago. A student says, "So the island and mainland foxes were one randomly mating population until then." Do the curves agree?

**e.** The fur trade nearly wiped out the island foxes in the 1800s. Can you see it here? What data would you use instead?

**f.** Give one explanation for the island's low point that does *not* involve a drop in the number of foxes.

### Solution

**Part a.** Between 20,000 and 40,000 years ago, at $N_e \approx 2{,}000$.

**Part b. Everything on both axes scales with $1/\mu$.**

*Why this step:* PSMC counts mutations. If mutations are rarer than we thought, the same number of them needs *more* time. A deeper tree also means a larger population.

Halving $\mu$ **doubles** both: $N_e \approx 4{,}000$, between 40,000 and 80,000 years ago.

**Part c.** Generation time only converts generations into years. The low point was 10,000 to 20,000 *generations* ago. At 1 year each, that is 10,000 to 20,000 **years** ago. $N_e$ stays at 2,000.

**Part d.** No. Two samples from one randomly mating population must have the same coalescence rates, so their curves must coincide before the split. These coincide only **before 200,000 years ago**. The ancestors of the two foxes were already in different populations long before the water rose. Perhaps the future island was already home to a distinct population. A wrong $\mu$ or generation time could shift the dates, but it would have to be wrong by a factor of almost 20 to rescue the claim.

**Part e.** No. A single genome has very few segments that coalesced within about the last $0.1N_e$ generations. For $N_e = 20{,}000$, that is 2,000 generations, or 4,000 years. For the 1800s, use signals of recent ancestry: long runs without heterozygous sites (Problem 18), long-distance LD (Problem 17), or IBD segments (Problem 22). Museum skins from before the crash would be even better.

**Part f.** **Population structure.** PSMC measures the coalescence rate and *calls* it $1/2N_e$. If the foxes lived in several partly isolated groups, a change in the migration between them would also change the coalescence rate, even with a constant total number.

**What it means.** The *shape* of a PSMC curve is more trustworthy than its *axes*. Before you match a dip to an event in history, ask what $\mu$ and what generation time were used.

> **Common mistake.** Changing $N_e$ when the generation time changes. Generation time only stretches the axis in years.

---

# Lecture 21: Admixture and ancestry tracts

## Problem 20. Wildcats and house cats

House cats arrived in a wildcat valley with the first farms. You find a marker allele $i$ at $p_A = 0.05$ in old museum wildcats and $p_B = 0.85$ in house cats. In the valley's wild-living cats today, it is at 0.21. A cat generation is about 3 years. Assume one pulse of mixing.

**a.** Estimate the admixture proportion $m$.

**b.** In today's cats, tracts of house cat ancestry average 5 cM. When did the mixing happen?

**c.** Predict the average length of the *wildcat* tracts.

**d.** Your software cannot detect tracts shorter than 2 cM. Because tract lengths are roughly exponential, the average length of the *detected* tracts is the true average plus 2 cM. If you had used the detected average as the true one, what date would you get?

**e.** What happened to heterozygosity at the marker? Is that good news for wildcat conservation?

### Solution

**Part a. Today's frequency is a weighted average.**

$$
p_A^{\prime} = (1-m)p_A + m\,p_B \quad\Longrightarrow\quad m = \frac{p_A^{\prime} - p_A}{p_B - p_A} = \frac{0.21 - 0.05}{0.85 - 0.05} = \frac{0.16}{0.80} = 0.20
$$

where:
- $p_A^{\prime}$ is the frequency after mixing.
- $p_B - p_A$ is the largest change possible, if house cats replaced everyone.

One marker also drifts, so a real study would average over many.

**Part b. Solve the tract formula for $t$.**

$$
t \approx \frac{100}{(1-m) \times \text{length}} = \frac{100}{(0.80)(5)} = 25 \text{ generations} = 75 \text{ years}
$$

where:
- $1 - m = 0.80$ is the chance that a crossover joins house cat DNA to wildcat DNA. A crossover between two house cat stretches does not end the tract.

**Part c. Switch the roles.** For wildcat tracts, the "other source" is the house cat, so $m$ replaces $1 - m$:

$$
E[\text{length}] \approx \frac{100}{m\,t} = \frac{100}{(0.20)(25)} = 20 \text{ cM}
$$

where:
- $m = 0.20$ is the chance that a crossover switches from wildcat to house cat DNA.

Wildcat tracts are four times longer, because there is four times more wildcat ancestry.

**Part d.** The detected average would be $5 + 2 = 7$ cM:

$$
t \approx \frac{100}{(0.80)(7)} = 18 \text{ generations} = 54 \text{ years}
$$

where:
- 7 cM is too long, because the short tracts are missing.

The mixing looks about 20 years more recent than it was. The fix is to subtract the threshold first.

**Part e.** It rose from $2(0.05)(0.95) = 0.095$ to $2(0.21)(0.79) = 0.33$. That is more than three times higher, but the new variation is house cat DNA. Heterozygosity alone would call this population healthy. A conservation team would also have to ask whether the wildcat's own gene pool is being replaced.

**What it means.** Allele frequencies tell you *how much* mixing there was. Tract lengths tell you *when*.

> **Common mistake.** Using the tract formula with $m$ where it needs $1 - m$. Ask: "What must a crossover join to, for this tract to end?" It must join DNA from the *other* source.

---

## Problem 21. Painted chromosomes

Three duck populations have each received about 20% of their ancestry from mallards. Each row is one 100-cM chromosome. Mallard tracts are red.

![Ancestry tracts on ten chromosomes from each of three populations](https://github.com/Jcbnunez/uvm-popgen/raw/main/Figures/exam3_solved_problems_figures/solved_painted_chromosomes.png)

**a.** Match the populations with these histories: one pulse 4 generations ago, one pulse 50 generations ago, and two pulses (about 80 and 4 generations ago).

**b.** Calculate the expected length of mallard tracts for the two single-pulse histories, with $m = 0.20$.

**c.** A student averages all the tracts in population 2 and uses the formula once. Why is the resulting date misleading?

**d.** In which of the single-pulse populations would LD extend over longer distances? Could a bottleneck produce the same LD? How would you tell them apart?

**e.** After 2,000 generations, would the mallard ancestry be gone?

### Solution

**Part a.**

- **Population 3: one pulse 4 generations ago.** A few very long tracts, and several chromosomes with none.
- **Population 1: one pulse 50 generations ago.** Many short tracts on every chromosome.
- **Population 2: two pulses.** A mix: many tiny tracts from the old pulse, and a few very long ones from the recent one.

**Part b.**

$$
\frac{100}{(0.80)(4)} = 31 \text{ cM}, \qquad \frac{100}{(0.80)(50)} = 2.5 \text{ cM}
$$

where:
- $0.80 = 1 - m$, and 4 and 50 are the generations since each pulse.

**Part c.** The formula assumes a single $t$. An average over both kinds of tract gives a date in between, when nothing happened. The clue is the *spread* of lengths: there are more very long and more very short tracts than one exponential distribution allows. Fit two pulses instead.

**Part d.** **Population 3.** A long mallard tract carries a whole set of mallard alleles together, so alleles are correlated over tens of cM. This is admixture LD.

A recent bottleneck also creates long-distance LD. To tell them apart, look at diversity and ancestry:

| | Admixture | Bottleneck |
|---|---|---|
| Heterozygosity | Raised | Lowered |
| Alleles in LD | Those that differ between mallards and the native duck | Any alleles |
| Long segments | Match mallards | Match each other |

**Part e.** Not necessarily. Neutral mallard DNA would still make up about 20% on average across the genome, although drift would remove it in some places and fix it in others. Only the *tracts* would be shorter, about $100/(0.80 \times 2000) = 0.06$ cM. Recombination chops ancestry up. It does not remove it.

**What it means.** The *amount* of red gives $m$. The *length* of the red pieces gives $t$. These three populations have the same $m$ and very different histories.

> **Common mistake.** Saying that population 1 has more mallard ancestry because it has more tracts. It has more *pieces*, not more red.

---

# Lecture 21: Identity by descent and caveats

## Problem 22. Distant relatives in the valley

You compare genomes between pairs of people, and look for IBD segments, which are long stretches that match.

| Pair or group | Average segment length | Note |
|---|---|---|
| Pair 1 | 12.5 cM | All segments detected |
| Pair 2 | 2 cM | All segments detected |

You then compare random pairs of residents in two places, using only segments longer than 3 cM.

| Place | Segments shared per pair | Average length of those segments |
|---|---|---|
| Mountain valley | 9 | 4.25 cM |
| Port city | 0.3 | 4.4 cM |

**a.** Estimate how many generations ago each pair's shared ancestors lived.

**b.** Why is the IBD formula $50/t$, while the ancestry tract formula has $100/t$?

**c.** For segments above a 3-cM cutoff, the average length is 3 cM plus the true average. Date the shared ancestors of the valley residents, using 25 years per generation.

**d.** What do the *numbers* of segments say about the two places?

**e.** Two residents of the port city share no IBD segment above 3 cM. Are they unrelated?

### Solution

**Part a.**

$$
t \approx \frac{50}{\text{length}}: \qquad \text{Pair 1: } \frac{50}{12.5} = 4, \qquad \text{Pair 2: } \frac{50}{2} = 25 \text{ generations}
$$

where:
- $t$ is the number of generations from each person back to the shared ancestor.

Pair 1 could be third cousins, who share great-great-grandparents.

**Part b.** Count the meioses that can cut a segment. An ancestry tract travels down **one** line of descent, from the admixture to a person living now: $t$ meioses. An IBD segment must survive down **two** lines, one to each person: $2t$ meioses. Twice the cuts means half the length. (The ancestry formula also has $1 - m$, because some crossovers do not switch ancestry.)

**Part c.** The true average is $4.25 - 3 = 1.25$ cM:

$$
t \approx \frac{50}{1.25} = 40 \text{ generations} \approx 1{,}000 \text{ years}
$$

where:
- 1.25 cM is the average length with the cutoff removed.

This is an average over many ancestors, so read it as "roughly a thousand years ago."

**Part d.** Valley residents share **30 times** more long segments than city residents. Any two of them have many common ancestors about 40 generations ago. This is the signature of a small founding group that stayed fairly isolated. In the city, the ancestral population was large, so two people rarely share a recent ancestor. The segments they do share have a similar *length*, but there are very few of them.

**Part e.** No. All people share ancestors if we go back far enough. Sharing no long segment means that no shared ancestor was *recent enough, and lucky enough,* to leave one. With $t = 1{,}000$, the average segment is 0.05 cM, far too short to detect. Even some fairly close cousins, such as fourth cousins, share no detectable segment by chance.

**What it means.** The *length* of IBD segments tells you when shared ancestors lived. The *number* of segments tells you how small the population was at that time.

> **Common mistake.** Forgetting the cutoff. Using 4.25 cM directly gives $t = 12$ generations, or 300 years, which is far too recent.

---

## Problem 23. Right or wrong?

Each statement comes from a draft report. Decide whether it is justified, and say what you would check.

**a.** "We pooled 20 frogs from the north pond and 20 from the south pond. $D_T = +1.7$ across the genome, so the frogs went through a recent bottleneck."

**b.** "This moth now numbers in the billions, so its nucleotide diversity must be very high."

**c.** "PSMC gives $N_e = 3{,}000$ at 50,000 years ago, so 3,000 lynx were alive at that time."

**d.** "Our model of a split 5,000 generations ago had the highest likelihood of the three models we tried, so the split happened then."

**e.** "$D_T = -1.8$ at our candidate gene, so it experienced a selective sweep. The genome-wide average is $-1.7$."

### Solution

**Part a. Not justified.** Pooling two isolated ponds creates the same pattern. Alleles that are common in one pond and rare in the other look *intermediate* in the pool, which raises $\pi$ compared with $\theta_W$. **Check:** calculate $D_T$ in each pond separately, and $F_{ST}$ between them. If $D_T$ is near zero within ponds, the signal was structure.

**Part b. Wrong.** Diversity reflects long-term $N_e$, which is dominated by the small past. If the moth exploded recently from a small population, $\pi$ is still low. New mutations need on the order of $N_e$ generations to build diversity up. **Check:** look for a negative $D_T$, the mark of growth.

**Part c. Not justified.** PSMC estimates *effective* size, as an inverse coalescence rate. The census is usually several times larger, because of unequal reproduction. Population structure can also distort the value. **Check:** the assumed $\mu$ and generation time, which set the scale of both axes.

**Part d. Not established.** It is the best of *three*. A fourth model, for example one with gene flow after the split, might fit better, and different histories can give almost the same SFS. **Check:** more models, and evidence of a different kind, such as LD or cross-population coalescence.

**Part e. Not justified.** The gene looks like the rest of the genome. A genome-wide negative $D_T$ points to demography, probably growth. **Check:** whether the gene is an outlier against the genome-wide distribution, and whether diversity drops locally around it.

**What it means.** A pattern rarely has one cause. Before you name a history, ask what *else* would produce the same number, and which second measurement would separate the two.

---

# Putting it all together

## Problem 24. Four islands, four histories

One lizard species lives on four islands. Researchers sampled each island in the same way. Assume $\mu = 1 \times 10^{-8}$ per base pair per generation.

| Island | $\pi$ | Genome-wide $D_T$ | $r^2$ at 5 cM | IBD segments above 3 cM, per pair | Heterozygous sites along one genome |
|---|---|---|---|---|---|
| **A** | 0.0040 | 0.0 | 0.01 | 0.1 | Even, at a medium level |
| **B** | 0.0026 | $+1.3$ | 0.12 | 9 | Medium, with long empty stretches |
| **C** | 0.0012 | $-1.6$ | 0.01 | 0.1 | Even, at a low level |
| **D** | 0.0062 | $+0.6$ | 0.07 | 0.2 | High, with blocks that match a neighboring species |

**a.** Match each island with a history: constant size, recent expansion from a small population, recent bottleneck, or recent admixture. Give two pieces of evidence for each.

**b.** Estimate the long-term $N_e$ of island A.

**c.** For island B, use the LD to estimate recent $N_e$. Then, assuming that B started with the diversity of A, estimate how many generations it has been that small.

**d.** On island D, 30% of ancestry comes from the neighboring species, in tracts that average 2.5 cM. When did they mix?

**e.** Which island's history would be missed by someone who measured only $\pi$?

**f.** A gene on island A has $D_T = -2.4$ and almost no diversity for 100 kb around it. A gene on island C has $D_T = -1.7$. Which one is the better candidate for a selective sweep?

### Solution

**Part a. Use one line of evidence to suggest a history, and another to confirm it.**

| Island | History | Evidence |
|---|---|---|
| A | Constant size | $D_T$ is zero. There is little long-distance LD and little IBD. |
| B | Recent bottleneck | $D_T$ is positive and $\pi$ is reduced. Long-distance LD is high, many IBD segments are shared, and there are long empty stretches. |
| C | Recent expansion | $D_T$ is strongly negative. $\pi$ is low, but there is no sign of recent small size in the LD or the IBD. |
| D | Admixture | $\pi$ is *raised*, while LD is also high. Blocks match another species. |

Islands B and C both have low diversity, but B lost it recently and C has not yet built it up. Islands B and D both have long-distance LD, but $\pi$ moves in opposite directions.

**Part b.**

$$
N_e = \frac{\pi}{4\mu} = \frac{0.0040}{4 \times 10^{-8}} = 100{,}000
$$

where:
- $\pi$ and $\mu$ are both per base pair.

**Part c.** First the size, with $\rho = 0.05$:

$$
N_e \approx \frac{1/r^2 - 1}{4\rho} = \frac{8.33 - 1}{0.2} = 37
$$

where:
- $1/r^2 = 1/0.12 = 8.33$.

This applies to about $1/(2\rho) = 10$ generations ago. Now the time. Island B keeps $0.0026/0.0040 = 0.65$ of the diversity:

$$
0.65 = e^{-t/2N_e} \quad\Longrightarrow\quad t = -2(37)\ln(0.65) = 32 \text{ generations}
$$

where:
- $e^{-t/2N_e}$ is the fraction of heterozygosity left after $t$ generations at size $N_e$.

**Part d.**

$$
t \approx \frac{100}{(1 - 0.30)(2.5)} = 57 \text{ generations}
$$

where:
- $1 - 0.30 = 0.70$ is the chance that a crossover joins a tract to native DNA.

**Part e.** Every island except A would be misread in some way. $\pi$ alone would rank D as the "healthiest" and hide its hybrid ancestry. It would treat B and C as the same problem, although B is small *now* and C is large *now*. For conservation, **B** is the urgent case.

**Part f.** The gene on **island A**. It is an extreme outlier against a genome-wide average of zero, and it has the wide valley of a sweep. The gene on island C is typical of its genome ($-1.7$ against $-1.6$), so demography explains it.

**What it means.** Each statistic reads the same genealogies through a different window. Diversity reads the long term, $D_T$ reads the balance of branch lengths, and LD, IBD, and tract lengths read the recent past. A history is convincing when several windows show the same view.

---

## Last check before the exam

Most lost points come from a short list of slips. Before you hand in an answer, ask:

1. **Did I use $2N$, not $N$?** Diploids carry two gene copies each.
2. **Is this an expectation or a single locus?** $H_t$ and $E[T_2]$ are averages. One locus can do almost anything.
3. **$N$ or $N_e$?** A new mutation starts at $1/2N$. Drift and coalescence run at $1/2N_e$.
4. **Which mean?** For population size through time, use the harmonic mean. The smallest generations dominate.
5. **Is $\lvert S\rvert$ above or below 1?** Decide this before you call a mutation harmful, helpful, or effectively neutral.
6. **Are my units consistent?** $\mu$ per site or per locus, time in generations or years, length in Morgans or centimorgans.
7. **Which time does this signal read?** Long-distance LD, long IBD segments, and long tracts are recent. Short ones are old.
8. **$50/t$ or $100/t$?** IBD goes down two lines of descent. An ancestry tract goes down one.
9. **Could structure, selection, or timing give the same pattern?** Name the alternative, and the measurement that would rule it out.
10. **Did I say what the number means?** A number without a sentence about biology is half an answer.
