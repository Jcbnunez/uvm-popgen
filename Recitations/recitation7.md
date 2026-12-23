# Booming Grounds: Effective Population Size and the Limits of Selection in Prairie Chickens

## Background

Every spring before dawn, male greater prairie chickens (*Tympanuchus cupido*) gather on a patch of short grass called a **lek**, or booming ground. They inflate orange air sacs on their necks, stamp their feet, and make a low "booming" call that carries for kilometers. Hens visit the lek, watch the display, and choose a mate. Most hens choose the same one or two dominant males. Most males on the lek never mate at all.

Prairie chickens once numbered in the millions across the tallgrass prairie. As prairie was plowed for row crops, the birds disappeared from most of their range. In this exercise, a remnant population survives on two small grassland sanctuaries in southeastern Illinois, about 640 km from the nearest large prairie chicken populations. Counts fell from thousands of birds in the 1930s to a few dozen by 1990, even though the sanctuaries were protected and the habitat was managed.

Then something else went wrong. Biologists checking nests noticed that **fewer and fewer eggs were hatching**. The hens were laying normal clutches, but many eggs were never fertilized or the embryos died. Hatching success in the large, healthy populations of Kansas and Minnesota stayed high.

The **Prairie Grouse Recovery Team** has three questions.

1. **How small is this population, really?** The spring count is about 60 birds. Is that the number that matters for drift?
2. **Why are eggs failing?** Did the hatching problem come from the population's small size, and how?
3. **What should we do?** The options are to expand the habitat and wait for numbers to grow, or to translocate birds from Kansas and Minnesota.

**Notation.** At any locus, allele $i$ has frequency $p$ and allele $j$ has frequency $q=1-p$. Genotypes are $ii$, $ij$, and $jj$. $N$ is the census number of breeding-age adults, and $N_e$ is the effective population size. $H$ is heterozygosity. For selection, we use the fitness scheme from lecture 19, in which $i$ is the new (mutant) allele:

| Genotype | $w$ |
|---|---|
| $ii$ | $1+s$ |
| $ij$ | $1+hs$ |
| $jj$ | $1$ |

Here $s>0$ means $i$ is beneficial and $s<0$ means $i$ is deleterious. $h$ is the dominance of $i$ ($h=0$ recessive, $h=0.5$ additive, $h=1$ dominant).

**Assumptions.** Prairie chickens breed at one year old and rarely live past three or four, so take one generation as about **2 years**. The Illinois sanctuaries exchange no birds with any other population (until Part C). All numbers are illustrative.

---

## Data and Parameters

### Spring lek survey, Illinois sanctuaries (1990)

| | Count |
|---|---|
| Hens that nested | 32 |
| Males displaying on leks | 28 |
| Males observed mating | 4 |
| Census of breeding-age adults, $N$ | 60 |

### Effective population size by generation (from census and lek data)

| Generation | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 |
|---|---|---|---|---|---|---|---|---|---|---|
| Years | 1970–71 | 1972–73 | 1974–75 | 1976–77 | 1978–79 | 1980–81 | 1982–83 | 1984–85 | 1986–87 | 1988–89 |
| $N_e$ | 400 | 300 | 200 | 100 | 40 | 20 | 10 | 10 | 12 | 16 |

### Genetic and reproductive data

| Population | Year | $H$ (average over 10 microsatellites) | Hatching success (% of eggs) |
|---|---|---|---|
| Illinois | 1970 | 0.60 | 91% |
| Illinois | 1990 | 0.48 | 56% |
| Kansas (large, $N_e\approx5000$) | 1990 | 0.62 | 90% |

---

# Part A: Who Actually Breeds?

## Question 1: The lek and the sex ratio

From lecture 18, when $N_f$ females and $N_m$ males breed,

$$
N_e=\frac{4N_fN_m}{N_f+N_m}
$$

where:

- $N_e$ = effective population size
- $N_f$ = number of females that breed
- $N_m$ = number of males that breed

a. Calculate $N_e$ for 1990 two ways: (i) assuming all 28 displaying males breed, and (ii) using only the 4 males seen mating. Which is correct for predicting drift, and why? What is $N_e/N$ in each case?

b. **Graph it.** Hold $N_f=32$ and calculate $N_e$ for $N_m=1, 2, 4, 8, 16, 32, 64, 128$. Plot $N_e$ (y-axis) against $N_m$ (x-axis, log scale). Draw a horizontal line at $4N_f=128$. What happens to $N_e$ as males become very common? As they become very rare?

c. The equation can be rewritten as

$$
\frac{1}{N_e}=\frac{1}{4N_m}+\frac{1}{4N_f}
$$

where:

- $\frac{1}{4N_m}$ = drift contributed by sampling the male half of the gene pool
- $\frac{1}{4N_f}$ = drift contributed by sampling the female half of the gene pool

Show that this is the same equation as above (combine the fractions). Then **argue it**: every chick gets exactly half its genes from its father. If only 4 males are fathers, those half-sets of genes are drawn from just 8 gene copies. Use this idea to explain why the rarer sex controls $N_e$, no matter how many of the other sex there are.

d. **Argue it.** A volunteer suggests releasing 20 extra captive-raised males onto the lek to "boost the population." Use your graph and the lek data to predict whether this would raise $N_e$. (Hint: what would hens do?)

e. **Argue it.** Even among the 32 hens, some raised large broods and some lost every nest to predators. The sex-ratio formula assumes every breeder of a given sex contributes equally on average. Would unequal nest success make the true $N_e$ higher or lower than your answer in part (a)? Explain in one or two sentences.

## Question 2: The memory of a bottleneck

From lecture 18, the long-term effective size over $T$ generations is the **harmonic mean**:

$$
\bar N_e=\frac{T}{\frac{1}{N_{e,1}}+\frac{1}{N_{e,2}}+\cdots+\frac{1}{N_{e,T}}}
$$

where:

- $\bar N_e$ = long-term effective population size
- $T$ = number of generations
- $N_{e,t}$ = effective size in generation $t$

a. Using the 1970–1989 table, calculate the arithmetic mean and the harmonic mean of $N_e$.

b. **Graph it.** Plot $N_e$ against generation (y-axis on a log scale). Add horizontal lines for the arithmetic mean and the harmonic mean. Which mean sits closer to the bottleneck years?

c. Drift removes the fraction $\frac{1}{2N_e}$ of heterozygosity each generation. Calculate $\frac{1}{2N_{e,t}}$ for each generation and **graph it** as a bar chart. What fraction of the total loss over the 20 years happened in generations 6–10? **Argue it:** use this bar chart to explain why the harmonic mean, not the arithmetic mean, is the right average.

d. A board member says: "Numbers were in the hundreds for most of the 1970s, so we can't have lost much variation." Respond using your answers from (a) and (c).

e. Suppose a wet spring in 1990 let the population boom so that $N_e=5000$ for one generation. Recalculate the harmonic mean over all 11 generations. Does one great year undo the bottleneck? Why not?

## Question 3: Does the loss of heterozygosity fit?

From lectures 17 and 18,

$$
H_T=H_0\left(1-\frac{1}{2\bar N_e}\right)^T
$$

where:

- $H_0$ = heterozygosity at the start (1970)
- $H_T$ = expected heterozygosity after $T$ generations
- $\bar N_e$ = harmonic-mean effective size over those $T$ generations

a. Using your harmonic mean from Question 2, predict $H$ in 1990. Compare with the observed value of 0.48. Now repeat the prediction using the **arithmetic** mean and using the **census** size $N=60$. Which prediction fits?

b. **Argue it.** The census was never lower than 60 birds during the 1980s, yet the data fit an effective size much lower than that. Give two biological reasons from this exercise that explain the gap between $N$ and $N_e$.

c. Kansas has $H=0.62$ and Illinois started at 0.60 in 1970. What does this suggest about how much variation Illinois had before the bottleneck?

---

# Part B: When Selection Stops Working

## Question 4: The scaled selection coefficient

Lecture 19 showed that a new mutation's fate depends on how strong selection is relative to drift, and that the deciding quantity is $S=4N_ehs$. From Kimura's result, for a new mutation that starts as one copy, the fixation probability **relative to a neutral mutation** is approximately

$$
R=\frac{S}{1-e^{-S}}
\qquad\text{with}\qquad
S=4N_ehs
$$

where:

- $R$ = fixation probability of the mutation divided by that of a neutral mutation ($R=1$ means "behaves like a neutral allele")
- $S$ = scaled selection coefficient: selection on heterozygotes measured in units of drift
- $hs$ = fitness advantage ($hs>0$) or cost ($hs<0$) of the heterozygote, which is where a new mutation almost always finds itself
- $N_e$ = effective population size

(Lecture 19 puts the boundary between drift and selection at $4N_e|hs|\approx1$, which is $|S|\approx1$. Some textbooks use $2N_e|hs|\approx1$. For a rough boundary that factor of 2 does not matter.)

**Caution.** This formula counts only selection on heterozygotes. It is accurate when $h$ is near 0.5 and becomes a rough approximation as $h$ moves away from 0.5. When $h=0$ it gives $S=0$ and $R=1$, but selection still acts on the $ii$ homozygotes once the allele drifts up, so the allele is weakly selected, not neutral (Questions 5d and 6c).

a. **Graph it.** Calculate $R$ for $S=-5,-2,-1,-0.5,0.5,1,2,5,10$. At $S=0$ the formula gives $0/0$, but $R\to1$ (try $S=0.001$ on your calculator). Plot $R$ against $S$ from $-5$ to $10$, and draw a horizontal dashed line at $R=1$.

b. Shade the region $-1<S<1$. In this "nearly neutral zone," how different is $R$ from 1? What does this mean for a slightly deleterious allele?

c. For $S>5$, how does $R$ compare with $S$? For $S<-5$, what is $R$ close to? Describe in words what selection is doing in each region.

d. **Argue it.** $S$ depends on $N_e$ as well as on $hs$. Explain why the **same mutation**, with the same effect on fitness, can be effectively neutral in one population and strongly selected in another.

## Question 5: Why are eggs failing?

Biologists suspect that many loci carry mildly deleterious alleles that reduce embryo survival. Consider one such allele with $s=-0.04$ and $h=0.25$, so that heterozygous embryos are 1% less likely to hatch.

a. Calculate $S$ and $R$ for this allele in Kansas ($N_e=5000$), in Illinois in 1970 ($N_e=400$), and in Illinois in the 1980s ($N_e\approx14$). In which population does it behave like a neutral allele? (With $h=0.25$ these values of $R$ are approximate. That does not change the comparison.)

b. **Graph it.** On one graph with $N_e$ on a log-scale x-axis from 1 to 10,000, plot $|S|$ for three alleles: $hs=-0.001$, $-0.01$, and $-0.05$. Draw a horizontal line at $|S|=1$. For each allele, read off the $N_e$ below which it enters the nearly neutral zone. Mark the Kansas and the 1980s Illinois values of $N_e$ on the x-axis.

c. **Argue it.** In Kansas, alleles like this one are kept rare by selection. Illinois started the 1970s carrying many harmful alleles at low frequency, at many loci. In the 1980s the mild ones drift almost as if they were neutral. Drift has no preferred direction, so it barely changes the **average** frequency of harmful alleles. What it does change is how many chicks carry **two copies**: as heterozygosity falls (Question 3), homozygotes become more common across the genome. Explain how this could add up to the drop in hatching success from 91% to 56% in only about 10 generations. Which would contribute more to a drop this fast: mild alleles like this one, or strongly harmful recessive alleles that heterozygotes used to hide? Why does the drop come mainly from alleles that were **already present** in 1970, not from new mutations? (Hints: think about many loci at once. Here an $ii$ embryo is only 4% less likely to hatch. What if it always died? A new neutral mutation takes about $4N_e$ generations to fix by drift. How many generations is that for $N_e\approx14$?)

d. **Argue it.** Now consider a **fully recessive** deleterious allele ($h=0$, $s=-0.5$). When it is rare, it is almost always in heterozygotes. What is $S$? While it is rare, is this allele hidden from selection in Kansas too? Is it still hidden once it becomes common enough to appear in $ii$ homozygotes? In a small population, homozygotes become more common because relatives mate with each other. Explain why this means small populations face two problems: weak selection against mildly harmful alleles (parts a and b) and exposure of hidden recessive ones (inbreeding depression).

e. **Argue it.** Hatching success fell, but the population did not go extinct right away. Why does natural selection not simply restore hatching success? (Hint: what is $S$ for each mild allele? And at a locus where Illinois has already lost $j$, what is left for selection to choose?)

## Question 6: Can Illinois adapt?

A parasitic worm spread by ring-necked pheasants infects prairie chickens. Suppose a mutation $i$ arises that makes birds resistant, with $s=+0.04$.

a. Calculate $S$ and $R$ for this beneficial mutation in Kansas and in 1980s Illinois, first assuming it is dominant ($h=1$) and then assuming it is additive ($h=0.5$).

b. **Argue it.** In which population does the resistance allele behave almost like a neutral allele? What does this mean for a small population facing a new parasite?

c. **Argue it.** Now suppose the resistance allele is **recessive** ($h=0$). What is $S$ when the allele is rare, in **both** populations? The formula then gives $R=1$, but this is too pessimistic: once the allele drifts up, $ii$ homozygotes appear and selection favors them. A more exact calculation gives $R\approx23$ in Kansas and $R\approx1.4$ in Illinois. Compare these with your dominant result. Explain the Haldane sieve in your own words, and say why recessive beneficial alleles are at a disadvantage even in Kansas, and why a small population almost cannot use them at all.

d. **Argue it.** Kansas also produces many more new mutations each generation than Illinois (about $2N\mu$ copies). Combine this with your answer to (a) to explain why large populations adapt faster for two separate reasons.

---

# Part C: Genetic Rescue

## Question 7: Translocation

In the early 1990s the team considers bringing in about 150 birds from Kansas and Minnesota over 5 years. Assume that this raises $N_e$ from about 14 to about 60 (more males win matings on more leks, and more hens nest) and that the new birds carry alleles that Illinois lost.

a. **Graph it.** Starting from $H=0.48$ in 1990, plot expected $H$ for the next 10 generations under (i) no translocation ($N_e=14$) and (ii) translocation ($N_e=60$). For (ii), ignore the new alleles the migrants bring in, which would raise $H$ even further. How much variation does the translocation save on its own?

b. Recalculate $S$ for the egg-viability allele from Question 5 ($hs=-0.01$) with $N_e=60$. Has the allele left the nearly neutral zone? What does this mean for purging such alleles in the future?

c. **Argue it.** The Kansas birds carry the "good" allele $j$ at many loci where Illinois has fixed the harmful allele $i$. Explain why bringing in $j$ copies can restore hatching success within a few generations, much faster than waiting for back-mutation.

d. **Argue it.** List one genetic risk of translocation. (Hint: recitation 4. Could Illinois birds have local adaptations that Kansas birds lack?) Explain why the team might still judge the benefit worth the risk.

> **Small populations cannot see small effects.** The spring count of 60 prairie chickens overstated the population's genetic size by roughly fourfold, because only a handful of males fathered the chicks. The population also still carried the memory of its 1980s crash. In a population that small, drift is strong enough to overpower selection on any allele whose effect is below about $1/(4N_e)$. Mildly harmful alleles that a large population would purge drift freely, and over many generations some of them fix. Inbreeding adds a second, faster problem: it exposes strongly harmful recessive alleles that heterozygotes used to hide. Together, many such loci can cut hatching success nearly in half. Weak selection also slows adaptation, because beneficial alleles of small effect behave almost as if they were neutral. This is why conservation genetics focuses on $N_e$ rather than $N$, and why moving a modest number of new birds into a small population, a genetic rescue, can do what decades of habitat protection could not.

---

## Analytical Questions (about 500 words)

*Write a briefing of about 500 words for the **Prairie Grouse Recovery Team**. The team is choosing between expanding habitat and waiting for numbers to grow, and translocating birds from Kansas and Minnesota. Address each of the following, citing your numbers.*

1. **How small is the population?** Report the census size, the effective size from the lek data, and the harmonic-mean effective size from 1970–1989. Explain in plain language why they differ.
2. **Is the loss of heterozygosity explained by drift?** Compare your predicted 1990 heterozygosity with the observed value, and say which measure of population size gives the best prediction.
3. **Why are eggs failing?** Use the scaled selection coefficient to explain how a small $N_e$ lets mildly harmful alleles accumulate, separate this from inbreeding depression caused by recessive alleles, and say which better explains a drop this fast.
4. **Can the population adapt on its own?** Use your Question 6 results to explain what a small $N_e$ means for responding to new threats such as parasites.
5. **What should the team do?** Compare habitat expansion alone with translocation. Which one restores lost alleles, and which one only slows further loss? Note at least one risk of translocation.
6. **What additional data would you collect?** Give at least three suggestions and say what each would tell you. (Examples: record which males mate on each lek every year to track $N_e$; genotype chicks to measure each male's paternity directly; track hatching success and $H$ in the years after translocation to test the rescue; compare Illinois, Kansas, and Minnesota birds at many loci to look for local adaptation; screen translocated birds for disease.)
