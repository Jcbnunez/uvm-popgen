# Native or Invader? Reading the Genealogies of Lake Champlain Sea Lampreys

## Background

The sea lamprey (*Petromyzon marinus*) is a jawless fish that feeds by clamping onto a host fish, rasping a hole through its skin, and drinking its blood. Larvae live buried in stream mud for several years, filter feeding. They then transform, move into open water to feed on fish for a year or two, and finally swim up streams to spawn once and die. In Lake Champlain, lamprey wounds are common on lake trout and landlocked Atlantic salmon, and the basin has spent decades treating spawning streams with lampricide.

A question that sounds academic has real consequences for management: **are Lake Champlain's sea lampreys native, or are they invaders?**

- **The canal hypothesis.** The Champlain Canal opened in **1823**, connecting the lake to the Hudson River and the Atlantic coast. Sea lampreys invaded the upper Great Lakes through shipping canals in the 1900s, so perhaps Champlain was invaded the same way, about 200 years ago.
- **The native hypothesis.** After the glaciers melted, the Champlain basin was flooded by an arm of the sea (the Champlain Sea). When the sea drained about **10,000 years ago**, marine fish trapped in the lake may have become landlocked, lampreys included.

Both hypotheses say the Champlain lampreys came from the Atlantic. They differ only in **when**. We cannot watch history, but every gene copy in a living lamprey carries a hidden genealogy, and the shape and depth of that genealogy depend on when, and in how small a population, its lineages have been merging.

The **Champlain Basin Lamprey Working Group** has three questions.

1. **What does diversity tell us?** Champlain lampreys carry about half the diversity of Atlantic lampreys. Can 200 years explain that?
2. **What should the genealogies look like** under each hypothesis, and what do the data show?
3. **What should we do?** If the lampreys are invaders, closing the canal route and aiming for eradication makes sense. If they are native, the goal is long-term suppression, and the canal is irrelevant.

**Notation.** $N$ is the census number of adults and $N_e$ is the effective population size. A diploid population has $2N_e$ gene copies at a locus. $n$ is the number of gene copies we sample, and $k$ is the number of lineages remaining at some point as we trace the sample back in time. $\mu$ is the mutation rate per generation. At a segregating site, call the ancestral allele $i$ and the derived (mutant) allele $j$. In Question 7, $c$ counts how many sampled copies carry $j$ (the SFS class). This is **not** the $c$ used for the coalescence probability in lecture 20; here that probability is always written $1/2N_e$.

**Assumptions.** Take one lamprey generation as about **6 years** (several years as larvae, one or two as parasites). That makes the canal about **33 generations** old and the end of the Champlain Sea about **1,700 generations** ago. Assume neutrality and no recombination within each locus. All numbers are illustrative.

---

## Data and Parameters

### Sequence data

Twenty unlinked nuclear loci, each 800 base pairs long (16,000 bp in total), were sequenced in $n=10$ gene copies (5 fish) from Champlain spawning streams and $n=10$ gene copies from Atlantic coastal rivers (Connecticut and Hudson). The derived allele at each site was identified using a related species (the river lamprey) as an outgroup.

| | Atlantic | Lake Champlain |
|---|---|---|
| Nucleotide diversity per site, $\pi$ | 0.0039 | 0.0020 |
| Average pairwise differences, summed over 20 loci | 62.2 | 32.3 |
| Segregating sites $S$, summed over 20 loci | 200 | 80 |
| Loci where Champlain has an allele not seen in the 10 Atlantic copies | | 9 of 20 |
| Loci where all 10 Champlain copies form their own cluster on the gene tree | | 4 of 20 |
| Loci with a positive $\pi-\theta_W$ (see Question 7) | 4 of 20 | 17 of 20 |

### Site frequency spectrum (number of segregating sites where the derived allele $j$ is carried by $c$ of the 10 sampled copies)

| Derived count | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | Total |
|---|---|---|---|---|---|---|---|---|---|---|
| Atlantic | 104 | 30 | 17 | 12 | 10 | 8 | 7 | 6 | 6 | 200 |
| Lake Champlain | 12 | 10 | 10 | 9 | 9 | 8 | 8 | 7 | 7 | 80 |

### Other parameters

| Parameter | Value |
|---|---|
| Mutation rate per site per generation, $\mu$ | $1\times10^{-8}$ |
| Mutation rate per 800-bp locus per generation | $8\times10^{-6}$ |
| Adult spawners counted in Champlain streams each year | several thousand |

---

# Part A: Two Gene Copies

## Question 1: Tracing two lineages by hand

Build a toy population of $N=4$ diploid lampreys, so there are $2N=8$ gene copies per generation. Number them 1 to 8. You need an 8-sided die (or a random-number app).

From lecture 20, two lineages pick the same parent copy in the previous generation with probability

$$
P(\text{coalescence in one generation})=\frac{1}{2N}
$$

where:

- $2N$ = number of gene copies in the parental generation
- the "1" = the single parent copy the second lineage must pick to match the first

a. **Simulate it.** Start with two sampled copies. Each generation back, roll the die twice, once for each lineage, to choose its parent copy. If the two numbers match, the lineages have coalesced. Record the number of generations $T_2$ it took. Repeat 10 times, drawing the first two runs as a grid (generations as rows, copies 1 to 8 as columns) with the two lineages traced as lines.

b. **Graph it.** Pool the class data and draw a histogram of $T_2$. On the same axes, plot the expected proportion

$$
P(T_2=t)=\left(1-\frac{1}{2N}\right)^{t-1}\frac{1}{2N}
$$

where:

- $t$ = the generation (counting back) in which the lineages first coalesce
- $\left(1-\frac{1}{2N}\right)^{t-1}$ = probability of failing to coalesce in each of the first $t-1$ generations

for $t=1$ to 20. How close is the class mean to $2N=8$?

c. **Argue it.** The single most likely value of $T_2$ is 1, yet the mean is 8. Explain how both can be true. What does this tell you about how much you can conclude from the genealogy of **one** locus?

## Question 2: How deep are lamprey genealogies?

From lecture 20,

$$
E[T_2]=2N_e
$$

where:

- $E[T_2]$ = expected number of generations back to the common ancestor of two gene copies
- $N_e$ = effective population size

a. Use $\pi=4N_e\mu$ (lecture 20, where $\pi$ is the expected number of differences per site between two copies and $\mu$ is the per-site mutation rate) to estimate $N_e$ for the Atlantic population.

b. Calculate $E[T_2]$ for the Atlantic population in generations and in years. Compare it with the age of the canal (200 years) and of the Champlain Sea (10,000 years). Are the genealogies of Atlantic lampreys mostly older or younger than either event?

c. **Argue it.** Most of the time depth in a Champlain genealogy could therefore sit in the Atlantic, before Champlain lampreys existed, under either hypothesis. Why does that make the question "native or invader?" hard to answer from the depth of a single tree?

## Question 3: Can 200 years explain the lost diversity?

Two lineages that remain separate are the same thing as heterozygosity that has not yet been lost. From lectures 17 and 20,

$$
\frac{H_t}{H_0}=\left(1-\frac{1}{2N_e}\right)^t\approx e^{-t/(2N_e)}
$$

where:

- $H_0$ = diversity when the population was founded
- $H_t$ = expected diversity $t$ generations later (with too little time for new mutations to matter)
- $t$ = generations since founding
- $N_e$ = effective population size since founding

Under the canal hypothesis, Champlain was founded from the Atlantic about $t=33$ generations ago, so $H_0$ is roughly the Atlantic diversity.

a. **Graph it.** Calculate $H_t/H_0$ after 33 generations for $N_e=10,25,50,100,1{,}000$, and $10{,}000$. Plot $H_t/H_0$ (y-axis) against $N_e$ (x-axis, log scale). Draw a horizontal line at the observed ratio $0.0020/0.0039$.

b. Read off the $N_e$ that Champlain would need to have kept, every generation since 1823, to lose this much diversity. Compare it with the spawner counts.

c. **Argue it.** A colleague suggests the founding group was tiny, maybe 5 lampreys, and the population then grew. In the founding generation, two lineages coalesce with probability $1/2N=1/10$. Is one tiny founding generation enough to halve diversity? How small would the population have to stay, and for how long? Is that plausible for a lake with thousands of spawners?

d. **Argue it.** If 200 years is not enough to explain the loss, what does the low Champlain diversity suggest about how long Champlain lampreys have been a small, separate population?

---

# Part B: Many Gene Copies

## Question 4: Waiting times and the age of the MRCA

From lecture 20, with $k$ lineages there are $\binom{k}{2}$ pairs that can merge, and the expected waiting time until the next merger is

$$
E[T_k]=\frac{4N_e}{k(k-1)}
$$

where:

- $k$ = number of lineages remaining
- $E[T_k]$ = expected generations spent with exactly $k$ lineages
- $N_e$ = effective population size

Adding the waiting times for a sample of $n$ copies gives the expected time to the most recent common ancestor (MRCA):

$$
E[T_{MRCA}]=4N_e\left(1-\frac{1}{n}\right)
$$

where:

- $n$ = number of sampled gene copies
- $E[T_{MRCA}]$ = expected generations back to the single ancestor of the whole sample

Suppose, under the native hypothesis, that Champlain has had $N_e=1{,}000$.

a. Fill in a table for $k=8$ down to $k=2$: the number of pairs, $E[T_k]$ in generations, and $E[T_k]$ in years.

b. **Graph it.** Draw the expected genealogy of $n=8$ copies **to scale**, with time running up the page and each merger placed at its expected time. What fraction of the total depth is spent with only two lineages?

c. Calculate $E[T_{MRCA}]$ two ways: by adding your table and with the formula. Convert to years and compare with 10,000 years. **Argue it.** If the expected MRCA of Champlain lampreys is older than the lake itself, where are the last few lineages when they finally merge? (Hint: lineages that have not merged by the time the lake was cut off keep going back into the ancestral Atlantic population.)

d. **Graph it.** Plot $E[T_{MRCA}]$ in units of $N_e$ against $n=2,4,8,16,32,64$, and draw a horizontal line at $4N_e$.

e. **Argue it.** A student proposes sequencing 200 Champlain lampreys at one locus to "find the deepest ancestor." Using your graph, argue whether this is a good use of money. Would sequencing 10 lampreys at 200 unlinked loci be better? (Hint: unlinked loci have independent genealogies, and you showed in Question 1 that one genealogy is very noisy.)

## Question 5: More copies, more branches, more mutations

Mutations land on branches, so the number of segregating sites depends on the **total length** of all branches in the genealogy, $L$. While there are $k$ lineages, there are $k$ branches, each lasting $T_k$. This is the one derivation in this recitation:

$$
k\,E[T_k]=k\cdot\frac{4N_e}{k(k-1)}=\frac{4N_e}{k-1}
$$

Adding over all stages from $k=n$ down to $k=2$,

$$
E[L]=4N_e\sum_{k=2}^{n}\frac{1}{k-1}=4N_e\,a_n
\qquad\text{and}\qquad
E[S]=\mu E[L]=\theta\,a_n
$$

where:

- $E[L]$ = expected total branch length of the genealogy, in generations
- $a_n=1+\frac12+\frac13+\cdots+\frac{1}{n-1}$
- $E[S]$ = expected number of segregating sites in the sample
- $\mu$ = mutation rate per generation for the stretch of DNA considered
- $\theta=4N_e\mu$ = population mutation rate

a. Which single stage contributes the most branch length? Do the many-lineage stages add up to more or less than that stage together?

b. **Graph it.** Calculate $a_n$ and $1-\frac1n$ for $n=2,5,10,20,50,100$. Plot both against $n$. One quantity levels off and the other keeps climbing. **Argue it:** why does adding samples keep adding segregating sites but barely deepens the tree? (Hint: where in the tree do new samples attach?)

c. For one 800-bp Atlantic locus, use your $N_e$ from Question 2 to calculate $\theta$. Predict $E[S]$ for $n=10$ and for $n=100$. How many more segregating sites does a tenfold larger sample buy?

d. Turning the equation around gives **Watterson's estimator** from lecture 21, $\theta_W=S/a_n$. Calculate $\theta_W$ (summed over the 20 loci) for each population. Compare with the average pairwise differences in the data table. You will use both in Question 7.

---

# Part C: Native or Invader?

## Question 6: Do Champlain lineages sort themselves out?

Picture each hypothesis as a set of pipes. The Atlantic is a wide pipe running back through time. Champlain is a narrower pipe that branches off it, either 33 generations ago (canal) or 1,700 generations ago (native). Lineages sampled in Champlain can merge with each other inside the Champlain pipe. Any that have not merged by the time they reach the branch point enter the Atlantic pipe, where they can merge with Atlantic lineages.

The probability that two Champlain lineages have already merged within Champlain by time $t$ is the complement of the survival probability from lecture 20:

$$
P(\text{coalesced within Champlain by } t)=1-e^{-t/(2N_e)}
$$

where:

- $t$ = generations back to the branch point (when Champlain was founded or cut off)
- $N_e$ = effective size of the Champlain population since then

a. **Graph it.** Plot this probability against $t$ from 0 to 3,000 generations for $N_e=1{,}000$ and $N_e=5{,}000$. Mark $t=33$ and $t=1{,}700$. Read off the probability under the canal hypothesis ($N_e=5{,}000$, $t=33$) and the native hypothesis ($N_e=1{,}000$, $t=1{,}700$). Then calculate it for a canal population that stayed as small as Question 3 requires ($N_e\approx25$, $t=33$).

b. **Draw it.** For each hypothesis, sketch the pipes and draw a plausible genealogy of three Champlain copies (C1 to C3) and three Atlantic copies (A1 to A3) inside them. Under which hypothesis do the Champlain copies tend to cluster together on the gene tree?

c. **Argue it: missing, or new?** An allele that truly arose in Champlain needs a mutation on a branch that lies entirely inside the Champlain pipe. With 10 sampled copies, those branches add up to at most $10\times t$ generations per locus.

   - Using the per-locus mutation rate, calculate the most Champlain-born mutations you could expect across all 20 loci under the canal hypothesis ($t=33$) and under the native hypothesis ($t=1{,}700$). (The native number is a generous upper bound, because lineages merge inside the pipe.)
   - The data show a Champlain allele not seen in the Atlantic sample at 9 of 20 loci. Can new mutations explain that under either hypothesis?
   - Where else could those alleles come from? (Hint: about half the Atlantic segregating sites are singletons. How many of the Atlantic's rare alleles would a sample of only 10 Atlantic copies miss?)
   - What sample would you need before "not seen in the Atlantic" could be read as "arose in Champlain"?

d. **Argue it.** A skeptic points out that all 10 Champlain copies cluster together at only 4 of 20 loci. "If Champlain lampreys had been isolated for 10,000 years, they would cluster at every locus." Use your answer to (a) to respond. Your probability in (a) is for **two** copies. Should the chance that **all ten** copies merge inside Champlain be higher or lower? (Hint: what happens to the lineages that have not coalesced by the branch point?)

e. **Argue it.** Under the canal hypothesis with $N_e=5{,}000$, how often would all ten Champlain copies cluster? Now use your probability for $N_e\approx25$ from (a). Can clustering alone rule out a canal founding by a very small population? If not, what is the strongest remaining argument against it? (Hint: compare $N_e\approx25$ with the spawner counts.)

## Question 7: The shape of the tree and the site frequency spectrum

A mutation on a branch is carried by every sampled copy below that branch. A mutation on a **terminal** branch (leading to a single tip) appears as a **singleton**, carried by one copy. A mutation on an **internal** branch is shared by several copies. So the shape of the genealogy sets the site frequency spectrum (SFS). Under constant population size,

$$
E[\xi_c]=\frac{\theta}{c}
$$

where:

- $\xi_c$ = number of segregating sites at which the derived allele $j$ is carried by $c$ of the $n$ sampled copies ($c=1,\dots,n-1$)
- $\theta=4N_e\mu$ = population mutation rate

Because the expected counts are proportional to $1/c$, the expected **proportion** of segregating sites in class $c$ is $\dfrac{1/c}{a_n}$.

a. **Draw it.** Sketch three genealogies of $n=6$ copies: (i) constant size, (ii) a population that **expanded** recently (going back in time it shrinks, so most lineages merge near the root and the tree looks like a star with long terminal branches), and (iii) a population that went through a recent **bottleneck** (many lineages merge quickly during the bottleneck, leaving a few long internal branches above it). Color the terminal branches. Predict which tree produces the most singletons.

b. **Graph it.** Convert both observed spectra to proportions of $S$, and calculate the expected proportions for $n=10$. Plot observed and expected side by side as bar charts, one panel per population.

c. Compare the average pairwise differences with your $\theta_W$ from Question 5d. Tajima's $D$ is proportional to $\pi-\theta_W$ (lecture 21). What is the sign for each population? **Argue it:** singletons add a full site to $S$ but contribute little to $\pi$. Use this to explain the signs.

d. **Argue it.** The Atlantic coast was recolonized after the glaciers retreated. Is the Atlantic SFS consistent with that history? Which of your three trees does Champlain resemble?

e. **Argue it.** Both a small native population and a recent canal founding event could make Champlain look bottlenecked in the SFS. Which line of evidence, the SFS, the amount of diversity together with the spawner counts (Question 3), or gene-tree clustering (Question 6), best separates the two hypotheses? Why are the alleles "not seen in the Atlantic sample" weak evidence about when Champlain was founded (Question 6c)?

f. **Argue it.** Balancing selection (lecture 16) also produces a positive Tajima's $D$. Champlain shows a positive $\pi-\theta_W$ at 17 of 20 loci. Is this more likely to reflect demography or selection? (Hint: does demography affect one locus or the whole genome?)

> **Diversity is the shadow of a hidden tree.** Every gene copy in a Champlain lamprey traces back through a genealogy that merges at a rate of $1/2N_e$ per pair per generation. A population founded 200 years ago from a large source keeps nearly all of the source's diversity and its genealogies run straight back into the source. To lose half its diversity in 200 years, it would have to keep an effective size of only about 25 the whole time. A population cut off for 10,000 years at modest size has had time to merge many of its lineages, lose diversity, and begin to sort into their own clusters, though not enough time for every locus to sort completely. Reading many independent loci, not one tree, is what lets geneticists tell these histories apart.

---

## Analytical Questions (about 500 words)

*Write a briefing of about 500 words for the **Champlain Basin Lamprey Working Group**. The group must decide whether to manage Champlain sea lampreys as a recent invader (close the canal route and aim for eradication) or as a native species (long-term suppression to protect lake trout and salmon). Address each of the following, citing your numbers.*

1. **How deep are lamprey genealogies?** Report $N_e$ and $E[T_2]$ for the Atlantic population in years, and explain why most of the genealogy of any lamprey is older than either hypothesized event.
2. **Can the canal explain the lost diversity?** Report the $N_e$ the canal hypothesis would require, and say whether it is plausible.
3. **What do the genealogies show?** Summarize the evidence from gene-tree clustering, explain why incomplete clustering does not rule out the native hypothesis, and explain why alleles "not seen in the Atlantic sample" say little about where they arose.
4. **What does the site frequency spectrum add?** Describe the SFS and the sign of $\pi-\theta_W$ in each population, and what kind of history each suggests.
5. **Native or invader?** State your conclusion, how confident you are, and which line of evidence is strongest.
6. **What should the group do?** Explain what your conclusion means for closing the canal route and for the goal of eradication versus suppression.
7. **What additional data would you collect?** Give at least three suggestions and say what each would tell you. (Examples: sequence many more unlinked loci; sample Lake Ontario and St. Lawrence lampreys as alternative sources; sequence lamprey specimens collected before 1823 or from archaeological sites; fit explicit demographic models to the SFS with programs such as dadi or fastsimcoal2; use whole genomes to estimate $N_e$ through time with PSMC.)
