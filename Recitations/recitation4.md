# Hatchery Trout in Acid Streams: Gene Flow, Local Adaptation, and Linked Selection!

## Background

High in the southern Green Mountains, small headwater brooks drain thin soils over gneiss and schist. These soils buffer acid poorly, and for decades acid deposition has pushed stream pH down, most sharply during spring snowmelt, when an "acid pulse" washes through the gravel where **brook trout** eggs and fry develop. Wild brook trout persist in many of these brooks, and earlier studies suggest that some populations tolerate acid pulses better than others.

For about **30 years**, the state has stocked some of these brooks with brook trout from a single **hatchery strain**. The hatchery strain was founded from a well-buffered lowland source and has been raised for generations in neutral-pH water. Stocked fish survive in the wild, and some of them breed with wild fish. Your team studies three brooks:

- **Ledge Brook** sits above a waterfall that blocks upstream movement. It has never been stocked.
- **Birch Hollow Brook** has been stocked lightly.
- **Sawmill Brook** has been stocked heavily.

Fin clips were genotyped at three kinds of loci: a set of **neutral SNPs** scattered across the genome (one is shown below as locus N), a candidate **acid-tolerance locus**, $\alpha$, which encodes a gill ion-transport protein, and a **neutral SNP**, $\beta$, that sits near $\alpha$ on the same chromosome.

The Vermont Fish & Wildlife Department has three questions.

1. **Has stocking changed the genetic makeup of wild brook trout, and how fast?**
2. **Why do stocked brooks still carry acid-tolerance alleles, and how much stocking can they absorb** before local adaptation is lost?
3. **Can we find acid-tolerance genes by scanning the genome**, and what would the signal look like?

**Notation.** At the acid-tolerance locus $\alpha$, allele $\alpha_i$ (acid-tolerant, wild) has frequency $p$ and allele $\alpha_j$ (acid-sensitive, hatchery) has frequency $q=1-p$. Genotypes are $ii$, $ij$, and $jj$. $W$ is absolute fitness and $w$ is relative fitness. Selection is measured against the $jj$ homozygote, $s=s_{jj}=1-w_{jj}$, and heterozygote fitness is $w_{ij}=1-hs$. The migration rate $m$ is the fraction of breeding adults in a brook each generation that are hatchery-origin. The subscript $C$ marks the source ("continent"), here the hatchery. For two loci, the haplotype frequencies are $y_1=\alpha_i\beta_i$, $y_2=\alpha_i\beta_j$, $y_3=\alpha_j\beta_i$, and $y_4=\alpha_j\beta_j$. The recombination fraction between loci is written $\rho$, so it is not confused with the LD statistic $r^2$.

**Assumptions.** One-way migration from hatchery to brook (island-continent model). The hatchery strain is maintained separately, so its allele frequencies do not change. Migration rates are constant. Random mating within each brook. Selection acts on egg-to-age-1 survival. Ignore genetic drift and mutation (drift comes in Exam 3). Brook trout generation time is about **3 years**, so 30 years of stocking is about **10 generations**. All numbers are illustrative.

---

## Data and Parameters

### Neutral locus N: frequency of allele N<sub>i</sub>

| Population | Stocking history | Frequency of N<sub>i</sub> |
|---|---|---|
| Hatchery strain | source | 0.10 |
| Ledge Brook | never stocked | 0.70 |
| Birch Hollow Brook | light | 0.63 |
| Sawmill Brook | heavy | 0.46 |

Archived fin clips from before stocking began show that all three brooks had N<sub>i</sub> at about 0.70.

**Stocking records.** Fish stocked each generation, as a fraction of the adult census: Birch Hollow 0.02, Sawmill 0.10.

### Acid-tolerance locus $\alpha$: egg-to-age-1 performance. In Question 4, you will complete this table.

| Genotype | Eggs per female ($\mathcal{M}$) | Survival, acidic brook ($\mathcal{L}$) | Survival, hatchery water | $W=\mathcal{M}\times \mathcal{L}$ (acidic brook) | $w$ |
|---|---|---|---|---|---|
| $\alpha_i\alpha_i$ | 300 | 0.40 | 0.60 | | |
| $\alpha_i\alpha_j$ | 300 | 0.40 | 0.60 | | |
| $\alpha_j\alpha_j$ | 300 | 0.28 | 0.60 | | |

**Observed frequency of $\alpha_j$ ($q$):** Hatchery 1.00, Ledge 0.00, Birch Hollow 0.09, Sawmill 0.30. Ledge Brook shows that, before stocking, the brooks carried essentially no $\alpha_j$.

### Haplotypes at $\alpha$ and $\beta$ in Sawmill Brook (1,000 chromosomes)

The two loci are about 1 cM apart ($\rho=0.01$). Every hatchery chromosome carries $\alpha_j\beta_j$.

| Haplotype | Count |
|---|---|
| $\alpha_i\beta_i$ | 604 |
| $\alpha_i\beta_j$ | 96 |
| $\alpha_j\beta_i$ | 10 |
| $\alpha_j\beta_j$ | 290 |

**Frequency of $\beta_i$:** Ledge 0.88, Sawmill (calculate in Question 7), Hatchery 0.00.

---

# Part A: Gene Flow at a Neutral Locus

## Question 1: How fast does stocking move a brook toward the hatchery?

The island-continent model gives the frequency in the brook next generation:

$$
p_{t+1}=(1-m)p_t+m\,p_C
$$

where:

- $p_t$ = frequency of N<sub>i</sub> in the brook in generation $t$
- $p_C$ = frequency of N<sub>i</sub> in the hatchery (migrants)
- $m$ = fraction of breeding adults that are hatchery-origin
- $1-m$ = fraction of breeding adults that are residents

a. Rearrange the recursion to show that $\Delta p=m(p_C-p_t)$. In words, which two things control how fast a brook changes?

b. **Graph it.** Repeating the recursion generation after generation gives the brook's frequency after $t$ generations of stocking:

$$
p_t=p_C+(p_0-p_C)(1-m)^t
$$

where:

- $p_0$ = frequency before stocking began
- $t$ = generations of stocking
- $(p_0-p_C)(1-m)^t$ = the part of the original difference that remains

On one set of axes, plot $p_t$ (y-axis, from 0 to 1) against $t$ (x-axis, from 0 to 30), using $p_0 = 0.70$ and $p_C = 0.10$.

- Draw one curve each for $m = 0.01$, $m = 0.05$, and $m = 0.10$. (Calculating $p_t$ at $t = 0, 5, 10, 20, 30$ is enough to sketch each curve.)
- Add dashed horizontal lines at $p_0$ and $p_C$.
- Note the observed values for Ledge, Birch Hollow, and Sawmill as points at $t = 10$.

Then answer:
1. Is the approach to the hatchery frequency faster at the beginning or the end of stocking? Explain why, using the idea that each generation the brook closes a fixed *fraction* of the remaining gap.
2. Which curve does each brook's data point fall closest to?
3. Extend your curves by eye. What value does every brook approach, no matter the value of $m$? What does $m$ control, and what does it not control?

c. Assume $m=0.01$ for Birch Hollow and $m=0.05$ for Sawmill. Predict N<sub>i</sub> in each brook after 10 generations and compare to the data.

d. Calculate the number of generations needed to close **half** the gap, $t_{1/2}=\ln(0.5)/\ln(1-m)$, for each brook, in generations and years. Where have you seen an equation of this same form before? (Hint: recitation 3, Question 6.)

e. Ledge Brook's frequency has not changed. Neither has the hatchery's. Which assumption explains each? If the hatchery began using wild Sawmill adults as broodstock (two-way gene flow), where would the two frequencies end up?

## Question 2: Stocking records versus genetic migration

a. Use the Sawmill data and your equation from 1b to **estimate** $m$. (Hint: solve for $(1-m)^{10}$ first.) Repeat for Birch Hollow.

b. Your estimates are about half the stocking records. Give two biological reasons why the fraction of fish stocked is not the same as $m$.

> **What does $m$ measure?** In population genetics, $m$ is not the number of fish released, or even the fraction of fish in the brook that came from the hatchery. It is the fraction of the **genes in the next generation** that come from immigrants. A stocked fish that dies before spawning, spawns late, or mates mostly with other hatchery fish whose eggs fail contributes little or nothing to $m$. This is why genetic estimates of gene flow are often far lower than counts of moving individuals, and why managers and geneticists can disagree about "how much migration" there is while both being right.

From here on, use $m=0.01$ (Birch Hollow) and $m=0.05$ (Sawmill).

---

# Part B: Measuring Differentiation with $F_{ST}$

## Question 3: How different are the brooks?

$$
F_{ST}=\frac{H_T-H_S}{H_T}
$$

where:

- $H_S$ = mean expected heterozygosity within populations, the average of $2p_kq_k$ across the $k$ populations
- $H_T=2\bar p\bar q$ = expected heterozygosity if all populations were pooled, using the mean allele frequency $\bar p$
- $H_T-H_S$ = heterozygosity attributable to differences among populations

a. Calculate $F_{ST}$ at locus N among the three wild brooks (equal weights).

b. Calculate pairwise $F_{ST}$ at locus N for Ledge vs. hatchery and for Sawmill vs. hatchery. Before stocking, Sawmill vs. hatchery would have looked like Ledge vs. hatchery. What has stocking done?

c. Use the sidebar to describe each value in words.

d. A colleague says: "$F_{ST}$ among our brooks is low, so the brooks are well connected and genetically healthy." Argue for or against this claim. (Hint: are the brooks exchanging fish with **each other**? What is making them similar?)

> **Reading $F_{ST}$.** Wright's widely used guidelines are: 0 to 0.05, little differentiation; 0.05 to 0.15, moderate; 0.15 to 0.25, great; above 0.25, very great. These are conventions, not laws. $F_{ST}$ describes how variation is partitioned; it does not tell you **why** populations are similar or different, or where migrants came from. Two brooks can have low $F_{ST}$ because they exchange fish, or because both receive fish from the same third source.

---

# Part C: Why Does Acid Tolerance Persist?

## Question 4: Fitness and dominance in acidic water

a. Complete the $W$ and $w$ columns for the acidic brook.

b. Calculate $s$ and $h$. Is acid sensitivity ($\alpha_j$) dominant, additive, or recessive? What does a heterozygous fry experience during an acid pulse?

c. In hatchery water all three genotypes survive equally. Is $\alpha_j$ a "bad" allele? Explain why fitness is a property of a genotype **in an environment**, and why this explains how the hatchery strain came to be fixed for $\alpha_j$ without any cost.

## Question 5: Migration-selection balance

Lecture derived the change in $q$ when the source is fixed for $\alpha_j$ ($q_C=1$) and $\alpha_j$ is recessive ($h=0$), under weak selection:

$$
\Delta q=m(1-q)-s\,q^2(1-q)=(1-q)\left[m-s\,q^2\right]
$$

where:

- $m(1-q)$ = increase in $q$ from hatchery migrants
- $s\,q^2(1-q)$ = decrease in $q$ from selection against $jj$ fry
- $s$ = selection coefficient against $jj$

a. Set $\Delta q=0$ and show that the non-trivial equilibrium is $q^*=\sqrt{m/s}$.

b. Calculate $q^*$ for Ledge, Birch Hollow, and Sawmill. Compare to the observed frequencies of $\alpha_j$. Are the brooks at equilibrium?

c. **Has there been enough time?** Before stocking, $q\approx 0$. Even if $\alpha_j$ were neutral, after 10 generations it could only have reached $1-(1-m)^{10}$, the same fraction of the gap that locus N closed (Question 1). Calculate this ceiling for Birch Hollow and Sawmill and compare it to $q^*$. Argue whether each brook could be at equilibrium yet, and whether selection makes the approach faster or slower. (Hint: selection removes $\alpha_j$, so it can only hold $q$ below the neutral curve.)

d. Compare locus N and locus $\alpha$ in Sawmill Brook. Where will N<sub>i</sub> end up if stocking continues forever? Where will $\alpha_j$ end up? Explain in words why one locus has a stopping point short of the hatchery frequency and the other does not.

e. Your selection coefficient is not small ($s=0.30$). Which step in the derivation used the weak-selection approximation? Would you expect the exact answer to be very different? (You do not need to calculate it.)

## Question 6: Migration load and gene swamping

a. Mean fitness is $\bar w=1-s\,q^2$ when $h=0$. Substitute $q^*$ and show that at equilibrium $\bar w=1-m$. Calculate $\bar w$ for Birch Hollow and Sawmill. In words, what fraction of fry are lost each generation, and why does this loss not depend on $s$? Compare to the mutation load in recitation 3 (Question 3d).

b. A proposal would raise stocking in Sawmill to $m=0.15$. Calculate the new $q^*$, the fraction of $jj$ fry, and $\bar w$.

c. For $h=0$, how large must $m$ be before $q^*$ reaches 1 and the acid-tolerant allele is lost (**gene swamping**)?

d. **Does dominance matter?** For any $h$, setting $m(1-q)=s\,p\,q\left[h+(1-2h)q\right]$ (migration in, selection out) gives the equilibrium condition

$$
m=s\,q^*\left[h+(1-2h)q^*\right]
$$

where:

- $h$ = dominance coefficient of $\alpha_j$ ($w_{ij}=1-hs$)
- $q^*$ = equilibrium frequency of $\alpha_j$ in the brook

Show that for an additive allele ($h=1/2$), $q^*=2m/s$. Calculate $q^*$ for Sawmill under $h=1/2$ and compare it to your $h=0$ answer. At what $m$ does swamping occur when $h=1/2$? Explain why a recessive maladaptive allele reaches a **higher** frequency, yet the population can absorb **more** migration before local adaptation is lost. (Hint: for the higher frequency, ask where most $\alpha_j$ copies are hiding when $q$ is small. For the swamping threshold, ask where the last few $\alpha_i$ copies sit when $q$ is close to 1, and what fitness they have under each $h$.)

---

# Part D: Linked Selection Near the Acid-Tolerance Gene

## Question 7: Linkage disequilibrium in Sawmill Brook

a. Convert the haplotype counts to frequencies ($y_1$ to $y_4$). Calculate $p_\alpha$, $q_\alpha$, $p_\beta$, and $q_\beta$. Does $q_\alpha$ agree with the value in the data table?

b. Calculate $D=y_1-p_\alpha p_\beta$ and check it with $D=y_1y_4-y_2y_3$.

c. Calculate $r^2=D^2/(p_\alpha q_\alpha p_\beta q_\beta)$.

d. Ledge Brook has essentially no $\alpha_j$, and the hatchery is fixed for $\alpha_j\beta_j$. Explain where the LD in Sawmill Brook came from. (Hint: what happens when you mix two populations that differ at both loci? Recitation 3, Question 7.)

## Question 8: Hitchhiking against the hatchery

Lecture gives the change from selection at the selected locus $\alpha$ (favored allele $\alpha_i$) and at a linked neutral locus $\beta$:

$$
\Delta p_\alpha=\frac{p_\alpha q_\alpha s\left[p_\alpha h+q_\alpha(1-h)\right]}{1-2p_\alpha q_\alpha hs-q_\alpha^2 s}
\qquad
\Delta p_\beta=\frac{D\,s\left[p_\alpha h+q_\alpha(1-h)\right]}{1-2p_\alpha q_\alpha hs-q_\alpha^2 s}
$$

where:

- $p_\alpha,q_\alpha$ = frequencies of $\alpha_i$ and $\alpha_j$
- $s,h$ = selection and dominance coefficients at $\alpha$
- $D$ = linkage disequilibrium between $\alpha$ and $\beta$
- the denominator = mean fitness $\bar w$

a. Calculate $\Delta p_\alpha$ and $\Delta p_\beta$ from one generation of selection in Sawmill Brook.

b. Show that $\Delta p_\beta/\Delta p_\alpha=D/(p_\alpha q_\alpha)$. In words, what sets how strongly a neutral allele follows the selected one?

c. Migration also acts on $\beta$: $\Delta p_\beta=m(p_{C}-p_\beta)$, with $p_C=0$ for $\beta_i$ in the hatchery. Calculate this change and compare it to the hitchhiking change from (a). Now consider a neutral SNP on another chromosome ($D=0$). Which forces act on it? Which locus, $\beta$ or the unlinked SNP, will stay more different from the hatchery?

d. With $\rho=0.01$, what fraction of $D$ does recombination remove each generation? If stocking stopped, how many generations until $D$ fell by half? Yet LD in Sawmill Brook persists year after year. Give two reasons. (Hint: what arrives every generation, and what does selection do to $\alpha_j\beta_j$ chromosomes?)

## Question 9: A genomic island of divergence

Sawmill Brook and the hatchery strain are adapted to different environments, yet they exchange genes every generation. The table gives $F_{ST}$ between **Sawmill Brook and the hatchery** for markers at increasing distance from $\alpha$. The neutral SNPs were chosen to be comparable: at each one, the hatchery is fixed for allele $j$, and allele $i$ had a frequency of about 0.88 in the wild brooks before stocking (as at $\beta$, and as in Ledge Brook today).

| Marker | Recombination fraction from $\alpha$ ($\rho$) | $F_{ST}$ (Sawmill vs. hatchery) |
|---|---|---|
| $\alpha$ | 0 | (calculate) |
| $\beta$ | 0.01 | (calculate) |
| SNP 3 | 0.05 | 0.43 |
| SNP 4 | 0.20 | 0.40 |
| Genome-wide average, unlinked SNPs | 0.5 | 0.38 |

a. Calculate $F_{ST}$ at $\alpha$ and at $\beta$ between Sawmill and the hatchery.

b. Sketch $F_{ST}$ against $\rho$. Describe the shape in one or two sentences.

c. Explain this pattern in terms of Questions 5 and 8: why does selection at $\alpha$ make **nearby** neutral markers resist gene flow, and why does the effect fade with distance?

d. A colleague computes $F_{ST}$ between **Ledge and Sawmill** instead, at the same neutral markers, and finds it is *lowest* near $\alpha$ and rises with $\rho$. Is this a contradiction? Argue using which allele selection favors in Sawmill Brook. (Hint: which population do the markers near $\alpha$ stay similar to?)

e. The department wants to estimate how much stocking has homogenized the brooks. Should it use markers near $\alpha$, or unlinked markers? Why?

f. A genome scan finds another region with high $F_{ST}$ in a part of the chromosome with very little recombination. Is this proof of a second acid-tolerance gene? Name one other process from the linked selection lecture that could elevate $F_{ST}$ there, and one piece of evidence that would help you decide.

> **Selection protects its neighbors from gene flow.** At an unlinked neutral SNP, a hatchery allele that enters a brook is invisible to selection, so it stays. At a SNP close to $\alpha$, a hatchery allele usually arrives on the same chromosome as $\alpha_j$, and is removed whenever selection removes that chromosome. It escapes only if recombination moves it onto an $\alpha_i$ background first. So the **effective** migration rate is lowest at the selected locus and rises with recombination distance. Linkage only *slows* gene flow: in this drift-free model, every neutral marker with $\rho>0$ eventually reaches the hatchery frequency, and only $\alpha$ itself stops short of it. In real populations, genetic drift works against gene flow, and that lets islands persist (Exam 3). Scans of $F_{ST}$ along the genome use exactly this signature to find candidate adaptive genes, which is why marine-freshwater stickleback and latitudinal *Drosophila* clines show "islands" of divergence amid a sea of similarity.

---

## Analytical Questions (about 500 words)

*Write a briefing of about 500 words for the **Vermont Fish & Wildlife Department**. The department is deciding whether to continue, reduce, or increase stocking in acid-affected headwater brooks. Address each of the following, citing your numbers.*

1. **Has stocking changed wild brook trout?** Summarize your neutral-locus predictions, your genetic estimates of $m$, and the $F_{ST}$ results. Explain why the number of fish stocked overstates gene flow, and why low $F_{ST}$ among brooks is not evidence of natural connectivity here.
2. **Why does acid tolerance persist?** Explain migration-selection balance in plain language, compare $q^*$ to the observed frequencies, say whether the brooks have had time to reach it, and contrast the fate of a neutral locus with the fate of the acid-tolerance locus under continued stocking.
3. **How much stocking is too much?** Report the migration load and what happens under the proposed $m=0.15$. Explain gene swamping, and why the swamping threshold depends on dominance ($h$), using your results from Question 6.
4. **What does the genome reveal?** Interpret $D$, $r^2$, hitchhiking at $\beta$, and the $F_{ST}$ profile around $\alpha$. Explain why markers near a locally adaptive gene behave differently from the rest of the genome, and which markers should be used to monitor gene flow.
5. **What additional data would you collect?** Give at least three suggestions and say what each would tell you. (Examples: parentage analysis to measure how often stocked fish actually breed; common-garden acid-pulse trials with crosses to confirm $s$ and $h$; temporal fin-clip samples to test whether $q$ has reached equilibrium; dense SNP sampling around $\alpha$ to map the island; testing a locally sourced, acid-tolerant broodstock.)
