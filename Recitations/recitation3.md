# Tracking a Rare Disease using Genetics!


## Background

The State Department of Health has asked its genetics advisory committee to look at a rare **autosomal recessive metabolic condition**, which we will call **Valley enzyme deficiency (VED)**. VED is caused by loss-of-function variants in a gene we will call **VED1**. Individuals born with two non-functional copies become seriously ill in early childhood and, without treatment, do not survive to reproductive age. People with one non-functional copy (**carriers**) are perfectly healthy.

The committee has two questions.

1. **Why does VED persist at all?** If mortality removes affected children every generation, shouldn't the disease allele have disappeared long ago? Likewise, if new therapies allow affected children to survive and reproduce, should we expect the frequency of this allele to increase over time? And would the allele itself become any less harmful?
2. **Can a cheap test stand in for the expensive one?** When it comes to rare diseases, identifying and monitoring these variants is key. Yet sequencing the full VED1 gene for every person is costly, since the gene sits in a region of the genome with complex transposable elements (this makes sequencing difficult). However, the team of doctors you lead has recently found that nearby SNPs can be read cheaply on a standard genotyping array. Three candidate markers (M1, M2, M3) lie at different distances from VED1. You have phased haplotype data for M1 only. Would these markers work as a stand-in for carrier screening?


**Notation.** At the disease locus, allele A<sub>i</sub> is functional (frequency $p$) and allele A<sub>j</sub> is the loss-of-function allele (frequency $q=1-p$). At the marker locus, the alleles are B<sub>i</sub> and B<sub>j</sub>. The four haplotype frequencies are $x_1=$ A<sub>i</sub>B<sub>i</sub>, $x_2=$ A<sub>i</sub>B<sub>j</sub>, $x_3=$ A<sub>j</sub>B<sub>i</sub>, and $x_4=$ A<sub>j</sub>B<sub>j</sub>.

---

## Data and Parameters

### **Reproductive performance of each VED1 genotype (untreated):** In Question 1, you will calculate the fitness of each genotype in this table.

| Genotype | Children per parent ($\mathcal{M}$) | Survival to reproductive age ($\mathcal{L}$) | Absolute fitness ($W=\mathcal{M}\times \mathcal{L}$) |
|---|---|---|---|
| A<sub>i</sub>A<sub>i</sub> | 2.0 | 1.00 | |
| A<sub>i</sub>A<sub>j</sub> (carrier) | 2.0 | 1.00 | |
| A<sub>j</sub>A<sub>j</sub> (affected) | 2.0 | 0.00 | |

**Mutation and population parameters:**

| Parameter | Value |
|---|---|
| Forward mutation rate, A<sub>i</sub> → A<sub>j</sub> ($\mu$, any loss-of-function change in the gene) | $1\times10^{-6}$ per generation |
| Back-mutation rate, A<sub>j</sub> → A<sub>i</sub> ($\nu$) | $1\times10^{-8}$ per generation |
| Population size | 5,000,000 people |
| Generation time | 25 years |

**Surveillance data:**

- **Birth registry:** 5 affected births among 5,000,000 births.
- **Carrier survey:** 20 carriers found among 10,000 sequenced adults.

### **Marker data for nearby mutations:** Used as a potential bellwether for the disease allele.

**Candidate markers and recombination fractions.** Assume about 1 cM (read as "centimorgan"; a unit of genetic distance) per megabase, so that $\rho\approx$ (cM)/100. These values are illustrative.

| Marker | Distance from VED1 | Recombination fraction ($\rho$) |
|---|---|---|
| M1 | about 20 kb | 0.0002 |
| M2 | about 200 kb | 0.002 |
| M3 | about 2 Mb | 0.02 |

**Haplotype data.** Phased haplotypes from 20,000 chromosomes, for marker M1 (about 20 kb from VED1).

| Haplotype | Count |
|---|---|
| A<sub>i</sub>B<sub>i</sub> | 13,986 |
| A<sub>i</sub>B<sub>j</sub> | 5,994 |
| A<sub>j</sub>B<sub>i</sub> | 2 |
| A<sub>j</sub>B<sub>j</sub> | 18 |


---

# Part A: Why Does VED Persist?

## Question 1: Fitness and dominance

a. Fill in the absolute fitness column of the table.

b. Calculate the relative fitness $w$ of each genotype.

c. Calculate the selection coefficient against affected individuals, $s_{jj}=1-w_{jj}$.

d. Calculate the dominance coefficient $h$ using $w_{ij}=1-h\,s_{jj}$. What does your value say about carriers?

## Question 2: Mutation is a weak force

a. Find the equilibrium frequency $\hat p$ expected under **mutation alone**. What is $\hat q$?

b. Ignore back-mutation. Starting from $p=1$, mutation alone gives $p_t=(1-\mu)^t$. How many generations does it take for $p$ to fall to 0.5? Convert to years.

c. Mutation alone would push the population almost entirely toward the disease allele. Explain why we never see this, and why mutation is called a "weak" force.

## Question 3: The balance point

a. Use the mutation-selection balance equation for a **recessive** disease allele ($h=0$), $\hat q\approx\sqrt{\mu/s_{jj}}$, to calculate the equilibrium frequency $\hat q$ of the disease allele. (For a partly dominant allele, $h>0$, the balance is instead $\hat q\approx\mu/(h\,s_{jj})$.)

b. At equilibrium, what is the carrier frequency ($2pq$)? What fraction of births is affected ($q^2$)? In a population of 5,000,000, how many carriers and how many affected births do you expect?

c. Compare your predictions to the **birth registry** and the **carrier survey**. Do they agree?

d. For $s_{jj}=1$, show that the incidence at equilibrium is $q^2=\mu$. In words, the birth incidence of a fully lethal recessive condition equals the mutation rate per generation. What does this imply about estimating $\mu$ from registry data?

e. Imagine a disease allele (A<sub>j</sub>) at random from the population. It sits in an affected individual only if its partner allele at that locus is also A<sub>j</sub>. Answer:

- i. Under random mating, what is the probability that the partner allele is A<sub>j</sub>? This is the fraction of disease alleles carried by affected individuals, where selection can act.
- ii. At $q=0.001$, how many disease alleles are in a population of 5,000,000? How many are in affected people?
- iii. Where are the remaining copies, and why does this make the disease hard to eliminate?

f. Show that selection and mutation cancel at $\hat q$: calculate $\Delta_s p$ (exact, $h=0$) and $\Delta_\mu p$ at $q=0.001$.

## Question 4: What if treatment improves?

Suppose effective therapy lets affected individuals survive to reproductive age 80% of the time (i.e., survival increases from 0.0 to 0.8).

a. Calculate the new selection coefficient $s_{jj}$, the new equilibrium $\hat q$, the new carrier frequency, and the new birth incidence. By what factor has incidence changed at the new equilibrium?

b. Now suppose therapy were perfect, so that selection against affected individuals disappears entirely ($s_{jj}=0$). Mutation then adds $\Delta_\mu q=\mu p-\nu q$ to $q$ each generation, which is roughly $\mu$ here because $p\approx1$ and $\nu q$ is tiny. How many generations would it take for $q$ to rise from 0.001 to 0.002? Convert to years.

c. Compare the timescale in part (b) to a human lifetime and to the timescale of medical progress. What does this say about how quickly relaxed selection changes the population frequency of a disease allele? (Note: this is a statement about evolutionary dynamics, not a policy recommendation.)

d. Does improved treatment make the VED1 allele itself less harmful? What changed, the allele or the environment? How is this reflected in the model?

---

# Part B: Can a Nearby Marker Stand in?

## Question 5: Measuring LD at the disease locus

a. Convert the haplotype counts to frequencies. Then calculate $p_{A_i}$, $p_{A_j}$, $p_{B_i}$, and $p_{B_j}$.

b. If the loci were in linkage equilibrium, what would the expected frequency of the A<sub>j</sub>B<sub>j</sub> haplotype be? How does it compare to the observed frequency?

c. Calculate $D$ in both ways, then $D_{max}$ and $D'$.

d. Calculate $r^2$.

e. Calculate 
(i) the **sensitivity** (see below) of the marker, $P(\text{B}_j\mid\text{A}_j)$, the fraction of disease alleles that carry marker allele B<sub>j</sub>; 
(ii) the **fraction of all chromosomes** that carry B<sub>j</sub>; and 
(iii) the **positive predictive value (PPV)** (see below), $P(\text{A}_j\mid\text{B}_j)$, the chance that a chromosome carrying B<sub>j</sub> also carries the disease allele. Compare the PPV to the baseline $p_{A_j}$.

>**Two ways to judge a screening marker.** Think of reading marker allele B<sub>j</sub> as a "positive" test result for the disease allele A<sub>j</sub>. Two questions matter, and they are not the same:
>-   **Sensitivity** asks: _of all the chromosomes that carry the disease allele, what fraction does the marker flag?_ It measures how many disease alleles the test catches. It is written $P(\text{B}_j \mid \text{A}_j)$, read as "the probability of B<sub>j</sub> given A<sub>j</sub>".
>-   **Positive predictive value (PPV)** asks: _of all the chromosomes the marker flags, what fraction really carry the disease allele?_ It measures how often a positive result is right. It is written $P(\text{A}_j \mid \text{B}_j)$.
>
>A marker can have high sensitivity and a poor PPV. This happens when the marker allele is common and the disease allele is rare, since most positives will then be false alarms. PPV depends on how common the disease allele is in the population, so you should always compare it to the baseline frequency $p_{A_j}$, which is what you would get from guessing with no marker at all.

f. $D'$ is high but $r^2$ is tiny. Explain how both can be true here. What does this mean for using the marker to screen the general population?

g. Only 20 of the 20,000 chromosomes carry A<sub>j</sub>. Recalculate $D'$ as if the A<sub>j</sub>B<sub>i</sub> count were 1 or 3 instead of 2 (keep 20 A<sub>j</sub> chromosomes in total). How much does $D'$ move? How confident should we be in the observed value?

## Question 6: Recombination and the age of the disease allele

a. For each marker (M1, M2, M3), use $t=\ln f/\ln(1-\rho)$ to calculate the half-life of LD ($f=0.5$) and the time for 90% of LD to decay ($f=0.1$), in generations and in years.

   where:
   - $t$ is the number of generations,
   - $f=D_t/D_0$ is the fraction of the starting LD that remains (this applies to $D$ and $D'$; $r^2\propto D^2$ decays about twice as fast),
   - $\rho$ is the recombination fraction between the marker and VED1.

b. As a working hypothesis, suppose the disease allele arose **once**, 40 generations ago (about 1,000 years), on a chromosome carrying marker allele B<sub>j</sub>. Then at the start $D'=1$. Calculate the fraction of LD remaining, $(1-\rho)^{40}$, for each marker.

c. The observed $D'$ for the 20 kb marker (M1, $\rho=0.0002$) is 0.857. How does this compare to the prediction from part (b)? Recombination alone cannot explain the gap over 40 generations.

- i. Use $t=\ln f/\ln(1-\rho)$ with $f=0.857$ to find how old a single-origin allele would have to be for recombination alone to explain the observed $D'$. Convert to years.
- ii. Now use Part A. At mutation-selection balance, mutation raises the frequency of A<sub>j</sub> by about $\mu$ per generation (and selection removes the same amount), so a fraction of about $\mu/q$ of disease copies is brand new each generation. Calculate $\mu/q$ and the average age of a disease copy, about $q/\mu$ generations. Is a single origin 40 generations ago consistent with balance?
- iii. Propose a biological explanation for the observed $D'$. Which explanation from (i) and (ii) do you find more plausible, and what data would tell them apart?

## Question 7: A marker that predicts disease for the wrong reason

The clinic draws patients from two communities. **Community F** is a small founder community, with disease-allele frequency $p_{A_j}=0.02$ and marker-allele frequency $p_{B_j}=0.80$. **Community G** is the general population, with $p_{A_j}=0.001$ and $p_{B_j}=0.30$. Within each community the marker and disease locus are in linkage equilibrium. The clinic's patients are an equal mixture (50:50) of the two.

a. Calculate $p_{A_j}$ and $p_{B_j}$ in the mixed sample, then $x_4$ (the A<sub>j</sub>B<sub>j</sub> frequency), then $D$.

b. Calculate $D_{max}$, $D'$, and $r^2$ for the mixed sample.

c. Calculate the PPV in the mixed sample. Compare it to the baseline $p_{A_j}$ in the mixed sample, and to the PPV within each community.

d. Is the marker causing, or even biologically related to, the disease in this example? Explain why it still looks informative in the mixed sample.

e. So far the two communities are separate, and the LD exists only because the clinic samples both. Will it decay over time if the communities stay separate? Explain.

f. Now suppose the two communities intermarry and then mate at random as one population (admixture). From then on, $D_t=D_0(1-\rho)^t$. How long would this admixture-generated LD last for a marker 200 kb away ($\rho=0.002$) compared to an unlinked marker ($\rho=0.5$)? Why does this matter for a clinic whose patients are descended from mixed ancestry?

---

## Analytical Questions (about 500 words)

*Write a briefing of about 500 words for the State Department of Health genetics advisory committee. The committee wants to know (1) whether the incidence of VED is likely to change as therapy improves, and (2) whether the health system can replace full-gene sequencing with a cheaper marker-based test. Address each of the following:*

1. **Why does VED persist?** Explain mutation-selection balance in plain language, and compare what the equation predicts to what the registry and carrier survey show. Explain why most disease alleles are hidden in healthy carriers.
2. **Will therapy change the incidence?** Describe what happens to the equilibrium carrier frequency and birth incidence as selection against affected individuals weakens, and how fast. Be clear about the difference between the long-run equilibrium and what planners will see over the next few decades.
3. **Can a marker stand in?** Interpret $D'$, $r^2$, sensitivity, and PPV for the marker. Explain how recombination limits how far from the gene a marker can be, using your half-life results.
4. **When would a marker mislead?** Discuss at least two ways a marker-based test can fail: samples that pool separate communities (stratification) or recently mixed ones (admixture), recurrent mutation creating many independent disease alleles (allelic heterogeneity), and the age of the disease allele.
5. **What additional data would you collect?** Give at least three suggestions and say what each would tell you. (Examples: direct sequencing in a validation cohort, family-based phasing to determine which marker allele travels with the disease allele, reference panels from several ancestries, and registry data over time.)
