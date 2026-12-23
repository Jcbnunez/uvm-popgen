# Champlain Valley Orchard Sweep: Selection, Dominance, and Adaptation!

## Background

Across the Champlain Valley, berry orchards manage **spotted wing Drosophila** (*Drosophila suzukii*) with a standard pyrethroid spray regime. Over the past several growing seasons, growers in multiple orchards have reported rising late-summer fruit damage despite following standard application schedules.

Working with pinned specimens from state agricultural extension collections and live larvae from sprayed orchards, entomologists identified a candidate biallelic locus, **$\beta$**, with alleles $\beta_i$ and $\beta_j$. Locus $\beta$ encodes a subunit of the voltage-gated sodium channel, the protein that carries the nerve impulse and the target site of pyrethroids. Changes in this channel are a classic route to insecticide resistance.

Before intensive spraying resumed, baseline monitoring estimated the frequency of the resistance-associated allele $\beta_i$ at $p_0 = 0.25$. The regional population is about $N = 50{,}000$ diploid flies. In a field-enclosure assay under standard spray exposure, researchers measured mean lifetime fecundity and survival to adulthood for all three genotypes.

The Vermont Agency of Agriculture has three questions.

1. **How strong is selection, and how is it shared between heterozygotes and homozygotes?**
2. **How fast will resistance spread** from its current frequency, and how fast could a brand-new resistance mutation spread?
3. **What controls that speed:** the strength of selection, dominance, or population size?

**Notation.** At locus $\beta$, allele $\beta_i$ (resistant) has frequency $p$ and allele $\beta_j$ (susceptible) has frequency $q = 1-p$. Genotypes are $ii$, $ij$, and $jj$. $W$ is absolute fitness and $w$ is relative fitness. Following lecture, selection coefficients are measured against the favored homozygote, $s_{jj} = 1 - w_{jj}$, and heterozygote fitness is $w_{ij} = 1 - h\,s_{jj}$. $N$ is the census number of diploid individuals.

**Assumptions.** Random mating, Hardy-Weinberg genotype proportions at birth, selection acting through survival and fecundity within each generation, no mutation or migration (except where stated), and non-overlapping generations. Assume about **14 fly generations per year** in the Champlain Valley. All numbers are illustrative.

---

## Data and Parameters

### Life-history and fitness data (sprayed enclosure). In Question 1, you will complete this table.

| Genotype | Mean fecundity ($\mathcal{M}$) | Survival to adulthood ($\mathcal{L}$) | Absolute fitness ($W = \mathcal{M} \times \mathcal{L}$) | Relative fitness ($w$) | $s$ |
|---|---|---|---|---|---|
| $\beta_i\beta_i$ | 1,250 | 0.80 | | | |
| $\beta_i\beta_j$ | 1,100 | 0.75 | | | |
| $\beta_j\beta_j$ | 800 | 0.625 | | | |

**Population parameters:** $p_0 = 0.25$, $q_0 = 0.75$, $N = 50{,}000$.

---

# Part A: Measuring Selection and Dominance

## Question 1: Fitness, selection, and dominance

a. Calculate $W = \mathcal{M} \times \mathcal{L}$ for each genotype. In one or two sentences, explain what $W$ represents biologically, and why $W = \mathcal{M} \times \mathcal{L}$ is a simplification of the Euler-Lotka equation ($R_0 = \sum \mathcal{L}_x \mathcal{M}_x$ with $r = 0$). Name one way pyrethroid resistance could violate this simplification (hint: think about development time).

b. Calculate the relative fitness $w = W/W_{max}$ of each genotype.

c. Calculate $s_{ij}$ and $s_{jj}$.

d. Calculate the dominance coefficient two ways, and confirm they agree:

$$
h = \frac{w_{ii} - w_{ij}}{w_{ii} - w_{jj}} \qquad\text{and}\qquad w_{ij} = 1 - h\,s_{jj}
$$

where:

- $h$ = dominance coefficient: the fraction of the full fitness cost of $jj$ that is expressed in heterozygotes
- $s_{jj}$ = selection coefficient against the susceptible homozygote

e. Where does the heterozygote fall between the two homozygotes? Is resistance ($\beta_i$) completely dominant, partially dominant, additive, partially recessive, or completely recessive? Explain your answer in terms of what a heterozygous fly experiences when sprayed.

## Question 2: Absolute versus relative fitness

a. Calculate the mean absolute fitness at $p_0$, $\bar W = p^2 W_{ii} + 2pq\,W_{ij} + q^2 W_{jj}$. Is the population growing or shrinking under spraying?

b. Selection equations use relative fitness, $w$. Show that dividing every $W$ by the same constant ($W_{max}$) leaves $p_{t+1}$ unchanged. What biological information is lost when we do this?

---

# Part B: One Generation of Selection

## Question 3: Mean fitness and the next generation

a. Starting from $p = 0.25$, calculate the Hardy-Weinberg genotype frequencies before selection.

b. Calculate mean relative fitness two ways and confirm they agree:

$$
\bar w = p^2 w_{ii} + 2pq\,w_{ij} + q^2 w_{jj} \qquad\text{and}\qquad \bar w = 1 - 2pq\,h\,s_{jj} - q^2 s_{jj}
$$

where:

- $\bar w$ = mean relative fitness of the population
- $p^2$, $2pq$, $q^2$ = genotype frequencies before selection

c. Calculate the post-selection genotype frequencies $x_{ii}' = p^2 w_{ii}/\bar w$, $x_{ij}' = 2pq\,w_{ij}/\bar w$, and $x_{jj}' = q^2 w_{jj}/\bar w$. Check that they sum to 1.

d. Calculate $p_{t+1} = x_{ii}' + \tfrac{1}{2}x_{ij}'$ and $\Delta p = p_{t+1} - p$.

e. Confirm your $\Delta p$ using the rate-of-selection equation with dominance:

$$
\Delta p = \frac{pq\,s_{jj}\left[ph + q(1-h)\right]}{1 - 2pq\,h\,s_{jj} - q^2 s_{jj}}
$$

where:

- $pq$ = the amount of genetic variation available to selection
- $s_{jj}\left[ph + q(1-h)\right]$ = the fitness difference between the two alleles, averaged over the genotypes they occur in
- the denominator is $\bar w$

---

# Part C: The Rate of Selection Depends on Frequency and Dominance

## Question 4: Rare, common, and nearly fixed

a. Using $s_{jj}$ and $h$ from Question 1, calculate $\Delta p$ at $p = 0.02$, $p = 0.50$, and $p = 0.98$. For each, report $pq$, the bracket $[ph + q(1-h)]$, and $\bar w$ separately.

b. It is tempting to say that selection is fastest when $p = q = 0.5$, because $pq$ is largest there. Compare your $\Delta p$ at $p = 0.50$ to your $\Delta p$ at $p = 0.25$ from Question 3. Which is larger? Use the three pieces in part (a) to explain why the maximum of $\Delta p$ need not fall at $p = 0.5$ when $h \neq 0.5$ or when selection is strong.

c. Explain, using $pq$, why the trajectory of a sweep is slow, then fast, then slow.

## Question 5: How dominance changes the rate

a. Keep $s_{jj} = 0.5$ and $p = 0.02$. Calculate $\Delta p$ for $h = 0$, $h = 0.5$, and $h = 1$. By what factor does $\Delta p$ differ between $h = 0$ and $h = 1$?

b. When resistance is rare, almost every $\beta_i$ copy is in a heterozygote. Use this fact to explain your answer to part (a).

c. Now consider the other end of the sweep. When $\beta_i$ is common, the rare susceptible allele $\beta_j$ is almost always in heterozygotes. If resistance were completely dominant ($h = 0$), what is the fitness of those heterozygotes relative to $\beta_i\beta_i$? What does this predict about how fast the last $\beta_j$ copies are removed? This is **genetic hiding**.

---

# Part D: How Long Does a Sweep Take?

## Question 6: Why selection acts on odds

Population geneticists sometimes track the **odds** of an allele, $O = p/q$, rather than its frequency, when trying to understand the time it will take to fix. Under selection, the odds change each generation as

$$
O_{t+1} = O_t \times \frac{p\,w_{ii} + q\,w_{ij}}{p\,w_{ij} + q\,w_{jj}}
$$

where:

- $O_t = p_t/q_t$ = odds of $\beta_i$ in generation $t$
- $p\,w_{ii} + q\,w_{ij}$ = average fitness of a $\beta_i$ allele (it pairs with $\beta_i$ with probability $p$ and with $\beta_j$ with probability $q$)
- $p\,w_{ij} + q\,w_{jj}$ = average fitness of a $\beta_j$ allele

>**Hint: What are allele odds?** Odds compare one allele directly to the other: $O = p/q$ answers "for every copy of $\beta_j$, how many copies of $\beta_i$ are there?"
>
>- $p = 0.5$: $O = 1$, the alleles are even (1 to 1).
>- $p = 0.2$: $O = 0.25$, one $\beta_i$ for every four $\beta_j$.
>- $p = 0.8$: $O = 4$, four $\beta_i$ for every one $\beta_j$.
>
>Frequency is stuck between 0 and 1, so it must slow down as it nears either end. Odds run from 0 to infinity, so they can keep multiplying by the same factor. That is why selection looks simpler on the odds scale: each generation, the head-to-head ratio between the two alleles gets multiplied by how much better one allele does than the other.

a. In your own words, explain why the change in odds depends only on how well each allele does *compared to the other*, and not on how well the population does overall ($\bar w$). Use an analogy if it helps, such as two competing companies in a growing or shrinking economy.

b. Why does the average fitness of a $\beta_i$ allele depend on $p$? Explain biologically what it means for an allele's success to depend on which partner it is paired with.

c. When $\beta_i$ is rare ($p \approx 0$), almost every $\beta_i$ copy is in a heterozygote. Use this idea to argue which genotype's fitness controls the early spread of a new resistance allele. Why does dominance ($h$) matter most at this stage? 

d. The lecture uses $O_{t+1} = O_t(1+s)$, with a constant $s$. Based on parts b and c, argue whether the multiplier is truly constant across all frequencies. Under what kind of dominance would it be closest to constant?

>**Hint.** The lecture's constant multiplier comes from a model where each copy of $\beta_i$ multiplies fitness by the same factor, so that $w_{ij}/w_{jj} = w_{ii}/w_{ij}$. Compare this with the additive model ($h = 0.5$), where each copy *adds* the same amount. Are the two the same when selection is weak? Are they the same when $s_{jj} = 0.5$?

## Question 7: Sweep time from standing variation

The lecture formula for the time between two frequencies is

$$
t = \frac{\ln\left(\dfrac{p_1(1-p_0)}{p_0(1-p_1)}\right)}{\ln(1+s)}
$$

where:

- $t$ = number of generations
- $p_0$ = starting frequency of $\beta_i$
- $p_1$ = ending frequency (use $p_1 = 0.99$ as "effectively fixed")
- $s$ = per-allele selective advantage, assumed constant

a. Calculate the fold change in odds ($O$) needed to go from $p_0 = 0.25$ to $p_1 = 0.99$. Recall that:

$$
O = \frac{p}{q} = \frac{p}{1-p}
$$

b. Your fitnesses are not multiplicative, so the odds multiplier changes during the sweep (Question 6d) and there is no single $s$ for your data. Use the multiplier at the start of the sweep,

$$
1 + s = \frac{p_0\,w_{ii} + q_0\,w_{ij}}{p_0\,w_{ij} + q_0\,w_{jj}}
$$

where:

- $p_0 = 0.25$, $q_0 = 0.75$
- $w_{ii}$, $w_{ij}$, $w_{jj}$ = your relative fitnesses from Question 1

Calculate $t$ in generations and in years. How long will the sweep take?

c. Recalculate $t$ using the multiplier near fixation ($p \approx 1$), where $1 + s = w_{ii}/w_{ij}$. The true sweep time lies between your two answers. Explain why, using your answers to Questions 6b to 6d.

## Question 8: A brand-new resistance mutation

Now suppose a **new** resistance mutation arises as a **single copy** in a population of $N = 50{,}000$ diploid flies, with additive effects and per-allele advantage $s = 0.02$.

>**Starting from one copy.** A diploid population of $N$ individuals carries $2N$ copies of every gene. A brand-new mutation is just one of those copies, so its starting frequency is
>
>$$p_0 = \frac{1}{2N}$$
>
>By symmetry, we call the sweep "complete" when only one susceptible copy remains:
>
>$$p_{end} = 1 - \frac{1}{2N}$$

a. Calculate $p_0$ and $p_{end}$ for this population. Then calculate the odds $O_0$ and $O_{end}$. (Hint: when $p$ is tiny, $q \approx 1$.) Compare these to the frequencies in Question 7a. Why is this sweep starting from much further "behind"?

b. Show that the fold change in odds needed for the sweep is approximately $(2N)^2$.

c. Calculate $t$ in generations and in years (14 generations per year), using both the exact and the approximate denominator. Does the weak-selection approximation matter here? Recall the two forms of the equation

$$
t = \frac{2\ln(2N)}{\ln(1+s)} \approx \frac{2\ln(2N)}{s}
$$

where:

- $t$ = generations to go from one copy to near fixation
- $2N$ = number of gene copies in the population
- $s$ = per-allele selective advantage
- the approximation uses $\ln(1+s) \approx s$ when $s \ll 1$

d. Compare your answer to Question 7. The new mutation starts from a single copy, and its $s$ is also much smaller. To separate the two effects, recalculate the Question 7 sweep ($p_0 = 0.25$ to $p_1 = 0.99$) with $s = 0.02$. With the same $s$, why does the new mutation still take so much longer? What does this say about adaptation from **standing variation** versus **new mutation**?

e. Recalculate $t$ (i) with $N$ increased tenfold to 500,000, and (ii) with $s$ increased tenfold to 0.20. Express each as a percent change from part c. Looking at the formula, explain why $s$ matters far more than $N$.

---

## Analytical Questions (about 500 words)

*Write a briefing of about 500 words for the **Vermont Agency of Agriculture** and regional orchard growers. Address each of the following, citing your numbers.*

1. **What happened?** Summarize the genotype fitness differences, $s_{jj}$ and $h$, and the predicted allele frequency shift at locus $\beta$ over the next generation and the next few years.
2. **How does selection act on sweep speed?** Explain the "compound interest" interpretation of allele odds, why the multiplier changes during a sweep unless fitness is multiplicative (Question 6d), and why adaptation from a rare allele follows a slow–fast–slow trajectory.
3. **Why does dominance matter here?** Explain how $h$ shapes both the early pace of resistance evolution and the persistence of susceptible alleles hidden in heterozygotes. Use your results from Question 5.
4. **How do selection strength ($s$) and population size ($N$) shape sweep duration?** Contrast the roles of $1/s$ and $\ln(N)$ for small isolated orchards versus large connected valley populations, and explain why standing variation ($p_0 = 0.25$) produces resistance far faster than a new mutation.
5. **What additional data would strengthen your conclusion?** Give at least three specific recommendations and explain what each resolves. Examples: unlinked loci to separate selection at $\beta$ from drift and demography; sampling sprayed versus unsprayed (organic or refuge) orchards; dose-response fitness assays across spray concentrations; development-time data to test the $W = \mathcal{M} \times \mathcal{L}$ approximation; multi-season temporal samples.
