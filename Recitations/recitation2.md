# Champlain Valley Orchard Sweep: Selection, Dominance, and Adaptation!

## Background

Across the Champlain Valley, berry orchards have managed **spotted wing Drosophila** populations using a standard synthetic pyrethroid spray regime. Over the past several growing seasons, growers across multiple valley orchards began reporting elevated late-summer fruit damage despite following standard application schedules.

Working with historical pinned specimens from state agricultural extension collections alongside live larvae sampled from sprayed orchards, entomologists identified a candidate biallelic locus, **$\beta$**, with alleles $\beta_i$ and $\beta_j$. Biochemical assays indicate that locus $\beta$ encodes a voltage-gated sodium channel subunit involved in neural membrane stability, a candidate target for insecticide resistance.

Before intensive spraying resumed across the valley, baseline monitoring estimated the frequency of the resistance-associated allele $\beta_i$ at $p_0 = 0.25$ in a regional effective population of $N = 50,000$ flies (recall flies are diploid!). In a controlled field-enclosure assay under standard spray exposure, researchers measured average fecundity and survival to adulthood across all three genotypes ($x_{\beta ii}$, $x_{\beta ij}$, and $x_{\beta jj}$). Your team has been tasked with modeling how directional selection acts on locus $\beta$, forecasting the pace of resistance evolution, and evaluating how dominance and population size shape the sweep trajectory.

---

### Data & Parameters

#### Life-History & Fitness Data (Sprayed Orchard Scenario)

| Genotype ($x$) | Mean Fecundity ($m$) | Survival ($l$) | Absolute Fitness ($W = m \times l$) |
| :--- | :---: | :---: | :---: |
| $\beta_i\beta_i$ | $1,250$ | $0.80$ | $1,000$ |
| $\beta_i\beta_j$ | $1,100$ | $0.75$ | $825$ |
| $\beta_j\beta_j$ | $800$ | $0.625$ | $500$ |

Assume a baseline allele frequency of $p_0 = 0.25$ (so $q_0 = 0.75$) and Hardy-Weinberg genotype proportions prior to selection in the current generation.

---

## Quantitative Questions: Short Answer & Mathematical Demonstrations

Address these questions using step-by-step mathematical demonstrations.

1. **Fitness, Selection, and Dominance Coefficients:**
   * Calculate the relative fitness ($w$) of each genotype ($\beta_i\beta_i$, $\beta_i\beta_j$, $\beta_j\beta_j$).
   * Using $\beta_i\beta_i$ as the reference favored homozygote, calculate $s_{jj}$ and the dominance coefficient $h$. What type of dominance relationship does this represent?

2. **One Generation of Selection ($\bar{w}$, $p_{t+1}$, and $\Delta p$):**
   * Starting from $p = 0.25$, calculate mean population fitness ($\bar{w}$).
   * Calculate the post-selection genotype frequencies ($x_{ii}'$, $x_{ij}'$, $x_{jj}'$), the new allele frequency $p_{t+1}$, and the change in allele frequency $\Delta p = p_{t+1} - p$.

3. **Rate of Selection Across Allele Frequencies ($pq$ vs. Fitness):**
   * Using the same fitness parameters ($s_{jj}$ and $h$ from Question 1), compare the expected $\Delta p$ if allele $\beta_i$ starts at $p = 0.02$ versus $p = 0.50$. Explain both mathematically and biologically why the rate of change differs.

4. **Odds and Selective Sweep Time:**
   * Estimate how many generations ($t$) it takes for $\beta_i$ to sweep from $p_0 = 0.25$.
   * Now suppose a **brand-new beneficial resistance mutation** arises as a single copy in a diploid population of $N = 50,000$ with $s = 0.02$. 
   * Explain how $t$ changes if population size $N$ increases tenfold to $500,000$ versus if selection $s$ increases tenfold to $0.20$.

---

## Analytical Questions: Scientific Briefing (~500 Words)

Write a short scientific report (approximately ~500 words) written as if you were preparing a briefing document for the **Vermont Agency of Agriculture** and regional orchard growers. Address all five questions below:

1. **What happened?** Summarize the genotype fitness differences and the predicted short-term allele frequency shift at locus $\beta$ under pyrethroid exposure.
2. **How does selection act on sweep speed?** Explain the "compound interest" interpretation of allele odds and why adaptation from a rare or new mutation typically follows a slow–fast–slow trajectory.
3. **Why does dominance matter here?** Explain how the dominance coefficient $h$ shapes both the immediate pace of directional selection and the long-term persistence ("genetic hiding") of alleles in heterozygotes.
4. **How do selection strength ($s$) and population size ($N$) shape sweep duration?** Contrast the roles of $1/s$ and $\ln(N)$ when forecasting how fast resistance spreads across small isolated orchards versus large interconnected valley populations.
5. **What additional data would strengthen your conclusion?** Provide **at least three** specific recommendations and explain what each resolves.

Examples may include:

* additional unlinked loci (to separate selection at locus $\beta$ from demography/drift)
* larger sample sizes across sprayed vs. unsprayed (organic/refuge) orchards
* direct field fitness and survival assays across spray concentrations
* environmental and spray-residue measurements
* multi-generation temporal replicates across growing seasons

