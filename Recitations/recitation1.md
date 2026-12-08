# Kill-Fish cold case!


## BACKGROUND

A manufacturing facility located upstream of a river system experienced a containment failure sometime between Year 0 and Year 5. Ecologists suspect the release altered environmental conditions and may have imposed natural selection on local fish populations.

Researchers identified a candidate locus, $\alpha$, that may influence pollution tolerance. The locus contains two alleles:

- $\alpha_i$
- $\alpha_j$

Your job is to determine whether the observed data provide evidence that the population has evolved. 

Importantly, remember that changes in allele frequency can occur for two reasons:

1. Sampling error
2. Evolutionary mechanisms

Your task is to determine which explanation is most consistent with the available evidence.


## DATA

YEAR 0 SAMPLE

| Genotype | Count |
|-----------|-------|
| $x_{ii}$ | 8 |
| $x_{ij}$ | 14 |
| $x_{jj}$ | 28 |

Total sampled individuals:

$$
N_0 = 50
$$

------------------------------------------------------------

YEAR 5 SAMPLE

| Genotype | Count |
|-----------|-------|
| $x_{ii}$ | 22 |
| $x_{ij}$ | 38 |
| $x_{jj}$ | 40 |

Total sampled individuals:

$$
N_5 = 100
$$



## PART I: ESTIMATING ALLELE FREQUENCIES 


Show all work.

#### A. YEAR 0

1. Calculate the frequency of allele $\alpha_i$. 
2. Calculate the frequency of allele $\alpha_j$. 

------------------------------------------------------------

#### B. YEAR 5

3. Calculate the frequency of allele $\alpha_i$. 
4. Calculate the frequency of allele $\alpha_j$. 

------------------------------------------------------------

#### C. MEASURING CHANGE

5. Calculate:

$$
\Delta p = p_5 - p_0
$$

6. In one or two sentences, explain the biological meaning of your estimate. 

## PART II: HARDY-WEINBERG EXPECTATIONS 

Using your estimated allele frequencies from Part I:

#### A. YEAR 0

1. Calculate expected genotype frequencies. 

$$
p^2
$$

$$
2pq
$$

$$
q^2
$$

2. Convert expected frequencies into expected genotype counts.

####  B. YEAR 5

3. Calculate expected genotype frequencies. 
4. Convert expected frequencies into expected genotype counts. 

------------------------------------------------------------

####  C. INTERPRETATION

5. Informally, compare observed and expected genotype counts for both years (i.e., what intuition do you see here?).
6. Formally, compare the observed and expected genotype counts. What assumptions are required for Hardy-Weinberg equilibrium to hold? Note that population geneticists often use a chi-square test to determine whether observed genotype frequencies differ significantly from Hardy-Weinberg expectations.

The chi-square statistic is calculated as:

$$
\chi^2 = \sum \frac{(O-E)^2}{E}
$$

where:

- $O$ = observed genotype count
- $E$ = expected genotype count

For a bi-allelic locus, we will use:

$$
df = 1
$$

At the 95% significance level ($\alpha = 0.05$), the critical value is:

$$
\chi^2_{0.05,1} = 3.841
$$

Decision rule:

- If $\chi^2 < 3.841$, fail to reject Hardy-Weinberg equilibrium.
- If $\chi^2 > 3.841$, reject Hardy-Weinberg equilibrium.

------------------------------------------------------------

#### Worked Example

Suppose a different fish population has the following genotype counts:

| Genotype | Observed | Expected |
|-----------|----------|----------|
| $x_{ii}$ | 20 | 25 |
| $x_{ij}$ | 50 | 40 |
| $x_{jj}$ | 30 | 35 |

For genotype $x_{ii}$:

$$
\frac{(20-25)^2}{25}=1
$$

For genotype $x_{ij}$:

$$
\frac{(50-40)^2}{40}=2.5
$$

For genotype $x_{jj}$:

$$
\frac{(30-35)^2}{35}=0.714
$$

Summing all contributions:

$$
\chi^2=1 + 2.5 + 0.714=4.214
$$

Since

$$
4.214 > 3.841
$$

we reject Hardy-Weinberg equilibrium at the 95% significance level.

#### Your Turn

Using your observed and expected genotype counts from Part II:

7. Calculate the chi-square statistic for Year 0.
8. Calculate the chi-square statistic for Year 5.
9. For each year, determine whether the population deviates significantly from Hardy-Weinberg expectations at the 95% significance level.
10. Compare the results of the chi-square test to your initial impression of the observed and expected genotype counts. Did the formal test agree with your intuition?

11. What does a significant deviation from Hardy-Weinberg equilibrium tell us about the population? What does it NOT tell us?

### PART III: SAMPLING ERROR AND CONFIDENCE INTERVALS

Assume allele counts follow a binomial sampling process.

Use:

$$
CI = p \pm 1.96\sqrt{\frac{p(1-p)}{n}}
$$

where:

- $p$ = estimated allele frequency
- $n$ = number of sampled chromosomes

#### A. YEAR 0

1. Determine the number of chromosomes sampled. 
2. Calculate the 95% confidence interval for $p_0$. 

#### B. YEAR 5

3. Determine the number of chromosomes sampled. 
4. Calculate the 95% confidence interval for $p_5$. 

#### C. INTERPRETATION

5. Do the confidence intervals overlap? 
6. Based on this heuristic, would you conclude that the allele frequency changed significantly through time? 
7. Why is confidence interval overlap only an approximation and not a formal hypothesis test? 


### PART IV: SAMPLING DESIGN AND STATISTICAL POWER


A wildlife agency plans to monitor this population in the future. The agency proposes sampling only 50 fish during each survey.

#### A. EVALUATING THE SAMPLING PLAN

Based on the calculations above, do you think 50 fish are likely to provide adequate statistical power to detect a change of similar magnitude? Explain. 

####  PART V: EVOLUTION OR SAMPLING NOISE?

Write a short scientific report (approximately ~500 words). Your report should be written as if you were preparing a briefing document for a state environmental agency.

1. WHAT HAPPENED?
2. COULD SAMPLING ERROR ALONE EXPLAIN THE RESULT?
3. DOES THE EVIDENCE SUPPORT EVOLUTION?
4. WHAT EVOLUTIONARY MECHANISMS COULD EXPLAIN THE CHANGE?
5. WHAT ADDITIONAL DATA WOULD STRENGTHEN YOUR CONCLUSION?

Provide at least three specific recommendations.

Examples may include:

- additional loci
- larger sample sizes
- environmental measurements
- fitness data
- temporal replicates

------------------------------------------------------------
### Important:

The Hardy-Weinberg chi-square test and the confidence interval
analysis answer different questions.

Chi-square asks:
"Do genotype frequencies match Hardy-Weinberg expectations?"

Confidence intervals ask:
"Can the observed allele-frequency change be explained by
sampling error?"

A significant chi-square result does not necessarily imply
evolution, and evidence for allele-frequency change does not
necessarily imply a violation of Hardy-Weinberg equilibrium.

------------------------------------------------------------