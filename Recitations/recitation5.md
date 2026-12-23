# Rats, Rat Poison, and the Fittest Heterozygote: Balancing Selection on the Farm!

## Background

Warfarin was the first anticoagulant rat poison, introduced around 1950. It blocks the enzyme encoded by the gene **VKORC1**, which recycles vitamin K. Without recycled vitamin K, blood cannot clot, and a rat that feeds on warfarin bait for several days dies of internal bleeding. Resistant Norway rats (*Rattus norvegicus*) were first reported in Scotland in 1958, and resistance alleles at VKORC1 are now known from rat populations around the world.

Resistance can have a price. In the strain modeled here, the resistance allele changes the enzyme so that warfarin binds it poorly, but the altered enzyme also recycles vitamin K poorly. Rats with **two** resistance alleles are protected from the poison but need far more vitamin K than a normal diet provides, so many of them suffer bleeding problems even without poison. Rats with **one** resistance allele are protected from the poison and pay little or none of the vitamin K cost.

The **Three Rivers Grain Cooperative** runs a cluster of grain elevators and feed barns that have been baited continuously with warfarin. Barn managers report that baiting "worked great for a few years, then stopped working, but it never stopped working completely." The cooperative's pest-management team has three questions.

1. **Why hasn't resistance taken over?** If resistant rats survive the poison, why are susceptible rats still common?
2. **Where will resistance settle, and how fast will it get there?**
3. **What happens if we change the baiting program?** Specifically, what if we use a stronger bait, a weaker bait, or stop baiting?

**Notation.** At VKORC1, allele $i$ (susceptible, the original allele) has frequency $p$ and allele $j$ (warfarin-resistant) has frequency $q=1-p$. Genotypes are $ii$, $ij$, and $jj$. $W$ is absolute fitness and $w$ is relative fitness. Under true overdominance the heterozygote has the highest fitness, so we set $w_{ij}=1$ and measure the cost to each homozygote: $w_{ii}=1-s_{ii}$ and $w_{jj}=1-s_{jj}$.

**Assumptions.** Random mating. Selection acts on survival and reproduction within each generation. Baiting intensity is constant unless stated otherwise. The rat population is large, so ignore genetic drift (that comes in Exam 3), and ignore mutation and migration. Norway rats breed year-round, with about **3 generations per year**. All numbers are illustrative.

---

## Data and Parameters

### VKORC1 genotypes in baited barns. In Question 1, you will complete this table.

| Genotype | Pups weaned per female ($\mathcal{M}$) | Survival to breeding age, baited barn ($\mathcal{L}$) | $W=\mathcal{M}\times\mathcal{L}$ | $w$ | $s$ |
|---|---|---|---|---|---|
| $ii$ (susceptible) | 20 | 0.28 | | | $s_{ii}=$ |
| $ij$ (resistant carrier) | 20 | 0.40 | | | 0 |
| $jj$ (resistant, vitamin K deficient) | 16 | 0.20 | | | $s_{jj}=$ |

### VKORC1 genotypes in unbaited barns

| Genotype | $\mathcal{M}$ | $\mathcal{L}$, unbaited |
|---|---|---|
| $ii$ | 20 | 0.40 |
| $ij$ | 20 | 0.40 |
| $jj$ | 16 | 0.20 |

### History

- Before baiting began, the resistance allele was rare: $q_0=0.01$.
- Baiting has run continuously for **10 years** (about 30 generations).
- A trapping survey this year genotyped 600 adult rats: 239 $ii$, 329 $ij$, 32 $jj$.

### Computer simulation of baited barns, starting from $q_0=0.01$

A colleague iterated the exact recursion from lecture, one generation at a time. You will use these values in Question 6.

| Generation $t$ | 0 | 2 | 4 | 6 | 8 | 10 | 12 | 15 | 20 | 25 | 30 |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Frequency of $j$ ($q_t$) | 0.010 | 0.020 | 0.038 | 0.068 | 0.112 | 0.166 | 0.218 | 0.276 | 0.318 | 0.330 | 0.332 |

---

# Part A: Why the Heterozygote Wins

## Question 1: Fitness in baited barns

a. Complete the $W$, $w$, and $s$ columns for baited barns. Confirm that this is true overdominance.

b. Explain biologically why the $ij$ rat has the highest fitness. What does each homozygote die of?

c. Repeat the calculation for **unbaited** barns. Is $j$ still overdominant? Which genotype is best now, and is the cost of $j$ dominant, additive, or recessive? Fitness is a property of a genotype **in an environment**. Explain what that means here.

## Question 2: Why does the rarer allele have the advantage?

Each allele's fitness is the average fitness of the genotypes it sits in. Under random mating, a copy of $i$ is paired with another $i$ with probability $p$ and with $j$ with probability $q$:

$$
w_i=p\,w_{ii}+q\,w_{ij}=1-p\,s_{ii}
\qquad
w_j=p\,w_{ij}+q\,w_{jj}=1-q\,s_{jj}
$$

where:

- $w_i$, $w_j$ = average (marginal) fitness of a copy of allele $i$ or $j$
- $p\,s_{ii}$ = chance that an $i$ copy lands in an $ii$ rat, times the cost of being $ii$
- $q\,s_{jj}$ = chance that a $j$ copy lands in a $jj$ rat, times the cost of being $jj$

a. Show that $w_i-w_j=q\,s_{jj}-p\,s_{ii}$. Compare this to the term in parentheses in the lecture's rate equation, $\Delta p=pq(q\,s_{jj}-p\,s_{ii})/\bar w$. In words, $\Delta p$ is positive exactly when ________.

b. Calculate $w_i$ and $w_j$ at $q=0.01$ (when baiting began) and at $q=0.60$. Which allele is favored in each case?

c. **Argue it.** A barn manager says: "Resistant rats survive the poison, so resistance should keep spreading until every rat is resistant." Use your answer to (b) to explain why this is wrong. (Hint: when $j$ is rare, what genotype is almost every $j$ copy in? When $j$ is common, what genotype are many $j$ copies in?)

---

# Part B: Where Resistance Settles

## Question 3: Graph the rate equation

From lecture:

$$
\Delta p=\frac{pq\left(q\,s_{jj}-p\,s_{ii}\right)}{1-p^2s_{ii}-q^2s_{jj}}
$$

where:

- $\Delta p$ = change in the frequency of the susceptible allele $i$ in one generation
- $pq$ = how much genetic variation there is for selection to act on
- $q\,s_{jj}-p\,s_{ii}$ = the fitness difference between alleles $i$ and $j$ (Question 2)
- $1-p^2s_{ii}-q^2s_{jj}=\bar w$ = mean fitness

a. **Graph it.** Using your $s_{ii}$ and $s_{jj}$, calculate $\Delta p$ at $p=0, 0.2, 0.4, 0.6, 0.8, 1.0$ and plot $\Delta p$ (y-axis) against $p$ (x-axis). Draw a horizontal line at $\Delta p=0$.

b. Mark every point where the curve crosses zero. Which are fixation points, and which is the internal equilibrium?

c. Draw arrows on the x-axis showing which way $p$ moves in each region. Use the arrows to explain why the internal equilibrium is **stable** and the fixation points are **unstable**.

d. Where on your graph is $\Delta p$ largest in magnitude? Why is the change slow near $p=1$ even though the population is far from equilibrium? (Hint: which term in the equation is small there?)

## Question 4: The equilibrium

$$
p_{eq}=\frac{s_{jj}}{s_{ii}+s_{jj}}
\qquad
q_{eq}=\frac{s_{ii}}{s_{ii}+s_{jj}}
$$

where:

- $p_{eq}$, $q_{eq}$ = equilibrium frequencies of alleles $i$ (susceptible) and $j$ (resistant)
- $s_{ii}$ = cost of being $ii$ (killed by bait)
- $s_{jj}$ = cost of being $jj$ (vitamin K deficiency)

a. Calculate $p_{eq}$ and $q_{eq}$ for baited barns. Does it match the zero crossing on your graph from Question 3?

b. Use the trapping survey to estimate $q$ today. Compare the observed genotype counts with Hardy-Weinberg expectations. Which genotype is over-represented? (Hint: these rats were trapped as adults, after selection had acted in their generation. Which genotypes did the bait and vitamin K deficiency remove?) Is the population at equilibrium?

c. Notice that $q_{eq}$ is set by the cost to the **other** homozygote. In one or two sentences, explain why a stronger poison (a larger $s_{ii}$) leads to **more** resistance alleles at equilibrium, not fewer.

d. **Graph it.** Plot $q_{eq}$ (y-axis, 0 to 1) against $s_{ii}$ (x-axis, 0 to 1), holding $s_{jj}=0.6$. Calculate at least five points. Then add a second curve for $s_{jj}=0.3$. Describe how the cost of resistance changes the curve.

e. Show that multiplying **both** $s_{ii}$ and $s_{jj}$ by the same factor $c$ leaves $q_{eq}$ unchanged. Check it by halving both baited-barn values. What, then, does the equilibrium actually depend on?

## Question 5: The cost of keeping both alleles

a. **Graph it.** Mean fitness is $\bar w=1-p^2s_{ii}-q^2s_{jj}$. Plot $\bar w$ against $p$ from 0 to 1. Where is $\bar w$ highest? Compare it to $p_{eq}$.

b. Substitute $p_{eq}$ and $q_{eq}$ into $\bar w$ and show that at equilibrium

$$
\bar w_{eq}=1-\frac{s_{ii}s_{jj}}{s_{ii}+s_{jj}}
$$

where:

- $\bar w_{eq}$ = mean fitness at the balanced equilibrium
- $\frac{s_{ii}s_{jj}}{s_{ii}+s_{jj}}$ = the fitness lost each generation because homozygotes keep being produced (the **segregation load**)

Calculate $\bar w_{eq}$ for baited barns. What fraction of potential offspring is lost each generation?

c. **Argue it.** Even at equilibrium, selection favors heterozygotes every single generation, so why can't the population become 100% heterozygotes? (Hint: what happens when two $ij$ rats mate?) Compare this load to the mutation load from recitation 3 and the migration load from recitation 4. What causes the load in each case?

---

# Part C: How Fast Does Resistance Settle?

## Question 6: The decay factor

Near equilibrium, the distance from equilibrium shrinks by a constant fraction each generation:

$$
d_t=|p_{eq}-p_t|
\qquad
d_{t+1}\approx\lambda\,d_t
\qquad
\lambda=1-\frac{s_{ii}s_{jj}}{s_{ii}+s_{jj}-s_{ii}s_{jj}}
$$

where:

- $d_t$ = distance from equilibrium in generation $t$
- $\lambda$ = asymptotic decay factor, the fraction of the distance that remains after one generation
- $1-\lambda$ = fraction of the remaining distance closed each generation

a. Calculate $\lambda$ for baited barns. What fraction of the remaining gap does the population close each generation?

b. Use the time-to-equilibrium equation from lecture,

$$
t\approx\frac{\ln\left(\frac{|p_{eq}-p_0|}{|p_{eq}-p_t|}\right)}{-\ln(\lambda)}
$$

where:

- $p_0$ = starting frequency of $i$
- $p_t$ = target frequency of $i$, the point where we call the population "effectively at equilibrium"
- $-\ln(\lambda)$ = rate of approach per generation

to estimate how many generations it takes to get within 0.01 of $p_{eq}$, starting from $q_0=0.01$. Convert to years.

c. **Graph it.** On one set of axes, plot $q_t$ against $t$ (0 to 30 generations) from the simulation table, and add the curve predicted by the decay factor, $q_t=q_{eq}-(q_{eq}-q_0)\lambda^t$. Calculate the prediction at $t=0, 4, 8, 12, 20$.

d. Where do the two curves agree, and where do they disagree? From the simulation table, how many generations did it actually take to get within 0.01 of equilibrium? Is your answer from (b) an over- or underestimate?

e. **Argue it.** The decay factor was derived for a population **near** equilibrium. Our rats started far away, with resistance at 1%. Explain why the early generations are slower than $\lambda$ predicts. (Hint: look back at Question 3d. Early on, what limits $\Delta q$: the strength of selection, or the number of $j$ copies?) Would the approximation work better or worse for a population that started at $q_0=0.25$? (Lecture 13's sickle-cell example went the other way: there the approximation overestimated the time. Which way it errs depends on where the population starts.)

## Question 7: Time to fixation versus time to equilibrium

a. In recitation 2, a pyrethroid-resistance allele in *D. suzukii* swept toward fixation. Here, resistance stalls at $q_{eq}$. What difference in the fitness table explains the difference in outcome?

b. Neither fixation nor an internal equilibrium is ever reached exactly in a deterministic model. Using the time equation, explain why. Why do we pick a threshold such as "within 0.01"?

c. Fill in the comparison:

| | Directional selection (recitation 2) | True overdominance (today) |
|---|---|---|
| Where the population ends up | | |
| What we track through time | | |
| What sets the speed | | |
| Is variation maintained? | | |

---

# Part D: Changing the Baiting Program

## Question 8: Stronger bait, weaker bait, or no bait?

The cooperative is considering three changes. For each, assume the new program runs for many years.

a. **Weaker bait.** A low-dose bait cuts the cost to susceptible rats in half ($s_{ii}=0.15$; $s_{jj}$ unchanged). Calculate the new $q_{eq}$ and $\lambda$. Does the population end up with more or less resistance? Does it reach its new equilibrium faster or slower than before?

b. **Stronger bait.** A high-dose bait raises $s_{ii}$ to 0.60. Calculate $q_{eq}$ and $\lambda$.

c. Use (a), (b), and Question 4e to argue: does the **strength** of selection determine **where** the population ends up, **how fast** it gets there, or both? (Hint: what happens to $\lambda$ when you halve both $s_{ii}$ and $s_{jj}$?)

d. **Stop baiting.** Use your unbaited fitnesses from Question 1c. Is there still an internal equilibrium? What happens to $q$ over time? Would you expect resistance to disappear quickly or slowly? (Hint: recitation 2 on recessive alleles. When $q$ is small, where are most $j$ copies hiding?)

e. **Argue it.** A manager proposes alternating years of baiting and no baiting. Without calculating, predict whether resistance would be lost, fixed, or maintained. What would you need to know to decide? (Note: selection that changes direction through time is the topic of lecture 15.)

> **The heterozygote is the best, but the population can't be made only of heterozygotes.** Overdominance is often described as selection "favoring variation," but selection here acts on individuals, not on the population's variation. Each generation, selection favors $ij$ rats. Mendelian segregation then turns a quarter of the offspring of $ij \times ij$ matings back into $ii$ and another quarter into $jj$, and those homozygotes pay their costs again. The equilibrium is the frequency where a copy of either allele pays the same average cost: an $i$ copy in rats killed by bait, a $j$ copy in rats bleeding from vitamin K deficiency. Change either cost and the balance point moves. That is why both alleles can persist in rat populations under steady warfarin baiting, why resistance can decline after baiting stops, and why the sickle-cell allele persists where malaria is common.

---

## Analytical Questions (about 500 words)

*Write a briefing of about 500 words for the **Three Rivers Grain Cooperative**. The cooperative is deciding whether to keep its current warfarin program, switch to a stronger or weaker bait, or stop baiting. Address each of the following, citing your numbers.*

1. **Why hasn't resistance taken over?** Explain heterozygote advantage in plain language using your fitness table, and explain why each allele is favored when it is rare.
2. **Where will resistance settle?** Report $q_{eq}$, compare it to the trapping survey, and explain what the equilibrium depends on.
3. **How fast?** Report $\lambda$, your estimated and simulated times to equilibrium in generations and years, and explain why the approximation was off for a population that started with rare resistance.
4. **What does the population pay?** Report the segregation load and explain why it can't be eliminated while both alleles remain.
5. **What should the cooperative do?** Compare the weaker bait, stronger bait, and no-bait scenarios. Explain why a stronger poison increases the equilibrium frequency of resistance.
6. **What additional data would you collect?** Give at least three suggestions and say what each would tell you. (Examples: genotype trapped rats every year to track $q$ through time; measure survival of each genotype in unbaited barns to confirm the cost of resistance; compare survival of each genotype with and without bait to test whether bait itself harms $ij$ or $jj$ rats; sample rats from neighboring farms to check whether migration is bringing in $i$ or $j$; test alternative poisons to which $j$ gives no protection.)
