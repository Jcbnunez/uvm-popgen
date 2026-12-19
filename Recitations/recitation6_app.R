# =====================================================================
#  BIOL 4260 Population Genetics | Recitation 6 companion app
#  Snakes on a Ledge: genetic drift in timber rattlesnake dens
#
#  How to run (RStudio on UVM Open OnDemand, or your own computer):
#    1. install.packages("shiny")      # only the first time
#    2. Open this file and click "Run App", or in the console type:
#         shiny::runApp("recitation6_app.R")
#
#  Only needs the 'shiny' package. All plots use base R graphics.
#
#  Model (lectures 17 and 18). Neutral locus, alleles i (frequency p)
#  and j (frequency q = 1 - p). Ideal Wright-Fisher den of N diploids,
#  so each generation is a binomial sample of 2N gene copies.
#    E[p_{t+1}] = p_t,   Var(p_{t+1}) = p_t q_t / 2N
#    P_fix(i)   = p_0    (a new mutant: 1/2N)
#    H_t        = H_0 (1 - 1/2N)^t,    t_1/2 ~ 2N ln 2
#    Var(p_t)   = p_0 q_0 [1 - (1 - 1/2N)^t]
#  Mutation-drift balance (infinite alleles, lecture 18):
#    Delta H = -H/2N + 2 mu (1 - H),   H-hat = 4N mu / (1 + 4N mu)
# =====================================================================

library(shiny)

# ---------- model functions ------------------------------------------

# Wright-Fisher replicates: rows = generations 0..gens, columns = dens
sim_wf <- function(N, p0, gens, reps) {
  n2 <- 2 * N
  m <- matrix(NA_real_, gens + 1, reps)
  m[1, ] <- p0
  for (t in seq_len(gens)) m[t + 1, ] <- rbinom(reps, n2, m[t, ]) / n2
  m
}

sd_one_gen <- function(p, N) sqrt(p * (1 - p) / (2 * N))
H_t        <- function(H0, N, t) H0 * (1 - 1 / (2 * N))^t
var_pt     <- function(p0, N, t) p0 * (1 - p0) * (1 - (1 - 1 / (2 * N))^t)
half_life  <- function(N) 2 * N * log(2)
H_eq       <- function(theta) theta / (1 + theta)

# starting allele frequencies of a multi-allele locus (microsatellite)
# with gene diversity 1 - sum(f^2) equal to H0 (geometric frequencies)
start_freqs <- function(H0, k = 30) {
  if (H0 <= 0) return(1)
  hfun <- function(x) { f <- x^(0:(k - 1)); f <- f / sum(f); 1 - sum(f^2) - H0 }
  x <- uniroot(hfun, c(1e-9, 1), tol = 1e-10)$root
  f <- x^(0:(k - 1)); f / sum(f)
}

# drift at L independent multi-allele loci; returns gene diversity matrix
sim_H_loci <- function(N, H0, gens, L) {
  f0 <- start_freqs(H0); n2 <- 2 * N
  Hm <- matrix(NA_real_, gens + 1, L)
  for (l in seq_len(L)) {
    f <- f0; Hm[1, l] <- 1 - sum(f^2)
    for (t in seq_len(gens)) {
      f <- as.vector(rmultinom(1, n2, f)) / n2
      Hm[t + 1, l] <- 1 - sum(f^2)
    }
  }
  Hm
}

# lecture 18 recursion, iterated; drift = FALSE gives mutation only
H_mut_path <- function(H0, N, mu, gens, drift = TRUE) {
  H <- numeric(gens + 1); H[1] <- H0
  for (t in seq_len(gens))
    H[t + 1] <- H[t] + (if (drift) -H[t] / (2 * N) else 0) + 2 * mu * (1 - H[t])
  pmin(pmax(H, 0), 1)
}

# colour-blind-safe palette (Okabe-Ito)
col_A <- "#0072B2"; col_B <- "#D55E00"; col_R <- "#009E73"
col_gain <- "#CC79A7"; col_ref <- "grey55"; col_mark <- "#E69F00"
alpha <- function(col, a) adjustcolor(col, alpha.f = a)

fmt <- function(x, d = 3) format(signif(x, d), big.mark = ",", scientific = FALSE, trim = TRUE)

# ---------- user interface -------------------------------------------
ui <- fluidPage(
  titlePanel("Recitation 6: Why do small dens keep losing variation?"),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Two dens"),
      numericInput("NA_", "Den A: N (breeding adults)", value = 50, min = 2, max = 5000, step = 1),
      numericInput("NB",  "Den B: N (breeding adults)", value = 12, min = 2, max = 5000, step = 1),
      numericInput("NR",  "Reference population: N",   value = 1000, min = 2, max = 1e6, step = 100),
      helpText("Each generation samples 2N gene copies. Enter the sizes from the recitation yourself."),
      hr(),
      h4("Starting point"),
      radioButtons("start", NULL,
                   choices = c("Choose p0" = "choose",
                               "One new mutant copy (p0 = 1/2N)" = "new")),
      conditionalPanel("input.start == 'choose'",
        sliderInput("p0", HTML("p<sub>0</sub> (starting frequency of allele i)"),
                    min = 0.01, max = 0.99, value = 0.30, step = 0.01)),
      numericInput("gen_years", "Generation time (years)", value = 10, min = 1, max = 50),
      hr(),
      helpText("Tip: write down your prediction BEFORE you move a slider or press a button.")
    ),
    mainPanel(width = 9,
      tabsetPanel(id = "tabs",

        tabPanel("1. Drift simulator",
          fluidRow(
            column(4, sliderInput("gens", "Generations", min = 1, max = 500, value = 20, step = 1)),
            column(4, sliderInput("reps", "Number of dens (replicates)", min = 1, max = 500, value = 20, step = 1)),
            column(4, br(), actionButton("rerun", "Run new dens"),
                   checkboxInput("showB", "Show den B too", TRUE))),
          plotOutput("sim_plot", height = "420px"),
          tableOutput("sim_table"),
          htmlOutput("sim_text")),

        tabPanel("2. Size of one step",
          sliderInput("sel_step", "Change per generation from weak selection (\u03b4)",
                      min = 0, max = 0.05, value = 0.02, step = 0.001, width = "60%"),
          fluidRow(
            column(6, plotOutput("sd_plot", height = "380px")),
            column(6, plotOutput("accum_plot", height = "380px"))),
          htmlOutput("sd_text")),

        tabPanel("3. Losing H",
          fluidRow(
            column(4, sliderInput("H0", HTML("H<sub>0</sub> (starting heterozygosity)"),
                                  min = 0.05, max = 0.95, value = 0.60, step = 0.01)),
            column(4, sliderInput("Hgens", "Generations to show", min = 5, max = 500, value = 60, step = 5)),
            column(4, checkboxInput("obs_on", "Add an observed data point", FALSE),
                   conditionalPanel("input.obs_on",
                     numericInput("obs_t", "Generations since H0", value = 4, min = 0),
                     numericInput("obs_H", "Observed H", value = 0.50, min = 0, max = 1, step = 0.01)))),
          plotOutput("H_plot", height = "400px"),
          fluidRow(
            column(4, checkboxInput("loci_on", "Simulate single loci in den B", FALSE)),
            column(4, conditionalPanel("input.loci_on",
              sliderInput("L", "Number of loci", min = 1, max = 50, value = 5, step = 1))),
            column(4, conditionalPanel("input.loci_on", actionButton("rerunH", "Simulate new loci")))),
          htmlOutput("H_text")),

        tabPanel("4. Drift or selection?",
          fluidRow(
            column(4, radioButtons("den4", "Den", c("Den A" = "A", "Den B" = "B"), inline = TRUE)),
            column(4, sliderInput("t4", "Generations of isolation (t)", min = 1, max = 100, value = 8, step = 1)),
            column(4, numericInput("obs_p", "Observed p today", value = 0.10, min = 0, max = 1, step = 0.01))),
          fluidRow(
            column(6, plotOutput("hist_plot", height = "380px")),
            column(6, plotOutput("var_plot", height = "380px"))),
          actionButton("rerun4", "Run 2,000 new dens"),
          htmlOutput("hist_text")),

        tabPanel("5. Mutation-drift balance",
          fluidRow(
            column(4, radioButtons("pop5", "Population",
                                   c("Den A" = "A", "Den B" = "B", "Reference" = "R"), inline = TRUE)),
            column(4, numericInput("mu", "\u03bc (mutation rate per locus per generation)",
                                   value = 1e-4, min = 1e-9, max = 0.01, step = 1e-5)),
            column(4, checkboxInput("theta_log", "Log scale for 4N\u03bc", TRUE))),
          fluidRow(
            column(6, plotOutput("gainloss_plot", height = "360px")),
            column(6, plotOutput("heq_plot", height = "360px"))),
          h4("How long would recovery take?"),
          fluidRow(
            column(4, sliderInput("Hstart", "Start at H =", min = 0, max = 0.95, value = 0.30, step = 0.01)),
            column(4, sliderInput("Htarget", "Target H =", min = 0.01, max = 0.99, value = 0.45, step = 0.01)),
            column(4, numericInput("gens5", "Generations to show", value = 2000, min = 10, max = 1e5, step = 100))),
          plotOutput("recover_plot", height = "320px"),
          htmlOutput("mut_text"))
      )
    )
  )
)

# ---------- server ----------------------------------------------------
server <- function(input, output, session) {

  NA_ <- reactive(max(2, round(input$NA_)))
  NB  <- reactive(max(2, round(input$NB)))
  NR  <- reactive(max(2, round(input$NR)))
  p_start <- function(N) if (input$start == "new") 1 / (2 * N) else input$p0
  yrs <- function(g) g * input$gen_years

  add_year_axis <- function(xmax) {
    y <- pretty(c(0, yrs(xmax)))
    axis(3, at = y / input$gen_years, labels = format(y, big.mark = ","), col.axis = "grey40")
    mtext("Years", side = 3, line = 2, col = "grey40")
  }

  # ----- tab 1: drift simulator -----
  simA <- reactive({ input$rerun; sim_wf(NA_(), p_start(NA_()), input$gens, input$reps) })
  simB <- reactive({ input$rerun; sim_wf(NB(),  p_start(NB()),  input$gens, input$reps) })

  output$sim_plot <- renderPlot({
    A <- simA(); g <- 0:input$gens
    a_line <- if (input$reps > 50) 0.25 else 0.6
    par(mar = c(5, 5, 6, 2))
    plot(NA, xlim = c(0, input$gens), ylim = c(0, 1), las = 1,
         xlab = "Generation", ylab = expression("Frequency of allele " * i * ", " * p[t]))
    title("Replicate dens drifting from the same start", line = 4)
    add_year_axis(input$gens)
    matlines(g, A, col = alpha(col_A, a_line), lty = 1, lwd = 1.5)
    leg <- sprintf("Den A (N = %s)", NA_()); lc <- col_A
    if (input$showB) {
      matlines(g, simB(), col = alpha(col_B, a_line), lty = 1, lwd = 1.5)
      leg <- c(leg, sprintf("Den B (N = %s)", NB())); lc <- c(lc, col_B)
    }
    abline(h = p_start(NA_()), lty = 3, col = col_ref)
    legend("topleft", leg, col = lc, lwd = 2.5, bty = "n", horiz = TRUE)
  })

  summarise_sim <- function(m, N, label) {
    last <- m[nrow(m), ]
    data.frame(Den = label, N = as.integer(N), `p0` = fmt(m[1, 1], 3),
               `Fixed i (p = 1)` = sum(last == 1), `Lost i (p = 0)` = sum(last == 0),
               `Still drifting` = sum(last > 0 & last < 1),
               `Mean p at end` = fmt(mean(last), 3),
               `SD of p at end (simulated)` = if (length(last) > 1) fmt(sd(last), 3) else "needs 2+ dens",
               `SD of p at end (formula)` = fmt(sqrt(var_pt(m[1, 1], N, nrow(m) - 1)), 3),
               check.names = FALSE)
  }

  output$sim_table <- renderTable({
    tab <- summarise_sim(simA(), NA_(), "A")
    if (input$showB) tab <- rbind(tab, summarise_sim(simB(), NB(), "B"))
    tab
  })

  output$sim_text <- renderUI({
    HTML(paste0(
      "Each line is one den. Every snake has the same fitness, so every change you see is sampling error. ",
      "The formula SD uses Var(p<sub>t</sub>) = p<sub>0</sub>q<sub>0</sub>[1 \u2212 (1 \u2212 1/2N)<sup>t</sup>]. ",
      "To test P<sub>fix</sub> = p<sub>0</sub>, use many dens and enough generations that almost none are still drifting."))
  })

  # ----- tab 2: size of one step -----
  pgrid <- seq(0, 1, length.out = 401)

  output$sd_plot <- renderPlot({
    Ns <- c(NA_(), NB(), NR()); cols <- c(col_A, col_B, col_R)
    ymax <- max(sd_one_gen(0.5, min(Ns)), input$sel_step) * 1.15
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, 1), ylim = c(0, ymax), las = 1,
         xlab = expression(p[t]), ylab = "SD of one generation's change",
         main = "Typical one-generation jump from drift")
    for (k in 1:3) lines(pgrid, sd_one_gen(pgrid, Ns[k]), col = cols[k], lwd = 3)
    abline(h = input$sel_step, col = col_mark, lwd = 2, lty = 2)
    legend("topright", c(sprintf("Den A (N = %s)", Ns[1]), sprintf("Den B (N = %s)", Ns[2]),
                         sprintf("Reference (N = %s)", format(Ns[3], big.mark = ",")),
                         "selection step \u03b4"),
           col = c(cols, col_mark), lwd = 2.5, lty = c(1, 1, 1, 2), bty = "n", cex = 0.9)
  })

  output$accum_plot <- renderPlot({
    Ns <- c(NA_(), NB(), NR()); cols <- c(col_A, col_B, col_R)
    tt <- 0:100; d <- input$sel_step
    sdt <- sapply(Ns, function(N) sqrt(var_pt(0.5, N, tt)))
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = range(tt), ylim = c(0, max(c(sdt, 0.5))), las = 1,
         xlab = "Generations", ylab = "Total change in p from p = 0.5",
         main = "Over many generations")
    for (k in 1:3) lines(tt, sdt[, k], col = cols[k], lwd = 3)
    lines(tt, pmin(d * tt, 0.5), col = col_mark, lwd = 2, lty = 2)
    legend("topleft", c("drift SD, den A", "drift SD, den B", "drift SD, reference",
                        "selection: \u03b4 every generation"),
           col = c(cols, col_mark), lwd = 2.5, lty = c(1, 1, 1, 2), bty = "n", cex = 0.9)
  })

  output$sd_text <- renderUI({
    Ns <- c(NA_(), NB(), NR())
    HTML(sprintf(paste0(
      "Left: SD = \u221a[p<sub>t</sub>(1 \u2212 p<sub>t</sub>)/2N]. At p = 0.5 the SD is <b>%s</b> (den A), <b>%s</b> (den B) ",
      "and <b>%s</b> (reference). Ratio den B / den A = <b>%s</b>; ratio of sizes = %s.<br>",
      "Right: selection that adds \u03b4 every generation grows in a straight line, while the drift SD grows more slowly ",
      "(and levels off). Compare one generation on the left with many generations on the right before you decide who wins."),
      fmt(sd_one_gen(0.5, Ns[1])), fmt(sd_one_gen(0.5, Ns[2])), fmt(sd_one_gen(0.5, Ns[3])),
      fmt(sd_one_gen(0.5, Ns[2]) / sd_one_gen(0.5, Ns[1])), fmt(Ns[1] / Ns[2])))
  })

  # ----- tab 3: losing H -----
  loci <- reactive({ input$rerunH; req(input$loci_on); sim_H_loci(NB(), input$H0, input$Hgens, input$L) })

  output$H_plot <- renderPlot({
    tt <- 0:input$Hgens; Ns <- c(NA_(), NB(), NR()); cols <- c(col_A, col_B, col_R)
    par(mar = c(5, 5, 6, 2))
    plot(NA, xlim = range(tt), ylim = c(0, max(input$H0, 0.05) * 1.05), las = 1,
         xlab = "Generation", ylab = "Heterozygosity, H")
    title(expression("Expected loss of heterozygosity: " * H[t] == H[0] * (1 - 1/2*N)^t), line = 4)
    add_year_axis(input$Hgens)
    if (input$loci_on) {
      Hm <- loci()
      matlines(tt, Hm, col = alpha(col_B, 0.35), lty = 1, lwd = 1.2)
      lines(tt, rowMeans(Hm), col = col_B, lwd = 2, lty = 2)
    }
    for (k in 1:3) {
      lines(tt, H_t(input$H0, Ns[k], tt), col = cols[k], lwd = 3)
      th <- half_life(Ns[k])
      if (th <= input$Hgens) points(th, input$H0 / 2, pch = 21, bg = cols[k], cex = 1.5)
    }
    abline(h = input$H0 / 2, lty = 3, col = col_ref)
    if (input$obs_on) points(input$obs_t, input$obs_H, pch = 23, bg = col_mark, cex = 2)
    leg <- c(sprintf("Den A (N = %s)", Ns[1]), sprintf("Den B (N = %s)", Ns[2]),
             sprintf("Reference (N = %s)", format(Ns[3], big.mark = ",")))
    lc <- cols; lt <- c(1, 1, 1)
    if (input$loci_on) { leg <- c(leg, "single loci, den B", "average of those loci")
                         lc <- c(lc, alpha(col_B, 0.5), col_B); lt <- c(lt, 1, 2) }
    legend("topright", leg, col = lc, lwd = 2.5, lty = lt, bty = "n", cex = 0.9)
  })

  output$H_text <- renderUI({
    Ns <- c(NA_(), NB(), NR())
    th <- half_life(Ns)
    obs <- if (input$obs_on && input$obs_t > 0 && input$obs_H > 0 && input$obs_H < input$H0) {
      Nfit <- 1 / (2 * (1 - (input$obs_H / input$H0)^(1 / input$obs_t)))
      sprintf("<br>Orange diamond: H = %s after %s generations. The N whose curve passes through it is about <b>%s</b>.",
              fmt(input$obs_H), input$obs_t, fmt(Nfit))
    } else if (input$obs_on) "<br>The observed H must be between 0 and H<sub>0</sub>, and t must be above 0." else ""
    HTML(paste0(sprintf(paste0(
      "Dots on the dotted line mark the half-life, t<sub>1/2</sub> \u2248 2N ln 2: ",
      "den A <b>%s</b> generations (%s years), den B <b>%s</b> generations (%s years), reference <b>%s</b> generations (%s years)."),
      fmt(th[1]), fmt(yrs(th[1])), fmt(th[2]), fmt(yrs(th[2])), fmt(th[3]), fmt(yrs(th[3]))), obs,
      if (input$loci_on) "<br>Thin lines: single multi-allele loci in den B. The dashed line is their average." else ""))
  })

  # ----- tab 4: drift or selection? -----
  N4 <- reactive(if (input$den4 == "A") NA_() else NB())
  col4 <- reactive(if (input$den4 == "A") col_A else col_B)
  p04 <- reactive(p_start(N4()))
  sim4 <- reactive({ input$rerun4; sim_wf(N4(), p04(), input$t4, 2000) })

  output$hist_plot <- renderPlot({
    last <- sim4()[input$t4 + 1, ]; N <- N4()
    par(mar = c(5, 5, 3, 2))
    bw <- max(1, round(2 * N / 40))
    breaks <- seq(-0.5, 2 * N + 0.5 + bw, by = bw) / (2 * N)
    hist(last, breaks = breaks, col = alpha(col4(), 0.5), border = "white",
         xlim = c(0, 1), las = 1, xlab = expression(p[t] ~ "in each den"), ylab = "Number of dens",
         main = sprintf("2,000 dens, N = %s, after %s generations", N, input$t4))
    abline(v = p04(), lty = 3, lwd = 2, col = col_ref)
    abline(v = input$obs_p, lwd = 3, col = col_mark)
    legend("topright", c("starting p0", "observed p"), col = c(col_ref, col_mark),
           lwd = c(2, 3), lty = c(3, 1), bty = "n")
  })

  output$var_plot <- renderPlot({
    N <- N4(); p0 <- p04(); tt <- 0:input$t4; m <- sim4()
    v_sim  <- apply(m, 1, var)
    pq_sim <- rowMeans(m * (1 - m))
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = range(tt), ylim = c(0, p0 * (1 - p0) * 1.05), las = 1,
         xlab = "Generation", ylab = "Variation", main = "Among dens vs within dens")
    abline(h = p0 * (1 - p0), lty = 3, col = col_ref)
    lines(tt, var_pt(p0, N, tt), col = col_mark, lwd = 3)
    lines(tt, p0 * (1 - p0) - var_pt(p0, N, tt), col = col4(), lwd = 3)
    points(tt, v_sim, pch = 16, col = alpha(col_mark, 0.6), cex = 0.8)
    points(tt, pq_sim, pch = 16, col = alpha(col4(), 0.6), cex = 0.8)
    legend("right", c(expression("among dens: Var(" * p[t] * ")"),
                      expression("within dens: average " * p[t] * q[t] == H[t] / 2),
                      expression(p[0] * q[0])),
           col = c(col_mark, col4(), col_ref), lwd = c(3, 3, 1), lty = c(1, 1, 3), bty = "n")
  })

  output$hist_text <- renderUI({
    last <- sim4()[input$t4 + 1, ]; p0 <- p04(); N <- N4()
    far <- mean(abs(last - p0) >= abs(input$obs_p - p0) - 1e-12)
    sdf <- sqrt(var_pt(p0, N, input$t4))
    HTML(sprintf(paste0(
      "Formula SD of p<sub>t</sub> = <b>%s</b> (simulated: %s). The observed p is %s SD from the start.<br>",
      "<b>%s%%</b> of the 2,000 neutral dens ended at least as far from p<sub>0</sub> as the observed value.<br>",
      "Right: lines are the formulas, dots are the simulated dens. The two curves always add up to p<sub>0</sub>q<sub>0</sub>."),
      fmt(sdf), fmt(sd(last)), fmt(abs(input$obs_p - p0) / sdf, 2), fmt(100 * far, 3)))
  })

  # ----- tab 5: mutation-drift balance -----
  N5 <- reactive(switch(input$pop5, A = NA_(), B = NB(), R = NR()))
  col5 <- reactive(switch(input$pop5, A = col_A, B = col_B, R = col_R))
  mu <- reactive(max(1e-12, input$mu))
  theta <- reactive(4 * N5() * mu())

  output$gainloss_plot <- renderPlot({
    N <- N5(); Hg <- seq(0, 1, length.out = 201)
    loss <- Hg / (2 * N); gain <- 2 * mu() * (1 - Hg); he <- H_eq(theta())
    par(mar = c(5, 6.5, 3, 2))
    plot(NA, xlim = c(0, 1), ylim = c(0, max(loss, gain)), las = 1, cex.axis = 0.85,
         xlab = "H", ylab = "",
         main = sprintf("Loss vs gain (N = %s, \u03bc = %s)", format(N, big.mark = ","), format(mu(), scientific = TRUE)))
    title(ylab = "Change in H per generation", line = 5)
    lines(Hg, loss, col = col5(), lwd = 3)
    lines(Hg, gain, col = col_gain, lwd = 3)
    abline(v = he, lty = 3, col = col_ref)
    points(he, he / (2 * N), pch = 19, cex = 1.5)
    legend("top", c("loss from drift: H/2N", "gain from mutation: 2\u03bc(1 \u2212 H)"),
           col = c(col5(), col_gain), lwd = 2.5, bty = "n")
  })

  output$heq_plot <- renderPlot({
    th <- 10^seq(-3, 3, length.out = 300)
    par(mar = c(5, 5, 3, 2))
    if (input$theta_log) {
      plot(th, H_eq(th), log = "x", type = "l", lwd = 3, col = "grey20", las = 1, ylim = c(0, 1), xaxt = "n",
           xlab = expression(4 * N * mu ~ "(log scale)"), ylab = expression(hat(H)),
           main = expression("Equilibrium heterozygosity " * hat(H) == 4 * N * mu / (1 + 4 * N * mu)))
      axis(1, at = 10^(-3:3), labels = c("0.001", "0.01", "0.1", "1", "10", "100", "1000"))
    } else {
      th <- seq(0, 20, length.out = 300)
      plot(th, H_eq(th), type = "l", lwd = 3, col = "grey20", las = 1, ylim = c(0, 1),
           xlab = expression(4 * N * mu), ylab = expression(hat(H)),
           main = expression("Equilibrium heterozygosity " * hat(H) == 4 * N * mu / (1 + 4 * N * mu)))
    }
    pts <- c(A = 4 * NA_() * mu(), B = 4 * NB() * mu(), R = 4 * NR() * mu())
    points(pts, H_eq(pts), pch = 21, bg = c(col_A, col_B, col_R), cex = 1.7)
    legend("topleft", c("Den A", "Den B", "Reference"), pt.bg = c(col_A, col_B, col_R),
           pch = 21, pt.cex = 1.5, bty = "n")
  })

  rec <- reactive({
    g <- max(10, round(input$gens5))
    list(g = g, both = H_mut_path(input$Hstart, N5(), mu(), g, TRUE),
         mut = H_mut_path(input$Hstart, N5(), mu(), g, FALSE))
  })

  output$recover_plot <- renderPlot({
    r <- rec(); tt <- 0:r$g
    par(mar = c(5, 5, 6, 2))
    plot(NA, xlim = range(tt), ylim = c(0, 1), las = 1, xlab = "Generation", ylab = "H")
    title("Starting from a depleted den", line = 4)
    add_year_axis(r$g)
    lines(tt, r$mut, col = col_gain, lwd = 3, lty = 2)
    lines(tt, r$both, col = col5(), lwd = 3)
    abline(h = input$Htarget, lty = 3, col = col_mark, lwd = 2)
    abline(h = H_eq(theta()), lty = 3, col = col_ref)
    legend("topleft", c("mutation and drift", "mutation only (no drift)", "target H", "\u0124 (equilibrium)"),
           col = c(col5(), col_gain, col_mark, col_ref), lwd = 2.5, lty = c(1, 2, 3, 3), bty = "n", cex = 0.9)
  })

  output$mut_text <- renderUI({
    r <- rec(); he <- H_eq(theta())
    hit <- function(H) {
      k <- which(H >= input$Htarget)[1]
      if (input$Htarget <= input$Hstart) "already there"
      else if (is.na(k)) sprintf("not reached in %s generations", format(r$g, big.mark = ","))
      else sprintf("<b>%s</b> generations (%s years)", format(k - 1, big.mark = ","), fmt(yrs(k - 1)))
    }
    HTML(sprintf(paste0(
      "4N\u03bc = <b>%s</b>, so \u0124 = <b>%s</b>. ",
      "At H = %s, drift removes %s per generation and mutation adds %s.<br>",
      "Time from H = %s to the target %s: mutation and drift, %s; mutation alone, %s.<br>",
      "<i>Curves iterate the lecture's \u0394H = \u2212H/2N + 2\u03bc(1 \u2212 H), which assumes every mutation makes a new allele.</i>"),
      fmt(theta()), fmt(he), fmt(input$Hstart), fmt(input$Hstart / (2 * N5())),
      fmt(2 * mu() * (1 - input$Hstart)), fmt(input$Hstart), fmt(input$Htarget),
      hit(r$both), hit(r$mut)))
  })
}

shinyApp(ui, server)
