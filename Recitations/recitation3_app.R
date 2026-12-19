# =====================================================================
#  BIOL 4260 Population Genetics | Recitation 3 companion app
#  Valley enzyme deficiency (VED): mutation-selection balance and
#  using a linked marker as a stand-in for the disease allele
#
#  How to run (RStudio on UVM Open OnDemand, or your own computer):
#    1. install.packages("shiny")      # only the first time
#    2. Open this file and click "Run App", or in the console type:
#         shiny::runApp("recitation3_app.R")
#
#  Only needs the 'shiny' package. All plots use base R graphics.
#
#  PART A model (lectures 05, 06). Disease locus, alleles i (functional,
#  frequency p) and j (loss of function, frequency q = 1 - p).
#    w_ii = 1,  w_ij = 1 - h s_jj,  w_jj = 1 - s_jj
#    selection:  Delta_s q = -pq s_jj [ph + q(1 - h)] / wbar
#    mutation:   Delta_mu q = mu p - nu q     (i -> j at mu, j -> i at nu)
#    balance (h = 0):  s_jj q^2 ~ mu,  so  q_hat ~ sqrt(mu / s_jj)
#    balance (h > 0, not too small):  q_hat ~ mu / (h s_jj)
#    One generation = selection, then mutation (exact recursion).
#
#  PART B model (lectures 07, 08). Marker alleles B_i, B_j.
#    Haplotypes x1 = AiBi, x2 = AiBj, x3 = AjBi, x4 = AjBj
#    D = x1 x4 - x2 x3 = x4 - p_Aj p_Bj
#    D_max = min(p_Ai p_Bj, p_Aj p_Bi) if D > 0
#          = min(p_Ai p_Bi, p_Aj p_Bj) if D < 0
#    D' = D / D_max  (Lewontin),   r^2 = D^2 / (p_Ai p_Aj p_Bi p_Bj)
#    Sensitivity = P(Bj | Aj) = x4 / p_Aj;   PPV = P(Aj | Bj) = x4 / p_Bj
#    Decay by recombination:  D_t = D_0 (1 - rho)^t
# =====================================================================

library(shiny)

# ---------- Part A: model functions ----------------------------------
fitness <- function(s, h) c(ii = 1, ij = 1 - h * s, jj = 1 - s)

wbar_fun <- function(q, s, h) { p <- 1 - q; 1 - 2 * p * q * h * s - q^2 * s }

# change in q from selection alone (negative = removal)
dq_sel <- function(q, s, h) {
  p <- 1 - q
  -p * q * s * (p * h + q * (1 - h)) / wbar_fun(q, s, h)
}

# change in q from mutation alone
dq_mut <- function(q, mu, nu) mu * (1 - q) - nu * q

# one full generation: selection, then mutation
next_q <- function(q, s, h, mu, nu) {
  qs <- q + dq_sel(q, s, h)
  qs * (1 - nu) + (1 - qs) * mu
}

# exact balance point (the low-q root of the full recursion)
q_hat_exact <- function(s, h, mu, nu) {
  if (s <= 0) return(NA_real_)
  f <- function(q) next_q(q, s, h, mu, nu) - q
  hi <- 0.5
  if (f(1e-12) <= 0 || f(hi) >= 0) return(NA_real_)
  uniroot(f, c(1e-12, hi), tol = 1e-14)$root
}

q_hat_approx <- function(s, h, mu) {
  if (s <= 0) return(NA_real_)
  if (h == 0) sqrt(mu / s) else min(sqrt(mu / s), mu / (h * s))
}

q_traj <- function(q0, s, h, mu, nu, n_gen) {
  q <- numeric(n_gen + 1); q[1] <- q0
  for (t in seq_len(n_gen)) q[t + 1] <- next_q(q[t], s, h, mu, nu)
  q
}

# ---------- Part B: LD functions --------------------------------------
ld_stats <- function(x) {          # x = c(x1, x2, x3, x4) frequencies
  pAi <- x[1] + x[2]; pAj <- x[3] + x[4]
  pBi <- x[1] + x[3]; pBj <- x[2] + x[4]
  D  <- x[1] * x[4] - x[2] * x[3]
  Dmax <- if (D >= 0) min(pAi * pBj, pAj * pBi) else min(pAi * pBi, pAj * pBj)
  denom <- pAi * pAj * pBi * pBj
  list(pAi = pAi, pAj = pAj, pBi = pBi, pBj = pBj,
       D = D, D_alt = x[4] - pAj * pBj, Dmax = Dmax,
       Dprime = if (Dmax > 0) D / Dmax else NA,
       r2 = if (denom > 0) D^2 / denom else NA,
       x4_LE = pAj * pBj,
       sens = if (pAj > 0) x[4] / pAj else NA,
       ppv  = if (pBj > 0) x[4] / pBj else NA)
}

# haplotype frequencies inside one population in linkage equilibrium
le_haps <- function(pAj, pBj) c((1 - pAj) * (1 - pBj), (1 - pAj) * pBj, pAj * (1 - pBj), pAj * pBj)

# colour-blind-safe palette (Okabe-Ito)
col_main <- "#0072B2"; col_sel <- "#D55E00"; col_mut <- "#009E73"
col_alt <- "#CC79A7"; col_ref <- "grey55"; col_mark <- "#E69F00"
col_3 <- c("#0072B2", "#D55E00", "#009E73")

fmt <- function(x, d = 3) {
  if (is.na(x)) return("NA")
  if (abs(x) < 1e-3 && x != 0) return(formatC(signif(x, d), format = "e", digits = d - 1))
  format(signif(x, d), big.mark = ",", scientific = FALSE, trim = TRUE)
}

partA_tabs <- c("A1", "A2", "A3")

# ---------- user interface -------------------------------------------
ui <- fluidPage(
  titlePanel("Recitation 3: Why does VED persist, and can a marker stand in?"),
  sidebarLayout(
    sidebarPanel(width = 3,
      conditionalPanel(sprintf("['%s'].indexOf(input.tabs) >= 0", paste(partA_tabs, collapse = "','")),
        h4("Selection at VED1"),
        sliderInput("s", HTML("s<sub>jj</sub> (selection against affected jj)"),
                    min = 0, max = 1, value = 0.50, step = 0.01),
        sliderInput("h", "h (dominance; 0 = fully recessive disease)",
                    min = 0, max = 0.2, value = 0, step = 0.005),
        helpText(HTML("w<sub>ii</sub> = 1, w<sub>ij</sub> = 1 \u2212 h s<sub>jj</sub>,",
                      "w<sub>jj</sub> = 1 \u2212 s<sub>jj</sub>. Enter the values",
                      "you calculated in Question 1.")),
        hr(),
        h4("Mutation"),
        numericInput("mu", HTML("\u03bc (i \u2192 j, per generation)"), value = 5e-6,
                     min = 0, max = 1e-3, step = 1e-6),
        numericInput("nu", HTML("\u03bd (j \u2192 i, per generation)"), value = 5e-8,
                     min = 0, max = 1e-3, step = 1e-8),
        helpText("Type numbers like 2e-6 for 2 \u00d7 10\u207b\u2076."),
        hr(),
        numericInput("N", "Population size (people)", value = 1e6, min = 100, step = 1e5),
        numericInput("gt", "Generation time (years)", value = 20, min = 1, max = 50),
        helpText("Tip: write down your prediction BEFORE you change a value.")
      ),
      conditionalPanel(sprintf("['%s'].indexOf(input.tabs) < 0", paste(partA_tabs, collapse = "','")),
        h4("Part B: linked markers"),
        helpText("Each Part B tab has its own inputs. Enter the counts or frequencies",
                 "you are working with, after you have done the hand calculation."),
        numericInput("gtB", "Generation time (years)", value = 20, min = 1, max = 50),
        helpText("Tip: write down your prediction BEFORE you change a value.")
      )
    ),
    mainPanel(width = 9,
      tabsetPanel(id = "tabs",
        # ---------------- Part A ----------------
        tabPanel("A1. Balance point", value = "A1",
          helpText(HTML(paste0(
            "Key idea: at balance, the copies of j that selection removes each generation equal the copies ",
            "that mutation adds. For a recessive lethal-like allele (h = 0) that is s<sub>jj</sub>q\u00b2 \u2248 \u03bc."))),
          plotOutput("bal_plot", height = "420px"),
          checkboxInput("h_ghosts", "Overlay h = 0, 0.01 and 0.05 (same s)", FALSE),
          htmlOutput("bal_text")),
        tabPanel("A2. Treatment improves", value = "A2",
          fluidRow(
            column(4, sliderInput("L_after", HTML("New survival of affected jj, \u2112<sub>jj</sub>"),
                                  min = 0, max = 1, value = 0.5, step = 0.05)),
            column(4, numericInput("n_gen", "Generations to simulate", value = 10000,
                                   min = 100, max = 200000, step = 1000)),
            column(4, checkboxInput("perfect", "Also show perfect therapy (s = 0)", TRUE))),
          helpText(HTML(paste0(
            "The population starts at the balance point for the sidebar s<sub>jj</sub>. Then therapy changes ",
            "survival, so the new s<sub>jj</sub> = 1 \u2212 \u2112<sub>jj</sub> (fecundity unchanged)."))),
          fluidRow(
            column(6, plotOutput("treat_q", height = "380px")),
            column(6, plotOutput("treat_inc", height = "380px"))),
          htmlOutput("treat_text")),
        tabPanel("A3. Where are the alleles?", value = "A3",
          fluidRow(
            column(6, plotOutput("hide_plot", height = "400px")),
            column(6, plotOutput("hide_bar", height = "400px"))),
          htmlOutput("hide_text")),
        # ---------------- Part B ----------------
        tabPanel("B1. LD calculator", value = "B1",
          h4("Phased haplotype counts"),
          fluidRow(
            column(3, numericInput("n1", HTML("A<sub>i</sub>B<sub>i</sub>"), 6000, min = 0)),
            column(3, numericInput("n2", HTML("A<sub>i</sub>B<sub>j</sub>"), 3920, min = 0)),
            column(3, numericInput("n3", HTML("A<sub>j</sub>B<sub>i</sub>"), 10, min = 0)),
            column(3, numericInput("n4", HTML("A<sub>j</sub>B<sub>j</sub>"), 70, min = 0))),
          fluidRow(
            column(5, tableOutput("ld_table")),
            column(7, plotOutput("ld_obs_exp", height = "330px"))),
          htmlOutput("ld_text")),
        tabPanel("B2. Why is r\u00b2 so small?", value = "B2",
          helpText(HTML(paste0(
            "Hold the disease-allele frequency and D\u2032 fixed and ask: how good could ANY marker be? ",
            "These curves assume D &gt; 0 (B<sub>j</sub> travels with A<sub>j</sub>)."))),
          fluidRow(
            column(4, numericInput("c_pAj", HTML("p<sub>Aj</sub> (disease allele)"), 0.005, min = 1e-5, max = 0.5, step = 0.001)),
            column(4, sliderInput("c_Dp", "D\u2032", min = 0, max = 1, value = 1, step = 0.01)),
            column(4, sliderInput("c_pBj", HTML("p<sub>Bj</sub> (your marker)"), min = 0.01, max = 0.99, value = 0.5, step = 0.01))),
          fluidRow(
            column(6, plotOutput("ceil_r2", height = "360px")),
            column(6, plotOutput("ceil_ppv", height = "360px"))),
          htmlOutput("ceil_text")),
        tabPanel("B3. Recombination clock", value = "B3",
          fluidRow(
            column(3, numericInput("rho1", HTML("\u03c1 marker 1"), 0.0005, min = 0, max = 0.5, step = 0.0001)),
            column(3, numericInput("rho2", HTML("\u03c1 marker 2"), 0.005, min = 0, max = 0.5, step = 0.001)),
            column(3, numericInput("rho3", HTML("\u03c1 marker 3"), 0.05, min = 0, max = 0.5, step = 0.01)),
            column(3, numericInput("tmax", "Generations to show", 300, min = 10, max = 1e5))),
          fluidRow(
            column(4, sliderInput("age", "Age of the disease allele (generations)", min = 0, max = 500, value = 100, step = 5)),
            column(4, numericInput("Dobs", "Observed D\u2032 (marker 1)", 0.95, min = 0, max = 1, step = 0.01)),
            column(4, checkboxInput("recur", "Add recurrent mutation (new j copies arise on random backgrounds)", FALSE),
                      conditionalPanel("input.recur",
                        numericInput("turn", HTML("Turnover \u03bc/q (fraction of j copies that are new each generation)"),
                                     0.002, min = 0, max = 0.5, step = 0.0005)))),
          plotOutput("decay_plot", height = "380px"),
          tableOutput("decay_table"),
          htmlOutput("decay_text")),
        tabPanel("B4. Mixed ancestry", value = "B4",
          fluidRow(
            column(3, h5("Community F"),
                   numericInput("F_pAj", HTML("p<sub>Aj</sub>"), 0.03, min = 0, max = 1, step = 0.001),
                   numericInput("F_pBj", HTML("p<sub>Bj</sub>"), 0.70, min = 0, max = 1, step = 0.01)),
            column(3, h5("Community G"),
                   numericInput("G_pAj", HTML("p<sub>Aj</sub>"), 0.002, min = 0, max = 1, step = 0.001),
                   numericInput("G_pBj", HTML("p<sub>Bj</sub>"), 0.20, min = 0, max = 1, step = 0.01)),
            column(3, sliderInput("mixF", "Fraction of the sample from F", min = 0, max = 1, value = 0.4, step = 0.05)),
            column(3, numericInput("rho_mix", HTML("\u03c1 for the decay plot"), 0.005, min = 0, max = 0.5, step = 0.001))),
          fluidRow(
            column(4, tableOutput("mix_table")),
            column(4, plotOutput("mix_ppv", height = "340px")),
            column(4, plotOutput("mix_decay", height = "340px"))),
          htmlOutput("mix_text"))
      )
    )
  )
)

# ---------- server ----------------------------------------------------
server <- function(input, output, session) {

  # safe numeric readers (empty boxes become sensible values)
  num <- function(x, default) if (is.null(x) || is.na(x)) default else x
  mu <- reactive(max(0, num(input$mu, 0)))
  nu <- reactive(max(0, num(input$nu, 0)))
  Npop <- reactive(max(1, num(input$N, 1e6)))
  gt <- reactive(max(1, num(input$gt, 20)))
  gtB <- reactive(max(1, num(input$gtB, 20)))

  qhat <- reactive(q_hat_exact(input$s, input$h, mu(), nu()))

  # ================= A1: balance point =================
  qgrid <- 10^seq(-6, log10(0.5), length.out = 600)

  output$bal_plot <- renderPlot({
    s <- input$s; h <- input$h
    rem <- -dq_sel(qgrid, s, h); add <- dq_mut(qgrid, mu(), nu())
    curves <- c(rem[rem > 0], add[add > 0])
    if (input$h_ghosts && s > 0) curves <- c(curves, -dq_sel(qgrid, s, 0.05))
    ylim <- if (length(curves)) range(curves) * c(0.5, 2) else c(1e-12, 1)
    ylim[1] <- max(ylim[1], 1e-14)
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = range(qgrid), ylim = ylim, log = "xy", las = 1, xaxt = "n", yaxt = "n",
         xlab = "q (frequency of disease allele j, log scale)",
         ylab = "Change in q per generation (log scale)",
         main = "Copies removed by selection vs copies added by mutation")
    xt <- 10^(-6:0); axis(1, at = xt, labels = formatC(xt, format = "g"))
    yt <- 10^(floor(log10(ylim[1])):ceiling(log10(ylim[2])))
    axis(2, at = yt, labels = formatC(yt, format = "g"), las = 1, cex.axis = 0.8)
    if (input$h_ghosts && s > 0) {
      for (k in 1:3) {
        hh <- c(0, 0.01, 0.05)[k]
        lines(qgrid, -dq_sel(qgrid, s, hh), col = c(col_sel, col_alt, col_mark)[k], lwd = 2, lty = 2)
      }
    }
    if (s > 0) lines(qgrid, rem, col = col_sel, lwd = 3)
    lines(qgrid, add, col = col_mut, lwd = 3)
    qh <- qhat()
    if (!is.na(qh)) {
      abline(v = qh, lty = 3, col = col_ref)
      points(qh, dq_mut(qh, mu(), nu()), pch = 19, cex = 1.6, col = col_main)
    }
    leg <- c(sprintf("selection removes  (s = %.2f, h = %.3f)", s, h), "mutation adds  (\u03bcp \u2212 \u03bdq)")
    lc <- c(col_sel, col_mut); lt <- c(1, 1)
    if (input$h_ghosts && s > 0) {
      leg <- c(leg, "h = 0", "h = 0.01", "h = 0.05"); lc <- c(lc, col_sel, col_alt, col_mark); lt <- c(lt, 2, 2, 2)
    }
    legend("bottomright", leg, col = lc, lwd = 2.5, lty = lt, bg = "white", cex = 0.9)
  })

  output$bal_text <- renderUI({
    s <- input$s; h <- input$h; qh <- qhat()
    if (s <= 0 || is.na(qh)) {
      return(HTML("With s<sub>jj</sub> = 0 nothing removes j, so there is no balance point: mutation slowly pushes q up toward \u03bc/(\u03bc + \u03bd)."))
    }
    p <- 1 - qh; qa <- q_hat_approx(s, h, mu())
    HTML(sprintf(paste0(
      "Balance point (blue dot): q\u0302 = <b>%s</b> (exact). Approximation %s = %s.<br>",
      "Carrier frequency 2pq = <b>%s</b>; affected births q\u00b2 = <b>%s</b> (%s per million). ",
      "In %s people: about <b>%s</b> carriers and <b>%s</b> affected births per generation.<br>",
      "Check at q\u0302: \u0394<sub>s</sub>q = %s and \u0394<sub>\u03bc</sub>q = %s. They cancel.<br>",
      "<i>Why do the lines have different slopes? On a log-log plot a slope of 2 means \u221d q\u00b2 and a slope of 1 means \u221d q.</i>"),
      fmt(qh, 4), if (h == 0) "\u221a(\u03bc/s<sub>jj</sub>)" else "min[\u221a(\u03bc/s<sub>jj</sub>), \u03bc/(h s<sub>jj</sub>)]",
      fmt(qa, 4), fmt(2 * p * qh, 4), fmt(qh^2, 4), fmt(qh^2 * 1e6, 3),
      format(Npop(), big.mark = ",", scientific = FALSE),
      fmt(2 * p * qh * Npop(), 3), fmt(qh^2 * Npop(), 3),
      fmt(dq_sel(qh, s, h), 4), fmt(dq_mut(qh, mu(), nu()), 4)))
  })

  # ================= A2: treatment =================
  treat <- reactive({
    q0 <- qhat(); if (is.na(q0)) q0 <- 0.001
    n <- max(10, min(200000, round(num(input$n_gen, 10000))))
    s_new <- 1 - input$L_after
    list(q0 = q0, s_new = s_new, n = n,
         q = q_traj(q0, s_new, input$h, mu(), nu(), n),
         q_perf = if (input$perfect) q_traj(q0, 0, input$h, mu(), nu(), n) else NULL,
         q_new_hat = q_hat_exact(s_new, input$h, mu(), nu()))
  })

  add_year_axis <- function(n) {
    yrs <- pretty(c(0, n * gt()))
    axis(3, at = yrs / gt(), labels = format(yrs, big.mark = ",", scientific = FALSE), col.axis = "grey40", cex.axis = 0.8)
    mtext("Years", side = 3, line = 2, col = "grey40")
  }

  output$treat_q <- renderPlot({
    tr <- treat(); g <- 0:tr$n
    ys <- c(tr$q, tr$q_perf, tr$q_new_hat)
    par(mar = c(5, 6, 5, 2))
    plot(g, tr$q, type = "n", ylim = c(0, max(ys, na.rm = TRUE) * 1.1), las = 1,
         xlab = "Generations after therapy starts", ylab = "")
    mtext("q (disease allele)", side = 2, line = 4.5)
    title("Disease-allele frequency", line = 3.5)
    add_year_axis(tr$n)
    abline(h = tr$q0, lty = 3, col = col_ref)
    if (!is.na(tr$q_new_hat)) abline(h = tr$q_new_hat, lty = 2, col = col_main)
    if (!is.null(tr$q_perf)) lines(g, tr$q_perf, col = col_sel, lwd = 2.5)
    lines(g, tr$q, col = col_main, lwd = 3)
    legend("bottomright", c(sprintf("new s = %.2f", tr$s_new), if (!is.null(tr$q_perf)) "perfect therapy, s = 0",
                            "old balance", if (!is.na(tr$q_new_hat)) "new balance"),
           col = c(col_main, if (!is.null(tr$q_perf)) col_sel, col_ref, if (!is.na(tr$q_new_hat)) col_main),
           lty = c(1, if (!is.null(tr$q_perf)) 1, 3, if (!is.na(tr$q_new_hat)) 2), lwd = 2.5, bty = "n")
  })

  output$treat_inc <- renderPlot({
    tr <- treat(); g <- 0:tr$n
    inc <- tr$q^2 * 1e6; car <- 2 * tr$q * (1 - tr$q) * 1000
    par(mar = c(5, 5, 5, 5))
    plot(g, inc, type = "l", lwd = 3, col = col_main, las = 1, ylim = c(0, max(inc) * 1.1),
         xlab = "Generations after therapy starts", ylab = "Affected births per million")
    title("Birth incidence (blue) and carriers (green)", line = 3.5)
    add_year_axis(tr$n)
    par(new = TRUE)
    plot(g, car, type = "l", lwd = 2.5, lty = 2, col = col_mut, axes = FALSE, xlab = "", ylab = "",
         ylim = c(0, max(car) * 1.1))
    axis(4, las = 1, col.axis = col_mut); mtext("Carriers per thousand", side = 4, line = 3.5, col = col_mut)
  })

  output$treat_text <- renderUI({
    tr <- treat()
    dbl <- which(tr$q >= 2 * tr$q0)[1] - 1
    dbl_p <- if (!is.null(tr$q_perf)) which(tr$q_perf >= 2 * tr$q0)[1] - 1 else NA
    half <- NA
    if (!is.na(tr$q_new_hat) && tr$q_new_hat > tr$q0)
      half <- which(tr$q >= (tr$q0 + tr$q_new_hat) / 2)[1] - 1
    yr <- function(g) if (is.na(g)) sprintf("not within %s generations", format(tr$n, big.mark = ",")) else
      sprintf("<b>%s</b> generations (%s years)", format(g, big.mark = ","), format(g * gt(), big.mark = ","))
    HTML(paste0(
      sprintf("Start q = %s. New balance q\u0302 = <b>%s</b>%s.<br>",
              fmt(tr$q0, 4), fmt(tr$q_new_hat, 4),
              if (!is.na(tr$q_new_hat)) sprintf("; incidence there is %s times the old value", fmt((tr$q_new_hat / tr$q0)^2, 3)) else " (no balance when s = 0)"),
      sprintf("Halfway to the new balance: %s.<br>", yr(half)),
      sprintf("q doubles (new s): %s.", yr(dbl)),
      if (!is.null(tr$q_perf)) sprintf("<br>q doubles (perfect therapy): %s. Shortcut: %s / \u03bc = %s generations.",
                                      yr(dbl_p), fmt(tr$q0, 3), fmt(tr$q0 / max(mu(), 1e-300), 4)) else ""))
  })

  # ================= A3: hidden alleles =================
  output$hide_plot <- renderPlot({
    qs <- 10^seq(-5, log10(0.5), length.out = 400)
    par(mar = c(5, 5, 3, 2))
    plot(qs, qs, log = "xy", type = "l", lwd = 3, col = col_sel, las = 1, xaxt = "n", yaxt = "n",
         xlab = "q (log scale)", ylab = "Fraction of j copies (log scale)",
         ylim = c(1e-5, 1), main = "Where do the j copies sit?")
    lines(qs, 1 - qs, lwd = 3, col = col_mut)
    t5 <- 10^(-5:0)
    axis(1, at = t5, labels = formatC(t5, format = "g")); axis(2, at = t5, labels = formatC(t5, format = "g"), las = 1)
    qh <- qhat()
    if (!is.na(qh)) { abline(v = qh, lty = 3, col = col_ref); points(qh, qh, pch = 19, cex = 1.5, col = col_main) }
    legend("bottomright", c("in affected jj (= q)", "in healthy carriers ij (= p)"),
           col = c(col_sel, col_mut), lwd = 3, bty = "n")
  })

  output$hide_bar <- renderPlot({
    qh <- qhat(); if (is.na(qh)) qh <- 0.001
    N <- Npop(); p <- 1 - qh
    counts <- c(Carriers = 2 * p * qh * N, Affected = 2 * qh^2 * N)
    par(mar = c(5, 6, 3, 2))
    b <- barplot(counts, col = c(col_mut, col_sel), las = 1, log = "y", ylim = c(0.5, max(counts) * 5),
                 ylab = "", main = sprintf("j copies in %s people at q = %s", format(N, big.mark = ",", scientific = FALSE), fmt(qh, 3)))
    mtext("Number of j copies (log scale)", side = 2, line = 4.5)
    text(b, counts * 1.8, labels = format(round(counts), big.mark = ","), font = 2)
  })

  output$hide_text <- renderUI({
    qh <- qhat(); if (is.na(qh)) qh <- 0.001
    N <- Npop()
    HTML(sprintf(paste0(
      "Pick one j copy at random. Its partner copy is j with probability q (random mating), so a fraction q = %s ",
      "of all j copies sit in affected people. Total j copies: 2Nq = <b>%s</b>; in affected people: 2Nq\u00b2 = <b>%s</b>.<br>",
      "<i>Argue:</i> selection can only \u2018see\u2019 the red bar when h = 0. What happens to this picture if h is a little above 0?"),
      fmt(qh, 3), fmt(2 * N * qh, 4), fmt(2 * N * qh^2, 3)))
  })

  # ================= B1: LD calculator =================
  haps <- reactive({
    n <- c(num(input$n1, 0), num(input$n2, 0), num(input$n3, 0), num(input$n4, 0))
    n <- pmax(n, 0)
    validate(need(sum(n) > 0, "Enter at least one haplotype count."))
    list(n = n, x = n / sum(n))
  })
  ld <- reactive(ld_stats(haps()$x))

  output$ld_table <- renderTable({
    L <- ld()
    data.frame(Quantity = c("p_Ai", "p_Aj", "p_Bi", "p_Bj", "D = x1x4 - x2x3", "D = x4 - p_Aj p_Bj",
                            "D_max", "D' = D / D_max", "r^2", "Sensitivity P(Bj | Aj)",
                            "Fraction of chromosomes with Bj", "PPV P(Aj | Bj)", "Baseline p_Aj"),
               Value = sapply(c(L$pAi, L$pAj, L$pBi, L$pBj, L$D, L$D_alt, L$Dmax, L$Dprime, L$r2,
                                L$sens, L$pBj, L$ppv, L$pAj), fmt, d = 4))
  })

  output$ld_obs_exp <- renderPlot({
    x <- haps()$x; L <- ld()
    ex <- c(L$pAi * L$pBi, L$pAi * L$pBj, L$pAj * L$pBi, L$pAj * L$pBj)
    m <- rbind(Observed = x, `Expected (LE)` = ex)
    colnames(m) <- c("AiBi", "AiBj", "AjBi", "AjBj")
    m[m <= 0] <- NA
    par(mar = c(5, 6, 3, 2))
    barplot(m, beside = TRUE, log = "y", col = c(col_main, "grey75"), las = 1,
            ylim = c(min(m, na.rm = TRUE) / 3, 1.5), main = "Observed vs expected under linkage equilibrium")
    mtext("Haplotype frequency (log scale)", side = 2, line = 4.5)
    legend("topright", c("observed", "expected if p_A p_B"), fill = c(col_main, "grey75"), bty = "n")
  })

  output$ld_text <- renderUI({
    L <- ld(); n <- haps()$n
    HTML(sprintf(paste0(
      "Total chromosomes: %s, of which <b>%s</b> carry A<sub>j</sub>. ",
      "The PPV is <b>%s times</b> the baseline p<sub>Aj</sub>.<br>",
      "<i>How sure are we?</i> D\u2032 here rests on only %s disease chromosomes. Change the A<sub>j</sub>B<sub>i</sub> count by 1 ",
      "and watch how far D\u2032 moves."),
      format(sum(n), big.mark = ","), format(n[3] + n[4], big.mark = ","),
      fmt(L$ppv / L$pAj, 3), format(n[3] + n[4], big.mark = ",")))
  })

  # ================= B2: ceiling on r^2 and PPV =================
  ceil <- reactive({
    pAj <- min(max(num(input$c_pAj, 0.005), 1e-6), 0.5); pAi <- 1 - pAj
    Dp <- input$c_Dp
    pBj <- seq(0.005, 0.995, length.out = 400); pBi <- 1 - pBj
    Dmax <- pmin(pAi * pBj, pAj * pBi)
    D <- Dp * Dmax
    list(pAj = pAj, Dp = Dp, pBj = pBj,
         r2 = D^2 / (pAi * pAj * pBi * pBj), ppv = (pAj * pBj + D) / pBj)
  })
  point_ceil <- function(pAj, Dp, pBj) {
    pAi <- 1 - pAj; pBi <- 1 - pBj; D <- Dp * min(pAi * pBj, pAj * pBi)
    c(r2 = D^2 / (pAi * pAj * pBi * pBj), ppv = (pAj * pBj + D) / pBj, sens = (pAj * pBj + D) / pAj)
  }

  output$ceil_r2 <- renderPlot({
    C <- ceil(); pt <- point_ceil(C$pAj, C$Dp, input$c_pBj)
    par(mar = c(5, 5, 3, 2))
    plot(C$pBj, C$r2, type = "l", lwd = 3, col = col_main, las = 1, log = "y",
         ylim = c(max(min(C$r2[C$r2 > 0]), 1e-6), 1),
         xlab = expression("Marker allele frequency " * p[Bj]), ylab = expression(r^2 * " (log scale)"),
         main = sprintf("r\u00b2 for p_Aj = %s, D\u2032 = %.2f", fmt(C$pAj), C$Dp))
    abline(v = C$pAj, lty = 3, col = col_ref)
    points(input$c_pBj, pt["r2"], pch = 21, bg = col_mark, cex = 1.7)
  })

  output$ceil_ppv <- renderPlot({
    C <- ceil(); pt <- point_ceil(C$pAj, C$Dp, input$c_pBj)
    par(mar = c(5, 5, 3, 2))
    plot(C$pBj, C$ppv, type = "l", lwd = 3, col = col_sel, las = 1, log = "y",
         ylim = c(C$pAj / 2, 1), xlab = expression("Marker allele frequency " * p[Bj]),
         ylab = "PPV  P(Aj | Bj)  (log scale)", main = "PPV vs marker frequency")
    abline(h = C$pAj, lty = 2, col = col_ref)
    text(0.75, C$pAj * 1.3, "baseline: guess with no marker", col = "grey40", cex = 0.9)
    points(input$c_pBj, pt["ppv"], pch = 21, bg = col_mark, cex = 1.7)
  })

  output$ceil_text <- renderUI({
    C <- ceil(); pt <- point_ceil(C$pAj, C$Dp, input$c_pBj)
    HTML(sprintf(paste0(
      "At p<sub>Bj</sub> = %.2f (orange dots): r\u00b2 = <b>%s</b>, PPV = <b>%s</b> (%s \u00d7 baseline), sensitivity = <b>%s</b>.<br>",
      "<i>Argue:</i> where along the x-axis does r\u00b2 peak, and why there? Can a common marker ever be a good stand-in ",
      "for a rare disease allele, even with D\u2032 = 1?"),
      input$c_pBj, fmt(pt["r2"], 3), fmt(pt["ppv"], 3), fmt(pt["ppv"] / C$pAj, 3), fmt(pt["sens"], 3)))
  })

  # ================= B3: recombination clock =================
  rhos <- reactive(pmin(pmax(c(num(input$rho1, 0), num(input$rho2, 0), num(input$rho3, 0)), 0), 0.5))
  turn <- reactive(if (isTRUE(input$recur)) min(max(num(input$turn, 0), 0), 0.5) else 0)

  output$decay_plot <- renderPlot({
    tm <- max(10, num(input$tmax, 300)); g <- seq(0, tm, length.out = 500)
    r <- rhos(); u <- turn()
    par(mar = c(5, 5, 5, 2))
    plot(NA, xlim = c(0, tm), ylim = c(0, 1), las = 1,
         xlab = "Generations since the disease allele arose", ylab = "D\u2032 remaining (starting at 1)")
    title("Decay of LD between VED1 and each marker", line = 3.5)
    yrs <- pretty(c(0, tm * gtB()))
    axis(3, at = yrs / gtB(), labels = format(yrs, big.mark = ",", scientific = FALSE), col.axis = "grey40", cex.axis = 0.8)
    mtext("Years", side = 3, line = 2, col = "grey40")
    abline(h = c(0.5, 0.1), lty = 3, col = col_ref)
    for (k in 1:3) {
      lines(g, (1 - r[k])^g, col = col_3[k], lwd = 3)
      if (u > 0) lines(g, ((1 - r[k]) * (1 - u))^g, col = col_3[k], lwd = 2, lty = 2)
    }
    abline(v = input$age, col = col_mark, lwd = 2)
    if (!is.na(input$Dobs)) points(input$age, input$Dobs, pch = 4, cex = 2, lwd = 3)
    legend("topright", c(sprintf("marker %d: \u03c1 = %s", 1:3, sapply(r, fmt)),
                         if (u > 0) "dashed: with recurrent mutation", "allele age", "observed D\u2032 (marker 1)"),
           col = c(col_3, if (u > 0) "black", col_mark, "black"),
           lty = c(1, 1, 1, if (u > 0) 2, 1, NA), pch = c(NA, NA, NA, if (u > 0) NA, NA, 4),
           lwd = 2.5, bg = "white", cex = 0.85)
  })

  output$decay_table <- renderTable({
    r <- rhos(); u <- turn(); a <- input$age
    tt <- function(f, k) { if (r[k] <= 0) return(Inf); log(f) / log(1 - r[k]) }
    data.frame(Marker = 1:3, rho = sapply(r, fmt, d = 3),
               `Half-life (gens)` = sapply(1:3, function(k) fmt(tt(0.5, k), 4)),
               `Half-life (years)` = sapply(1:3, function(k) fmt(tt(0.5, k) * gtB(), 4)),
               `90% decayed (gens)` = sapply(1:3, function(k) fmt(tt(0.1, k), 4)),
               `90% decayed (years)` = sapply(1:3, function(k) fmt(tt(0.1, k) * gtB(), 4)),
               `D' left at allele age` = sapply(1:3, function(k) fmt((1 - r[k])^a, 4)),
               `with recurrent mutation` = if (u > 0) sapply(1:3, function(k) fmt(((1 - r[k]) * (1 - u))^a, 4)) else "-",
               check.names = FALSE)
  })

  output$decay_text <- renderUI({
    r1 <- rhos()[1]; Dobs <- num(input$Dobs, NA)
    implied <- if (!is.na(Dobs) && Dobs > 0 && Dobs < 1 && r1 > 0) log(Dobs) / log(1 - r1) else NA
    HTML(paste0(
      sprintf("If recombination alone made the observed D\u2032 = %s at marker 1, the allele would be about <b>%s</b> generations (%s years) old.<br>",
              fmt(Dobs, 3), fmt(implied, 4), fmt(implied * gtB(), 4)),
      "Dashed lines (if ticked): each generation a fraction \u03bc/q of j copies are brand-new mutations on random marker backgrounds, ",
      "so D\u2032 shrinks by (1 \u2212 \u03c1)(1 \u2212 \u03bc/q). <i>Argue:</i> for the closest marker, which force erodes D\u2032 faster, recombination or recurrent mutation?"))
  })

  # ================= B4: mixed ancestry =================
  mix <- reactive({
    c1 <- min(max(num(input$F_pAj, 0), 0), 1); c2 <- min(max(num(input$F_pBj, 0), 0), 1)
    c3 <- min(max(num(input$G_pAj, 0), 0), 1); c4 <- min(max(num(input$G_pBj, 0), 0), 1)
    a <- input$mixF
    xF <- le_haps(c1, c2); xG <- le_haps(c3, c4)
    x <- a * xF + (1 - a) * xG
    list(x = x, L = ld_stats(x), LF = ld_stats(xF), LG = ld_stats(xG), a = a,
         shortcut = a * (1 - a) * (c1 - c3) * (c2 - c4))
  })

  output$mix_table <- renderTable({
    M <- mix(); L <- M$L
    data.frame(Quantity = c("p_Aj (mixed)", "p_Bj (mixed)", "x4 = AjBj", "D", "D_max", "D'", "r^2",
                            "PPV (mixed)", "PPV within F", "PPV within G"),
               Value = sapply(c(L$pAj, L$pBj, M$x[4], L$D, L$Dmax, L$Dprime, L$r2, L$ppv, M$LF$ppv, M$LG$ppv),
                              fmt, d = 4))
  })

  output$mix_ppv <- renderPlot({
    M <- mix()
    v <- rbind(PPV = c(M$LF$ppv, M$LG$ppv, M$L$ppv), Baseline = c(M$LF$pAj, M$LG$pAj, M$L$pAj))
    colnames(v) <- c("Within F", "Within G", "Mixed sample")
    par(mar = c(5, 5, 3, 1))
    barplot(v, beside = TRUE, col = c(col_sel, "grey75"), las = 1, ylim = c(0, max(v, na.rm = TRUE) * 1.25),
            ylab = "Probability", main = "Does B_j predict A_j?")
    legend("topright", c("PPV  P(Aj | Bj)", "baseline p_Aj"), fill = c(col_sel, "grey75"), bty = "n")
  })

  output$mix_decay <- renderPlot({
    M <- mix(); r <- min(max(num(input$rho_mix, 0.005), 0), 0.5); g <- 0:60
    par(mar = c(5, 5, 3, 1))
    plot(g, M$L$D * (1 - r)^g, type = "l", lwd = 3, col = col_main, las = 1,
         ylim = c(0, max(M$L$D, 1e-12) * 1.05), xlab = "Generations of random mating after mixing",
         ylab = "D", main = "If the communities interbreed")
    lines(g, M$L$D * 0.5^g, lwd = 3, col = col_sel, lty = 2)
    legend("topright", c(sprintf("linked, \u03c1 = %s", fmt(r)), "unlinked, \u03c1 = 0.5"),
           col = c(col_main, col_sel), lwd = 3, lty = c(1, 2), bty = "n")
  })

  output$mix_text <- renderUI({
    M <- mix()
    HTML(sprintf(paste0(
      "Within each community D = 0. In the mixed sample D = <b>%s</b>. Shortcut: D = a(1 \u2212 a)\u0394p<sub>A</sub>\u0394p<sub>B</sub> = %s, ",
      "where a is the fraction from F and \u0394p<sub>A</sub>, \u0394p<sub>B</sub> are the differences in allele frequency between communities.<br>",
      "<i>Argue:</i> the right-hand plot assumes the two communities merge and mate at random. What happens to the LD in the clinic's sample ",
      "if the communities stay separate?"),
      fmt(M$L$D, 4), fmt(M$shortcut, 4)))
  })
}

shinyApp(ui, server)
