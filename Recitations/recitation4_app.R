# =====================================================================
#  BIOL 4260 Population Genetics | Recitation 4 companion app
#  Hatchery trout in acid streams: gene flow, F_ST, migration-selection
#  balance, hitchhiking, and genomic islands (lectures 09, 10, 11)
#
#  How to run (RStudio on UVM Open OnDemand, or your own computer):
#    1. install.packages("shiny")      # only the first time
#    2. Open this file and click "Run App", or in the console type:
#         shiny::runApp("recitation4_app.R")
#
#  Only needs the 'shiny' package. All plots use base R graphics.
#
#  Models
#  Neutral locus N (island-continent, one-way gene flow from hatchery C):
#    p_{t+1} = (1 - m) p_t + m p_C        p_t = p_C + (p_0 - p_C)(1 - m)^t
#  F_ST = (H_T - H_S) / H_T,  H_S = mean of 2 p_k q_k,  H_T = 2 pbar qbar
#  Acid-tolerance locus alpha: allele i (tolerant, p), allele j (sensitive,
#  q = 1 - p). Hatchery fixed for j (q_C = 1).
#    w_ii = 1,  w_ij = 1 - h s,  w_jj = 1 - s
#  Each generation: hatchery adults join the breeders (fraction m), then
#  random mating, then selection on egg-to-age-1 survival.
#  Weak-selection balance (lecture 11):  m (1 - q) = s p q [h + (1 - 2h) q]
#    h = 0:  q* = sqrt(m / s),   h = 1/2:  q* = 2m / s
#  The app also iterates the exact recursion, so you can compare.
#  Two loci alpha and beta (neutral), recombination fraction rho.
#  Haplotypes y1 = alpha_i beta_i, y2 = alpha_i beta_j,
#             y3 = alpha_j beta_i, y4 = alpha_j beta_j.
#  Every hatchery chromosome is alpha_j beta_j.
#    D = y1 y4 - y2 y3
#    Delta p_beta (hitchhiking) = D s [p h + q (1 - h)] / wbar
# =====================================================================

library(shiny)

# ---------- model functions ------------------------------------------
fitness <- function(s, h) c(ii = 1, ij = 1 - h * s, jj = 1 - s)

wbar_q <- function(q, s, h) { p <- 1 - q; 1 - 2 * p * q * h * s - q^2 * s }

# neutral locus: closed form
p_neutral <- function(t, p0, pC, m) pC + (p0 - pC) * (1 - m)^t

# F_ST among any number of populations (equal weights)
fst_fun <- function(ps) {
  pbar <- mean(ps); HS <- mean(2 * ps * (1 - ps)); HT <- 2 * pbar * (1 - pbar)
  list(HS = HS, HT = HT, FST = if (HT > 0) (HT - HS) / HT else 0)
}
fst_pair <- function(a, b) {               # vectorised over a and b
  pbar <- (a + b) / 2; HS <- a * (1 - a) + b * (1 - b); HT <- 2 * pbar * (1 - pbar)
  ifelse(HT > 0, (HT - HS) / HT, 0)
}
wright_label <- function(f) {
  if (f < 0.05) "little differentiation" else if (f < 0.15) "moderate" else
    if (f < 0.25) "great" else "very great"
}

# one generation at alpha: migration (q_C = 1), then selection. Vectorised.
step_q <- function(q, m, s, h) {
  q <- (1 - m) * q + m
  p <- 1 - q
  (p * q * (1 - h * s) + q^2 * (1 - s)) / wbar_q(q, s, h)
}
traj_q <- function(q0, m, s, h, gens) {
  q <- numeric(gens + 1); q[1] <- q0
  for (t in 1:gens) q[t + 1] <- step_q(q[t], m, s, h)
  q
}
# exact equilibrium reached from q0 (vectorised over m)
q_eq_exact <- function(m, s, h, q0 = 0, gens = 3000) {
  q <- rep(q0, length(m))
  for (t in 1:gens) q <- step_q(q, m, s, h)
  q
}
# weak-selection equilibria: roots of s(1-2h) q^2 + s h q - m = 0 in (0, 1]
q_eq_approx <- function(m, s, h) {
  a <- s * (1 - 2 * h); b <- s * h; c0 <- -m
  if (m <= 0) return(0)
  r <- if (abs(a) < 1e-12) -c0 / b else {
    disc <- b^2 - 4 * a * c0
    if (disc < 0) numeric(0) else c((-b + sqrt(disc)) / (2 * a), (-b - sqrt(disc)) / (2 * a))
  }
  r <- sort(unique(round(r[r > 0 & r <= 1], 6)))
  if (length(r) == 0) 1 else r
}
# selection term and migration term in the weak-selection Delta q
dq_in  <- function(q, m) m * (1 - q)
dq_out <- function(q, s, h) s * (1 - q) * q * (h + (1 - 2 * h) * q)

# two-locus model: migration of alpha_j beta_j, random union, selection on
# alpha, recombination at rate rho in double heterozygotes.
two_locus_step <- function(y, m, s, h, rho) {
  y <- (1 - m) * y + m * c(0, 0, 0, 1)
  w <- fitness(s, h)
  wa <- unname(w)                                    # by count of alpha_j: 0, 1, 2
  carries_j <- c(0, 0, 1, 1)
  W <- outer(carries_j, carries_j, function(a, b) wa[a + b + 1])
  wb <- sum(outer(y, y) * W)
  ys <- y * as.vector(W %*% y) / wb
  Dterm <- rho * w[["ij"]] * (y[1] * y[4] - y[2] * y[3]) / wb
  ys + c(-1, 1, 1, -1) * Dterm
}
two_locus_traj <- function(y0, m, s, h, rho, gens) {
  out <- matrix(NA, gens + 1, 4); out[1, ] <- y0
  for (t in 1:gens) out[t + 1, ] <- two_locus_step(out[t, ], m, s, h, rho)
  data.frame(gen = 0:gens, pa = out[, 1] + out[, 2], pb = out[, 1] + out[, 3],
             D = out[, 1] * out[, 4] - out[, 2] * out[, 3])
}
ld_stats <- function(y) {
  pa <- y[1] + y[2]; pb <- y[1] + y[3]; qa <- 1 - pa; qb <- 1 - pb
  D <- y[1] * y[4] - y[2] * y[3]
  Dmax <- if (D >= 0) min(pa * qb, qa * pb) else min(pa * pb, qa * qb)
  list(pa = pa, qa = qa, pb = pb, qb = qb, D = D, D_alt = y[1] - pa * pb,
       r2 = if (pa * qa * pb * qb > 0) D^2 / (pa * qa * pb * qb) else NA,
       Dprime = if (Dmax > 0) D / Dmax else NA)
}

# colour-blind-safe palette (Okabe-Ito)
col_main <- "#0072B2"; col_h0 <- "#D55E00"; col_h5 <- "#009E73"
col_h1 <- "#CC79A7"; col_ref <- "grey55"; col_mark <- "#E69F00"

fmt <- function(x, d = 3) format(signif(x, d), big.mark = ",", scientific = FALSE, trim = TRUE)

# ---------- user interface -------------------------------------------
ui <- fluidPage(
  titlePanel("Recitation 4: Can wild brook trout absorb hatchery stocking?"),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Gene flow"),
      sliderInput("m", "m (fraction of breeders that are hatchery-origin, per generation)",
                  min = 0, max = 0.40, value = 0.03, step = 0.005),
      sliderInput("t", "t (generations of stocking)", min = 1, max = 100, value = 15, step = 1),
      numericInput("gpy", "Years per generation", value = 3, min = 0.5, max = 20),
      hr(),
      h4(HTML("Selection at locus \u03b1 (acidic brook)")),
      sliderInput("s", "s (cost to jj, acid-sensitive homozygote)",
                  min = 0.01, max = 0.90, value = 0.20, step = 0.01),
      sliderInput("h", "h (dominance of j; 0 = j recessive, 1 = j dominant)",
                  min = 0, max = 1, value = 0.25, step = 0.01),
      helpText(HTML("w<sub>ii</sub> = 1, w<sub>ij</sub> = 1 \u2212 hs, w<sub>jj</sub> = 1 \u2212 s.",
                    "Enter the values you calculated in Question 4.")),
      hr(),
      helpText("Tip: write down your prediction BEFORE you move a slider.")
    ),
    mainPanel(width = 9,
      tabsetPanel(id = "tabs",
        # ---------------------------------------------------------- 1
        tabPanel("1. Neutral gene flow",
          fluidRow(
            column(4, sliderInput("p0", HTML("p<sub>0</sub>: brook frequency before stocking"),
                                  min = 0, max = 1, value = 0.80, step = 0.01)),
            column(4, sliderInput("pC", HTML("p<sub>C</sub>: hatchery frequency"),
                                  min = 0, max = 1, value = 0.20, step = 0.01)),
            column(4, checkboxInput("m_overlay", "Overlay m = 0.01, 0.05, 0.10", FALSE))),
          plotOutput("nf_plot", height = "420px"),
          fluidRow(
            column(4, numericInput("obs1", "Observed brook 1 (at t)", value = NA, min = 0, max = 1, step = 0.01)),
            column(4, numericInput("obs2", "Observed brook 2 (at t)", value = NA, min = 0, max = 1, step = 0.01)),
            column(4, numericInput("obs3", "Observed brook 3 (at t)", value = NA, min = 0, max = 1, step = 0.01))),
          htmlOutput("nf_text")),
        # ---------------------------------------------------------- 2
        tabPanel(HTML("2. F<sub>ST</sub>"),
          h4("Calculator"),
          fluidRow(
            column(3, sliderInput("f1", "Population 1: p", 0, 1, 0.75, 0.01)),
            column(3, sliderInput("f2", "Population 2: p", 0, 1, 0.55, 0.01)),
            column(3, sliderInput("f3", "Population 3: p", 0, 1, 0.40, 0.01)),
            column(3, checkboxInput("use3", "Include population 3", TRUE))),
          fluidRow(
            column(6, plotOutput("fst_bar", height = "330px")),
            column(6, htmlOutput("fst_text"))),
          hr(),
          h4("Two stocked brooks over time (same start, same hatchery)"),
          fluidRow(
            column(6, sliderInput("mA", HTML("m for brook A"), 0, 0.3, 0.02, 0.005)),
            column(6, sliderInput("mB", HTML("m for brook B"), 0, 0.3, 0.08, 0.005))),
          plotOutput("fst_time", height = "380px"),
          htmlOutput("fst_time_text")),
        # ---------------------------------------------------------- 3
        tabPanel("3. Migration-selection balance",
          fluidRow(
            column(4, sliderInput("q0", HTML("q<sub>0</sub>: frequency of j before stocking"),
                                  0, 1, 0, 0.01)),
            column(4, numericInput("qobs", "Observed q at generation t (optional)", value = NA,
                                   min = 0, max = 1, step = 0.01)),
            column(4, checkboxInput("neutral_q", "Overlay a neutral allele (s = 0)", TRUE))),
          fluidRow(
            column(6, plotOutput("dq_plot", height = "400px")),
            column(6, plotOutput("q_traj", height = "400px"))),
          htmlOutput("msb_text")),
        # ---------------------------------------------------------- 4
        tabPanel("4. Swamping and dominance",
          fluidRow(
            column(6, plotOutput("swamp_plot", height = "420px")),
            column(6, plotOutput("load_plot", height = "420px"))),
          checkboxInput("show_approx", "Show weak-selection formula (dashed)", TRUE),
          htmlOutput("swamp_text")),
        # ---------------------------------------------------------- 5
        tabPanel("5. LD and hitchhiking",
          h4("Haplotype counts in the stocked brook"),
          fluidRow(
            column(3, numericInput("n1", HTML("\u03b1<sub>i</sub>\u03b2<sub>i</sub>"), 450, min = 0)),
            column(3, numericInput("n2", HTML("\u03b1<sub>i</sub>\u03b2<sub>j</sub>"), 90, min = 0)),
            column(3, numericInput("n3", HTML("\u03b1<sub>j</sub>\u03b2<sub>i</sub>"), 70, min = 0)),
            column(3, numericInput("n4", HTML("\u03b1<sub>j</sub>\u03b2<sub>j</sub>"), 390, min = 0))),
          fluidRow(
            column(5, tableOutput("ld_table")),
            column(7, htmlOutput("hh_text"))),
          hr(),
          fluidRow(
            column(4, sliderInput("rho", "\u03c1 (recombination fraction, \u03b1 to \u03b2)",
                                  0, 0.5, 0.03, 0.005)),
            column(4, checkboxInput("stop_stock", "Stop stocking (m = 0 from now on)", FALSE)),
            column(4, checkboxInput("stop_sel", "Turn off selection (s = 0)", FALSE))),
          fluidRow(
            column(6, plotOutput("hh_pb", height = "380px")),
            column(6, plotOutput("hh_D", height = "380px"))),
          htmlOutput("hh_traj_text")),
        # ---------------------------------------------------------- 6
        tabPanel("6. Genomic island",
          fluidRow(
            column(4, sliderInput("pb0", HTML("Neutral markers: frequency of allele i before stocking (all markers)"),
                                  0.05, 1, 0.80, 0.01)),
            column(4, sliderInput("qa0", HTML("q<sub>0</sub> at \u03b1 before stocking"), 0, 0.5, 0, 0.01)),
            column(4, helpText(HTML("Hatchery: fixed for j at every locus. Unstocked brook: stays at",
                                    "its starting frequencies. Stocked brook: receives m from the",
                                    "hatchery each generation and selection acts at \u03b1.")))),
          fluidRow(
            column(6, plotOutput("isl_gap", height = "400px")),
            column(6, plotOutput("isl_fst", height = "400px"))),
          htmlOutput("isl_text"))
      )
    )
  )
)

# ---------- server ----------------------------------------------------
server <- function(input, output, session) {

  gens_plot <- reactive(max(30, input$t))

  # ----- tab 1: neutral gene flow -----
  output$nf_plot <- renderPlot({
    tt <- 0:gens_plot(); p0 <- input$p0; pC <- input$pC
    par(mar = c(5, 5, 6, 2))
    plot(NA, xlim = c(0, max(tt)), ylim = c(0, 1), las = 1, xlab = "Generations of stocking, t",
         ylab = "Frequency of neutral allele, p")
    title("Neutral locus under one-way gene flow", line = 4)
    yrs <- pretty(c(0, max(tt) * input$gpy))
    axis(3, at = yrs / input$gpy, labels = yrs, col.axis = "grey40")
    mtext("Years", side = 3, line = 2, col = "grey40")
    abline(h = c(p0, pC), lty = 2, col = col_ref)
    text(max(tt), p0, expression(p[0]), pos = 3, col = col_ref)
    text(max(tt), pC, expression(p[C]), pos = 3, col = col_ref)
    leg <- sprintf("current m = %.3f", input$m); lc <- col_main; lt <- 1
    if (input$m_overlay) {
      ms <- c(0.01, 0.05, 0.10); cs <- c(col_h0, col_h5, col_h1)
      for (k in 1:3) lines(tt, p_neutral(tt, p0, pC, ms[k]), col = cs[k], lwd = 2, lty = 2)
      leg <- c(leg, paste("m =", ms)); lc <- c(lc, cs); lt <- c(lt, 2, 2, 2)
    }
    lines(tt, p_neutral(tt, p0, pC, input$m), col = col_main, lwd = 3)
    th <- log(0.5) / log(1 - input$m)
    if (is.finite(th) && th <= max(tt))
      points(th, (p0 + pC) / 2, pch = 19, col = col_main, cex = 1.3)
    abline(v = input$t, lty = 3, col = col_mark)
    obs <- c(input$obs1, input$obs2, input$obs3)
    if (any(!is.na(obs))) {
      points(rep(input$t, sum(!is.na(obs))), obs[!is.na(obs)], pch = 21, bg = col_mark, cex = 1.8)
      leg <- c(leg, "observed (at t)"); lc <- c(lc, col_mark); lt <- c(lt, NA)
    }
    legend("topright", legend = leg, col = lc, lwd = 2.5, lty = lt, bty = "n",
           pch = c(rep(NA, length(leg) - any(!is.na(obs))), if (any(!is.na(obs))) 21),
           pt.bg = col_mark)
  })

  output$nf_text <- renderUI({
    m <- input$m; th <- log(0.5) / log(1 - m)
    pt <- p_neutral(input$t, input$p0, input$pC, m)
    gap <- 1 - (1 - m)^input$t
    HTML(sprintf(paste0(
      "After t = %d generations (%s years): p<sub>t</sub> = <b>%s</b>. The brook has closed <b>%s%%</b> of the gap ",
      "to the hatchery. Every generation it closes the same <i>fraction</i> m of whatever gap remains.<br>",
      "Half the gap is closed after t<sub>1/2</sub> = ln(0.5)/ln(1 \u2212 m) = <b>%s</b> generations (%s years) ",
      "(filled dot)."),
      input$t, fmt(input$t * input$gpy), fmt(pt, 4), fmt(100 * gap, 3),
      if (is.finite(th)) fmt(th, 3) else "\u221e", if (is.finite(th)) fmt(th * input$gpy, 3) else "\u221e"))
  })

  # ----- tab 2: F_ST -----
  fst_now <- reactive({
    ps <- c(input$f1, input$f2, if (input$use3) input$f3)
    c(list(ps = ps), fst_fun(ps))
  })

  output$fst_bar <- renderPlot({
    f <- fst_now(); k <- length(f$ps)
    par(mar = c(5, 5, 3, 2))
    b <- barplot(2 * f$ps * (1 - f$ps), names.arg = paste("Pop", 1:k), col = col_main,
                 border = NA, ylim = c(0, 0.55), las = 1, ylab = "Expected heterozygosity 2pq",
                 main = "Heterozygosity within vs pooled")
    abline(h = f$HS, col = col_h5, lwd = 3)
    abline(h = f$HT, col = col_h0, lwd = 3, lty = 2)
    legend("topright", c(expression(H[S] ~ "(mean within)"), expression(H[T] ~ "(pooled)")),
           col = c(col_h5, col_h0), lwd = 3, lty = c(1, 2), bty = "n")
  })

  output$fst_text <- renderUI({
    f <- fst_now()
    HTML(sprintf(paste0(
      "<br>p\u0304 = %s<br>H<sub>S</sub> = %s<br>H<sub>T</sub> = 2p\u0304q\u0304 = %s<br>",
      "H<sub>T</sub> \u2212 H<sub>S</sub> = %s<br><br><b>F<sub>ST</sub> = %s</b> (Wright: %s)<br><br>",
      "<i>The gap between the two lines is the heterozygosity \"lost\" by keeping the populations apart. ",
      "F<sub>ST</sub> is that gap as a fraction of H<sub>T</sub>. It says nothing about why the populations differ.</i>"),
      fmt(mean(f$ps), 4), fmt(f$HS, 4), fmt(f$HT, 4), fmt(f$HT - f$HS, 4),
      fmt(f$FST, 3), wright_label(f$FST)))
  })

  fst_traj <- reactive({
    tt <- 0:gens_plot()
    pA <- p_neutral(tt, input$p0, input$pC, input$mA)
    pB <- p_neutral(tt, input$p0, input$pC, input$mB)
    data.frame(t = tt, AB = fst_pair(pA, pB), AC = fst_pair(pA, input$pC), BC = fst_pair(pB, input$pC))
  })

  output$fst_time <- renderPlot({
    d <- fst_traj()
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = range(d$t), ylim = c(0, max(c(d$AC, d$BC, d$AB, 0.05)) * 1.1), las = 1,
         xlab = "Generations of stocking, t", ylab = expression(F[ST]),
         main = sprintf("Start p0 = %.2f (tab 1), hatchery pC = %.2f", input$p0, input$pC))
    abline(h = c(0.05, 0.15, 0.25), lty = 3, col = "grey80")
    lines(d$t, d$AB, col = col_main, lwd = 3)
    lines(d$t, d$AC, col = col_h5, lwd = 2, lty = 2)
    lines(d$t, d$BC, col = col_h0, lwd = 2, lty = 2)
    abline(v = input$t, lty = 3, col = col_mark)
    legend("topright", c("brook A vs brook B", "brook A vs hatchery", "brook B vs hatchery"),
           col = c(col_main, col_h5, col_h0), lwd = 2.5, lty = c(1, 2, 2), bty = "n")
  })

  output$fst_time_text <- renderUI({
    d <- fst_traj(); k <- which.max(d$AB)
    HTML(sprintf(paste0(
      "The two brooks never exchange a single fish. Their F<sub>ST</sub> peaks at <b>%s</b> in generation <b>%d</b> ",
      "and then falls toward 0, because both are being pulled to the same hatchery frequency."),
      fmt(d$AB[k], 3), d$t[k]))
  })

  # ----- tab 3: migration-selection balance -----
  qgrid <- seq(0, 1, length.out = 501)

  msb <- reactive({
    m <- input$m; s <- input$s; h <- input$h
    G <- max(60, input$t)
    list(G = G, traj = traj_q(input$q0, m, s, h, G),
         neutral = traj_q(input$q0, m, 0, h, G),
         qe = q_eq_exact(m, s, h, q0 = input$q0), qa = q_eq_approx(m, s, h))
  })

  output$dq_plot <- renderPlot({
    m <- input$m; s <- input$s; h <- input$h
    inn <- dq_in(qgrid, m); out <- dq_out(qgrid, s, h)
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, 1), ylim = range(c(0, inn, out, inn - out)), las = 1,
         xlab = "q (frequency of acid-sensitive j)", ylab = "Change in q per generation",
         main = "Migration in vs selection out")
    abline(h = 0, col = col_ref)
    lines(qgrid, inn, col = col_h0, lwd = 3)
    lines(qgrid, out, col = col_h5, lwd = 3)
    lines(qgrid, inn - out, col = col_main, lwd = 2, lty = 2)
    qa <- msb()$qa
    points(qa, dq_in(qa, m), pch = 19, cex = 1.5)
    legend("topright", c("in: m(1 \u2212 q)", "out: s p q [h + (1 \u2212 2h) q]", "net \u0394q"),
           col = c(col_h0, col_h5, col_main), lwd = c(3, 3, 2), lty = c(1, 1, 2), bty = "n")
  })

  output$q_traj <- renderPlot({
    r <- msb(); tt <- 0:r$G
    par(mar = c(5, 5, 6, 2))
    plot(NA, xlim = c(0, r$G), ylim = c(0, 1), las = 1, xlab = "Generations of stocking, t",
         ylab = "q (frequency of j)")
    title("Acid-sensitive allele over time", line = 4)
    yrs <- pretty(c(0, r$G * input$gpy))
    axis(3, at = yrs / input$gpy, labels = yrs, col.axis = "grey40")
    mtext("Years", side = 3, line = 2, col = "grey40")
    abline(h = r$qe, col = col_main, lty = 3)
    abline(h = r$qa, col = col_ref, lty = 2)
    if (input$neutral_q) lines(tt, r$neutral, col = col_ref, lwd = 2)
    lines(tt, r$traj, col = col_main, lwd = 3)
    abline(v = input$t, lty = 3, col = col_mark)
    if (!is.na(input$qobs)) points(input$t, input$qobs, pch = 21, bg = col_mark, cex = 1.8)
    legend("bottomright", c("with selection (exact)", if (input$neutral_q) "neutral (s = 0)",
                            "exact equilibrium", "weak-selection q*"),
           col = c(col_main, if (input$neutral_q) col_ref, col_main, col_ref),
           lwd = c(3, if (input$neutral_q) 2, 1, 1), lty = c(1, if (input$neutral_q) 1, 3, 2), bty = "n")
  })

  output$msb_text <- renderUI({
    r <- msb(); s <- input$s; h <- input$h
    qe <- r$qe; wb <- wbar_q(qe, s, h)
    qt <- r$traj[input$t + 1]
    HTML(sprintf(paste0(
      "Weak-selection equilibrium (black dot, where in = out): q* = <b>%s</b>. ",
      "Exact iteration settles at <b>%s</b>.<br>",
      "After t = %d generations: q = <b>%s</b> with selection, <b>%s</b> if j were neutral.<br>",
      "At the exact equilibrium: jj fry = %s, mean fitness w\u0304 = <b>%s</b>, migration load 1 \u2212 w\u0304 = <b>%s</b> ",
      "(compare with m = %s)."),
      paste(fmt(r$qa, 4), collapse = " and "), fmt(qe, 4), input$t, fmt(qt, 4),
      fmt(r$neutral[input$t + 1], 4), fmt(qe^2, 3), fmt(wb, 4), fmt(1 - wb, 3), fmt(input$m, 3)))
  })

  # ----- tab 4: swamping and dominance -----
  swamp <- reactive({
    s <- input$s; hs <- c(0, 0.5, input$h)
    mgrid <- seq(0.0025, min(0.6, max(1.5 * s, 1.1 * input$m)), length.out = 240)
    q <- lapply(hs, function(h) q_eq_exact(mgrid, s, h, q0 = 0, gens = 2000))
    load <- lapply(1:3, function(k) 1 - wbar_q(q[[k]], s, hs[k]))
    list(hs = hs, q = q, load = load, mgrid = mgrid)
  })

  output$swamp_plot <- renderPlot({
    sw <- swamp(); s <- input$s; cs <- c(col_h0, col_h5, col_main); mgrid <- sw$mgrid
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = range(mgrid), ylim = c(0, 1), las = 1, xlab = "m (migration rate)",
         ylab = "Equilibrium q* (frequency of j)",
         main = sprintf("Equilibrium vs stocking rate (s = %.2f)", s))
    for (k in 1:3) {
      lines(mgrid, sw$q[[k]], col = cs[k], lwd = if (k == 3) 3 else 2)
      if (input$show_approx) {
        qa <- sapply(mgrid, function(m) min(q_eq_approx(m, s, sw$hs[k])))
        lines(mgrid, qa, col = cs[k], lty = 2)
      }
    }
    abline(v = input$m, lty = 3, col = col_mark)
    legend("bottomright", c("h = 0 (j recessive)", "h = 0.5 (additive)", sprintf("current h = %.2f", input$h)),
           col = cs, lwd = c(2, 2, 3), bty = "n")
  })

  output$load_plot <- renderPlot({
    sw <- swamp(); cs <- c(col_h0, col_h5, col_main); mgrid <- sw$mgrid
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = range(mgrid), ylim = c(0, input$s), las = 1, xlab = "m (migration rate)",
         ylab = expression("Migration load " * 1 - bar(w)), main = "Fitness cost of stocking")
    abline(0, 1, col = col_ref, lty = 2); abline(0, 2, col = col_ref, lty = 3)
    text(input$s * 0.6, input$s * 0.6, "load = m", col = col_ref, pos = 4, cex = 0.9)
    text(input$s * 0.3, input$s * 0.6, "load = 2m", col = col_ref, pos = 2, cex = 0.9)
    for (k in 1:3) lines(mgrid, sw$load[[k]], col = cs[k], lwd = if (k == 3) 3 else 2)
    abline(h = input$s, col = col_ref)
    abline(v = input$m, lty = 3, col = col_mark)
    legend("bottomright", c("h = 0", "h = 0.5", sprintf("h = %.2f", input$h)),
           col = cs, lwd = c(2, 2, 3), bty = "n")
  })

  output$swamp_text <- renderUI({
    s <- input$s; h <- input$h
    m_exact <- s * (1 - h) / (1 - h * s)
    m_approx <- s * (1 - h)
    bist <- if (h > 2/3) sprintf(paste0(
      "<br><i>With h = %.2f (j more than 2/3 dominant) the weak-selection curve bends back: for some m there are ",
      "two stable states, and the brook can tip into swamping before m reaches the value above. ",
      "The solid curve starts from q = 0, so it shows where that tipping point is.</i>"), h) else ""
    HTML(sprintf(paste0(
      "Swamping means q* reaches 1 and the tolerant allele i is lost. A rare i allele left in a swamped brook sits in ",
      "ij heterozygotes, with fitness 1 \u2212 hs against 1 \u2212 s for jj. It can still increase only if ",
      "m &lt; s(1 \u2212 h)/(1 \u2212 hs) = <b>%s</b> (weak-selection version: s(1 \u2212 h) = %s).%s"),
      fmt(m_exact, 3), fmt(m_approx, 3), bist))
  })

  # ----- tab 5: LD and hitchhiking -----
  hap <- reactive({
    n <- c(input$n1, input$n2, input$n3, input$n4); n[is.na(n) | n < 0] <- 0
    validate(need(sum(n) > 0, "Enter at least one haplotype count."))
    list(n = n, y = n / sum(n))
  })

  output$ld_table <- renderTable({
    y <- hap()$y; L <- ld_stats(y)
    data.frame(Quantity = c("y1 (\u03b1i\u03b2i)", "y2 (\u03b1i\u03b2j)", "y3 (\u03b1j\u03b2i)", "y4 (\u03b1j\u03b2j)",
                            "p\u03b1", "q\u03b1", "p\u03b2", "q\u03b2", "D = y1y4 \u2212 y2y3",
                            "D = y1 \u2212 p\u03b1p\u03b2", "r\u00b2", "D\u2032 (Lewontin)"),
               Value = c(y, L$pa, L$qa, L$pb, L$qb, L$D, L$D_alt, L$r2, L$Dprime))
  }, digits = 4)

  output$hh_text <- renderUI({
    y <- hap()$y; L <- ld_stats(y); s <- input$s; h <- input$h
    adv <- s * (L$pa * h + L$qa * (1 - h)); wb <- wbar_q(L$qa, s, h)
    dpa <- L$pa * L$qa * adv / wb; dpb <- L$D * adv / wb
    y1 <- two_locus_step(y, 0, s, h, 0)               # one generation, selection only
    HTML(sprintf(paste0(
      "<b>One generation of selection (no migration):</b><br>",
      "\u0394p<sub>\u03b1</sub> = p q s[ph + q(1 \u2212 h)] / w\u0304 = <b>%s</b><br>",
      "\u0394p<sub>\u03b2</sub> = D s[ph + q(1 \u2212 h)] / w\u0304 = <b>%s</b><br>",
      "Ratio \u0394p<sub>\u03b2</sub>/\u0394p<sub>\u03b1</sub> = %s; D/(p<sub>\u03b1</sub>q<sub>\u03b1</sub>) = %s<br>",
      "(Full two-locus calculation gives \u0394p<sub>\u03b2</sub> = %s.)<br><br>",
      "<b>Migration at \u03b2</b> (hatchery has no \u03b2<sub>i</sub>): m(0 \u2212 p<sub>\u03b2</sub>) = <b>%s</b><br>",
      "Net change at \u03b2 \u2248 %s. An unlinked neutral SNP (D = 0) feels only the migration term."),
      fmt(dpa, 4), fmt(dpb, 4), fmt(dpb / dpa, 4), fmt(L$D / (L$pa * L$qa), 4),
      fmt((y1[1] + y1[3]) - L$pb, 4), fmt(-input$m * L$pb, 4), fmt(dpb - input$m * L$pb, 3)))
  })

  hh <- reactive({
    y <- hap()$y; G <- max(60, input$t)
    m <- if (input$stop_stock) 0 else input$m
    s <- if (input$stop_sel) 0 else input$s
    list(G = G, cur = two_locus_traj(y, m, s, input$h, input$rho, G),
         unl = two_locus_traj(y, m, s, input$h, 0.5, G),
         neu = two_locus_traj(y, m, 0, input$h, input$rho, G))
  })

  output$hh_pb <- renderPlot({
    r <- hh()
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, r$G), ylim = c(0, 1), las = 1, xlab = "Generations from now",
         ylab = expression("Frequency of " * beta[i]), main = expression(beta[i] * " in the stocked brook"))
    lines(r$neu$gen, r$neu$pb, col = col_ref, lwd = 2)
    lines(r$unl$gen, r$unl$pb, col = col_h5, lwd = 2, lty = 2)
    lines(r$cur$gen, r$cur$pb, col = col_main, lwd = 3)
    lines(r$cur$gen, r$cur$pa, col = col_h0, lwd = 2, lty = 3)
    legend("topright", as.expression(c(bquote(beta[i] ~ "at" ~ rho == .(input$rho)),
                         quote("unlinked SNP," ~ rho == 0.5), quote("no selection at" ~ alpha),
                         quote(alpha[i] ~ "(selected)"))),
           col = c(col_main, col_h5, col_ref, col_h0), lwd = c(3, 2, 2, 2), lty = c(1, 2, 1, 3), bty = "n")
  })

  output$hh_D <- renderPlot({
    r <- hh(); D0 <- r$cur$D[1]
    par(mar = c(5, 5, 3, 2))
    rng <- range(c(0, r$cur$D, D0 * (1 - input$rho)^r$cur$gen))
    plot(r$cur$gen, r$cur$D, type = "l", lwd = 3, col = col_main, las = 1, ylim = rng,
         xlab = "Generations from now", ylab = "D", main = "Linkage disequilibrium")
    lines(r$cur$gen, D0 * (1 - input$rho)^r$cur$gen, col = col_ref, lwd = 2, lty = 2)
    abline(h = 0, col = col_ref)
    legend("topright", c("full model", expression(D[0] * (1 - rho)^t ~ "(recombination only)")),
           col = c(col_main, col_ref), lwd = c(3, 2), lty = c(1, 2), bty = "n")
  })

  output$hh_traj_text <- renderUI({
    th <- log(0.5) / log(1 - input$rho)
    HTML(sprintf(paste0(
      "Recombination alone removes a fraction \u03c1 = %s of D each generation, so D halves in ",
      "ln(0.5)/ln(1 \u2212 \u03c1) = <b>%s</b> generations (dashed line). Compare it with the full model, ",
      "and try stopping the stocking."),
      fmt(input$rho, 3), if (is.finite(th)) fmt(th, 3) else "\u221e"))
  })

  # ----- tab 6: genomic island -----
  rgrid <- c(0, 0.0025, 0.005, 0.01, 0.02, 0.03, 0.05, 0.075, 0.1, 0.15, 0.2, 0.3, 0.4, 0.5)

  isl <- reactive({
    pb0 <- input$pb0; qa0 <- input$qa0
    y0 <- c((1 - qa0) * pb0, (1 - qa0) * (1 - pb0), qa0 * pb0, qa0 * (1 - pb0))
    pb <- sapply(rgrid, function(r) tail(two_locus_traj(y0, input$m, input$s, input$h, r, input$t)$pb, 1))
    pa <- tail(two_locus_traj(y0, input$m, input$s, input$h, 0.5, input$t)$pa, 1)
    neutral <- pb0 * (1 - input$m)^input$t
    list(pb = pb, pa = pa, pb0 = pb0, neutral = neutral,
         gap = (pb0 - pb) / pb0, gap_neutral = 1 - (1 - input$m)^input$t)
  })

  output$isl_gap <- renderPlot({
    d <- isl()
    par(mar = c(5, 5, 3, 2))
    plot(rgrid, d$gap, type = "b", pch = 19, lwd = 3, col = col_main, las = 1,
         ylim = c(0, max(c(d$gap, d$gap_neutral)) * 1.15),
         xlab = expression("Recombination fraction from " * alpha * ", " * rho),
         ylab = "Fraction of gap to hatchery closed",
         main = sprintf("Effective gene flow after %d generations", input$t))
    abline(h = d$gap_neutral, col = col_ref, lty = 2, lwd = 2)
    legend("bottomright", c("neutral marker near \u03b1", "no linked selection: 1 \u2212 (1 \u2212 m)^t"),
           col = c(col_main, col_ref), lwd = c(3, 2), lty = c(1, 2), pch = c(19, NA), bty = "n")
  })

  output$isl_fst <- renderPlot({
    d <- isl()
    f_hat <- fst_pair(d$pb, 0); f_wild <- fst_pair(d$pb, d$pb0)
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, 0.5), ylim = c(0, max(c(f_hat, f_wild, 0.05)) * 1.15), las = 1,
         xlab = expression(rho), ylab = expression(F[ST]), main = expression(F[ST] * " profile around " * alpha))
    lines(rgrid, f_hat, type = "b", pch = 19, col = col_h0, lwd = 3)
    lines(rgrid, f_wild, type = "b", pch = 17, col = col_h5, lwd = 3)
    legend("right", c("stocked brook vs hatchery", "stocked brook vs unstocked brook"),
           col = c(col_h0, col_h5), lwd = 3, pch = c(19, 17), bty = "n")
  })

  output$isl_text <- renderUI({
    d <- isl()
    HTML(sprintf(paste0(
      "After %d generations q at \u03b1 = %s. At an unlinked marker (\u03c1 = 0.5) the brook has closed %s%% of the gap; ",
      "at \u03c1 = 0 it has closed %s%%; with no linked selection it would be %s%%.<br>",
      "Which comparison shows a <i>peak</i> of F<sub>ST</sub> at \u03b1, and which shows a dip? Which pair of ",
      "populations is adapted to different environments while exchanging genes?"),
      input$t, fmt(1 - d$pa, 3), fmt(100 * d$gap[length(rgrid)], 3), fmt(100 * d$gap[1], 3),
      fmt(100 * d$gap_neutral, 3)))
  })
}

shinyApp(ui, server)
