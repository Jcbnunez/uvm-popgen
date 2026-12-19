# =====================================================================
#  BIOL 4260 Population Genetics | Recitation 1 companion app
#  Kill-Fish Cold Case: sampling error, Hardy-Weinberg, F, Wahlund
#
#  How to run (RStudio on UVM Open OnDemand, or your own computer):
#    1. install.packages("shiny")      # only the first time
#    2. Open this file and click "Run App", or in the console type:
#         shiny::runApp("recitation1_app.R")
#
#  Only needs the 'shiny' package. All plots use base R graphics.
#
#  Model (lectures 01, 02.0, 02.1). Locus alpha, alleles i (frequency p)
#  and j (frequency q = 1 - p). n fish sampled = 2n chromosomes.
#    p_hat      = (2 N_ii + N_ij) / 2n
#    SE(p_hat)  = sqrt(pq / 2n)
#    CI         = p_hat +/- gamma sqrt(p_hat q_hat / 2n)
#    2n (lecture rule): gamma sqrt(p0 q0 / 2n) + gamma sqrt(p5 q5 / 2n) = Delta p
#    z          = (p5 - p0) / sqrt(pbar qbar (1/2n0 + 1/2n5))
#    HW counts  = n p^2, 2n pq, n q^2;  chi^2 = sum (O - E)^2 / E, 1 df
#    F          = 1 - H_obs / H_exp,  H_obs = N_ij / n,  H_exp = 2pq
#    Var(p_hat) = pq (1 + F) / 2n   when the two copies in a fish are correlated
#  Wahlund (reaches k with weights c_k, each in HWE):
#    H_obs = sum c_k 2 p_k q_k = 2 pbar qbar - 2 Var(p),  F = Var(p) / (pbar qbar)
#  Drift (Wright-Fisher, N diploids, so 2N gene copies each generation):
#    2N p_{t+1} ~ Binomial(2N, p_t after selection)
# =====================================================================

library(shiny)

# ---------- helper functions -----------------------------------------
allele_freq <- function(Nii, Nij, Njj) {
  n <- Nii + Nij + Njj
  list(n = n, p = (2 * Nii + Nij) / (2 * n))
}

se_p <- function(p, n, F = 0) sqrt(p * (1 - p) * (1 + F) / (2 * n))

hw_table <- function(Nii, Nij, Njj) {
  a <- allele_freq(Nii, Nij, Njj); n <- a$n; p <- a$p; q <- 1 - p
  O <- c(Nii, Nij, Njj); E <- n * c(p^2, 2 * p * q, q^2)
  list(O = O, E = E, chi = sum((O - E)^2 / E), Hobs = Nij / n,
       Hexp = 2 * p * q, F = 1 - (Nij / n) / (2 * p * q), p = p, n = n)
}

# z test for two proportions (pooled variance), optional (1 + F) inflation
z_test <- function(p0, n0, p5, n5, F = 0) {
  pbar <- (p0 * 2 * n0 + p5 * 2 * n5) / (2 * n0 + 2 * n5)
  z <- (p5 - p0) / sqrt(pbar * (1 - pbar) * (1 + F) * (1 / (2 * n0) + 1 / (2 * n5)))
  list(pbar = pbar, z = z, P = 2 * pnorm(-abs(z)))
}

# Okabe-Ito colour-blind-safe palette
col_y0 <- "#0072B2"; col_y5 <- "#D55E00"; col_alt <- "#009E73"
col_ref <- "grey55"; col_mark <- "#E69F00"; col_pink <- "#CC79A7"

fmt <- function(x, d = 3) format(signif(x, d), big.mark = ",", scientific = FALSE, trim = TRUE)
pgrid <- seq(0.001, 0.999, length.out = 999)

count_inputs <- function(id, label, vals) {
  tagList(
    h5(label),
    fluidRow(
      column(4, numericInput(paste0(id, "_ii"), "N_ii", vals[1], min = 0, step = 1)),
      column(4, numericInput(paste0(id, "_ij"), "N_ij", vals[2], min = 0, step = 1)),
      column(4, numericInput(paste0(id, "_jj"), "N_jj", vals[3], min = 0, step = 1))))
}

# ---------- user interface -------------------------------------------
ui <- fluidPage(
  titlePanel("Recitation 1: Did the Winooski minnow evolve, or did we just sample differently?"),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Genotype counts at locus \u03b1"),
      helpText("Enter the counts from the Data table (the defaults are made-up numbers)."),
      count_inputs("y0", "Year 0 (before the breach)", c(6, 22, 32)),
      count_inputs("y5", "Year 5 (after the breach)", c(18, 40, 42)),
      numericInput("tgen", "Generations between surveys (t)", 5, min = 1, max = 100),
      selectInput("conf", "Confidence level",
                  c("90% (\u03b3 = 1.645)" = 1.645, "95% (\u03b3 = 1.96)" = 1.96,
                    "99% (\u03b3 = 2.576)" = 2.576), selected = 1.96),
      hr(),
      htmlOutput("side_summary"),
      helpText("Tip: write down your prediction BEFORE you move a slider or press a button.")
    ),
    mainPanel(width = 9,
      tabsetPanel(id = "tabs",

        tabPanel("1. Sampling error",
          fluidRow(
            column(4, sliderInput("sim_p", "True p in the river", 0.01, 0.99, 0.50, 0.01)),
            column(4, sliderInput("sim_n", "Fish sampled, n", 5, 500, 25, 5)),
            column(4, br(), actionButton("draw1", "Catch 1 sample"),
                   actionButton("draw100", "Catch 100 samples"),
                   actionButton("draw_clear", "Clear"))),
          fluidRow(
            column(6, plotOutput("sim_hist", height = "340px")),
            column(6, plotOutput("se_n_plot", height = "340px"))),
          fluidRow(
            column(6, plotOutput("se_p_plot", height = "300px")),
            column(6, br(), checkboxInput("relse", "Show relative error, SE / p (dashed)", FALSE),
                   htmlOutput("sim_text")))),

        tabPanel("2. Compare the two years",
          plotOutput("ci_plot", height = "330px"),
          fluidRow(
            column(6, checkboxInput("show_point", "Shortcut: is each estimate outside the other year's CI?", FALSE),
                      checkboxInput("show_overlap", "Lecture rule: do the two CIs overlap?", FALSE)),
            column(6, checkboxInput("inflate", "Inflate the variance by (1 + F) (Question 5f)", FALSE),
                   conditionalPanel("input.inflate",
                     sliderInput("F_inf", "F used for the inflation", 0, 0.6, 0.10, 0.01)))),
          htmlOutput("ci_text"),
          hr(),
          h4("A world with no change: what does sampling error alone produce?"),
          helpText("Assume the true p never changed (it equals the pooled frequency). Catch a Year 0 and a Year 5 sample of your sizes, many times, and record the difference."),
          actionButton("null_go", "Run 2,000 'no change' studies"),
          plotOutput("null_plot", height = "300px"),
          htmlOutput("null_text")),

        tabPanel("3. How many fish?",
          fluidRow(
            column(4, sliderInput("ss_p", "Baseline p", 0.02, 0.98, 0.20, 0.01)),
            column(4, sliderInput("ss_dp", "Change to detect, \u0394p", 0.02, 0.30, 0.08, 0.01)),
            column(4, checkboxInput("ss_both", "Compare with a shortcut that uses only the baseline pq", FALSE))),
          plotOutput("ss_plot", height = "400px"),
          htmlOutput("ss_text")),

        tabPanel("4. Hardy-Weinberg and F",
          fluidRow(
            column(6, plotOutput("hw_bar0", height = "300px")),
            column(6, plotOutput("hw_bar5", height = "300px"))),
          tableOutput("hw_table"),
          htmlOutput("hw_text"),
          fluidRow(
            column(7, plotOutput("h_parab", height = "360px")),
            column(5, br(), sliderInput("F_curve", "Draw H = 2pq(1 \u2212 F) for F =", 0, 1, 0, 0.05),
                   helpText("Each year's sample is a dot at (p, H_obs). Dots on the black curve fit Hardy-Weinberg. Move F until the curve passes through a dot.")))),

        tabPanel("5. Pooling reaches (Wahlund)",
          helpText("Three reaches, each in Hardy-Weinberg on its own. The crew pools fish from all three before genotyping."),
          fluidRow(
            column(4, sliderInput("pA", "p in reach A", 0, 1, 0.15, 0.01),
                      sliderInput("nA0", "Fish from A, Year 0", 0, 100, 20, 1),
                      sliderInput("nA5", "Fish from A, Year 5", 0, 100, 20, 1)),
            column(4, sliderInput("pB", "p in reach B", 0, 1, 0.45, 0.01),
                      sliderInput("nB0", "Fish from B, Year 0", 0, 100, 20, 1),
                      sliderInput("nB5", "Fish from B, Year 5", 0, 100, 20, 1)),
            column(4, sliderInput("pC", "p in reach C", 0, 1, 0.55, 0.01),
                      sliderInput("nC0", "Fish from C, Year 0", 0, 100, 20, 1),
                      sliderInput("nC5", "Fish from C, Year 5", 0, 100, 20, 1))),
          fluidRow(
            column(7, plotOutput("wahlund_plot", height = "400px")),
            column(5, htmlOutput("wahlund_text")))),

        tabPanel("6. Sampling error vs drift",
          fluidRow(
            column(3, sliderInput("wf_N", "Population size N (log10)", 1, 5, 2, 0.1)),
            column(3, sliderInput("wf_n", "Fish sampled each year, n", 5, 500, 50, 5)),
            column(3, sliderInput("wf_s", HTML("Selection s<sub>jj</sub> against jj (h = 0.5)"), 0, 0.5, 0, 0.01)),
            column(3, sliderInput("wf_p0", HTML("Starting p<sub>0</sub>"), 0.05, 0.95, 0.5, 0.01))),
          fluidRow(
            column(3, sliderInput("wf_t", "Generations", 2, 50, 10, 1)),
            column(3, sliderInput("wf_reps", "Replicate rivers", 1, 20, 5, 1)),
            column(3, br(), checkboxInput("wf_census", "Genotype every fish (n = N)", FALSE)),
            column(3, br(), actionButton("wf_go", "New simulation"))),
          plotOutput("wf_plot", height = "420px"),
          htmlOutput("wf_text"))
      )
    )
  )
)

# ---------- server ----------------------------------------------------
server <- function(input, output, session) {

  num <- function(x) { x <- suppressWarnings(as.numeric(x)); if (length(x) == 0 || is.na(x) || x < 0) 0 else round(x) }
  y0 <- reactive(c(num(input$y0_ii), num(input$y0_ij), num(input$y0_jj)))
  y5 <- reactive(c(num(input$y5_ii), num(input$y5_ij), num(input$y5_jj)))
  ok <- reactive(sum(y0()) > 0 && sum(y5()) > 0)
  gam <- reactive(as.numeric(input$conf))
  a0 <- reactive(do.call(allele_freq, as.list(unname(y0()))))
  a5 <- reactive(do.call(allele_freq, as.list(unname(y5()))))

  output$side_summary <- renderUI({
    validate(need(ok(), "Enter at least one fish in each year."))
    HTML(sprintf(
      "<b>Your numbers</b><br>Year 0: n = %d, 2n = %d, p\u0302 = %s<br>Year 5: n = %d, 2n = %d, p\u0302 = %s<br>\u0394p = %s, \u0394p / t = %s",
      a0()$n, 2 * a0()$n, fmt(a0()$p, 4), a5()$n, 2 * a5()$n, fmt(a5()$p, 4),
      fmt(a5()$p - a0()$p, 3), fmt((a5()$p - a0()$p) / input$tgen, 3)))
  })

  # ----- tab 1: sampling error -----
  draws <- reactiveVal(numeric(0))
  catch <- function(k) rbinom(k, 2 * input$sim_n, input$sim_p) / (2 * input$sim_n)
  observeEvent(input$draw1, draws(c(draws(), catch(1))))
  observeEvent(input$draw100, draws(c(draws(), catch(100))))
  observeEvent(list(input$draw_clear, input$sim_p, input$sim_n), draws(numeric(0)), ignoreInit = TRUE)

  output$sim_hist <- renderPlot({
    d <- draws(); p <- input$sim_p; se <- se_p(p, input$sim_n)
    par(mar = c(5, 5, 3, 2))
    br <- seq(0, 1, by = 1 / (2 * input$sim_n))
    if (length(br) > 120) br <- seq(0, 1, length.out = 101)
    if (length(d) > 0) {
      hist(d, breaks = br, col = "#0072B255", border = "white", xlim = c(0, 1), las = 1,
           xlab = expression("Estimate " * hat(p) * " from one sample"), ylab = "Number of samples",
           main = sprintf("%d samples of %d fish", length(d), input$sim_n))
    } else {
      plot(NA, xlim = c(0, 1), ylim = c(0, 1), las = 1, yaxt = "n", xlab = expression(hat(p)),
           ylab = "", main = "Press a 'Catch' button")
    }
    abline(v = p, lwd = 3, col = col_y5)
    abline(v = p + c(-1, 1) * 1.96 * se, lty = 2, col = col_y5, lwd = 2)
    if (length(d) > 0) rug(tail(d, 1), col = "black", lwd = 3, ticksize = 0.08)
  })

  output$se_n_plot <- renderPlot({
    ns <- 5:500; p <- input$sim_p
    par(mar = c(5, 5, 3, 2))
    plot(ns, se_p(p, ns), type = "l", lwd = 3, col = col_y0, las = 1, ylim = c(0, 0.25),
         xlab = "Fish sampled, n", ylab = expression(SE(hat(p))), main = "Standard error vs sample size")
    points(input$sim_n, se_p(p, input$sim_n), pch = 19, cex = 1.5, col = col_y0)
    points(4 * input$sim_n, se_p(p, 4 * input$sim_n), pch = 21, bg = col_mark, cex = 1.5)
    legend("topright", c("current n", "4 \u00d7 n"), pch = c(19, 21), pt.bg = c(NA, col_mark),
           col = c(col_y0, "black"), bty = "n")
  })

  output$se_p_plot <- renderPlot({
    n <- input$sim_n; se <- se_p(pgrid, n)
    par(mar = c(5, 5, 3, 5))
    plot(pgrid, se, type = "l", lwd = 3, col = col_y0, las = 1, ylim = c(0, max(se) * 1.1),
         xlab = "True p", ylab = expression(SE(hat(p))), main = sprintf("Standard error vs p  (n = %d fish)", n))
    points(input$sim_p, se_p(input$sim_p, n), pch = 19, cex = 1.5, col = col_y0)
    if (input$relse) {
      rel <- se / pgrid; par(new = TRUE)
      plot(pgrid, pmin(rel, 2), type = "l", lty = 2, lwd = 2, col = col_pink, axes = FALSE,
           xlab = "", ylab = "", ylim = c(0, 2))
      axis(4, las = 1, col.axis = col_pink); mtext("SE / p (capped at 2)", 4, line = 3, col = col_pink)
    }
  })

  output$sim_text <- renderUI({
    d <- draws(); p <- input$sim_p; se <- se_p(p, input$sim_n)
    inside <- if (length(d)) mean(abs(d - p) <= 1.96 * se) else NA
    HTML(sprintf(paste0(
      "Red line: the true p. Dashed lines: p \u00b1 1.96 SE, with SE = \u221a(pq / 2n) = <b>%s</b>.<br>",
      "%s<br>Quadrupling the fish (orange dot) changes SE from %s to %s."),
      fmt(se), if (length(d)) sprintf("Your %d samples: spread (SD) = <b>%s</b>; %s%% landed inside the dashed lines.",
                                    length(d), if (length(d) > 1) fmt(sd(d)) else "needs 2+ samples",
                                    fmt(100 * inside, 3))
               else "No samples yet.",
      fmt(se), fmt(se_p(p, 4 * input$sim_n))))
  })

  # ----- tab 2: compare years -----
  ci <- reactive({
    F <- if (isTRUE(input$inflate)) input$F_inf else 0
    p <- c(a0()$p, a5()$p); n <- c(a0()$n, a5()$n); hw <- gam() * se_p(p, n, F)
    data.frame(year = c("Year 0", "Year 5"), p = p, n = n, lo = p - hw, hi = p + hw)
  })

  output$ci_plot <- renderPlot({
    validate(need(ok(), "Enter genotype counts in the sidebar."))
    d <- ci(); cols <- c(col_y0, col_y5)
    par(mar = c(5, 7, 2, 2))
    plot(NA, xlim = range(0, 1, d$lo, d$hi), ylim = c(0.5, 2.5), yaxt = "n", las = 1,
         xlab = expression("Allele frequency of " * alpha[i] * ", " * hat(p)), ylab = "")
    axis(2, at = 1:2, labels = d$year, las = 1)
    if (input$show_overlap) {
      lo <- max(d$lo); hi <- min(d$hi)
      if (lo < hi) rect(lo, 0.5, hi, 2.5, col = "grey85", border = NA)
    }
    if (input$show_point) {
      segments(d$p[2], 0.6, d$p[2], 1.4, lty = 2, col = col_y5, lwd = 2)
      segments(d$p[1], 1.6, d$p[1], 2.4, lty = 2, col = col_y0, lwd = 2)
    }
    arrows(d$lo, 1:2, d$hi, 1:2, angle = 90, code = 3, length = 0.08, lwd = 3, col = cols)
    points(d$p, 1:2, pch = 19, cex = 1.8, col = cols)
  })

  output$ci_text <- renderUI({
    req(ok()); d <- ci()
    F <- if (isTRUE(input$inflate)) input$F_inf else 0
    zt <- z_test(d$p[1], d$n[1], d$p[2], d$n[2], F)
    out1 <- d$p[2] < d$lo[1] || d$p[2] > d$hi[1]; out2 <- d$p[1] < d$lo[2] || d$p[1] > d$hi[2]
    overlap <- max(d$lo) < min(d$hi)
    HTML(sprintf(paste0(
      "Year 0 CI: <b>%s to %s</b>. Year 5 CI: <b>%s to %s</b>%s.<br>",
      "%s%s",
      "Two-sample test: pooled p\u0304 = <b>%s</b>, z = <b>%s</b>, two-sided P \u2248 <b>%s</b>."),
      fmt(d$lo[1], 3), fmt(d$hi[1], 3), fmt(d$lo[2], 3), fmt(d$hi[2], 3),
      if (F > 0) sprintf(" (variance inflated by 1 + F = %s)", fmt(1 + F)) else "",
      if (input$show_point) sprintf("Shortcut: Year 5 estimate is %s the Year 0 CI; Year 0 estimate is %s the Year 5 CI.<br>",
                                    if (out1) "<b>outside</b>" else "<b>inside</b>",
                                    if (out2) "<b>outside</b>" else "<b>inside</b>") else "",
      if (input$show_overlap) sprintf("Lecture rule: the intervals <b>%s</b> (grey band = overlap).<br>",
                                      if (overlap) "overlap" else "do not overlap") else "",
      fmt(zt$pbar, 4), fmt(zt$z, 3), fmt(zt$P, 2)))
  })

  null_sims <- eventReactive(input$null_go, {
    req(ok()); d <- ci(); pbar <- z_test(d$p[1], d$n[1], d$p[2], d$n[2])$pbar
    s0 <- rbinom(2000, 2 * d$n[1], pbar) / (2 * d$n[1])
    s5 <- rbinom(2000, 2 * d$n[2], pbar) / (2 * d$n[2])
    list(diff = s5 - s0, obs = d$p[2] - d$p[1], pbar = pbar)
  })

  output$null_plot <- renderPlot({
    ns <- null_sims(); obs <- ns$obs
    big <- abs(ns$diff) >= abs(obs) - 1e-12
    br <- pretty(range(c(ns$diff, obs, -obs)), 40)
    h <- hist(ns$diff, breaks = br, plot = FALSE)
    cols <- ifelse(abs(h$mids) >= abs(obs), col_y5, "#0072B255")
    par(mar = c(5, 5, 2, 2))
    plot(h, col = cols, border = "white", las = 1, main = "",
         xlab = expression(hat(p)[5] - hat(p)[0] * "  when nothing changed"), ylab = "Number of studies")
    abline(v = c(-1, 1) * obs, lwd = 3, lty = c(2, 1), col = "black")
  })

  output$null_text <- renderUI({
    ns <- null_sims(); frac <- mean(abs(ns$diff) >= abs(ns$obs) - 1e-12)
    HTML(sprintf(paste0(
      "Black line: your observed change (%s); dashed: the same size in the other direction. ",
      "Red bars: 'no change' studies that produced a change at least that big. ",
      "Fraction = <b>%s</b>. Compare it with the P-value of the z test above."),
      fmt(ns$obs), fmt(frac, 3)))
  })

  # ----- tab 3: sample size -----
  nc_one <- function(p, dp, g) (2 * g)^2 * p * (1 - p) / dp^2
  nc_two <- function(p, dp, g) (g * (sqrt(p * (1 - p)) + sqrt((p + dp) * (1 - p - dp))) / dp)^2

  output$ss_plot <- renderPlot({
    g <- gam(); p <- input$ss_p
    dps <- seq(0.01, min(0.4, 0.99 - p), length.out = 300)
    y1 <- nc_two(p, dps, g)
    par(mar = c(5, 6, 3, 2))
    plot(dps, y1, log = "y", type = "l", lwd = 3, col = col_y0, las = 1,
         ylim = range(c(10, y1, if (input$ss_both) nc_one(p, dps, g))),
         xlab = expression("Change you want to detect, " * Delta * p),
         ylab = "", main = sprintf("Chromosomes needed per year  (baseline p = %.2f)", p))
    mtext("Chromosomes per year, 2n (log scale)", 2, line = 4.5)
    if (input$ss_both) lines(dps, nc_one(p, dps, g), lwd = 3, lty = 2, col = col_alt)
    if (input$ss_dp <= max(dps)) points(input$ss_dp, nc_two(p, input$ss_dp, g), pch = 19, cex = 1.5, col = col_y0)
    if (ok()) abline(h = 2 * c(a0()$n, a5()$n), col = c(col_y0, col_y5), lty = 3, lwd = 2)
    legend("topright", c("lecture rule: two half-widths, each year's own pq",
                         if (input$ss_both) "shortcut: baseline pq for both years",
                         if (ok()) "chromosomes in your Year 0 sample", if (ok()) "chromosomes in your Year 5 sample"),
           col = c(col_y0, if (input$ss_both) col_alt, if (ok()) c(col_y0, col_y5)),
           lty = c(1, if (input$ss_both) 2, if (ok()) c(3, 3)), lwd = c(3, if (input$ss_both) 3, if (ok()) c(2, 2)), bty = "n")
  })

  output$ss_text <- renderUI({
    g <- gam(); p <- input$ss_p; dp <- input$ss_dp
    a <- nc_one(p, dp, g); b <- nc_two(p, dp, g)
    HTML(sprintf(paste0(
      "To detect \u0394p = %s from p = %s: <b>%s chromosomes (%s fish)</b> per year with the lecture rule (second year at p + \u0394p)%s.<br>",
      "Halve \u0394p and watch what happens to the sample you need."),
      fmt(dp, 2), fmt(p, 2), ceiling(b), ceiling(ceiling(b) / 2),
      if (input$ss_both) sprintf("; <b>%s chromosomes (%s fish)</b> with the baseline-only shortcut", ceiling(a), ceiling(ceiling(a) / 2)) else ""))
  })

  # ----- tab 4: HWE and F -----
  hw0 <- reactive(do.call(hw_table, as.list(unname(y0()))))
  hw5 <- reactive(do.call(hw_table, as.list(unname(y5()))))

  hw_bar <- function(hw, title, col) {
    m <- rbind(Observed = hw$O, Expected = hw$E)
    par(mar = c(4, 5, 3, 1))
    barplot(m, beside = TRUE, names.arg = c("ii", "ij", "jj"), col = c(col, "grey80"),
            las = 1, ylab = "Number of fish", main = title, ylim = c(0, max(m) * 1.25))
    legend("topleft", c("observed", "expected under HW"), fill = c(col, "grey80"), bty = "n")
  }
  output$hw_bar0 <- renderPlot({ validate(need(ok(), "")); hw_bar(hw0(), "Year 0", col_y0) })
  output$hw_bar5 <- renderPlot({ validate(need(ok(), "")); hw_bar(hw5(), "Year 5", col_y5) })

  output$hw_table <- renderTable({
    req(ok())
    row <- function(hw, y) data.frame(Year = y, p = hw$p, `E(ii)` = hw$E[1], `E(ij)` = hw$E[2], `E(jj)` = hw$E[3],
                                      `chi-square` = hw$chi, H_obs = hw$Hobs, H_exp = hw$Hexp, F = hw$F,
                                      check.names = FALSE)
    rbind(row(hw0(), "Year 0"), row(hw5(), "Year 5"))
  }, digits = 3)

  output$hw_text <- renderUI({
    req(ok())
    flag <- function(hw) if (hw$chi > 3.84) "<b>above</b>" else "<b>below</b>"
    small <- any(c(hw0()$E, hw5()$E) < 5)
    HTML(sprintf(paste0(
      "Critical value with 1 df at 0.05 is 3.84. Year 0 \u03c7\u00b2 is %s it, Year 5 \u03c7\u00b2 is %s it.%s"),
      flag(hw0()), flag(hw5()),
      if (small) " <i>At least one expected count is below 5, so treat that \u03c7\u00b2 with caution.</i>" else ""))
  })

  output$h_parab <- renderPlot({
    par(mar = c(5, 5, 2, 2))
    plot(pgrid, 2 * pgrid * (1 - pgrid), type = "l", lwd = 3, las = 1, ylim = c(0, 0.6),
         xlab = "p", ylab = "Heterozygosity, H")
    if (input$F_curve > 0)
      lines(pgrid, 2 * pgrid * (1 - pgrid) * (1 - input$F_curve), lwd = 2, lty = 2, col = col_pink)
    if (ok()) {
      points(hw0()$p, hw0()$Hobs, pch = 19, cex = 1.8, col = col_y0)
      points(hw5()$p, hw5()$Hobs, pch = 19, cex = 1.8, col = col_y5)
    }
    legend("topright", c("H = 2pq (Hardy-Weinberg)", sprintf("H = 2pq(1 \u2212 %.2f)", input$F_curve),
                         "Year 0 sample", "Year 5 sample"),
           lty = c(1, 2, NA, NA), pch = c(NA, NA, 19, 19), lwd = c(3, 2, NA, NA),
           col = c("black", col_pink, col_y0, col_y5), bty = "n")
  })

  # ----- tab 5: Wahlund -----
  pool <- function(p, n) {
    c_k <- if (sum(n) > 0) n / sum(n) else rep(1 / 3, 3)
    pbar <- sum(c_k * p); varp <- sum(c_k * (p - pbar)^2)
    Hobs <- sum(c_k * 2 * p * (1 - p)); Hexp <- 2 * pbar * (1 - pbar)
    list(pbar = pbar, varp = varp, Hobs = Hobs, Hexp = Hexp,
         F = if (Hexp > 0) 1 - Hobs / Hexp else 0, n = sum(n))
  }
  reach_p <- reactive(c(input$pA, input$pB, input$pC))
  w0 <- reactive(pool(reach_p(), c(input$nA0, input$nB0, input$nC0)))
  w5 <- reactive(pool(reach_p(), c(input$nA5, input$nB5, input$nC5)))

  output$wahlund_plot <- renderPlot({
    p <- reach_p(); a <- w0(); b <- w5()
    par(mar = c(5, 5, 2, 2))
    plot(pgrid, 2 * pgrid * (1 - pgrid), type = "l", lwd = 3, las = 1, ylim = c(0, 0.6),
         xlab = "p", ylab = "Heterozygosity, H")
    points(p, 2 * p * (1 - p), pch = 21, bg = "white", cex = 2, lwd = 2)
    text(p, 2 * p * (1 - p), c("A", "B", "C"), pos = 3, offset = 0.9)
    segments(a$pbar, a$Hobs, a$pbar, a$Hexp, col = col_y0, lwd = 2, lty = 3)
    points(a$pbar, a$Hexp, pch = 4, cex = 1.6, lwd = 2, col = col_y0)
    points(a$pbar, a$Hobs, pch = 19, cex = 1.8, col = col_y0)
    points(b$pbar, b$Hobs, pch = 17, cex = 1.6, col = col_y5)
    legend("topright", c("each reach (in HW)", "pooled Year 0: H_obs", "pooled Year 0: 2 p\u0304 q\u0304",
                         "pooled Year 5: H_obs"),
           pch = c(21, 19, 4, 17), col = c("black", col_y0, col_y0, col_y5), pt.cex = 1.5, bty = "n")
  })

  output$wahlund_text <- renderUI({
    a <- w0(); b <- w5()
    HTML(sprintf(paste0(
      "<b>Pooled Year 0 sample</b> (%d fish)<br>p\u0304 = %s<br>H<sub>obs</sub> = average of the reaches' 2pq = <b>%s</b>",
      "<br>H<sub>exp</sub> = 2p\u0304q\u0304 = <b>%s</b><br>F = <b>%s</b>",
      "<br>Check: 2\u00b7Var(p) = %s, and H<sub>exp</sub> \u2212 H<sub>obs</sub> = %s",
      "<br><br><b>Pooled Year 5 sample</b> (%d fish)<br>p\u0304 = %s, F = %s",
      "<br><br>No reach changed its p between years, yet the pooled \u0394p = <b>%s</b>."),
      a$n, fmt(a$pbar), fmt(a$Hobs), fmt(a$Hexp), fmt(a$F), fmt(2 * a$varp), fmt(a$Hexp - a$Hobs),
      b$n, fmt(b$pbar), fmt(b$F), fmt(b$pbar - a$pbar)))
  })

  # ----- tab 6: sampling error vs drift -----
  wf_sim <- eventReactive(list(input$wf_go, input$wf_N, input$wf_n, input$wf_s, input$wf_p0,
                               input$wf_t, input$wf_reps, input$wf_census), {
    N <- round(10^input$wf_N); n <- if (input$wf_census) N else min(input$wf_n, N)
    s <- input$wf_s; tt <- input$wf_t
    truth <- est <- matrix(NA, input$wf_reps, tt + 1)
    for (r in seq_len(input$wf_reps)) {
      p <- input$wf_p0
      for (g in 0:tt) {
        truth[r, g + 1] <- p
        # sample n fish without replacement: hypergeometric on gene copies
        est[r, g + 1] <- if (n >= N) p else rhyper(1, round(p * 2 * N), 2 * N - round(p * 2 * N), 2 * n) / (2 * n)
        q <- 1 - p; wb <- p^2 + 2 * p * q * (1 - 0.5 * s) + q^2 * (1 - s)
        ps <- (p^2 + p * q * (1 - 0.5 * s)) / wb
        p <- rbinom(1, 2 * N, ps) / (2 * N)
      }
    }
    list(truth = truth, est = est, N = N, n = n, tt = tt)
  }, ignoreNULL = FALSE)

  output$wf_plot <- renderPlot({
    w <- wf_sim(); gens <- 0:w$tt
    cols <- adjustcolor(hcl.colors(max(2, nrow(w$truth)), "Dark 3"), 0.9)
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, w$tt), ylim = c(0, 1), las = 1, xlab = "Generation",
         ylab = expression("Frequency of " * alpha[i]),
         main = sprintf("N = %s fish in each river, n = %s sampled each year", format(w$N, big.mark = ","), w$n))
    for (r in seq_len(nrow(w$truth))) {
      lines(gens, w$truth[r, ], lwd = 2.5, col = cols[r])
      points(gens + 0.12, w$est[r, ], pch = 1, col = cols[r], cex = 1.1)
    }
    legend("topleft", c("true p in the river (drift + selection)", "our estimate from the sample"),
           lty = c(1, NA), pch = c(NA, 1), lwd = c(2.5, NA), bty = "n")
  })

  output$wf_text <- renderUI({
    w <- wf_sim()
    gap <- mean(abs(w$est - w$truth)); spread <- sd(w$truth[, ncol(w$truth)])
    HTML(sprintf(paste0(
      "Lines are what really happened in each river; open circles are what the crew measured. ",
      "Average gap between circle and line (sampling error): <b>%s</b>. ",
      "Spread of the true p among rivers at the end (drift): <b>%s</b>.<br>",
      "<i>Assumes N<sub>e</sub> = N (an idealized Wright-Fisher population).</i>"),
      fmt(gap, 2), if (nrow(w$truth) > 1) fmt(spread, 2) else "add replicates"))
  })
}

shinyApp(ui, server)
