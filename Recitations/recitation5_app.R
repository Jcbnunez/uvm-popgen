# =====================================================================
#  BIOL 4260 Population Genetics | Recitation 5 companion app
#  Three Rivers Grain Cooperative: warfarin resistance in Norway rats
#  True overdominance (lecture 12) and time to equilibrium (lecture 13)
#
#  How to run (RStudio on UVM Open OnDemand, or your own computer):
#    1. install.packages("shiny")      # only the first time
#    2. Open this file and click "Run App", or in the console type:
#         shiny::runApp("recitation5_app.R")
#
#  Only needs the 'shiny' package. All plots use base R graphics.
#
#  Model. Locus VKORC1, allele i (susceptible, frequency p) and
#  allele j (warfarin-resistant, frequency q = 1 - p).
#    w_ii = 1 - s_ii,  w_ij = 1,  w_jj = 1 - s_jj
#    wbar     = 1 - p^2 s_ii - q^2 s_jj
#    w_i      = p w_ii + q w_ij = 1 - p s_ii     (marginal fitness of i)
#    w_j      = p w_ij + q w_jj = 1 - q s_jj     (marginal fitness of j)
#    q_{t+1}  = [pq + q^2 (1 - s_jj)] / wbar
#    Delta p  = pq (q s_jj - p s_ii) / wbar
#    p_eq     = s_jj / (s_ii + s_jj),   q_eq = s_ii / (s_ii + s_jj)
#    L        = s_ii s_jj / (s_ii + s_jj)          (segregation load)
#    lambda   = 1 - s_ii s_jj / (s_ii + s_jj - s_ii s_jj) = 1 - L / (1 - L)
#    t        ~ ln(d_0 / d_t) / (-ln lambda),  d_t = |p_eq - p_t|
# =====================================================================

library(shiny)

# ---------- model functions ------------------------------------------
fitness <- function(sii, sjj) c(ii = 1 - sii, ij = 1, jj = 1 - sjj)

wbar_fun <- function(p, sii, sjj) { q <- 1 - p; 1 - p^2 * sii - q^2 * sjj }

delta_p <- function(p, sii, sjj) {
  q <- 1 - p
  p * q * (q * sjj - p * sii) / wbar_fun(p, sii, sjj)
}

next_q <- function(q, sii, sjj) {
  p <- 1 - q
  (p * q + q^2 * (1 - sjj)) / wbar_fun(p, sii, sjj)
}

# equilibrium frequency of j (NA if there is no selection at all)
q_eq_fun <- function(sii, sjj) ifelse(sii + sjj > 0, sii / (sii + sjj), NA)

load_fun <- function(sii, sjj) ifelse(sii + sjj > 0, sii * sjj / (sii + sjj), 0)

lambda_fun <- function(sii, sjj) {
  den <- sii + sjj - sii * sjj
  ifelse(den > 0, 1 - sii * sjj / den, 1)
}

# exact iteration of q for n generations (s_ii may change by generation)
iterate_q <- function(q0, sii_vec, sjj) {
  q <- numeric(length(sii_vec) + 1); q[1] <- q0
  for (t in seq_along(sii_vec)) q[t + 1] <- next_q(q[t], sii_vec[t], sjj)
  q
}

# approximate (lambda) prediction: q_t = q_eq - (q_eq - q0) lambda^t
approx_q <- function(t, q0, sii, sjj) {
  qe <- q_eq_fun(sii, sjj); qe - (qe - q0) * lambda_fun(sii, sjj)^t
}

t_approx <- function(q0, d, sii, sjj) {
  d0 <- abs(q_eq_fun(sii, sjj) - q0); lam <- lambda_fun(sii, sjj)
  if (is.na(d0)) return(NA)
  if (d0 <= d) return(0)
  if (lam >= 1) return(Inf)
  if (lam <= 0) return(1)
  log(d0 / d) / (-log(lam))
}

# first generation at which |q_t - q_eq| < d under exact iteration
t_exact <- function(q0, d, sii, sjj, max_gen = 5000) {
  qe <- q_eq_fun(sii, sjj); if (is.na(qe)) return(NA)
  q <- q0
  for (t in 0:max_gen) {
    if (abs(q - qe) < d) return(t)
    q <- next_q(q, sii, sjj)
  }
  NA
}

# colleague's simulation table from the recitation handout
sim_table <- data.frame(
  gen = c(0, 2, 4, 6, 8, 10, 12, 15, 20, 25, 30),
  q   = c(0.010, 0.020, 0.038, 0.068, 0.112, 0.166, 0.218, 0.276, 0.318, 0.330, 0.332))

# colour-blind-safe palette (Okabe-Ito)
col_main <- "#0072B2"; col_alt <- "#D55E00"; col_ok <- "#009E73"
col_pink <- "#CC79A7"; col_ref <- "grey55"; col_mark <- "#E69F00"

fmt <- function(x, d = 3) {
  if (length(x) == 1 && (is.na(x) || is.infinite(x))) return(ifelse(is.na(x), "undefined", "\u221e"))
  format(signif(x, d), big.mark = ",", scientific = FALSE, trim = TRUE)
}

# ---------- user interface -------------------------------------------
ui <- fluidPage(
  titlePanel("Recitation 5: Why hasn't warfarin resistance taken over?"),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Selection at VKORC1"),
      sliderInput("sii", HTML("s<sub>ii</sub> (cost to susceptible ii: the bait)"),
                  min = 0, max = 0.99, value = 0.20, step = 0.01),
      sliderInput("sjj", HTML("s<sub>jj</sub> (cost to resistant jj: vitamin K deficiency)"),
                  min = 0, max = 0.99, value = 0.50, step = 0.01),
      helpText(HTML("w<sub>ii</sub> = 1 \u2212 s<sub>ii</sub>, w<sub>ij</sub> = 1,",
                    "w<sub>jj</sub> = 1 \u2212 s<sub>jj</sub>. Enter the values",
                    "you calculated in Question 1. Setting s<sub>ii</sub> = 0",
                    "means no bait.")),
      hr(),
      h4("Starting point"),
      sliderInput("q0", HTML("q<sub>0</sub> (starting frequency of resistance allele j)"),
                  min = 0.001, max = 0.99, value = 0.05, step = 0.001),
      sliderInput("d", "Call it \"at equilibrium\" when within this distance",
                  min = 0.001, max = 0.05, value = 0.01, step = 0.001),
      numericInput("gpy", "Generations per year", value = 3, min = 1, max = 12),
      hr(),
      actionButton("save", "Save current curve for comparison"),
      actionButton("clear", "Clear saved"),
      helpText("Tip: write down your prediction BEFORE you move a slider.")
    ),
    mainPanel(width = 9,
      tabsetPanel(id = "tabs",
        tabPanel("1. Allele fitness",
          plotOutput("allele_plot", height = "420px"),
          sliderInput("q_look", "Look at the allele fitnesses at q =",
                      min = 0, max = 1, value = 0.80, step = 0.01, width = "60%"),
          htmlOutput("allele_text")),
        tabPanel("2. \u0394p vs p",
          plotOutput("dp_plot", height = "420px"),
          checkboxInput("pieces", "Show the three pieces of \u0394p (pq, allele fitness difference, mean fitness)", FALSE),
          conditionalPanel("input.pieces", plotOutput("pieces_plot", height = "260px")),
          htmlOutput("dp_text")),
        tabPanel("3. Equilibrium and load",
          fluidRow(
            column(6, plotOutput("qeq_plot", height = "400px")),
            column(6, plotOutput("wbar_plot", height = "400px"))),
          sliderInput("sjj2", HTML("Second curve on the left: s<sub>jj</sub> ="),
                      min = 0.01, max = 0.99, value = 0.15, step = 0.01, width = "60%"),
          htmlOutput("eq_text")),
        tabPanel("4. Approach to equilibrium",
          fluidRow(
            column(6, plotOutput("traj_plot", height = "420px")),
            column(6, plotOutput("dist_plot", height = "420px"))),
          checkboxInput("show_sim", "Show the colleague's simulation table (baited barns, q0 = 0.01)", FALSE),
          htmlOutput("traj_text")),
        tabPanel("5. Change the baiting program",
          p(HTML("The population starts at the equilibrium of the program in the sidebar.",
                 "At generation 0 the cooperative switches to a new program.")),
          fluidRow(
            column(4,
              radioButtons("prog", "New program",
                           choices = c("Different bait strength" = "new",
                                       "Stop baiting (s_ii = 0)" = "stop",
                                       "Alternate: bait one year, no bait the next" = "alt")),
              conditionalPanel("input.prog == 'new'",
                sliderInput("sii_new", HTML("New s<sub>ii</sub>"),
                            min = 0.01, max = 0.99, value = 0.40, step = 0.01)),
              sliderInput("years", "Years to run", min = 5, max = 100, value = 30, step = 5)),
            column(8, plotOutput("switch_plot", height = "380px"))),
          plotOutput("map_plot", height = "330px"),
          htmlOutput("switch_text")),
        tabPanel("6. One generation (check)",
          h4(HTML("One generation of selection, starting from the current q<sub>0</sub>")),
          tableOutput("gen_table"),
          htmlOutput("gen_text"))
      )
    )
  )
)

# ---------- server ----------------------------------------------------
server <- function(input, output, session) {

  qeq <- reactive(q_eq_fun(input$sii, input$sjj))
  lam <- reactive(lambda_fun(input$sii, input$sjj))
  ngen <- reactive({
    te <- t_exact(input$q0, input$d, input$sii, input$sjj)
    if (is.na(te)) 60 else max(20, min(5000, ceiling(1.5 * te)))
  })
  traj <- reactive({
    n <- ngen()
    data.frame(gen = 0:n, q = iterate_q(input$q0, rep(input$sii, n), input$sjj))
  })

  saved <- reactiveVal(NULL)
  observeEvent(input$save, saved(list(
    traj = traj(), sii = input$sii, sjj = input$sjj,
    label = sprintf("saved: s_ii=%.2f, s_jj=%.2f, q0=%s", input$sii, input$sjj, fmt(input$q0)))))
  observeEvent(input$clear, saved(NULL))

  no_sel_msg <- "<i>With s<sub>ii</sub> = s<sub>jj</sub> = 0 there is no selection, so nothing changes.</i>"

  # ----- tab 1: allele fitness -----
  qgrid <- seq(0, 1, length.out = 501)

  output$allele_plot <- renderPlot({
    wi <- 1 - (1 - qgrid) * input$sii; wj <- 1 - qgrid * input$sjj
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, 1), ylim = c(min(wi, wj, 0.9), 1), las = 1,
         xlab = "q (frequency of resistance allele j)", ylab = "Average fitness of one allele copy",
         main = "Which allele does better? It depends on q")
    lines(qgrid, wi, col = col_main, lwd = 3)
    lines(qgrid, wj, col = col_alt, lwd = 3)
    if (!is.na(qeq())) {
      abline(v = qeq(), lty = 3, col = col_ref)
      points(qeq(), 1 - qeq() * input$sjj, pch = 19, cex = 1.4)
    }
    abline(v = input$q_look, col = col_mark, lwd = 2)
    legend("bottomleft", c(expression(w[i] == 1 - p * s[ii] ~ "(susceptible)"),
                           expression(w[j] == 1 - q * s[jj] ~ "(resistant)")),
           col = c(col_main, col_alt), lwd = 3, bty = "n")
  })

  output$allele_text <- renderUI({
    q <- input$q_look; p <- 1 - q
    wi <- 1 - p * input$sii; wj <- 1 - q * input$sjj
    fav <- if (abs(wi - wj) < 1e-9) "neither allele" else if (wj > wi) "<b>j (resistance)</b>" else "<b>i (susceptible)</b>"
    HTML(sprintf(paste0(
      "At q = %s: w<sub>i</sub> = %s and w<sub>j</sub> = %s, so %s is favored. ",
      "A copy of j is in a jj rat with probability q = %s, and in an ij rat with probability p = %s.",
      "<br>The lines cross (black dot) where w<sub>i</sub> = w<sub>j</sub>."),
      fmt(q, 2), fmt(wi, 4), fmt(wj, 4), fav, fmt(q, 2), fmt(p, 2)))
  })

  # ----- tab 2: delta p vs p -----
  pgrid <- seq(0, 1, length.out = 1001)

  output$dp_plot <- renderPlot({
    dp <- delta_p(pgrid, input$sii, input$sjj)
    sv <- saved(); dps <- if (!is.null(sv)) delta_p(pgrid, sv$sii, sv$sjj) else NULL
    yl <- range(c(dp, dps, -0.01, 0.01)) * 1.15
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, 1), ylim = yl, las = 1,
         xlab = "p (frequency of susceptible allele i)", ylab = expression(Delta * p ~ "per generation"),
         main = expression("Rate of selection: " * Delta * p * " vs " * p))
    abline(h = 0, lwd = 1.5)
    if (!is.null(dps)) lines(pgrid, dps, col = col_ref, lwd = 3)
    lines(pgrid, dp, col = col_main, lwd = 3)
    # zero crossings
    points(c(0, 1), c(0, 0), pch = 21, bg = "white", cex = 1.6, lwd = 2)
    if (!is.na(qeq()) && qeq() > 0 && qeq() < 1) {
      peq <- 1 - qeq()
      points(peq, 0, pch = 19, cex = 1.6)
      # arrows showing direction of change
      ya <- yl[1] * 0.6
      for (x in seq(0.05, 0.95, by = 0.1)) {
        if (abs(x - peq) < 0.04) next
        dir <- sign(delta_p(x, input$sii, input$sjj))
        if (dir != 0) arrows(x - 0.03 * dir, ya, x + 0.03 * dir, ya, length = 0.08, col = col_mark, lwd = 2)
      }
    }
    points(1 - input$q0, delta_p(1 - input$q0, input$sii, input$sjj), pch = 21, bg = col_mark, cex = 1.6)
  })

  output$pieces_plot <- renderPlot({
    p <- pgrid; q <- 1 - p
    par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
    plot(p, p * q, type = "l", lwd = 3, col = col_main, las = 1,
         xlab = "p", ylab = "pq", main = "Variation: pq")
    br <- q * input$sjj - p * input$sii
    plot(p, br, type = "l", lwd = 3, col = col_main, las = 1,
         xlab = "p", ylab = expression(q * s[jj] - p * s[ii]), main = "Allele fitness difference")
    abline(h = 0, lty = 3, col = col_ref)
    plot(p, wbar_fun(p, input$sii, input$sjj), type = "l", lwd = 3, col = col_main, las = 1,
         xlab = "p", ylab = expression(bar(w)), main = "Mean fitness (denominator)")
  })

  output$dp_text <- renderUI({
    if (input$sii + input$sjj == 0) return(HTML(no_sel_msg))
    dp <- delta_p(pgrid, input$sii, input$sjj)
    kmax <- which.max(dp); kmin <- which.min(dp)
    HTML(sprintf(paste0(
      "Open circles: the fixation points p = 0 and p = 1. Filled dot: the internal equilibrium p<sub>eq</sub> = <b>%s</b>%s. ",
      "Orange arrows: the direction p moves. Orange dot: your starting point (p<sub>0</sub> = 1 \u2212 q<sub>0</sub>).<br>",
      "Largest increase in p: \u0394p = %s at p \u2248 %s. Largest decrease: \u0394p = %s at p \u2248 %s."),
      fmt(1 - qeq(), 3),
      if (qeq() %in% c(0, 1)) " (here it sits on a fixation point: no internal equilibrium)" else "",
      fmt(dp[kmax], 3), fmt(pgrid[kmax], 2), fmt(dp[kmin], 3), fmt(pgrid[kmin], 2)))
  })

  # ----- tab 3: equilibrium and load -----
  output$qeq_plot <- renderPlot({
    sg <- seq(0, 0.99, length.out = 199)
    par(mar = c(5, 5, 3, 2))
    plot(sg, q_eq_fun(sg, input$sjj), type = "l", lwd = 3, col = col_main, las = 1,
         ylim = c(0, 1), xlab = expression(s[ii] ~ "(strength of the bait)"),
         ylab = expression(q[eq] ~ "(resistance at equilibrium)"),
         main = expression("Equilibrium resistance vs bait strength"))
    lines(sg, q_eq_fun(sg, input$sjj2), lwd = 3, col = col_alt, lty = 2)
    if (!is.na(qeq())) points(input$sii, qeq(), pch = 19, cex = 1.5, col = col_main)
    legend("bottomright", c(sprintf("s_jj = %.2f (sidebar)", input$sjj), sprintf("s_jj = %.2f", input$sjj2)),
           col = c(col_main, col_alt), lwd = 3, lty = c(1, 2), bty = "n")
  })

  output$wbar_plot <- renderPlot({
    wb <- wbar_fun(pgrid, input$sii, input$sjj)
    par(mar = c(5, 5, 3, 2))
    plot(pgrid, wb, type = "l", lwd = 3, col = col_main, las = 1,
         ylim = c(min(wb), 1), xlab = "p (frequency of susceptible allele i)",
         ylab = expression(bar(w)), main = "Mean fitness vs p")
    abline(h = 1, lty = 3, col = col_ref)
    if (!is.na(qeq())) {
      peq <- 1 - qeq(); weq <- wbar_fun(peq, input$sii, input$sjj)
      abline(v = peq, lty = 3, col = col_ref)
      points(peq, weq, pch = 19, cex = 1.5)
      if (1 - weq > 1e-6) {
        arrows(peq, 1, peq, weq, code = 3, length = 0.07, col = col_alt, lwd = 2)
        text(peq, (1 + weq) / 2, "  load", adj = 0, col = col_alt)
      }
    }
  })

  output$eq_text <- renderUI({
    if (input$sii + input$sjj == 0) return(HTML(no_sel_msg))
    s1 <- input$sii; s2 <- input$sjj; L <- load_fun(s1, s2)
    dbl <- sprintf("Halving both costs (s<sub>ii</sub> = %s, s<sub>jj</sub> = %s) gives q<sub>eq</sub> = <b>%s</b>, load = %s, \u03bb = %s.",
                   fmt(s1 / 2), fmt(s2 / 2), fmt(q_eq_fun(s1 / 2, s2 / 2), 4), fmt(load_fun(s1 / 2, s2 / 2), 3),
                   fmt(lambda_fun(s1 / 2, s2 / 2), 3))
    HTML(sprintf(paste0(
      "p<sub>eq</sub> = s<sub>jj</sub>/(s<sub>ii</sub> + s<sub>jj</sub>) = <b>%s</b>, ",
      "q<sub>eq</sub> = s<sub>ii</sub>/(s<sub>ii</sub> + s<sub>jj</sub>) = <b>%s</b>.<br>",
      "Mean fitness at equilibrium w\u0304<sub>eq</sub> = <b>%s</b>; segregation load L = s<sub>ii</sub>s<sub>jj</sub>/(s<sub>ii</sub> + s<sub>jj</sub>) = <b>%s</b>. ",
      "Highest point of the right-hand curve: p \u2248 %s.<br>%s"),
      fmt(1 - qeq(), 4), fmt(qeq(), 4), fmt(1 - L, 4), fmt(L, 4),
      fmt(pgrid[which.max(wbar_fun(pgrid, s1, s2))], 3), dbl))
  })

  # ----- tab 4: approach to equilibrium -----
  output$traj_plot <- renderPlot({
    tr <- traj(); sv <- saved(); n <- max(tr$gen)
    if (!is.null(sv)) n <- max(n, max(sv$traj$gen))
    if (input$show_sim) n <- max(n, 30)
    par(mar = c(5, 5, 6, 2))
    plot(NA, xlim = c(0, n), ylim = c(0, 1), las = 1, xlab = "Generation",
         ylab = "q (frequency of resistance allele j)")
    title("Resistance through time", line = 4)
    yrs <- pretty(c(0, n / input$gpy))
    axis(3, at = yrs * input$gpy, labels = yrs, col.axis = "grey40")
    mtext("Years", side = 3, line = 2, col = "grey40")
    leg <- c("exact iteration"); lc <- col_main; lt <- 1; pc <- NA
    if (!is.null(sv)) {
      lines(sv$traj$gen, sv$traj$q, col = col_ref, lwd = 3)
      leg <- c(leg, sv$label); lc <- c(lc, col_ref); lt <- c(lt, 1); pc <- c(pc, NA)
    }
    if (!is.na(qeq())) {
      polygon(c(-10, n + 10, n + 10, -10), qeq() + input$d * c(-1, -1, 1, 1),
              col = adjustcolor(col_ok, 0.2), border = NA)
      abline(h = qeq(), lty = 3, col = col_ok)
      tt <- seq(0, n, length.out = 400)
      lines(tt, approx_q(tt, input$q0, input$sii, input$sjj), col = col_alt, lwd = 2.5, lty = 2)
      leg <- c(leg, expression("prediction " * q[eq] - (q[eq] - q[0]) * lambda^t)); lc <- c(lc, col_alt)
      lt <- c(lt, 2); pc <- c(pc, NA)
    }
    lines(tr$gen, tr$q, col = col_main, lwd = 3)
    if (input$show_sim) {
      points(sim_table$gen, sim_table$q, pch = 22, bg = col_pink, cex = 1.3)
      leg <- c(leg, "colleague's table"); lc <- c(lc, "black"); lt <- c(lt, NA); pc <- c(pc, 22)
    }
    legend("right", legend = leg, col = lc, lwd = 2.5, lty = lt, pch = pc, pt.bg = col_pink, bty = "n")
  })

  output$dist_plot <- renderPlot({
    if (is.na(qeq())) { plot.new(); text(0.5, 0.5, "No selection: no equilibrium"); return() }
    tr <- traj(); dist <- abs(tr$q - qeq())
    ok <- dist > 1e-12
    par(mar = c(5, 5, 6, 2))
    plot(tr$gen[ok], dist[ok], log = "y", type = "l", lwd = 3, col = col_main, las = 1,
         xlab = "Generation", ylab = expression("Distance from equilibrium " * d[t] * " (log scale)"))
    title("Distance from equilibrium", line = 4)
    mtext("A straight line on this scale = a constant decay factor", side = 3, line = 2, col = "grey40")
    if (lam() < 1) {
      tt <- seq(0, max(tr$gen), length.out = 200)
      lines(tt, abs(qeq() - input$q0) * lam()^tt, col = col_alt, lwd = 2.5, lty = 2)
    }
    abline(h = input$d, col = col_ok, lty = 3, lwd = 2)
    legend("topright", c("exact", expression(d[0] * lambda^t), "threshold"),
           col = c(col_main, col_alt, col_ok), lwd = 2.5, lty = c(1, 2, 3), bty = "n")
  })

  output$traj_text <- renderUI({
    if (input$sii + input$sjj == 0) return(HTML(no_sel_msg))
    ta <- t_approx(input$q0, input$d, input$sii, input$sjj)
    te <- t_exact(input$q0, input$d, input$sii, input$sjj)
    q1 <- next_q(input$q0, input$sii, input$sjj)
    d0 <- abs(qeq() - input$q0)
    closed1 <- if (d0 > 0) (d0 - abs(qeq() - q1)) / d0 else NA
    HTML(sprintf(paste0(
      "\u03bb = <b>%s</b>, so the prediction closes %s%% of the remaining gap every generation. ",
      "In the first generation the exact model actually closes <b>%s%%</b>.<br>",
      "Generations to get within %s of q<sub>eq</sub> = %s: prediction <b>%s</b> (%s years), exact iteration <b>%s</b> (%s years).%s"),
      fmt(lam(), 4), fmt(100 * (1 - lam()), 3), fmt(100 * closed1, 3),
      fmt(input$d), fmt(qeq(), 4), fmt(ta, 4), fmt(ta / input$gpy, 3),
      ifelse(is.na(te), "> 5,000", te), ifelse(is.na(te), "?", fmt(te / input$gpy, 3)),
      if (lam() >= 1) "<br><i>\u03bb = 1: one homozygote is as fit as the heterozygote, so the distance does not shrink by a constant fraction. The exact approach is very slow.</i>" else ""))
  })

  # ----- tab 5: change the baiting program -----
  sii_schedule <- reactive({
    n <- input$years * input$gpy
    switch(input$prog,
      new  = rep(input$sii_new, n),
      stop = rep(0, n),
      alt  = rep(rep(c(input$sii, 0), each = input$gpy), length.out = n))
  })

  switch_traj <- reactive({
    q_start <- if (is.na(qeq())) input$q0 else qeq()
    sch <- sii_schedule()
    data.frame(gen = 0:length(sch), q = iterate_q(q_start, sch, input$sjj))
  })

  output$switch_plot <- renderPlot({
    st <- switch_traj(); n <- max(st$gen)
    par(mar = c(5, 5, 6, 2))
    plot(st$gen, st$q, type = "l", lwd = 3, col = col_main, las = 1, ylim = c(0, 1),
         xlab = "Generations since the switch", ylab = "q (frequency of resistance allele j)")
    title("After the switch", line = 4)
    yrs <- pretty(c(0, n / input$gpy))
    axis(3, at = yrs * input$gpy, labels = yrs, col.axis = "grey40")
    mtext("Years", side = 3, line = 2, col = "grey40")
    if (!is.na(qeq())) abline(h = qeq(), lty = 3, col = col_ref)
    if (input$prog == "new") abline(h = q_eq_fun(input$sii_new, input$sjj), lty = 2, col = col_alt, lwd = 2)
    legend("topright", c("old equilibrium", if (input$prog == "new") "new equilibrium"),
           col = c(col_ref, if (input$prog == "new") col_alt), lty = c(3, if (input$prog == "new") 2),
           lwd = 2, bty = "n")
  })

  output$map_plot <- renderPlot({
    sg <- seq(0.01, 0.99, length.out = 197)
    par(mar = c(5, 5, 3, 2))
    plot(q_eq_fun(sg, input$sjj), lambda_fun(sg, input$sjj), type = "l", lwd = 3, col = col_ref,
         xlim = c(0, 1), ylim = c(0, 1), las = 1,
         xlab = expression(q[eq] ~ "(where resistance settles)"),
         ylab = expression(lambda ~ "(closer to 1 = slower)"),
         main = sprintf("Every bait strength, with s_jj = %.2f: where it goes and how fast", input$sjj))
    if (!is.na(qeq())) points(qeq(), lam(), pch = 19, cex = 1.6, col = col_main)
    if (input$prog == "new")
      points(q_eq_fun(input$sii_new, input$sjj), lambda_fun(input$sii_new, input$sjj),
             pch = 17, cex = 1.6, col = col_alt)
    legend("topright", c("current program (sidebar)", if (input$prog == "new") "new program"),
           pch = c(19, if (input$prog == "new") 17), col = c(col_main, if (input$prog == "new") col_alt),
           bty = "n")
  })

  output$switch_text <- renderUI({
    st <- switch_traj(); qend <- tail(st$q, 1)
    extra <- switch(input$prog,
      new = sprintf("New program: q<sub>eq</sub> = <b>%s</b>, \u03bb = <b>%s</b>.",
                    fmt(q_eq_fun(input$sii_new, input$sjj), 4), fmt(lambda_fun(input$sii_new, input$sjj), 4)),
      stop = "No bait: s<sub>ii</sub> = 0, so ii and ij rats are equally fit and only jj pays a cost.",
      alt = sprintf("Alternating %d generations with bait (s<sub>ii</sub> = %s) and %d without.",
                    input$gpy, fmt(input$sii), input$gpy))
    HTML(sprintf("Start q = %s. After %d years (%d generations), q = <b>%s</b>. %s",
                 fmt(st$q[1], 4), input$years, max(st$gen), fmt(qend, 4), extra))
  })

  # ----- tab 6: one generation -----
  output$gen_table <- renderTable({
    q <- input$q0; p <- 1 - q; w <- fitness(input$sii, input$sjj)
    pre <- c(p^2, 2 * p * q, q^2); wb <- sum(pre * w)
    data.frame(Genotype = c("ii", "ij", "jj"),
               `Zygotes (HW)` = pre, `Relative fitness w` = w,
               `Frequency x w` = pre * w, `Survivors (after selection)` = pre * w / wb,
               check.names = FALSE)
  }, digits = 5)

  output$gen_text <- renderUI({
    q <- input$q0; p <- 1 - q; s1 <- input$sii; s2 <- input$sjj
    q1 <- next_q(q, s1, s2); w <- fitness(s1, s2)
    post <- c(p^2, 2 * p * q, q^2) * w / wbar_fun(p, s1, s2)
    HTML(sprintf(paste0(
      "w\u0304 = 1 \u2212 p<sup>2</sup>s<sub>ii</sub> \u2212 q<sup>2</sup>s<sub>jj</sub> = <b>%s</b>.<br>",
      "q<sub>t+1</sub> = x\u2032<sub>jj</sub> + \u00bd x\u2032<sub>ij</sub> = <b>%s</b>, so \u0394q = <b>%s</b> ",
      "and \u0394p = <b>%s</b> (formula: %s).<br>",
      "Heterozygotes among survivors: <b>%s</b>. Hardy-Weinberg at the survivors' own allele frequency would predict 2p<sub>t+1</sub>q<sub>t+1</sub> = %s. ",
      "Which would you expect to see if you trapped adults after selection?"),
      fmt(wbar_fun(p, s1, s2), 5), fmt(q1, 5), fmt(q1 - q, 4), fmt(q - q1, 4),
      fmt(delta_p(p, s1, s2), 4), fmt(post[2], 4), fmt(2 * q1 * (1 - q1), 4)))
  })
}

shinyApp(ui, server)
