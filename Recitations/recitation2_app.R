# =====================================================================
#  BIOL 4260 Population Genetics | Recitation 2 companion app
#  Champlain Valley orchard sweep: selection, dominance, and odds
#
#  How to run (RStudio on UVM Open OnDemand, or your own computer):
#    1. install.packages("shiny")      # only the first time
#    2. Open this file and click "Run App", or in the console type:
#         shiny::runApp("recitation2_app.R")
#
#  Only needs the 'shiny' package. All plots use base R graphics.
#
#  Model (lectures 04.1, 04.2, 05). Locus beta, alleles i (resistant,
#  frequency p) and j (susceptible, frequency q = 1 - p).
#    w_ii = 1,  w_ij = 1 - h s_jj,  w_jj = 1 - s_jj
#    wbar     = 1 - 2pq h s_jj - q^2 s_jj
#    p_{t+1}  = [p^2 + pq(1 - h s_jj)] / wbar
#    Delta p  = pq s_jj [ph + q(1 - h)] / wbar
#    O_{t+1}  = O_t (p w_ii + q w_ij) / (p w_ij + q w_jj),  O = p/q
#  Sweep-time formula (lecture 04.2, constant per-allele advantage s):
#    t = ln[ p1(1 - p0) / (p0(1 - p1)) ] / ln(1 + s)
#  From one copy (p0 = 1/2N) to one remaining j copy (p1 = 1 - 1/2N):
#    t ~ 2 ln(2N) / ln(1 + s)  ~  2 ln(2N) / s
# =====================================================================

library(shiny)

# ---------- model functions ------------------------------------------
fitness <- function(s, h) c(ii = 1, ij = 1 - h * s, jj = 1 - s)

wbar_fun <- function(p, s, h) { q <- 1 - p; 1 - 2 * p * q * h * s - q^2 * s }

next_p <- function(p, s, h) {
  q <- 1 - p
  (p^2 + p * q * (1 - h * s)) / wbar_fun(p, s, h)
}

delta_p <- function(p, s, h) {
  q <- 1 - p
  p * q * s * (p * h + q * (1 - h)) / wbar_fun(p, s, h)
}

# factor by which the odds O = p/q are multiplied in one generation
odds_mult <- function(p, s, h) {
  q <- 1 - p; w <- fitness(s, h)
  (p * w["ii"] + q * w["ij"]) / (p * w["ij"] + q * w["jj"])
}

# iterate the exact recursion until p reaches p_end (or max_gen)
trajectory <- function(p0, s, h, p_end, max_gen = 20000) {
  p <- numeric(max_gen + 1); p[1] <- p0; t <- 1
  while (p[t] < p_end && t <= max_gen) { p[t + 1] <- next_p(p[t], s, h); t <- t + 1 }
  data.frame(gen = 0:(t - 1), p = p[1:t])
}

gens_to <- function(traj, p_end) {
  k <- which(traj$p >= p_end)[1]
  if (is.na(k)) NA else traj$gen[k]
}

t_formula <- function(p0, p1, s, approx = FALSE) {
  fold <- p1 * (1 - p0) / (p0 * (1 - p1))
  log(fold) / (if (approx) s else log(1 + s))
}

# colour-blind-safe palette (Okabe-Ito)
col_main <- "#0072B2"; col_h0 <- "#D55E00"; col_h5 <- "#009E73"
col_h1 <- "#CC79A7"; col_ref <- "grey55"; col_mark <- "#E69F00"

fmt <- function(x, d = 3) format(signif(x, d), big.mark = ",", scientific = FALSE, trim = TRUE)

# ---------- user interface -------------------------------------------
ui <- fluidPage(
  titlePanel("Recitation 2: How fast does pyrethroid resistance spread?"),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Selection at locus \u03b2"),
      sliderInput("s", HTML("s<sub>jj</sub> (cost to susceptible jj)"),
                  min = 0.01, max = 0.90, value = 0.20, step = 0.01),
      sliderInput("h", "h (dominance; 0 = resistance dominant, 1 = recessive)",
                  min = 0, max = 1, value = 0.50, step = 0.01),
      helpText(HTML("w<sub>ii</sub> = 1, w<sub>ij</sub> = 1 \u2212 h s<sub>jj</sub>,",
                    "w<sub>jj</sub> = 1 \u2212 s<sub>jj</sub>. Enter the values",
                    "you calculated in Question 1.")),
      hr(),
      h4("Starting point"),
      radioButtons("start", NULL,
                   choices = c("Standing variation (choose p0)" = "stand",
                               "One new mutant copy (p0 = 1/2N)" = "new")),
      conditionalPanel("input.start == 'stand'",
        sliderInput("p0", HTML("p<sub>0</sub> (starting frequency of \u03b2<sub>i</sub>)"),
                    min = 0.01, max = 0.95, value = 0.10, step = 0.01)),
      numericInput("N", "N (census number of diploid flies)",
                   value = 10000, min = 10, max = 1e8, step = 1000),
      numericInput("gpy", "Generations per year", value = 14, min = 1, max = 50),
      hr(),
      checkboxInput("ghosts", "Overlay h = 0, 0.5 and 1 (same s)", FALSE),
      actionButton("save", "Save current curve for comparison"),
      actionButton("clear", "Clear saved"),
      helpText("Tip: write down your prediction BEFORE you move a slider.")
    ),
    mainPanel(width = 9,
      tabsetPanel(id = "tabs",
        tabPanel("1. Trajectory",
          plotOutput("traj_plot", height = "430px"),
          htmlOutput("traj_text")),
        tabPanel("2. \u0394p vs p",
          plotOutput("dp_plot", height = "400px"),
          checkboxInput("pieces", "Show the three pieces of \u0394p (pq, bracket, mean fitness)", FALSE),
          conditionalPanel("input.pieces", plotOutput("pieces_plot", height = "260px")),
          htmlOutput("dp_text")),
        tabPanel("3. Odds",
          fluidRow(
            column(6, plotOutput("odds_time", height = "400px")),
            column(6, plotOutput("odds_mult", height = "400px"))),
          htmlOutput("odds_text")),
        tabPanel("4. Sweep time",
          sliderInput("s_add", "Per-allele advantage s (additive / multiplicative model)",
                      min = 0.005, max = 0.5, value = 0.05, step = 0.005, width = "60%"),
          fluidRow(
            column(6, plotOutput("t_vs_N", height = "380px")),
            column(6, plotOutput("t_vs_s", height = "380px"))),
          htmlOutput("t_text")),
        tabPanel("5. One generation (check)",
          h4("One generation of selection, starting from the current p\u2080"),
          tableOutput("gen_table"),
          htmlOutput("gen_text"))
      )
    )
  )
)

# ---------- server ----------------------------------------------------
server <- function(input, output, session) {

  N2 <- reactive(2 * max(10, input$N))
  p_start <- reactive(if (input$start == "new") 1 / N2() else input$p0)
  p_end   <- reactive(if (input$start == "new") 1 - 1 / N2() else 0.99)

  traj <- reactive(trajectory(p_start(), input$s, input$h, p_end()))
  ghost_traj <- function(h) trajectory(p_start(), input$s, h, p_end())

  saved <- reactiveVal(NULL)
  observeEvent(input$save, saved(list(
    traj = traj(), s = input$s, h = input$h, p0 = p_start(),
    label = sprintf("saved: s=%.2f, h=%.2f, p0=%s", input$s, input$h, fmt(p_start())))))
  observeEvent(input$clear, saved(NULL))

  # ----- tab 1: trajectory -----
  output$traj_plot <- renderPlot({
    tr <- traj(); sv <- saved()
    curves <- list(tr)
    if (input$ghosts) curves <- c(curves, lapply(c(0, 0.5, 1), ghost_traj))
    if (!is.null(sv)) curves <- c(curves, list(sv$traj))
    xmax <- max(sapply(curves, function(d) max(d$gen)), 5) * 1.05
    par(mar = c(5, 5, 6, 2))
    plot(NA, xlim = c(0, xmax), ylim = c(0, 1), las = 1,
         xlab = "Generation", ylab = expression("Frequency of resistance allele " * beta[i] * ", " * p))
    title("Allele frequency over time", line = 4)
    yrs <- pretty(c(0, xmax / input$gpy))
    axis(3, at = yrs * input$gpy, labels = yrs, col.axis = "grey40")
    mtext("Years", side = 3, line = 2, col = "grey40")
    abline(h = c(p_end(), 0.5), lty = 3, col = col_ref)
    if (!is.null(sv)) lines(sv$traj$gen, sv$traj$p, col = col_ref, lwd = 3)
    leg <- c(sprintf("current: s=%.2f, h=%.2f", input$s, input$h)); lc <- col_main
    if (input$ghosts) {
      g <- lapply(c(0, 0.5, 1), ghost_traj)
      lines(g[[1]]$gen, g[[1]]$p, col = col_h0, lwd = 2, lty = 2)
      lines(g[[2]]$gen, g[[2]]$p, col = col_h5, lwd = 2, lty = 2)
      lines(g[[3]]$gen, g[[3]]$p, col = col_h1, lwd = 2, lty = 2)
      leg <- c(leg, "h = 0 (dominant)", "h = 0.5 (additive)", "h = 1 (recessive)")
      lc <- c(lc, col_h0, col_h5, col_h1)
    }
    lines(tr$gen, tr$p, col = col_main, lwd = 3)
    if (!is.null(sv)) { leg <- c(leg, sv$label); lc <- c(lc, col_ref) }
    legend("bottomright", legend = leg, col = lc, lwd = 2.5, bty = "n",
           lty = c(1, if (input$ghosts) rep(2, 3), if (!is.null(sv)) 1))
  })

  output$traj_text <- renderUI({
    t_end <- gens_to(traj(), p_end())
    HTML(sprintf(
      "Start p<sub>0</sub> = %s, end p = %s. Generations to reach the end: <b>%s</b> (about <b>%s years</b> at %g generations per year).%s",
      fmt(p_start()), fmt(p_end(), 6),
      ifelse(is.na(t_end), "> 20,000", format(t_end, big.mark = ",")),
      ifelse(is.na(t_end), "?", fmt(t_end / input$gpy, 3)), input$gpy,
      if (input$h == 1 && input$start == "new")
        "<br><i>With h = 1 a single new copy is hidden in heterozygotes and spreads extremely slowly.</i>" else ""))
  })

  # ----- tab 2: delta p vs p -----
  pgrid <- seq(0.001, 0.999, length.out = 999)

  output$dp_plot <- renderPlot({
    dp <- delta_p(pgrid, input$s, input$h)
    curves <- list(dp)
    if (input$ghosts) curves <- c(curves, lapply(c(0, 0.5, 1), function(h) delta_p(pgrid, input$s, h)))
    sv <- saved(); if (!is.null(sv)) curves <- c(curves, list(delta_p(pgrid, sv$s, sv$h)))
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, 1), ylim = c(0, max(unlist(curves)) * 1.1), las = 1,
         xlab = "p (frequency of resistance allele)", ylab = expression(Delta * p ~ "per generation"),
         main = expression("Rate of selection: " * Delta * p * " vs " * p))
    abline(v = 0.5, lty = 3, col = col_ref)
    if (!is.null(sv)) lines(pgrid, delta_p(pgrid, sv$s, sv$h), col = col_ref, lwd = 3)
    if (input$ghosts) {
      lines(pgrid, curves[[2]], col = col_h0, lwd = 2, lty = 2)
      lines(pgrid, curves[[3]], col = col_h5, lwd = 2, lty = 2)
      lines(pgrid, curves[[4]], col = col_h1, lwd = 2, lty = 2)
      legend("topright", c("h = 0", "h = 0.5", "h = 1"), col = c(col_h0, col_h5, col_h1),
             lwd = 2, lty = 2, bty = "n")
    }
    lines(pgrid, dp, col = col_main, lwd = 3)
    k <- which.max(dp)
    points(pgrid[k], dp[k], pch = 19, col = col_main, cex = 1.4)
    if (input$start == "stand") {
      points(input$p0, delta_p(input$p0, input$s, input$h), pch = 21, bg = col_mark, cex = 1.6)
    }
  })

  output$pieces_plot <- renderPlot({
    q <- 1 - pgrid; s <- input$s; h <- input$h
    par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
    plot(pgrid, pgrid * q, type = "l", lwd = 3, col = col_main, las = 1,
         xlab = "p", ylab = "pq", main = "Variation: pq")
    plot(pgrid, s * (pgrid * h + q * (1 - h)), type = "l", lwd = 3, col = col_main, las = 1,
         ylim = c(0, s), xlab = "p", ylab = "s[ph + q(1-h)]",
         main = "Allele fitness difference")
    plot(pgrid, wbar_fun(pgrid, s, h), type = "l", lwd = 3, col = col_main, las = 1,
         ylim = c(1 - s, 1), xlab = "p", ylab = expression(bar(w)), main = "Mean fitness (denominator)")
  })

  output$dp_text <- renderUI({
    dp <- delta_p(pgrid, input$s, input$h)
    HTML(sprintf(
      "Filled blue dot: the peak of \u0394p, at p \u2248 <b>%s</b>.%s<br>\u0394p = pq s<sub>jj</sub>[ph + q(1 \u2212 h)] / w\u0304. Tick the box above to see how each piece changes with p.",
      fmt(pgrid[which.max(dp)], 2),
      if (input$start == "stand") sprintf(" Orange dot: your p<sub>0</sub> = %s.", fmt(input$p0, 2)) else ""))
  })

  # ----- tab 3: odds -----
  output$odds_time <- renderPlot({
    tr <- traj(); O <- tr$p / (1 - tr$p)
    par(mar = c(5, 5, 3, 2))
    plot(tr$gen, O, log = "y", type = "l", lwd = 3, col = col_main, las = 1, yaxt = "n",
         xlab = "Generation", ylab = expression("Odds " * O == p / q * " (log scale)"),
         main = "Odds over time")
    ticks <- 10^(floor(log10(min(O))):ceiling(log10(max(O))))
    axis(2, at = ticks, labels = formatC(ticks, format = "g"), las = 1, cex.axis = 0.8)
    abline(h = 1, lty = 3, col = col_ref)
    sv <- saved(); if (!is.null(sv)) lines(sv$traj$gen, sv$traj$p / (1 - sv$traj$p), col = col_ref, lwd = 3)
  })

  output$odds_mult <- renderPlot({
    m <- odds_mult(pgrid, input$s, input$h)
    curves <- list(m)
    if (input$ghosts) curves <- c(curves, lapply(c(0, 0.5, 1), function(h) odds_mult(pgrid, input$s, h)))
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(0, 1), ylim = range(c(1, unlist(curves))), las = 1,
         xlab = "p", ylab = expression(O[t + 1] / O[t]),
         main = "Odds multiplier each generation")
    abline(h = 1, lty = 3, col = col_ref)
    if (input$ghosts) {
      lines(pgrid, curves[[2]], col = col_h0, lwd = 2, lty = 2)
      lines(pgrid, curves[[3]], col = col_h5, lwd = 2, lty = 2)
      lines(pgrid, curves[[4]], col = col_h1, lwd = 2, lty = 2)
      legend("top", c("h = 0", "h = 0.5", "h = 1"), col = c(col_h0, col_h5, col_h1),
             lwd = 2, lty = 2, bty = "n", horiz = TRUE)
    }
    lines(pgrid, m, col = col_main, lwd = 3)
  })

  output$odds_text <- renderUI({
    m <- odds_mult(c(0.001, 0.999), input$s, input$h)
    HTML(sprintf(
      "Left: if the odds rise in a straight line on the log scale, they are multiplied by the same factor every generation. Right: that factor, (p w<sub>ii</sub> + q w<sub>ij</sub>) / (p w<sub>ij</sub> + q w<sub>jj</sub>). It is <b>%s</b> when \u03b2<sub>i</sub> is rare and <b>%s</b> when it is common. A flat line means a constant multiplier, the assumption behind the sweep-time formula.",
      fmt(m[1]), fmt(m[2])))
  })

  # ----- tab 4: sweep time -----
  output$t_vs_N <- renderPlot({
    Ns <- 10^seq(2, 8, length.out = 200); s <- input$s_add
    t_new <- t_formula(1 / (2 * Ns), 1 - 1 / (2 * Ns), s)
    p0s <- if (input$start == "stand") input$p0 else 0.25
    t_std <- t_formula(p0s, 0.99, s)
    par(mar = c(5, 5, 3, 2))
    plot(Ns, t_new, log = "x", type = "l", lwd = 3, col = col_main, las = 1, xaxt = "n",
         ylim = c(0, max(t_new) * 1.05),
         xlab = "N (log scale)", ylab = "Generations", main = sprintf("Sweep time vs N  (s = %.3f)", s))
    axis(1, at = 10^(2:8), labels = parse(text = paste0("10^", 2:8)))
    abline(h = t_std, col = col_mark, lwd = 2, lty = 2)
    points(input$N, t_formula(1 / N2(), 1 - 1 / N2(), s), pch = 19, cex = 1.5, col = col_main)
    legend("topleft", c("new mutation: 1/2N to 1 - 1/2N",
                        sprintf("standing variation: p0 = %s to 0.99", fmt(p0s, 2))),
           col = c(col_main, col_mark), lwd = 2.5, lty = c(1, 2), bty = "n")
  })

  output$t_vs_s <- renderPlot({
    ss <- seq(0.005, 0.5, length.out = 200)
    t_new <- t_formula(1 / N2(), 1 - 1 / N2(), ss)
    par(mar = c(5, 5, 3, 2))
    plot(ss, t_new, type = "l", lwd = 3, col = col_main, las = 1, log = "y",
         xlab = "s (per-allele advantage)", ylab = "Generations (log scale)",
         main = sprintf("Sweep time vs s  (N = %s)", format(input$N, big.mark = ",")))
    lines(ss, t_formula(1 / N2(), 1 - 1 / N2(), ss, approx = TRUE), col = col_h0, lwd = 2, lty = 2)
    points(input$s_add, t_formula(1 / N2(), 1 - 1 / N2(), input$s_add), pch = 19, cex = 1.5, col = col_main)
    legend("topright", c("exact: ln(1 + s) in denominator", "approx: s in denominator"),
           col = c(col_main, col_h0), lwd = 2.5, lty = c(1, 2), bty = "n")
  })

  output$t_text <- renderUI({
    s <- input$s_add
    te <- t_formula(1 / N2(), 1 - 1 / N2(), s); ta <- t_formula(1 / N2(), 1 - 1 / N2(), s, TRUE)
    HTML(sprintf(paste0(
      "This tab uses the lecture formula t = ln(fold change in odds) / ln(1 + s), which assumes a constant per-allele advantage s ",
      "(it ignores the s<sub>jj</sub> and h sliders). New mutation with N = %s: <b>%s</b> generations exact, ",
      "<b>%s</b> approximate (<b>%s</b> years exact). Fold change in odds = %s, compared with (2N)<sup>2</sup> = %s."),
      format(input$N, big.mark = ","), fmt(te, 4), fmt(ta, 4), fmt(te / input$gpy, 3),
      format((N2() - 1)^2, scientific = TRUE, digits = 6),
      format(N2()^2, scientific = TRUE, digits = 3)))
  })

  # ----- tab 5: one generation -----
  output$gen_table <- renderTable({
    p <- p_start(); q <- 1 - p; w <- fitness(input$s, input$h)
    pre <- c(p^2, 2 * p * q, q^2); wb <- sum(pre * w); post <- pre * w / wb
    data.frame(Genotype = c("ii", "ij", "jj"),
               `Before selection` = pre, `Relative fitness w` = w,
               `Frequency x w` = pre * w, `After selection` = post, check.names = FALSE)
  }, digits = 5)

  output$gen_text <- renderUI({
    p <- p_start(); s <- input$s; h <- input$h; q <- 1 - p
    p1 <- next_p(p, s, h)
    HTML(sprintf(paste0(
      "Mean fitness w\u0304 = <b>%s</b> (shortcut 1 \u2212 2pq h s<sub>jj</sub> \u2212 q<sup>2</sup>s<sub>jj</sub> = %s).<br>",
      "p<sub>t+1</sub> = x\u2032<sub>ii</sub> + \u00bd x\u2032<sub>ij</sub> = <b>%s</b>, so \u0394p = <b>%s</b> ",
      "(formula: %s).<br>Odds go from %s to %s, a multiplier of %s."),
      fmt(sum(c(p^2, 2*p*q, q^2) * fitness(s, h)), 5), fmt(wbar_fun(p, s, h), 5),
      fmt(p1, 5), fmt(p1 - p, 4), fmt(delta_p(p, s, h), 4),
      fmt(p / q, 4), fmt(p1 / (1 - p1), 4), fmt(odds_mult(p, s, h), 4)))
  })
}

shinyApp(ui, server)
